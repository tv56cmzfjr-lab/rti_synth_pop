# Description: This script recodes the PUMS data to match the synthetic population data.
# CC BY-NC-SA 4.0
# Kruskamp, N., Kery, C., & Rineer, J. rti_synth_pop [Computer software].
# https://github.com/RTIInternational/rti_synth_pop
# nkruskamp@rti.org , ckery@rti.org, jrin@rti.org

# Load necessary libraries
# install.packages(c("here", "dplyr", "readr", "arrow", "stringr", "purrr"))
library(here)
library(dplyr)
library(readr)
library(arrow)
library(stringr)
library(purrr)

# --- Configuration ---
# Replicating settings from rti_synth_pop/config.py
STATE_INFO <- list(c("WY", "56"))
YEAR <- 2019

# Define directories
raw_data_dir <- here("data", "raw")
interim_data_dir <- here("data", "interim")
dir.create(interim_data_dir, showWarnings = FALSE, recursive = TRUE)

# PUMS column names (from config.py)
pums_h_col_dict <- list(
  "size" = "NP",
  "race" = "HHLDRRAC1P",
  "income" = "HINCP",
  "age" = "HHLDRAGEP",
  "ethnicity" = "HHLDRHISP"
)
pums_col_list <- unlist(pums_h_col_dict, use.names = FALSE)

# Recoding maps (from config.py)
race_map <- c(
  `1` = "white", `2` = "black", `6` = "asian", `9` = "twoplusraces",
  `3` = "other", `4` = "other", `5` = "other", `7` = "other", `8` = "other"
)

# --- Recoding Functions ---

#' Recode income into categories.
income_map <- function(column) {
  cut(
    column,
    breaks = c(-Inf, 9999, 14999, 24999, 34999, 49999, 99999, Inf),
    labels = c("<10k", "10k-15k", "15k-25k", "25k-35k", "35k-50k", "50k-100k", ">100k"),
    right = TRUE
  )
}

#' Recode age into categories.
age_map <- function(column) {
  cut(
    column,
    breaks = c(-1, 24.5, 34.5, 44.5, 54.5, 64.5, 74.5, Inf),
    labels = c("<25", "25-34", "35-44", "45-54", "55-64", "65-74", ">=75"),
    right = TRUE
  )
}

#' Recode ethnicity into categories.
ethnicity_map <- function(column) {
  cut(
    column,
    breaks = c(-1, 1, 100),
    labels = c("hispanic", "not_hispanic"),
    right = TRUE,
    ordered_result = FALSE
  )
}

# --- Task: Recode PUMS Data ---

#' Read and prepare PUMS household data for IPF.
#'
#' @param input_path Path to the PUMS Household zip file.
#' @param input_persons_path Path to the PUMS Person zip file.
#' @param year The year of the data.
#' @param output_path Path for the output Parquet file.
#' @return None, writes a file.
recode_pums_data <- function(input_path, input_persons_path, year, output_path) {
  message(paste("Recoding PUMS data for:", basename(input_path)))

  # Helper function to read all CSVs from a zip file
  read_zip_csvs <- function(zip_path, col_types, select_cols = NULL) {
    if (!file.exists(zip_path)) {
      warning(paste("Zip file not found:", zip_path))
      return(tibble())
    }
    files_in_zip <- unzip(zip_path, list = TRUE)$Name
    csv_files <- files_in_zip[endsWith(files_in_zip, ".csv")]

    if (length(csv_files) == 0) {
      warning(paste("No CSV files found in:", zip_path))
      return(tibble())
    }

    map_dfr(csv_files, ~ read_csv(unz(zip_path, .), col_types = col_types, col_select = all_of(select_cols)))
  }

  # Conditional logic for years before 2021
  if (year < 2021) {
    # Read persons data to get head of household info
    pums_p_df <- read_zip_csvs(
      input_persons_path,
      col_types = cols(.default = "c"),
      c("SERIALNO", "SPORDER", "RAC1P", "AGEP", "HISP")
    ) %>%
      rename(HHLDRRAC1P = RAC1P, HHLDRHISP = HISP, HHLDRAGEP = AGEP) %>%
      filter(as.integer(SPORDER) == 1) %>%
      select(-SPORDER)

    # Read household data
    pums_h_df <- read_zip_csvs(
      input_path,
      col_types = cols(.default = "c"),
      c("SERIALNO", "PUMA", "ST", "HINCP", "NP")
    )

    # Join household and person data
    pums_df <- pums_h_df %>%
      left_join(pums_p_df, by = "SERIALNO")
  } else {
    # For 2021 and later, household file has all needed columns
    pums_df <- read_zip_csvs(
      input_path,
      col_types = cols(.default = "c"),
      c("SERIALNO", "PUMA", "ST", pums_col_list)
    )
  }

  # Convert necessary columns to numeric for recoding
  # Specify columns to convert and suppress warnings for NAs
  cols_to_numeric <- c("NP", "HINCP", "HHLDRAGEP", "HHLDRRAC1P", "HHLDRHISP", "ST", "PUMA")

  # Ensure columns exist before trying to convert
  cols_to_convert <- intersect(cols_to_numeric, names(pums_df))

  pums_df_numeric <- pums_df %>%
    mutate(across(all_of(cols_to_convert), ~ as.numeric(suppressWarnings(.))))

  # Recode and clean the data
  pums_recode <- pums_df_numeric %>%
    filter(NP > 0) %>%
    filter(if_any(all_of(pums_col_list[-1]), ~ !is.na(.))) %>%
    mutate(
      size = as.factor(if_else(NP >= 7, "7+", as.character(NP))),
      race = as.factor(race_map[as.character(HHLDRRAC1P)]),
      income = income_map(HINCP),
      age = age_map(HHLDRAGEP),
      ethnicity = ethnicity_map(HHLDRHISP),
      PUMA_GEOID = paste0(str_pad(ST, 2, "left", "0"), str_pad(PUMA, 5, "left", "0")),
      SERIALNO = as.character(SERIALNO)
    ) %>%
    select(-all_of(c(pums_col_list, "ST", "PUMA")))

  # Write the output to a Parquet file
  write_parquet(pums_recode, output_path)
  message("...Success")
}


# --- Main Execution Logic ---
# # Loop through each state to recode PUMS data
# for (state in STATE_INFO) {
#   st_abbr <- tolower(state[1])
#   st_fips <- state[2]
#
#   input_file <- file.path(raw_data_dir, paste0("csv_h", st_abbr, "_", YEAR, ".zip"))
#   input_persons_file <- file.path(raw_data_dir, paste0("csv_p", st_abbr, "_", YEAR, ".zip"))
#   output_file <- file.path(interim_data_dir, paste0("csv_h", st_fips, "_", YEAR, "_recoded.parquet"))
#
#   recode_pums_data(
#     input_path = input_file,
#     input_persons_path = input_persons_file,
#     year = YEAR,
#     output_path = output_file
#   )
# }
