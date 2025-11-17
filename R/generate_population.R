# Description: This script generates complete synthetic population files.
# CC BY-NC-SA 4.0
# Kruskamp, N., Kery, C., & Rineer, J. rti_synth_pop [Computer software].
# https://github.com/RTIInternational/rti_synth_pop
# nkruskamp@rti.org , ckery@rti.org, jrin@rti.org

# Load necessary libraries
# install.packages(c("here", "arrow", "dplyr", "readr", "purrr", "stringr"))
library(here)
library(arrow)
library(dplyr)
library(readr)
library(purrr)
library(stringr)

# --- Configuration ---
STATE_INFO <- list(c("WY", "56"))
YEAR <- 2019

# Define directories
interim_data_dir <- here("data", "interim")
processed_data_dir <- here("data", "processed")
raw_data_dir <- here("data", "raw")
dir.create(processed_data_dir, showWarnings = FALSE, recursive = TRUE)

# Category mappings for recoding (from config.py)
category_maps <- list(
  size = setNames(0:6, c("1", "2", "3", "4", "5", "6", "7+")),
  age = setNames(0:6, c("<25", "25-34", "35-44", "45-54", "55-64", "65-74", ">=75")),
  income = setNames(0:6, c("<10k", "10k-15k", "15k-25k", "25k-35k", "35k-50k", "50k-100k", ">100k")),
  race = setNames(0:4, c("white", "black", "asian", "other", "twoplusraces")),
  ethnicity = setNames(0:1, c("hispanic", "not_hispanic"))
)

# Column renaming map
rename_synpop_h <- c(
  "serialno" = "SERIALNO",
  "blkgrp_fips" = "BG_GEOID",
  "hh_race" = "race",
  "hh_income" = "income",
  "hh_age" = "age",
  "hh_ethnicity" = "ethnicity",
  "puma_fips" = "PUMA_GEOID"
)

# --- Task: Generate Synthetic Population Files ---

#' Generate complete synthetic household and person population files.
#'
#' @param pums_h_path Path to the recoded PUMS household Parquet file.
#' @param pums_p_path Path to the raw PUMS person zip file.
#' @param sampled_serialno_path Path to the sampled serial numbers Parquet file.
#' @param output_path Path for the output household-level synthetic population Parquet file.
#' @param output_path_persons Path for the output person-level synthetic population Parquet file.
#' @return None, writes two files.
generate_synthetic_population <- function(pums_h_path, pums_p_path, sampled_serialno_path,
                                          output_path, output_path_persons) {
  message("Generating synthetic population files...")

  # --- 1. Load Data ---
  sampled_serialnos <- read_parquet(sampled_serialno_path)
  pums_h_df <- read_parquet(pums_h_path)

  # Helper to read all CSVs from a zip file
  read_zip_csvs <- function(zip_path, col_types, select_cols = NULL) {
    files_in_zip <- unzip(zip_path, list = TRUE)$Name
    csv_files <- files_in_zip[endsWith(files_in_zip, ".csv")]
    map_dfr(csv_files, ~ read_csv(unz(zip_path, .), col_types = col_types, col_select = all_of(select_cols)))
  }

  pums_p_df <- read_zip_csvs(
    pums_p_path,
    col_types = cols(.default = "c"),
    select_cols = c("SERIALNO", "SPORDER", "RAC1P", "HISP", "AGEP", "SEX", "RELSHIPP")
  ) %>%
    rename_with(tolower)

  # --- 2. Create Synthetic Household File ---

  # Join sampled serial numbers with the recoded PUMS data
  synthpop_df <- sampled_serialnos %>%
    select(SERIALNO = serialno, BG_GEOID = blkgrp_fips) %>%
    left_join(pums_h_df, by = "SERIALNO")

  # Reverse-map categorical variables to numeric codes
  for (col in names(category_maps)) {
    # Ensure column exists before trying to map
    if (col %in% names(synthpop_df)) {
      synthpop_df <- synthpop_df %>%
        mutate(!!col := recode(!!sym(col), !!!category_maps[[col]]))
    }
  }

  # Add unique hh_id and derive FIPS codes
  synthpop_households <- synthpop_df %>%
    rename(any_of(rename_synpop_h)) %>%
    mutate(
      state_fips = str_sub(blkgrp_fips, 1, 2),
      county_fips = str_sub(blkgrp_fips, 1, 5),
      tract_fips = str_sub(blkgrp_fips, 1, 11),
      # Create a unique hh_id, ensuring row_number() is consistent
      hh_id = paste0(state_fips, row_number())
    ) %>%
    select(
      hh_id, hh_age, hh_income, hh_race, size, serialno,
      state_fips, puma_fips, county_fips, tract_fips, blkgrp_fips
    )

  # Write household file
  write_parquet(synthpop_households, output_path)
  message(paste("Wrote household file to:", output_path))

  # --- 3. Create Synthetic Person File ---

  # Join synthetic households with the raw PUMS person data
  synthpop_persons <- synthpop_households %>%
    select(hh_id, serialno) %>%
    left_join(pums_p_df, by = "serialno") %>%
    select(hh_id, serialno, sporder, rac1p, agep, sex, relshipp)

  # Write person file
  write_parquet(synthpop_persons, output_path_persons)
  message(paste("Wrote person file to:", output_path_persons))
}

# --- Main Execution Logic ---
# # Loop through each state to generate the final population files
# for (state in STATE_INFO) {
#   st_abbr <- tolower(state[1])
#   st_fips <- state[2]
#
#   pums_h_file <- here(interim_data_dir, paste0("csv_h", st_fips, "_", YEAR, "_recoded.parquet"))
#   pums_p_file <- here(raw_data_dir, paste0("csv_p", st_abbr, "_", YEAR, ".zip"))
#   sampled_file <- here(interim_data_dir, paste0(st_fips, "_", YEAR, "_household_synthpop_serialnos.parquet"))
#
#   output_hh_file <- here(processed_data_dir, paste0(st_fips, "_", YEAR, "_households.parquet"))
#   output_p_file <- here(processed_data_dir, paste0(st_fips, "_", YEAR, "_persons.parquet"))
#
#   generate_synthetic_population(
#     pums_h_path = pums_h_file,
#     pums_p_path = pums_p_file,
#     sampled_serialno_path = sampled_file,
#     output_path = output_hh_file,
#     output_path_persons = output_p_file
#   )
# }
