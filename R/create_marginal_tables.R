# Description: This script creates the marginal tables for the synthetic population
# generation using DuckDB.
# CC BY-NC-SA 4.0
# Kruskamp, N., Kery, C., & Rineer, J. rti_synth_pop [Computer software].
# https://github.com/RTIInternational/rti_synth_pop
# nkruskamp@rti.org , ckery@rti.org, jrin@rti.org

# Load necessary libraries
# install.packages(c("here", "duckdb", "arrow", "tidyr", "dplyr"))
library(here)
library(duckdb)
library(arrow)
library(tidyr)
library(dplyr)

# --- Configuration ---
# Replicating settings from rti_synth_pop/config.py
STATE_INFO <- list(c("WY", "56"))
YEAR <- 2019
SURVEY <- "acs5"

# Define directories
raw_data_dir <- here("data", "raw")
interim_data_dir <- here("data", "interim")
dir.create(interim_data_dir, showWarnings = FALSE, recursive = TRUE)

# SQL queries for creating marginal tables (from config.py)
query_dict <- list(
  age = '
    SELECT GEOID,
    "B25007_003E" + "B25007_013E" as "<25",
    "B25007_004E" + "B25007_014E" as "25-34",
    "B25007_005E" + "B25007_015E" as "35-44",
    "B25007_006E" + "B25007_016E" as "45-54",
    "B25007_007E" + "B25007_017E" + "B25007_008E" + "B25007_018E" as "55-64",
    "B25007_009E" + "B25007_019E" as "65-74",
    "B25007_010E" + "B25007_011E" + "B25007_020E" + "B25007_021E" as ">=75"
  ',
  income = '
    SELECT GEOID,
    "B19001_002E" as "<10k",
    "B19001_003E" as "10k-15k",
    "B19001_004E" + "B19001_005E" as "15k-25k",
    "B19001_006E" + "B19001_007E" as "25k-35k",
    "B19001_008E" + "B19001_009E" + "B19001_010E" as "35k-50k",
    "B19001_011E" + "B19001_012E" + "B19001_013E" as "50k-100k",
    "B19001_014E" + "B19001_015E" + "B19001_016E" + "B19001_017E" as ">100k"
  ',
  size = '
    SELECT GEOID,
    "B11016_010E" as "1",
    "B11016_003E" + "B11016_011E" as "2",
    "B11016_004E" + "B11016_012E" as "3",
    "B11016_005E" + "B11016_013E" as "4",
    "B11016_006E" + "B11016_014E" as "5",
    "B11016_007E" + "B11016_015E" as "6",
    "B11016_008E" + "B11016_016E" as "7+"
  ',
  ethnicity = '
    SELECT GEOID,
    "B11001I_001E" as hispanic,
    "B11001_001E" - "B11001I_001E" as not_hispanic
  ',
  race = '
    SELECT GEOID,
    "B11001A_001E" as "white",
    "B11001B_001E" as "black",
    "B11001D_001E" as "asian",
    "B11001C_001E" + "B11001E_001E" + "B11001F_001E" as "other",
    "B11001G_001E" as "twoplusraces"
  '
)


# --- Task: Create Marginal Tables ---

#' Process census data to create marginal tables.
#'
#' @param input_path Path to the input Parquet file with census data.
#' @param query A SQL query string to transform the data.
#' @param output_path Path for the output Parquet file.
#' @return None, writes a file.
make_marginal_tables <- function(input_path, query, output_path) {
  if (!file.exists(input_path)) {
    message(paste("Input file not found:", input_path))
    return()
  }

  message(paste("Creating marginal table:", basename(output_path)))

  # Establish a DuckDB connection
  con <- dbConnect(duckdb())
  on.exit(dbDisconnect(con, shutdown = TRUE))

  # The FROM clause will read directly from the Parquet file
  full_query <- paste(query, "FROM read_parquet(?)")

  # Prepare and execute the query
  # Using prepared statements to safely handle the file path
  result_df <- dbGetQuery(con, full_query, params = list(input_path))

  # Melt the dataframe (long format)
  melted_df <- result_df %>%
    pivot_longer(
      cols = -GEOID,
      names_to = "variable",
      values_to = "value"
    )

  # Write the final dataframe to a Parquet file
  write_parquet(melted_df, output_path)
  message("...Success")
}


# --- Main Execution Logic ---

# # Loop through each state and each variable to create the marginal tables
# for (state in STATE_INFO) {
#   st_abbr <- state[1]
#   st_fips <- state[2]
#
#   for (var_name in names(query_dict)) {
#     query <- query_dict[[var_name]]
#
#     input_file <- file.path(raw_data_dir, paste0(st_fips, "_", SURVEY, "_", YEAR, ".parquet"))
#     output_file <- file.path(interim_data_dir, paste0(st_fips, "_", SURVEY, "_", YEAR, "_", var_name, ".parquet"))
#
#     make_marginal_tables(input_path = input_file, query = query, output_path = output_file)
#   }
# }
