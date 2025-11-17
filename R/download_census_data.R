# Description: This script downloads the census data for the states we are interested in.
# CC BY-NC-SA 4.0
# Kruskamp, N., Kery, C., & Rineer, J. rti_synth_pop [Computer software].
# https://github.com/RTIInternational/rti_synth_pop
# nkruskamp@rti.org , ckery@rti.org, jrin@rti.org

# Load necessary libraries
# install.packages(c("here", "tidycensus", "dplyr", "arrow", "tidyr", "readr", "stringr", "terra", "utils"))
library(here)
library(tidycensus)
library(dplyr)
library(arrow)
library(tidyr)
library(readr)
library(stringr)
library(terra)
library(utils)


# --- Configuration ---
# Replicating settings from rti_synth_pop/config.py
STATE_INFO <- list(c("WY", "56"))
YEAR <- 2019
SURVEY <- "acs5"

# Define the directory for raw data
raw_data_dir <- here("data", "raw")
dir.create(raw_data_dir, showWarnings = FALSE, recursive = TRUE)

# Census variables needed
CENSUS_COLS <- c(
    # RACE & ETHNICITY
    "B11001_001E", "B11001A_001E", "B11001B_001E", "B11001C_001E", "B11001D_001E",
    "B11001E_001E", "B11001F_001E", "B11001G_001E", "B11001H_001E", "B11001I_001E",
    # SIZE
    "B11016_001E", "B11016_003E", "B11016_004E", "B11016_005E", "B11016_006E",
    "B11016_007E", "B11016_008E", "B11016_010E", "B11016_011E", "B11016_012E",
    "B11016_013E", "B11016_014E", "B11016_015E", "B11016_016E",
    # INCOME
    "B19001_001E", "B19001_002E", "B19001_003E", "B19001_004E", "B19001_005E",
    "B19001_006E", "B19001_007E", "B19001_008E", "B19001_009E", "B19001_010E",
    "B19001_011E", "B19001_012E", "B19001_013E", "B19001_014E", "B19001_015E",
    "B19001_016E", "B19001_017E",
    # AGE
    "B25007_001E", "B25007_003E", "B25007_004E", "B25007_005E", "B25007_006E",
    "B25007_007E", "B25007_008E", "B25007_009E", "B25007_010E", "B25007_011E",
    "B25007_013E", "B25007_014E", "B25007_015E", "B25007_016E", "B25007_017E",
    "B25007_018E", "B25007_019E", "B25007_020E", "B25007_021E"
)

# --- Task 1: Download Census Data ---

#' Download all census columns needed for IPF by state
#'
#' This function downloads block group level data for a given state.
#' @param st_fips Character string for the state FIPS code (2 digits).
#' @param year Numeric, the year of the survey.
#' @param survey Character, the survey type (e.g., "acs5").
#' @param output_path Path object for the output Parquet file.
#' @return None, writes a file to the output_path.
download_census_data <- function(st_fips, year, survey, output_path) {
  message(paste("Downloading census data for state FIPS:", st_fips))

  # tidycensus needs the estimate columns without the "E" suffix
  vars_to_get <- sub("E$", "", CENSUS_COLS)

  # Download data using tidycensus
  # Note: A Census API key is recommended. Set with census_api_key("YOUR_KEY", install = TRUE)
  census_df_long <- get_acs(
    geography = "block group",
    variables = vars_to_get,
    state = st_fips,
    year = year,
    survey = survey,
    output = "wide"
  )

  # tidycensus appends E for estimate and M for margin of error. We only want estimates.
  # We select GEOID and the estimate columns.
  estimate_cols <- paste0(vars_to_get, "E")
  final_df <- census_df_long %>%
    select(GEOID, all_of(estimate_cols))

  # Write the output to a Parquet file
  write_parquet(final_df, output_path)
  message(paste("Successfully wrote census data to:", output_path))
}


# --- Task 2: Download State FIPS Codes ---

#' Download a table of all state codes and FIPS
#'
#' @param url Character string URL for the data file.
#' @param output_path Path object for the output Parquet file.
#' @return None, writes a file to the output_path.
download_state_fips <- function(url, output_path) {
  message("Downloading state FIPS codes")

  st_fips_df <- read_delim(url, delim = "|") %>%
    mutate(STATEFP = str_pad(STATEFP, 2, "left", "0"))

  write_parquet(st_fips_df, output_path)
  message(paste("Successfully wrote state FIPS to:", output_path))
}


# --- Task 3: Merge LandScan Rasters ---

#' Extract and merge LandScan population rasters
#'
#' NOTE: The LandScan data must be downloaded manually. The zip file should be
#' in the raw data folder.
#'
#' @param input_path Path to the LandScan zip file.
#' @param year The year of the data.
#' @param output_path Path for the final merged TIFF file.
#' @return None, writes the merged raster to output_path.
merge_landscan <- function(input_path, year, output_path) {
  message("Merging LandScan data")

  # Create a temporary directory to extract files
  temp_dir <- tempdir()

  # Path to the inner zip file within the main zip
  inner_zip_path <- paste0("landscan-usa-", year, "-night.zip")

  # Unzip the inner zip file from the outer zip file to the temp dir
  unzip(input_path, files = inner_zip_path, exdir = temp_dir)

  # List of TIFF files to extract from the inner zip
  files_to_extract <- c(
    paste0("landscan-usa-", year, "-conus-night.tif"),
    paste0("landscan-usa-", year, "-ak-night.tif"),
    paste0("landscan-usa-", year, "-hi-night.tif")
  )

  # Unzip the TIFFs from the inner zip
  unzip(file.path(temp_dir, inner_zip_path), files = files_to_extract, exdir = temp_dir)

  # Create full paths to the extracted tifs
  file_path_list <- file.path(temp_dir, files_to_extract)

  # Check which files were actually extracted
  existing_files <- file_path_list[file.exists(file_path_list)]
  if (length(existing_files) == 0) {
    stop("No TIFF files were found to merge. Check zip file contents and year.")
  }

  # Merge the rasters using terra
  raster_collection <- sprc(lapply(existing_files, rast))
  merged_raster <- merge(raster_collection)

  # Write the merged raster to the output file
  writeRaster(merged_raster, output_path, overwrite = TRUE)

  # Clean up temporary files
  unlink(temp_dir, recursive = TRUE)

  message(paste("Successfully merged LandScan rasters to:", output_path))
}

# --- Main Execution Logic ---
# This part would be called by a master script (like _targets.R in the future)

# # Example of how to run the functions:
# # 1. Download census data for each state
# for (state in STATE_INFO) {
#   st_abbr <- state[1]
#   st_fips <- state[2]
#   output_file <- file.path(raw_data_dir, paste0(st_fips, "_", SURVEY, "_", YEAR, ".parquet"))
#   download_census_data(st_fips = st_fips, year = YEAR, survey = SURVEY, output_path = output_file)
# }
#
# # 2. Download national state FIPS file
# fips_url <- "https://www2.census.gov/geo/docs/reference/codes2020/national_state2020.txt"
# fips_output_file <- file.path(raw_data_dir, "national_state2020.parquet")
# download_state_fips(url = fips_url, output_path = fips_output_file)
#
# # 3. Merge LandScan data
# landscan_input_file <- file.path(raw_data_dir, paste0("landscan-usa-", YEAR, "-night-assets.zip"))
# landscan_output_file <- file.path(raw_data_dir, paste0("landscan-usa-", YEAR, "-merged-night.tif"))
# merge_landscan(input_path = landscan_input_file, year = YEAR, output_path = landscan_output_file)
