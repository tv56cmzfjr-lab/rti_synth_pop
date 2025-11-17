# Description: This script downloads the PUMS and geographic data for the given state.
# CC BY-NC-SA 4.0
# Kruskamp, N., Kery, C., & Rineer, J. rti_synth_pop [Computer software].
# https://github.com/RTIInternational/rti_synth_pop
# nkruskamp@rti.org , ckery@rti.org, jrin@rti.org

# Load necessary libraries
# install.packages(c("here", "utils"))
library(here)
library(utils)

# --- Configuration ---
# Replicating settings from rti_synth_pop/config.py
STATE_INFO <- list(c("WY", "56"))
YEAR <- 2019

# Define the directory for raw data
raw_data_dir <- here("data", "raw")
dir.create(raw_data_dir, showWarnings = FALSE, recursive = TRUE)

# --- Function to Generate URLs and Paths ---

#' Create a list of URLs and output paths for required data files
#'
#' @param state_info A list of vectors, where each vector contains a state
#'   abbreviation and FIPS code.
#' @param year The year for the data.
#' @param raw_data_dir The directory to save files.
#' @return A list of lists, where each inner list contains an input URL and output path.
create_download_parametrization <- function(state_info, year, raw_data_dir) {
  base_tiger_url <- paste0("https://www2.census.gov/geo/tiger/TIGER", year, "/")
  base_pums_url <- paste0("https://www2.census.gov/programs-surveys/acs/data/pums/", year, "/5-Year/")

  tasks <- list()

  # Add state geography file
  tasks[["state_geo"]] <- list(
    input_url = paste0(base_tiger_url, "STATE/tl_", year, "_us_state.zip"),
    output_path = file.path(raw_data_dir, paste0("tl_", year, "_us_state.zip"))
  )

  # Add files for each state
  for (state in state_info) {
    st_abbr <- tolower(state[1])
    st_fips <- state[2]

    # PUMS household data
    tasks[[paste0(st_abbr, "_pums-h")]] <- list(
      input_url = paste0(base_pums_url, "csv_h", st_abbr, ".zip"),
      output_path = file.path(raw_data_dir, paste0("csv_h", st_abbr, "_", year, ".zip"))
    )

    # PUMS person data
    tasks[[paste0(st_abbr, "_pums-p")]] <- list(
      input_url = paste0(base_pums_url, "csv_p", st_abbr, ".zip"),
      output_path = file.path(raw_data_dir, paste0("csv_p", st_abbr, "_", year, ".zip"))
    )

    # Block group geography data
    tasks[[paste0(st_abbr, "_bg_geo")]] <- list(
      input_url = paste0(base_tiger_url, "BG/tl_", year, "_", st_fips, "_bg.zip"),
      output_path = file.path(raw_data_dir, paste0("tl_", year, "_", st_fips, "_bg.zip"))
    )

    # PUMA geography data
    tasks[[paste0(st_abbr, "_puma_geo")]] <- list(
      input_url = paste0(base_tiger_url, "PUMA/tl_", year, "_", st_fips, "_puma10.zip"),
      output_path = file.path(raw_data_dir, paste0("tl_", year, "_", st_fips, "_puma10.zip"))
    )
  }

  return(tasks)
}


# --- Task 1: Download PUMS and Geographic Data ---

#' Download a file from a URL
#'
#' @param input_url The URL of the file to download.
#' @param output_path The local path to save the file.
#' @return None, downloads a file.
download_data <- function(input_url, output_path) {
  if (!file.exists(output_path)) {
    message(paste("Downloading:", basename(output_path)))
    tryCatch({
      download.file(input_url, output_path, mode = "wb")
      message("...Success")
    }, error = function(e) {
      message(paste("...Failed to download:", e$message))
    })
  } else {
    message(paste("File already exists:", basename(output_path)))
  }
}


# --- Task 2: Download PUMS Data Dictionary ---

#' Download the PUMS data dictionary
#'
#' @param year The year for the data dictionary.
#' @param output_path The local path to save the CSV file.
#' @return None, downloads a file.
get_pums_data_dict <- function(year, output_path) {
  url <- paste0(
    "https://www2.census.gov/programs-surveys/acs/tech_docs/pums/data_dict/",
    "PUMS_Data_Dictionary_", year - 4, "-", year, ".csv"
  )
  download_data(url, output_path)
}


# --- Main Execution Logic ---

# # Generate the list of files to download
# download_tasks <- create_download_parametrization(STATE_INFO, YEAR, raw_data_dir)
#
# # Execute all download tasks
# for (task_name in names(download_tasks)) {
#   task <- download_tasks[[task_name]]
#   download_data(input_url = task$input_url, output_path = task$output_path)
# }
#
# # Download the data dictionary
# dict_output_path <- file.path(raw_data_dir, paste0("PUMS_Data_Dictionary_", YEAR - 4, "-", YEAR, ".csv"))
# get_pums_data_dict(year = YEAR, output_path = dict_output_path)
