# Description: This script samples from the PUMS to fill the households expected by IPF.
# CC BY-NC-SA 4.0
# Kruskamp, N., Kery, C., & Rineer, J. rti_synth_pop [Computer software].
# https://github.com/RTIInternational/rti_synth_pop
# nkruskamp@rti.org , ckery@rti.org, jrin@rti.org

# Load necessary libraries
# install.packages(c("here", "arrow", "dplyr", "tidyr", "purrr", "furrr", "progressr"))
library(here)
library(arrow)
library(dplyr)
library(tidyr)
library(purrr)
library(furrr)
library(progressr)

# Source the helper functions
source(here("R", "sample_pums_functions.R"))

# --- Configuration ---
STATE_INFO <- list(c("WY", "56"))
YEAR <- 2019
SURVEY <- "acs5"

interim_data_dir <- here("data", "interim")
raw_data_dir <- here("data", "raw")
vars_list <- c("size", "age", "income", "race", "ethnicity")

# --- Task: Sample PUMS Serial Numbers ---

#' Sample from the PUMS in parallel to fill all households expected by IPF.
#'
#' @param ipf_path Path to the IPF counts Parquet file.
#' @param pums_h_path Path to the recoded PUMS Household Parquet file.
#' @param crosswalk_path Path to the PUMA/block group crosswalk Parquet file.
#' @param output_path Path for the output Parquet file of sampled serial numbers.
#' @return None, writes a file.
sample_pums_serial_numbers <- function(ipf_path, pums_h_path, crosswalk_path, output_path) {
  message("Starting PUMS serial number sampling...")

  # --- 1. Load and Prepare Data ---
  ipf_counts <- read_parquet(ipf_path) %>%
    filter(count > 0)

  pums_h_df <- read_parquet(pums_h_path) %>%
    mutate(PUMA_GEOID = as.integer(PUMA_GEOID))

  crosswalk <- read_parquet(crosswalk_path) %>%
    rename(GEOID = BG_GEOID) %>%
    mutate(PUMA_GEOID = as.integer(PUMA_GEOID))

  # Join IPF counts with crosswalk to get PUMA for each GEOID
  ipf_df <- ipf_counts %>%
    left_join(crosswalk, by = "GEOID") %>%
    # Round counts to determine the number of households to generate
    mutate(count = round(count + 0.1)) %>%
    filter(count > 0) %>%
    # Convert character variables to factors with consistent levels from `label_dict`
    mutate(across(all_of(vars_list), ~factor(.x, levels = label_dict[[cur_column()]])))

  # --- 2. Calculate PUMA Similarity ---
  scaled_euclidean_matrix <- get_similarity_df(pums_h_df, vars_list)

  # --- 3. Parallel Sampling ---
  # Set up parallel processing using the furrr package
  # The number of workers can be adjusted, e.g., plan(multisession, workers = 4)
  plan(multisession)

  message("Sampling households in parallel by PUMA...")

  # Split the IPF dataframe into a list of dataframes, one for each PUMA
  ipf_by_puma <- ipf_df %>%
    group_by(PUMA_GEOID) %>%
    group_split()

  # Use progressr to show a progress bar with future_map_dfr
  with_progress({
    p <- progressor(steps = length(ipf_by_puma))

    # Use future_map_dfr for parallel iteration
    sampled_results_df <- future_map_dfr(ipf_by_puma, ~{
      puma_df <- .x
      current_puma <- first(puma_df$PUMA_GEOID)

      # Get the similarity weights for the current PUMA
      # Ensure weights are a named vector for easy lookup
      puma_weights <- scaled_euclidean_matrix[as.character(current_puma), ]

      # Iterate over each row of the PUMA's IPF data and sample
      # map_dfr is used for sequential iteration within each parallel worker
      sampled_data <- map_dfr(
        split(puma_df, seq(nrow(puma_df))),
        ~sample_pums_data(row = .x, pums_h_df = pums_h_df, puma_sample_weights = puma_weights)
      )

      p() # Update progress bar
      sampled_data
    }, .options = furrr_options(seed = TRUE)) # Use seed for reproducibility
  })

  # Shut down the parallel workers
  plan(sequential)

  # --- 4. Save Results ---
  if (nrow(sampled_results_df) > 0) {
    write_parquet(sampled_results_df, output_path)
    message(paste("Successfully wrote sampled serial numbers to:", output_path))
  } else {
    warning("Sampling resulted in an empty dataframe. No file was written.")
  }
}

# --- Main Execution Logic ---
# # Loop through each state to run the sampling
# for (state in STATE_INFO) {
#   st_abbr <- state[1]
#   st_fips <- state[2]
#
#   ipf_file <- here(interim_data_dir, paste0(st_fips, "_", SURVEY, "_", YEAR, "_IPF_counts.parquet"))
#   pums_file <- here(interim_data_dir, paste0("csv_h", st_fips, "_", YEAR, "_recoded.parquet"))
#   crosswalk_file <- here(interim_data_dir, paste0(st_fips, "_", YEAR, "_pums_2_bg_crosswalk.parquet"))
#   output_file <- here(interim_data_dir, paste0(st_fips, "_", YEAR, "_household_synthpop_serialnos.parquet"))
#
#   sample_pums_serial_numbers(
#     ipf_path = ipf_file,
#     pums_h_path = pums_file,
#     crosswalk_path = crosswalk_file,
#     output_path = output_file
#   )
# }
