# Description: This script runs the Iterative Proportional Fitting (IPF) algorithm to
# estimate the combined counts from marginal tables.
# CC BY-NC-SA 4.0
# Kruskamp, N., Kery, C., & Rineer, J. rti_synth_pop [Computer software].
# https://github.com/RTIInternational/rti_synth_pop
# nkruskamp@rti.org , ckery@rti.org, jrin@rti.org

# Load necessary libraries
# install.packages(c("here", "arrow", "dplyr", "purrr", "tidyr", "mipfp", "progress"))
library(here)
library(arrow)
library(dplyr)
library(purrr)
library(tidyr)
library(mipfp)
library(progress)

# --- Configuration ---
STATE_INFO <- list(c("WY", "56"))
YEAR <- 2019
SURVEY <- "acs5"

interim_data_dir <- here("data", "interim")
dir.create(interim_data_dir, showWarnings = FALSE, recursive = TRUE)

# The variables used in IPF
vars_list <- c("size", "age", "income", "race", "ethnicity")

# --- Task: Run Iterative Proportional Fitting (IPF) ---

#' Run IPF to estimate combined counts from marginal tables.
#'
#' @param input_variables A named list of paths to the marginal table Parquet files.
#' @param output_path Path for the output Parquet file of IPF counts.
#' @return None, writes a file.
run_ipf <- function(input_variables, output_path) {
  message("Starting IPF process...")

  # Read all marginal tables into a list of dataframes
  data_list <- map(input_variables, ~{
    if (file.exists(.x)) read_parquet(.x) else NULL
  })

  # Handle cases where files might be missing
  if (any(sapply(data_list, is.null))) {
    stop("One or more input marginal table files are missing.")
  }

  # Get unique category labels for each variable to define array dimensions and labels
  # Ensure the order of variables is consistent
  variable_labels <- map(data_list[vars_list], ~ sort(unique(.x$variable)))

  # Get a list of all unique GEOIDs from the first table (all should be the same)
  geoids <- unique(data_list[[1]]$GEOID)

  # Prepare the seed array (a multi-dimensional array of 1s)
  # The dimensions are based on the number of categories for each variable
  all_dimensions <- map_int(variable_labels, length)
  seed_array <- array(1, dim = all_dimensions)

  # Define the target dimensions for IPF, which is one for each variable
  target_dims <- as.list(1:length(all_dimensions))

  # Initialize a progress bar
  pb <- progress_bar$new(
    format = "  Processing GEOID :current/:total [:bar] :percent eta: :eta",
    total = length(geoids),
    clear = FALSE,
    width = 60
  )

  # Use map_dfr to iterate over each GEOID, run IPF, and row-bind the results
  ipf_results_df <- map_dfr(geoids, ~{
    pb$tick() # Update progress bar
    current_geoid <- .x

    # For the current GEOID, get the marginal totals for each variable
    target_marginals <- map(vars_list, function(var) {
      data_list[[var]] %>%
        filter(GEOID == current_geoid) %>%
        arrange(variable) %>% # Ensure consistent order
        pull(value)
    })

    # Run the IPF algorithm
    # Using tryCatch to handle potential convergence issues
    ipf_result <- tryCatch({
      # Set maxiter to a reasonable number, e.g., 1000
      Ipfp(seed_array, target_dims, target_marginals, iter = 1000)
    }, error = function(e) {
      warning(paste("IPF failed for GEOID:", current_geoid, "-", e$message))
      return(NULL)
    })

    if (is.null(ipf_result) || !ipf_result$conv) {
      warning(paste("IPF did not converge for GEOID:", current_geoid))
      return(NULL) # Return NULL for this GEOID if IPF fails or doesn't converge
    }

    # Convert the resulting array to a tidy dataframe
    as.data.frame.table(ipf_result$x.hat, responseName = "count") %>%
      # Rename factor columns to their corresponding variable names
      rename_with(~ vars_list, .cols = starts_with("Var")) %>%
      # Add the GEOID
      mutate(GEOID = current_geoid)
  })

  if (nrow(ipf_results_df) == 0) {
    stop("IPF process resulted in an empty dataframe. Please check inputs and warnings.")
  }

  # Final processing of the combined dataframe
  final_df <- ipf_results_df %>%
    # Convert factor levels to character strings using the stored labels
    mutate(across(all_of(vars_list), as.character)) %>%
    # Reorder columns
    select(GEOID, all_of(vars_list), count) %>%
    # Filter out rows with zero count to save space
    filter(count > 0)

  # Write the final dataframe to a Parquet file
  write_parquet(final_df, output_path)
  message(paste("\nSuccessfully wrote IPF counts to:", output_path))
}

# --- Main Execution Logic ---
# # Loop through each state to run the IPF
# for (state in STATE_INFO) {
#   st_abbr <- state[1]
#   st_fips <- state[2]
#
#   # Create the list of input file paths for the marginal tables
#   input_files <- setNames(
#     map(vars_list, ~ here(interim_data_dir, paste0(st_fips, "_", SURVEY, "_", YEAR, "_", .x, ".parquet"))),
#     vars_list
#   )
#
#   output_file <- here(interim_data_dir, paste0(st_fips, "_", SURVEY, "_", YEAR, "_IPF_counts.parquet"))
#
#   run_ipf(input_variables = input_files, output_path = output_file)
# }
