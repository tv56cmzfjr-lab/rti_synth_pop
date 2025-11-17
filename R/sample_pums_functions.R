# Description: This file contains the functions to sample PUMS records.
# CC BY-NC-SA 4.0
# Kruskamp, N., Kery, C., & Rineer, J. rti_synth_pop [Computer software].
# https://github.com/RTIInternational/rti_synth_pop
# nkruskamp@rti.org , ckery@rti.org, jrin@rti.org

# Load necessary libraries
# install.packages(c("dplyr", "tidyr", "purrr", "stringr", "stats"))
library(dplyr)
library(tidyr)
library(purrr)
library(stringr)
library(stats)

# --- Configuration: Variable Labels ---
# Replicating label_dict from config.py
label_dict <- list(
  size = c("1", "2", "3", "4", "5", "6", "7+"),
  age = c("<25", "25-34", "35-44", "45-54", "55-64", "65-74", ">=75"),
  income = c("<10k", "10k-15k", "15k-25k", "25k-35k", "35k-50k", "50k-100k", ">100k"),
  race = c("white", "black", "asian", "other", "twoplusraces"),
  ethnicity = c("hispanic", "not_hispanic")
)

# --- Function 1: Get PUMA Similarity Matrix ---

#' Calculate similarity between PUMAs based on demographic profiles.
#'
#' @param input_df A dataframe of recoded PUMS data.
#' @param var_list A character vector of variables to use for similarity calculation.
#' @param scaled A boolean indicating whether to scale the resulting distance matrix.
#' @return A matrix with scaled Euclidean distances between each pair of PUMAs.
get_similarity_df <- function(input_df, var_list, scaled = TRUE) {
  message("Calculating PUMA similarity matrix...")

  # Aggregate data to get demographic profiles for each PUMA
  agg_df <- input_df %>%
    select(PUMA_GEOID, all_of(var_list)) %>%
    # Ensure all variables are factors for correct grouping
    mutate(across(all_of(var_list), as.factor)) %>%
    count(PUMA_GEOID, .drop = FALSE, name = "count") %>%
    # Pivot to wide format where rows are PUMAs and columns are variable combinations
    pivot_wider(names_from = all_of(var_list), values_from = count, values_fill = 0)

  # Normalize by row totals to get proportions
  profile_matrix <- agg_df %>%
    select(-PUMA_GEOID) %>%
    as.matrix()

  rownames(profile_matrix) <- agg_df$PUMA_GEOID

  profile_matrix_normalized <- profile_matrix / rowSums(profile_matrix)

  # Calculate Euclidean distance
  euclidean_matrix <- as.matrix(dist(profile_matrix_normalized, method = "euclidean"))

  if (scaled) {
    # Scale the distances: (1 - (distance / row_sum_of_distances))
    # This creates a similarity score where higher is more similar
    scaled_euclidean_matrix <- 1 - (euclidean_matrix / rowSums(euclidean_matrix))
    return(scaled_euclidean_matrix)
  } else {
    return(euclidean_matrix)
  }
}

# --- Function 2: Expand Search Criteria for a Variable ---

#' Expand the search for a variable to include neighboring categories.
#'
#' @param label The name of the variable (e.g., "age").
#' @param val The current value of the variable.
#' @return A character vector of the original value plus its neighbors.
expand_var <- function(label, val) {
  label_list <- label_dict[[label]]
  if (is.null(label_list)) return(val)

  code_idx <- match(val, label_list)
  max_idx <- length(label_list)

  if (is.na(code_idx)) return(val)

  if (code_idx == 1) {
    range_indices <- c(1, 2, 3)
  } else if (code_idx == max_idx) {
    range_indices <- c(max_idx - 2, max_idx - 1, max_idx)
  } else {
    range_indices <- c(code_idx - 1, code_idx, code_idx + 1)
  }

  # Ensure indices are within bounds
  valid_indices <- range_indices[range_indices > 0 & range_indices <= max_idx]

  return(label_list[valid_indices])
}


# --- Function 3: Iterative PUMS Sampling ---

#' Sample PUMS records for a specific demographic profile, expanding criteria if needed.
#'
#' @param row A single row from the IPF results dataframe.
#' @param pums_h_df The full recoded PUMS dataset for the state.
#' @param puma_sample_weights A named vector of weights for sampling across all PUMAs.
#' @return A dataframe of sampled SERIALNOs with metadata, or NULL.
sample_pums_data <- function(row, pums_h_df, puma_sample_weights) {

  num_needed <- ceiling(row$count)
  if (num_needed < 1) return(NULL)

  # Determine how many potential candidates we need before sampling
  sample_size_requirement <- case_when(
    num_needed <= 10 ~ 1,
    num_needed <= 15 ~ 2,
    num_needed <= 20 ~ 3,
    num_needed <= 25 ~ 4,
    TRUE ~ 5
  )

  puma_geoid <- row$PUMA_GEOID

  # Base query dictionary with exact matches
  query_dict <- as.list(row[names(label_dict)])

  # --- Sampling Strategy ---
  # The logic proceeds in stages, relaxing criteria until enough candidate households are found.

  # Initial check: Exact match within the target PUMA
  expansion_level <- "1. Exact match in PUMA"
  candidate_df <- pums_h_df %>% filter(PUMA_GEOID == puma_geoid)
  for(var in names(query_dict)) {
    candidate_df <- candidate_df %>% filter(.data[[var]] == query_dict[[var]])
  }

  # Stage 2: Exact match anywhere in the state (if needed)
  if (nrow(candidate_df) < sample_size_requirement) {
    expansion_level <- "2. Exact match in State"
    candidate_df <- pums_h_df
    for(var in names(query_dict)) {
      candidate_df <- candidate_df %>% filter(.data[[var]] == query_dict[[var]])
    }
  }

  # Stage 3-5: Expand 'size', 'age', 'income' criteria (if needed)
  expanded_vars <- c()
  for (variable_to_expand in c("size", "age", "income")) {
    if (nrow(candidate_df) < sample_size_requirement) {
      expanded_vars <- c(expanded_vars, variable_to_expand)
      expansion_level <- paste0("3. Expanded: ", paste(expanded_vars, collapse=", "))

      temp_query_dict <- query_dict
      temp_query_dict[[variable_to_expand]] <- expand_var(variable_to_expand, temp_query_dict[[variable_to_expand]])

      # Try within PUMA first
      candidate_df <- pums_h_df %>% filter(PUMA_GEOID == puma_geoid)
      for(var in names(temp_query_dict)) {
        candidate_df <- candidate_df %>% filter(.data[[var]] %in% temp_query_dict[[var]])
      }

      # Then expand to the whole state if still not enough
      if (nrow(candidate_df) < sample_size_requirement) {
        expansion_level <- paste0(expansion_level, " (State)")
        candidate_df <- pums_h_df
        for(var in names(temp_query_dict)) {
          candidate_df <- candidate_df %>% filter(.data[[var]] %in% temp_query_dict[[var]])
        }
      }
    } else {
      break
    }
  }

  # Final stages: remove criteria if still not enough matches
  # (Simplified for clarity - the Python version had more complex elimination stages)
  if (nrow(candidate_df) < sample_size_requirement) {
    expansion_level <- "6. Broad match (any PUMA, exact race/size)"
    candidate_df <- pums_h_df %>%
      filter(race == query_dict$race, size == query_dict$size)
  }

  # --- Final Sampling ---
  if (nrow(candidate_df) == 0) {
    warning(paste("No matches found for a required sample for GEOID:", row$GEOID))
    return(NULL)
  }

  # Apply weights if the search expanded beyond the initial PUMA
  weights_to_use <- NULL
  if (expansion_level != "1. Exact match in PUMA") {
    candidate_df <- candidate_df %>%
      mutate(sample_weights = puma_sample_weights[as.character(PUMA_GEOID)])
    weights_to_use <- candidate_df$sample_weights
  }

  # Perform the final weighted sample
  set.seed(42) # for reproducibility
  sampled_records <- sample_n(
    candidate_df,
    size = num_needed,
    replace = TRUE,
    weight = weights_to_use
  )

  # Return the results
  sampled_records %>%
    select(SERIALNO) %>%
    mutate(BG_GEOID = row$GEOID, expansion = expansion_level)
}
