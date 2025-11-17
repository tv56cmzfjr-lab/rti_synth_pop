# Description: This script creates a crosswalk between PUMA and block groups.
# CC BY-NC-SA 4.0
# Kruskamp, N., Kery, C., & Rineer, J. rti_synth_pop [Computer software].
# https://github.com/RTIInternational/rti_synth_pop
# nkruskamp@rti.org , ckery@rti.org, jrin@rti.org

# Load necessary libraries
# install.packages(c("here", "sf", "dplyr", "arrow"))
library(here)
library(sf)
library(dplyr)
library(arrow)

# --- Configuration ---
STATE_INFO <- list(c("WY", "56"))
YEAR <- 2019

# Define directories
raw_data_dir <- here("data", "raw")
interim_data_dir <- here("data", "interim")
dir.create(interim_data_dir, showWarnings = FALSE, recursive = TRUE)


# --- Task: Create PUMA to Block Group Crosswalk ---

#' Identify which PUMA each block group falls into using spatial analysis.
#'
#' @param input_pums_path Path to the PUMS geographic data (zip file).
#' @param input_bg_path Path to the census block group geographic data (zip file).
#' @param output_path Path for the output Parquet file.
#' @return None, writes a file.
create_pums_bg_crosswalk <- function(input_pums_path, input_bg_path, output_path) {
  message("Creating PUMA to Block Group crosswalk...")

  # Check for input files
  if (!file.exists(input_pums_path) || !file.exists(input_bg_path)) {
    stop("Input PUMA or Block Group zip file not found.")
  }

  # Read the shapefiles directly from the zip archives
  # st_read can handle the /vsizip/ virtual file system for zip files
  puma_gdf <- st_read(paste0("/vsizip/", input_pums_path), quiet = TRUE)
  bg_gdf <- st_read(paste0("/vsizip/", input_bg_path), quiet = TRUE)

  # Ensure both layers have the same CRS, transform if necessary
  if (st_crs(puma_gdf) != st_crs(bg_gdf)) {
    message("CRS mismatch. Transforming block group CRS to match PUMA CRS.")
    bg_gdf <- st_transform(bg_gdf, st_crs(puma_gdf))
  }

  # Use representative points of block groups for a clean one-to-one join
  # st_point_on_surface is a good equivalent to geopandas' representative_point
  bg_points <- st_point_on_surface(bg_gdf)

  # Perform the spatial join
  # This finds which PUMA polygon each block group point falls into
  crosswalk <- st_join(bg_points, puma_gdf, join = st_within) %>%
    # Select and rename the relevant columns
    select(PUMA_GEOID = GEOID10, BG_GEOID = GEOID) %>%
    # Drop the geometry column to create a standard dataframe
    st_drop_geometry()

  # --- Validation Checks ---
  # Check 1: Verify that each block group is assigned to exactly one PUMA
  bg_counts <- crosswalk %>% count(BG_GEOID)
  if (any(bg_counts$n > 1)) {
    warning("Some block groups were assigned to more than one PUMA.")
  }

  # Check 2: Verify that all block groups from the input are present in the crosswalk
  if (nrow(crosswalk) != nrow(bg_gdf)) {
    warning("Not all block groups have results in the crosswalk. Some may not have been matched to a PUMA.")
  }

  # Write the crosswalk dataframe to a Parquet file
  write_parquet(crosswalk, output_path)
  message(paste("Successfully wrote crosswalk to:", output_path))
}

# --- Main Execution Logic ---
# # Loop through each state to create the crosswalk
# for (state in STATE_INFO) {
#   st_abbr <- state[1]
#   st_fips <- state[2]
#
#   pums_path <- file.path(raw_data_dir, paste0("tl_", YEAR, "_", st_fips, "_puma10.zip"))
#   bg_path <- file.path(raw_data_dir, paste0("tl_", YEAR, "_", st_fips, "_bg.zip"))
#   output_file <- file.path(interim_data_dir, paste0(st_fips, "_", YEAR, "_pums_2_bg_crosswalk.parquet"))
#
#   create_pums_bg_crosswalk(
#     input_pums_path = pums_path,
#     input_bg_path = bg_path,
#     output_path = output_file
#   )
# }
