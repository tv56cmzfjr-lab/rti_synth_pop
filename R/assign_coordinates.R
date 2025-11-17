# Description: This script assigns coordinates to the synthetic population households.
# CC BY-NC-SA 4.0
# Kruskamp, N., Kery, C., & Rineer, J. rti_synth_pop [Computer software].
# https://github.com/RTIInternational/rti_synth_pop
# nkruskamp@rti.org , ckery@rti.org, jrin@rti.org

# Load necessary libraries
# install.packages(c("here", "arrow", "dplyr", "sf", "terra", "furrr", "progressr"))
library(here)
library(arrow)
library(dplyr)
library(sf)
library(terra)
library(furrr)
library(progressr)

# --- Configuration ---
STATE_INFO <- list(c("WY", "56"))
YEAR <- 2019

# Define directories
interim_data_dir <- here("data", "interim")
raw_data_dir <- here("data", "raw")
processed_data_dir <- here("data", "processed")

# --- Helper Function for Point Sampling ---

#' Sample points within a single block group, weighted by a population raster.
#'
#' @param bg_geometry An sf polygon object for a single block group.
#' @param household_count The number of households to sample points for.
#' @param pop_raster A SpatRaster object for the population density.
#' @return An sf object with sampled points.
sample_points_in_bg <- function(bg_geometry, household_count, pop_raster) {
  if (household_count < 1) return(NULL)

  # Crop and mask the population raster to the block group geometry
  # Using a small buffer to ensure edge cells are included
  cropped_raster <- tryCatch({
    crop(pop_raster, ext(bg_geometry) + 0.01) %>%
    mask(vect(bg_geometry))
  }, error = function(e) NULL)

  # Check if the cropped raster has data
  has_data <- !is.null(cropped_raster) && has.values(cropped_raster) && (global(cropped_raster, "sum", na.rm = TRUE)[1,1] > 0)

  if (has_data) {
    # Weighted sampling based on population raster
    # spatSample requires the raster to have a single layer
    points_sf <- spatSample(cropped_raster, size = household_count, method = "weights",
                              replace = TRUE, as.points = TRUE, na.rm = TRUE) %>%
                 st_as_sf()
  } else {
    # Uniform random sampling if no raster data is available
    points_sf <- st_sample(bg_geometry, size = household_count, type = "random") %>%
                 st_as_sf()
  }

  return(points_sf)
}

# --- Task: Assign Coordinates to Households ---

#' Assigns spatial coordinates to each household in the synthetic population.
#'
#' @param h_sp_path Path to the household synthetic population file.
#' @param bg_geo_path Path to the block group geometry zip file.
#' @param pop_raster_path Path to the LandScan population raster.
#' @param h_sp_w_xy_output_path Path for the output households file with lat/lon columns.
#' @param h_sp_w_geom_output_path Path for the output households file with a geometry column.
#' @return None, writes two files.
assign_coordinates <- function(h_sp_path, bg_geo_path, pop_raster_path,
                               h_sp_w_xy_output_path, h_sp_w_geom_output_path) {
  message("Assigning coordinates to synthetic households...")

  # --- 1. Load Data ---
  h_sp <- read_parquet(h_sp_path)
  bg_gdf <- st_read(paste0("/vsizip/", bg_geo_path), quiet = TRUE)
  pop_raster <- rast(pop_raster_path)

  # Ensure CRS match
  bg_gdf <- st_transform(bg_gdf, crs = st_crs(pop_raster))

  # --- 2. Count Households per Block Group ---
  household_counts <- h_sp %>%
    count(blkgrp_fips, name = "household_count")

  bg_geometries_with_counts <- bg_gdf %>%
    select(GEOID, geometry) %>%
    left_join(household_counts, by = c("GEOID" = "blkgrp_fips")) %>%
    filter(!is.na(household_count) & household_count > 0)

  # --- 3. Parallel Sampling of Points ---
  plan(multisession)

  message("Sampling household locations in parallel...")
  with_progress({
    p <- progressor(steps = nrow(bg_geometries_with_counts))

    sampled_points_list <- future_map(1:nrow(bg_geometries_with_counts), ~{
      p() # Update progress bar
      record <- bg_geometries_with_counts[.x, ]
      points <- sample_points_in_bg(record$geometry, record$household_count, pop_raster)
      if (!is.null(points)) {
        # Assign GEOID to link back to households
        points$GEOID <- record$GEOID
      }
      return(points)
    }, .options = furrr_options(seed = TRUE))
  })

  plan(sequential)

  # --- 4. Assign Points to Households and Save ---
  # Combine all sampled points into one sf dataframe
  all_sampled_points <- bind_rows(compact(sampled_points_list))

  # Assign a unique ID to each point within its block group
  all_sampled_points <- all_sampled_points %>%
    group_by(GEOID) %>%
    mutate(point_id_in_bg = row_number()) %>%
    ungroup()

  # Assign a similar ID to each household
  h_sp_with_id <- h_sp %>%
    group_by(blkgrp_fips) %>%
    mutate(point_id_in_bg = row_number()) %>%
    ungroup()

  # Join points to households
  final_households_geom <- h_sp_with_id %>%
    left_join(all_sampled_points, by = c("blkgrp_fips" = "GEOID", "point_id_in_bg")) %>%
    select(-point_id_in_bg) %>%
    st_as_sf()

  # Transform to EPSG:4326 for standard lat/lon
  final_households_geom <- st_transform(final_households_geom, crs = 4326)

  # Create the two output files
  # File 1: With geometry column
  st_write(final_households_geom, h_sp_w_geom_output_path, driver = "Parquet", delete_dsn = TRUE)
  message(paste("Wrote households with geometry to:", h_sp_w_geom_output_path))

  # File 2: With lat/lon columns
  final_households_xy <- final_households_geom %>%
    mutate(
      lon_4326 = st_coordinates(.)[,1],
      lat_4326 = st_coordinates(.)[,2]
    ) %>%
    st_drop_geometry()

  write_parquet(final_households_xy, h_sp_w_xy_output_path)
  message(paste("Wrote households with lat/lon to:", h_sp_w_xy_output_path))
}

# --- Main Execution Logic ---
# for (state in STATE_INFO) {
#   st_abbr <- state[1]
#   st_fips <- state[2]
#
#   h_sp_file <- here(processed_data_dir, paste0(st_fips, "_", YEAR, "_households.parquet"))
#   bg_geo_file <- here(raw_data_dir, paste0("tl_", YEAR, "_", st_fips, "_bg.zip"))
#   pop_raster_file <- here(raw_data_dir, paste0("landscan-usa-", YEAR, "-merged-night.tif"))
#
#   xy_output_file <- here(processed_data_dir, paste0(st_abbr, "_", YEAR, "_households.parquet"))
#   geom_output_file <- here(processed_data_dir, paste0(st_abbr, "_", YEAR, "_households_w_geom.parquet"))
#
#   assign_coordinates(
#     h_sp_path = h_sp_file,
#     bg_geo_path = bg_geo_file,
#     pop_raster_path = pop_raster_file,
#     h_sp_w_xy_output_path = xy_output_file,
#     h_sp_w_geom_output_path = geom_output_file
#   )
# }
