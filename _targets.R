# _targets.R file
# Created by the `targets` R package.
# CC BY-NC-SA 4.0
# Kruskamp, N., Kery, C., & Rineer, J. rti_synth_pop [Computer software].
# https://github.com/RTIInternational/rti_synth_pop
# nkruskamp@rti.org , ckery@rti.org, jrin@rti.org

# Load packages required to define the pipeline.
library(targets)
library(tarchetypes)

# --- Configuration ---
# Source the R scripts that contain the functions for each step
tar_source("R/download_census_data.R")
tar_source("R/download_pums_and_geo_data.R")
tar_source("R/create_marginal_tables.R")
tar_source("R/recode_pums_data.R")
tar_source("R/run_ipf.R")
tar_source("R/puma_bg_crosswalk.R")
tar_source("R/sample_pums_serialnos.R")
tar_source("R/generate_population.R")
tar_source("R/assign_coordinates.R")

# --- Set Global Options ---
# tar_option_set(
#   packages = c("here", "dplyr", "arrow", "sf", "terra", "tidycensus", "readr", "stringr", "purrr", "mipfp", "furrr", "progressr")
# )

# --- Pipeline Definition ---
list(
  # --- Configuration Values ---
  tar_target(state_info, list(c("WY", "56"))),
  tar_target(year, 2019),
  tar_target(survey, "acs5"),
  tar_target(raw_data_dir, here::here("data", "raw"), format = "file"),
  tar_target(interim_data_dir, here::here("data", "interim"), format = "file"),
  tar_target(processed_data_dir, here::here("data", "processed"), format = "file"),

  # --- Task 1: Download Census and LandScan Data ---
  tar_target(
    census_data_files,
    {
      dir.create(raw_data_dir, showWarnings = FALSE, recursive = TRUE)
      map(state_info, ~{
        st_fips <- .x[2]
        output_file <- file.path(raw_data_dir, paste0(st_fips, "_", survey, "_", year, ".parquet"))
        download_census_data(st_fips = st_fips, year = year, survey = survey, output_path = output_file)
        return(output_file)
      })
    },
    format = "file"
  ),
  tar_target(
    merged_landscan_file,
    {
      input_file <- file.path(raw_data_dir, paste0("landscan-usa-", year, "-night-assets.zip"))
      output_file <- file.path(raw_data_dir, paste0("landscan-usa-", year, "-merged-night.tif"))
      merge_landscan(input_path = input_file, year = year, output_path = output_file)
      return(output_file)
    },
    format = "file"
  ),

  # --- Task 1b: Download PUMS and Geo Data ---
  tar_target(
    pums_geo_files,
    {
      dir.create(raw_data_dir, showWarnings = FALSE, recursive = TRUE)
      download_tasks <- create_download_parametrization(state_info, year, raw_data_dir)
      walk(download_tasks, ~download_data(.x$input_url, .x$output_path))

      # Also download the data dictionary
      dict_output_path <- file.path(raw_data_dir, paste0("PUMS_Data_Dictionary_", year - 4, "-", year, ".csv"))
      get_pums_data_dict(year = year, output_path = dict_output_path)

      return(map_chr(download_tasks, "output_path"))
    },
    format = "file"
  ),

  # --- Dynamic Branching for State-Specific Processing ---
  tar_map(
    values = tibble::tibble(
      st_abbr = map_chr(state_info, 1),
      st_fips = map_chr(state_info, 2)
    ),
    names = "st_abbr",

    # --- Task 2: Create Marginal Tables ---
    tar_target(marginal_tables, {
      dir.create(interim_data_dir, showWarnings = FALSE, recursive = TRUE)
      walk(names(query_dict), ~{
        input_file <- file.path(raw_data_dir, paste0(st_fips, "_", survey, "_", year, ".parquet"))
        output_file <- file.path(interim_data_dir, paste0(st_fips, "_", survey, "_", year, "_", .x, ".parquet"))
        make_marginal_tables(input_file, query_dict[[.x]], output_file)
      })
      # Return the directory as a proxy for all files
      return(interim_data_dir)
    }, format = "file"),

    # --- Task 3: Recode PUMS Data ---
    tar_target(recoded_pums_file, {
      input_file <- file.path(raw_data_dir, paste0("csv_h", tolower(st_abbr), "_", year, ".zip"))
      persons_file <- file.path(raw_data_dir, paste0("csv_p", tolower(st_abbr), "_", year, ".zip"))
      output_file <- file.path(interim_data_dir, paste0("csv_h", st_fips, "_", year, "_recoded.parquet"))
      recode_pums_data(input_file, persons_file, year, output_file)
      return(output_file)
    }, format = "file"),

    # --- Task 5: PUMA-BG Crosswalk ---
    tar_target(crosswalk_file, {
      pums_path <- file.path(raw_data_dir, paste0("tl_", year, "_", st_fips, "_puma10.zip"))
      bg_path <- file.path(raw_data_dir, paste0("tl_", year, "_", st_fips, "_bg.zip"))
      output_file <- file.path(interim_data_dir, paste0(st_fips, "_", year, "_pums_2_bg_crosswalk.parquet"))
      create_pums_bg_crosswalk(pums_path, bg_path, output_file)
      return(output_file)
    }, format = "file"),

    # --- Task 4: Run IPF ---
    # This must run after marginal tables and crosswalk are created
    tar_target(ipf_counts_file, {
      # Depends on marginal_tables target
      input_files <- setNames(
        map(names(query_dict), ~ file.path(interim_data_dir, paste0(st_fips, "_", survey, "_", year, "_", .x, ".parquet"))),
        names(query_dict)
      )
      output_file <- file.path(interim_data_dir, paste0(st_fips, "_", survey, "_", year, "_IPF_counts.parquet"))
      run_ipf(input_files, output_file)
      return(output_file)
    }, format = "file"),

    # --- Task 6: Sample PUMS Serial Numbers ---
    tar_target(sampled_serialnos_file, {
      output_file <- file.path(interim_data_dir, paste0(st_fips, "_", year, "_household_synthpop_serialnos.parquet"))
      sample_pums_serial_numbers(ipf_counts_file, recoded_pums_file, crosswalk_file, output_file)
      return(output_file)
    }, format = "file"),

    # --- Task 7: Generate Population ---
    tar_target(generated_pop_files, {
      dir.create(processed_data_dir, showWarnings = FALSE, recursive = TRUE)
      pums_p_path <- file.path(raw_data_dir, paste0("csv_p", tolower(st_abbr), "_", year, ".zip"))
      output_hh <- file.path(interim_data_dir, paste0(st_fips, "_", year, "_households.parquet"))
      output_p <- file.path(processed_data_dir, paste0(st_fips, "_", year, "_persons.parquet"))
      generate_synthetic_population(recoded_pums_file, pums_p_path, sampled_serialnos_file, output_hh, output_p)
      return(c(output_hh, output_p))
    }, format = "file"),

    # --- Task 8: Assign Coordinates ---
    tar_target(final_pop_files, {
      output_xy <- file.path(processed_data_dir, paste0(st_abbr, "_", year, "_households.parquet"))
      output_geom <- file.path(processed_data_dir, paste0(st_abbr, "_", year, "_households_w_geom.parquet"))
      bg_geo_path <- file.path(raw_data_dir, paste0("tl_", year, "_", st_fips, "_bg.zip"))

      assign_coordinates(
        h_sp_path = generated_pop_files[1], # first file from previous step
        bg_geo_path = bg_geo_path,
        pop_raster_path = merged_landscan_file, # Global, not state-specific
        h_sp_w_xy_output_path = output_xy,
        h_sp_w_geom_output_path = output_geom
      )
      return(c(output_xy, output_geom))
    }, format = "file")
  )
)
