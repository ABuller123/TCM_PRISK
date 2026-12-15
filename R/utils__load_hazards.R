#' Build a structured indicator key (implementation detail)
#' @noRd
build_indicator_key <- function(indicator_file, indicator_variable, index_values, ensemble = "mean") {
  file_part <- gsub("/+$", "", as.character(indicator_file))
  file_part <- sub("__agg\\d+$", "", tools::file_path_sans_ext(file_part))
  var_part <- as.character(indicator_variable)
  
  key <- paste0(file_part, "__", var_part)
  
  # Add index dimensions in specific order if they exist
  # Order: return_period -> gwl -> scenario_name -> season
  if (!is.null(index_values$return_period) && !is.na(index_values$return_period)) {
    val <- index_values$return_period
    if (is.numeric(val) && val == as.integer(val)) val <- as.integer(val)
    key <- paste0(key, "__return_period=", val)
  }
  
  if (!is.null(index_values$gwl) && !is.na(index_values$gwl)) {
    key <- paste0(key, "__gwl=", index_values$gwl)
  }
  
  if (!is.null(index_values$scenario_name) && !is.na(index_values$scenario_name)) {
    key <- paste0(key, "__scenario_name=", index_values$scenario_name)
  }
  
  if (!is.null(index_values$season) && !is.na(index_values$season)) {
    key <- paste0(key, "__season=", index_values$season)
  }
  
  if (!is.null(ensemble) && !is.na(ensemble) && ensemble != "" && ensemble != "NA") {
    key <- paste0(key, "__ensemble=", ensemble)
  }
  
  return(key)
}

#' Build a semantic hazard name (public identifier)
#' @description Creates a semantic hazard name with explicit column names.
#'   Format: hazard_type__hazard_indicator__return_period=X__gwl=Y__season=Z__ensemble=W
#'   This is the user-facing identifier that includes the hazard type prefix.
#' @noRd
build_hazard_name <- function(hazard_type, hazard_indicator, index_values, ensemble = "mean") {
  key <- paste0(hazard_type, "__", hazard_indicator)
  
  # Add index dimensions in specific order with explicit column names
  # Order: return_period -> gwl -> scenario_name -> season -> ensemble
  # This format shows column names for clarity (e.g., return_period=5 instead of just 5)
  
  if (!is.null(index_values$return_period) && !is.na(index_values$return_period)) {
    val <- index_values$return_period
    if (is.numeric(val) && val == as.integer(val)) val <- as.integer(val)
    key <- paste0(key, "__return_period=", val)
  }
  
  if (!is.null(index_values$gwl) && !is.na(index_values$gwl)) {
    key <- paste0(key, "__gwl=", index_values$gwl)
  }
  
  if (!is.null(index_values$scenario_name) && !is.na(index_values$scenario_name)) {
    key <- paste0(key, "__scenario_name=", index_values$scenario_name)
  }
  
  if (!is.null(index_values$season) && !is.na(index_values$season)) {
    key <- paste0(key, "__season=", index_values$season)
  }
  
  if (!is.null(ensemble) && !is.na(ensemble) && ensemble != "" && ensemble != "NA") {
    key <- paste0(key, "__ensemble=", ensemble)
  }
  
  return(key)
}

#' Load hazards (TIF + NC) and build complete inventory
#'
#' @title Load all hazard data and generate inventory
#' @description Self-contained loader that:
#' 1. Reads hazard configs from `hazards/config/` (one YAML per hazard)
#' 2. Loads NetCDF indicators from `hazards/indicators/` root
#' 3. Loads TIF indicators from `hazards/indicators/<indicator_folder>/` using metadata.csv
#' 4. Generates a unified inventory with hazard metadata
#' 5. Returns both hazards and inventory
#'
#' @param hazards_dir Character path to hazards/config directory containing hazard YAML files
#' @param hazard_indicators_dir Character path to hazards/indicators directory
#' @param hazards_override_path Optional path to a config_overrides.yml file.
#'   When NULL, defaults to hazards_dir/config_overrides.yml. Missing files are ignored.
#' @param aggregate_factor Integer >= 1. Aggregation factor for TIF and NetCDF rasters (default: `NULL`).
#'   When `NULL`, reads the `climate_risk_tool_nc_aggregate_factor` option (default: 1).
#'   Values > 1 spatially aggregate each raster on load so that tests can run with lower resolution.
#' @param ensemble_filter Optional character vector of ensemble variant names to retain.
#'   When `NULL`, all ensemble variants are kept.
#' @return A list with two elements:
#'   - `hazards`: Named list of SpatRaster objects (combined from all sources)
#'   - `inventory`: Tibble with columns: hazard_type, hazard_indicator, scenario_name,
#'     return_period, hazard_name (unified format),
#'     ensemble (ensemble variant), source ("tif", "nc", or "csv")
#' @examples
#' \dontrun{
#' result <- load_hazards_and_inventory(
#'   hazards_dir = file.path(base_dir, "hazards", "config"),
#'   hazard_indicators_dir = file.path(base_dir, "hazards", "indicators"),
#'   aggregate_factor = 1L
#' )
#'
#' # Access hazards (for compute pipeline)
#' all_hazards <- result$hazards
#'
#' # Access inventory (for UI dropdowns)
#' inventory <- result$inventory
#' }
#' @export
load_hazards_and_inventory <- function(
  hazards_dir,
  hazard_indicators_dir,
  hazards_override_path = NULL,
  aggregate_factor = NULL,
  ensemble_filter = NULL
) {
  message("[load_hazards_and_inventory] Starting hazard loading and inventory...")

  normalize_indicator_file <- function(x) {
    x <- gsub("/+$", "", as.character(x))
    tools::file_path_sans_ext(x)
  }

  if (is.null(aggregate_factor)) {
    aggregate_factor <- getOption("climate_risk_tool_nc_aggregate_factor", 1L)
  }
  aggregate_factor <- as.integer(aggregate_factor)
  if (aggregate_factor < 1) {
    stop("aggregate_factor must be >= 1")
  }

  # Load hazard configs
  hazard_configs <- load_hazard_configs(
    hazards_dir = hazards_dir,
    hazards_override_path = hazards_override_path
  )

  tif_list <- list()
  tif_inventory <- tibble::tibble(
    hazard_type = character(),
    hazard_indicator = character(),
    scenario_name = character(),
    return_period = numeric(),
    hazard_name = character(),
    ensemble = character(),
    season = character(),
    source = character()
  )

  # Load indicators defined in hazard configs
  all_hazards <- list()
  inventory <- tibble::tibble()

  for (hazard_type in names(hazard_configs)) {
    hazard_config <- hazard_configs[[hazard_type]]
    for (indicator_key in names(hazard_config$indicators)) {
      indicator <- hazard_config$indicators[[indicator_key]]
      
      # Determine source based on file path: if it's a directory, it's TIF-based
      indicator_path <- file.path(hazard_indicators_dir, indicator$file)
      is_dir <- dir.exists(indicator_path)

      # Global heat maps: multi-band change maps that are read lazily at compute
      # time (the map window depends on the shock year), so only inventory rows
      # are produced here -- no rasters are added to `all_hazards`.
      if (identical(as.character(indicator$type), "global_heat_maps")) {
        heat_inventory <- build_global_heat_inventory(
          hazard_type = hazard_type,
          indicator_key = indicator_key,
          indicator = indicator,
          hazard_indicators_dir = hazard_indicators_dir
        )
        if (!is.null(heat_inventory) && nrow(heat_inventory) > 0) {
          message("  Registered ", nrow(heat_inventory), " global heat map combinations for ", hazard_type)
          inventory <- dplyr::bind_rows(inventory, heat_inventory)
        }
        next
      }

      # Global drought maps: SPEI-3 return-level maps per season, read lazily at compute
      # time like the heat maps (inventory rows only).
      if (identical(as.character(indicator$type), "global_drought_maps")) {
        drought_inventory <- build_global_drought_inventory(
          hazard_type = hazard_type,
          indicator_key = indicator_key,
          indicator = indicator,
          hazard_indicators_dir = hazard_indicators_dir
        )
        if (!is.null(drought_inventory) && nrow(drought_inventory) > 0) {
          message("  Registered ", nrow(drought_inventory), " global drought map combinations for ", hazard_type)
          inventory <- dplyr::bind_rows(inventory, drought_inventory)
        }
        next
      }
      
      # Global fire maps: fire-index return-level maps, read lazily at compute time like the
      # heat and drought maps (inventory rows only).
      if (identical(as.character(indicator$type), "global_fire_maps")) {
        fire_inventory <- build_global_fire_inventory(
          hazard_type = hazard_type,
          indicator_key = indicator_key,
          indicator = indicator,
          hazard_indicators_dir = hazard_indicators_dir
        )
        if (!is.null(fire_inventory) && nrow(fire_inventory) > 0) {
          message("  Registered ", nrow(fire_inventory), " global fire map combinations for ", hazard_type)
          inventory <- dplyr::bind_rows(inventory, fire_inventory)
        }
        next
      }

      if (indicator$source == "nc" && !is_dir) {
        nc_result <- load_nc_hazards_with_metadata(
          indicator_path = indicator_path,
          hazard_type = hazard_type,
          hazard_indicator = indicator_key,
          indicator_config = indicator,
          aggregate_factor = aggregate_factor,
          ensemble_filter = ensemble_filter
        )
        all_hazards <- c(all_hazards, nc_result$hazards)
        inventory <- dplyr::bind_rows(inventory, nc_result$inventory)
      } else if (indicator$source == "tif" || is_dir) {
        indicator_folder <- indicator_path
        mapping_path <- file.path(indicator_folder, "metadata.csv")
        
        if (!file.exists(mapping_path)) {
          message("  No TIF metadata file found at: ", mapping_path)
          next
        }
        message("  Found TIF metadata at: ", mapping_path)
        mapping_df <- read_hazards_mapping(mapping_path)

        tif_mapping <- mapping_df |>
          dplyr::filter(.data$hazard_indicator == indicator_key)

        # Fallback: if no rows match indicator_key, try matching by hazard_type
        # this handles cases where metadata.csv uses a generic indicator name (like 'depth')
        # while the config uses a more specific one (like 'flood_depth')
        if (nrow(tif_mapping) == 0 && "hazard_type" %in% names(mapping_df)) {
          tif_mapping <- mapping_df |>
            dplyr::filter(.data$hazard_type == !!hazard_type)
          if (nrow(tif_mapping) > 0) {
            # Update hazard_indicator to match config for consistency in inventory
            tif_mapping$hazard_indicator <- indicator_key
          }
        }

        # Handle optional hazard_type column in mapping
        if ("hazard_type" %in% names(tif_mapping)) {
          tif_mapping <- tif_mapping |>
            dplyr::filter(.data$hazard_type == !!hazard_type)
        } else {
          tif_mapping$hazard_type <- hazard_type
        }

        if (nrow(tif_mapping) == 0) {
          next
        }

        variable_fallback <- if (!is.null(indicator$variable) && nzchar(indicator$variable)) {
          indicator$variable
        } else {
          NA_character_
        }
        if (!"variable" %in% names(tif_mapping)) {
          tif_mapping$variable <- variable_fallback
        } else {
          tif_mapping$variable <- dplyr::coalesce(tif_mapping$variable, variable_fallback)
        }

        # Use only the index dims and ensemble declared in the indicator config,
        # matching the key logic in read_precomputed_hazards / get_index_dims.
        # This must be computed BEFORE load_tif_hazards so raster keys match inventory keys.
        tif_index_dims <- if (!is.null(indicator$index)) as.character(unlist(indicator$index)) else character(0)
        tif_ens        <- if (!is.null(indicator$fixed$ensemble)) as.character(indicator$fixed$ensemble) else "mean"

        tif_list <- load_tif_hazards(
          mapping_df             = tif_mapping,
          hazards_dir            = indicator_folder,
          aggregate_factor       = aggregate_factor,
          indicator_index_dims   = tif_index_dims,
          indicator_ensemble     = tif_ens
        )

        all_hazards <- c(all_hazards, tif_list)

        if (nrow(tif_mapping) > 0) {
          # Get index configuration for this hazard type
          index_cols <- indicator$index

        tif_inventory_rows <- tif_mapping |>
          dplyr::mutate(
            ensemble = tif_ens,
            season = NA_character_,
            source = "tif",
            agg = indicator$agg,
            categorical = indicator$categorical,
            variable = indicator$variable
          )

        # Build structured indicator_key for each row
        tif_inventory_rows$indicator_key <- purrr::map_chr(seq_len(nrow(tif_inventory_rows)), function(j) {
          row <- tif_inventory_rows[j, ]
          index_values <- list(
            return_period = if ("return_period" %in% tif_index_dims && "return_period" %in% names(row)) row$return_period else NA_real_,
            gwl           = if ("gwl"           %in% tif_index_dims && "gwl"           %in% names(row)) row$gwl           else NA_character_,
            scenario_name = if ("scenario_name" %in% tif_index_dims && "scenario_name" %in% names(row)) row$scenario_name else NA_character_,
            season        = if ("season"        %in% tif_index_dims && "season"        %in% names(row)) row$season        else NA_character_
          )
          build_indicator_key(
            indicator_file     = basename(indicator_folder),
            indicator_variable = dplyr::coalesce(row$variable, row$hazard_indicator),
            index_values       = index_values,
            ensemble           = tif_ens
          )
        })

        # Build structured hazard_name (semantic)
        tif_inventory_rows$hazard_name <- purrr::map_chr(seq_len(nrow(tif_inventory_rows)), function(j) {
          row <- tif_inventory_rows[j, ]
          index_values <- list(
            return_period = if ("return_period" %in% tif_index_dims && "return_period" %in% names(row)) row$return_period else NA_real_,
            gwl           = if ("gwl"           %in% tif_index_dims && "gwl"           %in% names(row)) row$gwl           else NA_character_,
            scenario_name = if ("scenario_name" %in% tif_index_dims && "scenario_name" %in% names(row)) row$scenario_name else NA_character_,
            season        = if ("season"        %in% tif_index_dims && "season"        %in% names(row)) row$season        else NA_character_
          )
          build_hazard_name(
            hazard_type      = hazard_type,
            hazard_indicator = indicator_key,
            index_values     = index_values,
            ensemble         = tif_ens
          )
        })
        
        # Ensure all index columns exist in the inventory
        for (idx_col in index_cols) {
          if (!idx_col %in% names(tif_inventory_rows)) {
             # If an index column is missing from TIF mapping, we might have an issue
             # but we'll try to fallback to standard names if they match
             if (idx_col == "gwl" && "scenario_name" %in% names(tif_inventory_rows)) {
               tif_inventory_rows[[idx_col]] <- tif_inventory_rows$scenario_name
             } else {
               tif_inventory_rows[[idx_col]] <- NA_character_
             }
          }
        }

          tif_inventory <- tif_inventory_rows |>
          dplyr::select(
            "hazard_type",
            "hazard_indicator",
            "hazard_name",
            "indicator_key",
            "ensemble",
            "season",
            "source",
            "agg",
            "categorical",
            "variable",
            dplyr::any_of(c("scenario_name", "return_period", index_cols))
          )
          inventory <- dplyr::bind_rows(inventory, tif_inventory)
        }
      }
    }
  }

  message(
    "[load_hazards_and_inventory] Complete: ",
    length(all_hazards), " hazard layers loaded"
  )

  indicator_registry <- lapply(names(hazard_configs), function(hazard_type) {
    hazard_config <- hazard_configs[[hazard_type]]
    lapply(names(hazard_config$indicators), function(indicator_key) {
      indicator <- hazard_config$indicators[[indicator_key]]
      tibble::tibble(
        hazard_type = hazard_type,
        hazard_indicator = indicator_key,
        indicator_file = indicator$file,
        indicator_variable = indicator$variable,
        indicator_file_key = normalize_indicator_file(indicator$file)
      )
    }) |>
      dplyr::bind_rows()
  }) |>
    dplyr::bind_rows()

  inventory <- inventory |>
    dplyr::left_join(
      indicator_registry,
      by = c("hazard_type", "hazard_indicator")
    )

  if (!"indicator_variable" %in% names(inventory)) {
    inventory$indicator_variable <- NA_character_
  }

  inventory <- inventory |>
    dplyr::mutate(
      indicator_variable = dplyr::coalesce(.data$indicator_variable, .data$variable, .data$hazard_indicator),
      season = dplyr::na_if(as.character(.data$season), "NA"),
      ensemble = dplyr::na_if(as.character(.data$ensemble), "NA"),
      ensemble = dplyr::na_if(.data$ensemble, ""),
      ensemble = dplyr::coalesce(.data$ensemble, "mean")
    )

  # Ensure hazard_key is available (for backward compatibility if needed, but we use indicator_key)
  inventory <- inventory |>
    dplyr::mutate(hazard_key = .data$indicator_key)

  return(list(
    hazards = all_hazards,
    inventory = inventory,
    configs = hazard_configs
  ))
}

#' Validate no mixed hazard file types in same folder
#'
#' @description Checks that each leaf directory contains only one type of hazard
#'   file (.tif, .nc, or .csv). Mixed types in the same folder will raise an error.
#'
#' @param hazards_dir Character. Root directory to scan
#' @noRd
validate_no_mixed_hazard_types <- function(hazards_dir) {
  # Normalize hazards_dir
  hazards_dir <- normalizePath(hazards_dir, winslash = "/", mustWork = TRUE)

  # Find all hazard files
  tif_files <- list.files(hazards_dir, pattern = "\\.tif$", full.names = TRUE, recursive = TRUE)
  nc_files <- list.files(hazards_dir, pattern = "\\.nc$", full.names = TRUE, recursive = TRUE)
  csv_files <- list.files(hazards_dir, pattern = "\\.csv$", full.names = TRUE, recursive = TRUE)
  
  # Exclude metadata CSV files (metadata.csv, *_factors.csv, *_legend.csv, etc.)
  # These are configuration/mapping files, not hazard files
  metadata_patterns <- c("metadata\\.csv$", "_factors\\.csv$", "_legend\\.csv$", "_exposure\\.csv$", "_links\\.csv$")
  csv_files <- csv_files[!grepl(paste(metadata_patterns, collapse = "|"), basename(csv_files), ignore.case = TRUE)]

  # Get directories for each file type
  tif_dirs <- unique(dirname(tif_files))
  nc_dirs <- unique(dirname(nc_files))
  csv_dirs <- unique(dirname(csv_files))

  # Check for overlaps
  tif_nc_overlap <- intersect(tif_dirs, nc_dirs)
  tif_csv_overlap <- intersect(tif_dirs, csv_dirs)
  nc_csv_overlap <- intersect(nc_dirs, csv_dirs)

  mixed_dirs <- unique(c(tif_nc_overlap, tif_csv_overlap, nc_csv_overlap))

  if (length(mixed_dirs) > 0) {
    # Build detailed error message
    error_details <- character(0)
    for (dir in mixed_dirs) {
      types_found <- character(0)
      if (dir %in% tif_dirs) types_found <- c(types_found, "tif")
      if (dir %in% nc_dirs) types_found <- c(types_found, "nc")
      if (dir %in% csv_dirs) types_found <- c(types_found, "csv")

      error_details <- c(
        error_details,
        paste0("  - ", dir, ": found ", paste(types_found, collapse = ", "))
      )
    }

    stop(
      "Mixed hazard types detected in the same folder. ",
      "Each folder must contain only one hazard format (tif, nc, or csv).\n",
      "Folders with mixed types:\n",
      paste(error_details, collapse = "\n")
    )
  }
}
