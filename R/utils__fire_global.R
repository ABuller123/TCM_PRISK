# Global fire hazard (physical damage / yield loss) -- Global mode only.
#
# Brazil's Fire hazard (FWI + days-danger NetCDF, GWL-indexed, Brazil land cover, ignition
# factors) is completely untouched: everything here is gated on a hazard config whose
# indicator is declared `type: global_fire_maps` (see `{base_dir}/hazards/config_global/Fire.yml`).
#
# Data
#   * Fire-weather return-level maps: one GeoTIFF per SSP x 20-year window
#     (`fwijoint_rl_<ssp>_<start>-<end>.tif`, 2.5 degree), bands `rl_<median|mean|p10|p90>_RP<n>`
#     (RP 2..100) plus `n_models`. The band value is the fire risk indicator itself,
#     H = min(FWImax / 50, 1) x fire-weather days / 365 (0-1), per return period and ensemble
#     statistic, in absolute terms (not a change versus the historical map). The historical map
#     (`fwijoint_rl_historical_1995-2014.tif`) is not used. As for heat and drought, each window
#     represents the climate of its centre year and a shock year between two centres is
#     blended linearly (`heat_blend_weights()`).
#   * Land cover: the WorldEcosystem raster (code per ~250 m cell) and the risk table
#     (`Global_Land Cover_Risk Categories.xlsx`: ecosystem name, risk class and risk weight 0.25 /
#     0.5 / 0.75 / 1 per code).
#   * Cost factors: the global flood cost factors (country x asset category), shared with flood.
#
# Impact
#   damage_factor = land_cover_risk_weight x fire index
#   agriculture assets            : revenue x (1 - damage_factor)               (yield loss)
#   commercial / industrial bldgs : profit - damage_factor x cost_factor         (physical damage)
#   other categories (residential, ...) are not shocked; there is no business-disruption channel.

#' Fire-map statistics available as bands (median is the default)
#' @noRd
FIRE_STATISTICS <- c("median", "mean", "p10", "p90")

#' Land-cover risk weight used when no land cover can be read at an asset (internal)
#' @noRd
FIRE_DEFAULT_LAND_COVER_WEIGHT <- 0.5

#' Asset categories shocked through profit (buildings) (internal)
#' @noRd
FIRE_BUILDING_CATEGORIES <- c("commercial building", "industrial building")

# ---------------------------------------------------------------------------
# Config helpers
# ---------------------------------------------------------------------------

#' TRUE when a hazard config describes the global fire-map engine (internal)
#' @noRd
is_global_fire_config <- function(cfg) {
  if (is.null(cfg) || is.null(cfg$indicators) || length(cfg$indicators) == 0) {
    return(FALSE)
  }
  any(vapply(
    cfg$indicators,
    function(ind) identical(as.character(ind$type), "global_fire_maps"),
    logical(1)
  ))
}

#' Names of hazard types that use the global fire-map engine (internal)
#' @noRd
global_fire_hazard_types <- function(hazard_configs) {
  if (is.null(hazard_configs) || length(hazard_configs) == 0) {
    return(character(0))
  }
  names(hazard_configs)[vapply(hazard_configs, is_global_fire_config, logical(1))]
}

#' Logical vector: which event rows are global-fire events (internal)
#' @noRd
is_global_fire_event <- function(events, hazard_configs) {
  if (is.null(events) || nrow(events) == 0 || !"hazard_type" %in% names(events)) {
    return(logical(0))
  }
  as.character(events$hazard_type) %in% global_fire_hazard_types(hazard_configs)
}

#' The global fire indicator of a config (internal)
#' @noRd
global_fire_indicator <- function(hazard_config) {
  Filter(function(ind) identical(as.character(ind$type), "global_fire_maps"), hazard_config$indicators)[[1]]
}

#' Resolve the fire maps folder from a hazards config directory (internal)
#' @param hazards_dir Path to `.../hazards/config_global`
#' @noRd
global_fire_maps_dir <- function(hazards_dir, hazard_config) {
  indicator <- global_fire_indicator(hazard_config)
  file.path(dirname(hazards_dir), "indicators", gsub("/+$", "", indicator$file))
}

#' Land-cover raster, risk table and default weight from the config (internal)
#'
#' @description Read from the hazard config's `land_cover` block (paths relative to
#'   `hazards/indicators`), with the shipped file names as defaults.
#' @return list(raster, table, default_weight)
#' @noRd
global_fire_land_cover_settings <- function(hazards_dir, hazard_config) {
  lc <- hazard_config$land_cover
  pick <- function(key, default) {
    v <- lc[[key]]
    if (is.null(v) || !nzchar(as.character(v))) default else as.character(v)
  }
  base <- file.path(dirname(hazards_dir), "indicators")
  weight <- suppressWarnings(as.numeric(lc$default_weight))
  if (length(weight) != 1 || is.na(weight)) weight <- FIRE_DEFAULT_LAND_COVER_WEIGHT
  list(
    raster = file.path(base, pick("raster", "land_cover/Global_WorldEcosystem.tif")),
    table = file.path(base, pick("risk_table", "land_cover/Global_Land Cover_Risk Categories.xlsx")),
    default_weight = weight
  )
}

#' Mapping file name from the config, with a default (internal)
#' @noRd
global_fire_mapping_file <- function(hazard_config, key, default) {
  f <- hazard_config$mappings[[key]]$file
  if (is.null(f) || !nzchar(as.character(f))) default else as.character(f)
}

#' Class of an asset for the fire impact: agriculture, building or other (internal)
#' @noRd
fire_asset_class <- function(asset_category) {
  k <- tolower(trimws(as.character(asset_category)))
  dplyr::case_when(
    !is.na(k) & k == "agriculture" ~ "agriculture",
    !is.na(k) & k %in% FIRE_BUILDING_CATEGORIES ~ "building",
    TRUE ~ "other"
  )
}

# ---------------------------------------------------------------------------
# Map discovery, inventory
# ---------------------------------------------------------------------------

#' Discover global fire return-level maps and their bands (internal)
#'
#' @param maps_dir Folder holding `fwijoint_rl_<ssp>_<start>-<end>.tif` (the historical map,
#'   `fwijoint_rl_historical_1995-2014.tif`, does not match and is not used)
#' @return list(files = tibble(ssp, start_year, end_year, centre_year, path),
#'   bands = tibble(statistic, return_period, band))
#' @noRd
scan_global_fire_maps <- function(maps_dir) {
  empty <- list(
    files = tibble::tibble(
      ssp = character(), start_year = integer(), end_year = integer(),
      centre_year = numeric(), path = character()
    ),
    bands = tibble::tibble(statistic = character(), return_period = numeric(), band = character())
  )
  if (is.null(maps_dir) || !dir.exists(maps_dir)) {
    return(empty)
  }
  rx <- "^fwijoint_rl_(ssp[0-9]+)_([0-9]{4})-([0-9]{4})\\.tif$"
  paths <- list.files(maps_dir, pattern = rx, full.names = TRUE)
  if (length(paths) == 0) {
    return(empty)
  }
  m <- regmatches(basename(paths), regexec(rx, basename(paths)))
  files <- tibble::tibble(
    ssp = vapply(m, `[[`, character(1), 2),
    start_year = as.integer(vapply(m, `[[`, character(1), 3)),
    end_year = as.integer(vapply(m, `[[`, character(1), 4)),
    path = paths
  ) |>
    dplyr::mutate(centre_year = (.data$start_year + .data$end_year) / 2) |>
    dplyr::arrange(.data$ssp, .data$centre_year) |>
    dplyr::select("ssp", "start_year", "end_year", "centre_year", "path")

  band_names <- names(terra::rast(files$path[[1]]))
  bm <- regmatches(band_names, regexec("^rl_(median|mean|p10|p90)_RP([0-9]+)$", band_names))
  bm <- bm[lengths(bm) == 3]
  bands <- tibble::tibble(
    statistic = vapply(bm, `[[`, character(1), 2),
    return_period = as.numeric(vapply(bm, `[[`, character(1), 3)),
    band = vapply(bm, `[[`, character(1), 1)
  )
  list(files = files, bands = bands)
}

#' Build the global Fire inventory rows for the UI / event reconciliation (internal)
#'
#' @description One row per (scenario, return period, statistic). As for heat and drought,
#'   the map window is not an inventory dimension: it follows from the shock year.
#' @noRd
build_global_fire_inventory <- function(hazard_type, indicator_key, indicator, hazard_indicators_dir) {
  maps_dir <- file.path(hazard_indicators_dir, gsub("/+$", "", indicator$file))
  scanned <- scan_global_fire_maps(maps_dir)
  if (nrow(scanned$files) == 0 || nrow(scanned$bands) == 0) {
    message("  No global fire maps found at: ", maps_dir)
    return(NULL)
  }

  grid <- tidyr::crossing(
    scenario_name = unique(scanned$files$ssp),
    scanned$bands |> dplyr::select("return_period", "statistic")
  ) |>
    dplyr::arrange(.data$scenario_name, .data$statistic, .data$return_period)

  if (all(grid$return_period == round(grid$return_period))) {
    grid$return_period <- as.integer(grid$return_period)
  }

  grid |>
    dplyr::mutate(
      hazard_type = hazard_type,
      hazard_indicator = indicator_key,
      indicator_key = paste0(
        "fire_global__", indicator$variable,
        "__scenario_name=", .data$scenario_name,
        "__return_period=", .data$return_period,
        "__statistic=", .data$statistic
      ),
      hazard_name = paste0(hazard_type, "__", .data$indicator_key),
      ensemble = "mean",
      season = NA_character_,
      source = "fire_maps",
      agg = indicator$agg,
      categorical = FALSE,
      variable = indicator$variable
    ) |>
    dplyr::select(
      "hazard_type", "hazard_indicator", "hazard_name", "indicator_key", "ensemble", "season",
      "source", "agg", "categorical", "variable", "scenario_name", "return_period", "statistic"
    )
}

# ---------------------------------------------------------------------------
# Land cover
# ---------------------------------------------------------------------------

#' Load the land-cover risk table (internal)
#'
#' @description Columns are matched by header name: `ecosystem_code`, `ecosystem`,
#'   `land_cover_risk_class`, `land_cover_risk_weight` (and `land_cover_class` when present).
#'   Duplicate codes and weights outside [0, 1] are errors; a missing weight leaves the code
#'   without a weight (the default weight is then used for assets on it).
#' @return tibble(land_cover_code, land_cover, land_cover_class, land_cover_risk_class,
#'   land_cover_risk_weight)
#' @noRd
load_fire_land_cover_table <- function(path) {
  if (!file.exists(path)) {
    stop("Land cover risk table not found: ", path)
  }
  raw <- suppressMessages(readxl::read_excel(path, .name_repair = "minimal"))
  names(raw) <- tolower(trimws(names(raw)))
  required <- c("ecosystem_code", "ecosystem", "land_cover_risk_class", "land_cover_risk_weight")
  missing <- setdiff(required, names(raw))
  if (length(missing) > 0) {
    stop("Land cover risk table is missing column(s): ", paste(missing, collapse = ", "), " (", path, ")")
  }
  out <- tibble::tibble(
    land_cover_code = suppressWarnings(as.integer(raw$ecosystem_code)),
    land_cover = trimws(as.character(raw$ecosystem)),
    land_cover_class = if ("land_cover_class" %in% names(raw)) trimws(as.character(raw$land_cover_class)) else NA_character_,
    land_cover_risk_class = trimws(as.character(raw$land_cover_risk_class)),
    land_cover_risk_weight = suppressWarnings(as.numeric(raw$land_cover_risk_weight))
  ) |>
    dplyr::filter(!is.na(.data$land_cover_code))
  if (anyDuplicated(out$land_cover_code) > 0) {
    stop(
      "Land cover risk table has duplicate ecosystem_code(s): ",
      paste(unique(out$land_cover_code[duplicated(out$land_cover_code)]), collapse = ", ")
    )
  }
  bad <- !is.na(out$land_cover_risk_weight) & (out$land_cover_risk_weight < 0 | out$land_cover_risk_weight > 1)
  if (any(bad)) {
    stop(
      "Land cover risk weights must be between 0 and 1; found ",
      paste(unique(out$land_cover_risk_weight[bad]), collapse = ", ")
    )
  }
  out
}

#' Valid-coordinate flag: finite and inside the lon/lat range (internal)
#' @noRd
fire_valid_coordinates <- function(lon, lat) {
  is.finite(lon) & is.finite(lat) & abs(lon) <= 180 & abs(lat) <= 90
}

#' Read the land cover at the asset locations and attach the risk weight (internal)
#'
#' @description Point extraction on the land-cover raster. An asset without coordinates, on a
#'   pixel without land cover (sea, outside the raster), or on a code that is not in the
#'   risk table gets the default weight and is flagged in `land_cover_source`.
#' @param assets data.frame with asset, longitude, latitude
#' @return tibble(asset, land_cover_code, land_cover, land_cover_risk_class,
#'   land_cover_risk_weight, land_cover_source)
#' @noRd
extract_fire_land_cover <- function(assets, raster_path, table, default_weight = FIRE_DEFAULT_LAND_COVER_WEIGHT) {
  lon <- suppressWarnings(as.numeric(assets$longitude))
  lat <- suppressWarnings(as.numeric(assets$latitude))
  ok <- fire_valid_coordinates(lon, lat)
  code <- rep(NA_integer_, nrow(assets))
  if (any(ok)) {
    if (!file.exists(raster_path)) {
      stop("Land cover raster not found: ", raster_path)
    }
    ex <- terra::extract(terra::rast(raster_path), cbind(lon[ok], lat[ok]))
    code[ok] <- suppressWarnings(as.integer(ex[[ncol(ex)]]))
  }
  idx <- match(code, table$land_cover_code)
  weight <- table$land_cover_risk_weight[idx]
  found <- !is.na(code) & !is.na(idx) & !is.na(weight)
  note <- function(why) paste0("default (", default_weight, "): ", why)
  source <- dplyr::case_when(
    !ok ~ note("no coordinates"),
    is.na(code) ~ note("no land cover at location"),
    is.na(idx) ~ note("land cover code not in risk table"),
    is.na(weight) ~ note("no risk weight for land cover code"),
    TRUE ~ "raster"
  )
  tibble::tibble(
    asset = as.character(assets$asset),
    land_cover_code = ifelse(found, code, NA_integer_),
    land_cover = ifelse(found, table$land_cover[idx], NA_character_),
    land_cover_risk_class = ifelse(found, table$land_cover_risk_class[idx], NA_character_),
    land_cover_risk_weight = ifelse(found, weight, default_weight),
    land_cover_source = source
  )
}

# ---------------------------------------------------------------------------
# Fire-map cells and extraction
# ---------------------------------------------------------------------------

#' Cell of the fire maps to read for each asset (internal)
#'
#' @description The fire maps are 2.5 degree and cover land only. An asset whose own cell
#'   has a value reads that cell. An asset whose cell is empty (coast, island) reads the
#'   nearest cell with a value (great-circle distance to the cell centre), and the distance is
#'   reported. All maps share one land mask, so the first map is used as the reference.
#' @param assets data.frame with asset, longitude, latitude
#' @param reference_path any fire map
#' @return tibble(asset, cell_lon, cell_lat, fire_cell_match, fire_cell_distance_km);
#'   `fire_cell_match` is "own cell", "nearest valid cell" or "no coordinates"
#' @noRd
resolve_fire_cells <- function(assets, reference_path) {
  lon <- suppressWarnings(as.numeric(assets$longitude))
  lat <- suppressWarnings(as.numeric(assets$latitude))
  ok <- fire_valid_coordinates(lon, lat)
  n <- nrow(assets)
  cell_lon <- rep(NA_real_, n)
  cell_lat <- rep(NA_real_, n)
  match_type <- rep("no coordinates", n)
  dist_km <- rep(NA_real_, n)

  if (any(ok)) {
    r <- terra::rast(reference_path)[[1]]
    ex <- terra::extract(r, cbind(lon[ok], lat[ok]))
    own_value <- ex[[ncol(ex)]]
    has_value <- !is.na(own_value)

    ok_idx <- which(ok)
    own_idx <- ok_idx[has_value]
    cell_lon[own_idx] <- lon[own_idx]
    cell_lat[own_idx] <- lat[own_idx]
    match_type[own_idx] <- "own cell"
    dist_km[own_idx] <- 0

    need <- ok_idx[!has_value]
    if (length(need) > 0) {
      valid_cells <- which(!is.na(terra::values(r, mat = FALSE)))
      if (length(valid_cells) == 0) {
        stop("resolve_fire_cells: the fire map has no cell with a value: ", reference_path)
      }
      xy <- terra::xyFromCell(r, valid_cells)
      for (i in need) {
        d <- haversine_km(lon[[i]], lat[[i]], xy[, 1], xy[, 2])
        j <- which.min(d)
        cell_lon[[i]] <- xy[j, 1]
        cell_lat[[i]] <- xy[j, 2]
        match_type[[i]] <- "nearest valid cell"
        dist_km[[i]] <- d[[j]]
      }
    }
  }
  tibble::tibble(
    asset = as.character(assets$asset),
    cell_lon = cell_lon, cell_lat = cell_lat,
    fire_cell_match = match_type, fire_cell_distance_km = dist_km
  )
}

#' Extract the fire index per asset, window and return period (internal)
#'
#' @param cells output of `resolve_fire_cells()` (asset, cell_lon, cell_lat)
#' @param maps_dir fire maps folder
#' @param ssp scenario, e.g. "ssp585"
#' @param statistic one of FIRE_STATISTICS
#' @param return_periods numeric vector (default: all available)
#' @return tibble(asset, centre_year, return_period, fire_index), values clamped to [0, 1];
#'   NA for assets without a usable cell
#' @noRd
extract_global_fire_index <- function(cells, maps_dir, ssp, statistic = "median", return_periods = NULL) {
  scanned <- scan_global_fire_maps(maps_dir)
  files <- scanned$files[scanned$files$ssp == ssp, , drop = FALSE]
  if (nrow(files) == 0) {
    stop("extract_global_fire_index: no fire maps found for scenario '", ssp, "' in ", maps_dir)
  }
  if (!statistic %in% FIRE_STATISTICS) {
    stop("extract_global_fire_index: statistic must be one of: ", paste(FIRE_STATISTICS, collapse = ", "))
  }
  bands <- scanned$bands[scanned$bands$statistic == statistic, , drop = FALSE]
  if (!is.null(return_periods)) {
    bands <- bands[bands$return_period %in% as.numeric(return_periods), , drop = FALSE]
  }
  if (nrow(bands) == 0) {
    stop("extract_global_fire_index: no bands for statistic '", statistic, "' and the requested return periods")
  }

  ok <- !is.na(cells$cell_lon) & !is.na(cells$cell_lat)
  out <- vector("list", nrow(files))
  for (i in seq_len(nrow(files))) {
    vals <- matrix(NA_real_, nrow = nrow(cells), ncol = nrow(bands))
    if (any(ok)) {
      r <- terra::rast(files$path[[i]])[[bands$band]]
      ex <- terra::extract(r, cbind(cells$cell_lon[ok], cells$cell_lat[ok]))
      vals[ok, ] <- as.matrix(ex[, bands$band, drop = FALSE])
    }
    vals[!is.finite(vals)] <- NA_real_
    vals <- pmin(pmax(vals, 0), 1)
    out[[i]] <- tibble::tibble(
      asset = rep(as.character(cells$asset), times = nrow(bands)),
      centre_year = files$centre_year[[i]],
      return_period = rep(bands$return_period, each = nrow(cells)),
      fire_index = as.vector(vals)
    )
  }
  dplyr::bind_rows(out)
}

#' Blend per-window fire index to one value per asset and return period (internal)
#' @param fire_long output of `extract_global_fire_index()`
#' @param year calendar year
#' @return tibble(asset, return_period, fire_index)
#' @noRd
blend_global_fire_index <- function(fire_long, year) {
  w <- heat_blend_weights(year, unique(fire_long$centre_year))
  fire_long |>
    dplyr::inner_join(w, by = "centre_year") |>
    dplyr::group_by(.data$asset, .data$return_period) |>
    dplyr::summarise(
      fire_index = if (any(is.na(.data$fire_index))) NA_real_ else sum(.data$weight * .data$fire_index),
      .groups = "drop"
    )
}

# ---------------------------------------------------------------------------
# Asset attributes (land cover, cost factor)
# ---------------------------------------------------------------------------

#' Per-asset fire attributes: land cover weight and cost factor (internal)
#'
#' @description The cost factor is the global flood cost factor (country ISO2 x asset
#'   category) and is used for commercial / industrial buildings only. Agriculture assets
#'   carry no cost factor: the fire damage is applied as a yield loss.
#' @param assets assets (already filtered to portfolio companies)
#' @param hazards_dir `.../hazards/config_global`
#' @param hazard_config the global fire config
#' @return tibble(asset, asset_class, country_code, land cover columns, cost_factor)
#' @noRd
build_global_fire_asset_attributes <- function(assets, hazards_dir, hazard_config) {
  settings <- global_fire_land_cover_settings(hazards_dir, hazard_config)
  mappings_dir <- file.path(dirname(hazards_dir), "mappings")
  lc_table <- load_fire_land_cover_table(settings$table)

  asset_pts <- assets |>
    dplyr::mutate(asset = as.character(.data$asset)) |>
    dplyr::distinct(.data$asset, .keep_all = TRUE)
  category <- if ("asset_category" %in% names(asset_pts)) asset_pts$asset_category else rep(NA_character_, nrow(asset_pts))
  country <- if ("country" %in% names(asset_pts)) asset_pts$country else rep(NA_character_, nrow(asset_pts))

  lc <- extract_fire_land_cover(asset_pts, settings$raster, lc_table, settings$default_weight)

  cost_long <- load_global_cost_factors_long(
    mappings_dir, global_fire_mapping_file(hazard_config, "cost_factors_global", "flood_cost_factors_global.xlsx")
  )
  key <- tibble::tibble(
    asset = asset_pts$asset,
    asset_class = fire_asset_class(category),
    category_key = tolower(trimws(as.character(category))),
    country_code = toupper(trimws(as.character(country)))
  )
  cost <- key |>
    dplyr::left_join(
      cost_long |> dplyr::rename(country_code = "iso2", category_key = "asset_category"),
      by = c("country_code", "category_key")
    )
  cost$cost_factor[cost$asset_class != "building"] <- NA_real_

  dplyr::bind_cols(
    tibble::tibble(asset = key$asset, asset_class = key$asset_class, country_code = key$country_code),
    lc |> dplyr::select(-"asset"),
    tibble::tibble(cost_factor = cost$cost_factor)
  )
}

#' Warnings describing fallbacks applied while building fire attributes (internal)
#' @param attrs output of `build_global_fire_asset_attributes()`
#' @param asset_category named vector of asset categories (names = asset) for the message text
#' @param cells output of `resolve_fire_cells()`
#' @noRd
global_fire_attribute_warnings <- function(attrs, cells = NULL, category_lookup = NULL) {
  msgs <- character(0)
  other <- attrs[attrs$asset_class == "other", , drop = FALSE]
  if (nrow(other) > 0) {
    cats <- if (!is.null(category_lookup)) category_lookup[other$asset] else rep(NA_character_, nrow(other))
    msgs <- c(msgs, paste0(
      "[fire] Fire only affects agriculture and commercial / industrial building assets; no fire shock for asset(s) ",
      paste0(other$asset, " (", ifelse(is.na(cats), "no category", cats), ")", collapse = ", "), "."
    ))
  }
  applicable <- attrs[attrs$asset_class != "other", , drop = FALSE]
  dflt <- applicable[applicable$land_cover_source != "raster", , drop = FALSE]
  if (nrow(dflt) > 0) {
    msgs <- c(msgs, paste0(
      "[fire] Default land cover risk weight used for asset(s) ",
      paste0(dflt$asset, " (", sub("^default \\([^)]*\\): ", "", dflt$land_cover_source), ")", collapse = ", "), "."
    ))
  }
  no_cost <- applicable[applicable$asset_class == "building" & is.na(applicable$cost_factor), , drop = FALSE]
  if (nrow(no_cost) > 0) {
    msgs <- c(msgs, paste0(
      "[fire] No cost factor for country code(s) ",
      paste(unique(ifelse(is.na(no_cost$country_code) | !nzchar(no_cost$country_code), "(none)", no_cost$country_code)), collapse = ", "),
      " (asset(s) ", paste(no_cost$asset, collapse = ", "), "); no fire damage applied to these buildings."
    ))
  }
  if (!is.null(cells)) {
    cells <- cells[cells$asset %in% applicable$asset, , drop = FALSE]
    near <- cells[cells$fire_cell_match == "nearest valid cell", , drop = FALSE]
    if (nrow(near) > 0) {
      msgs <- c(msgs, paste0(
        "[fire] No fire-map value at the location of asset(s) ",
        paste0(near$asset, " (", round(near$fire_cell_distance_km), " km)", collapse = ", "),
        "; used the nearest cell with a value."
      ))
    }
    none <- cells[cells$fire_cell_match == "no coordinates", , drop = FALSE]
    if (nrow(none) > 0) {
      msgs <- c(msgs, paste0(
        "[fire] No coordinates for asset(s) ", paste(none$asset, collapse = ", "),
        "; no fire-map value, no fire shock applied."
      ))
    }
  }
  msgs
}

# ---------------------------------------------------------------------------
# Deterministic event rows
# ---------------------------------------------------------------------------

#' Build deterministic Fire event rows (one per asset x event) for the shock engine (internal)
#'
#' @description Rows carry `damage_factor` (land cover weight x fire index) and `cost_factor`
#'   (buildings), which the config's revenue (agriculture) and profit (buildings) equations
#'   use, plus display columns (land cover, fire index, status). They are bound to the other
#'   hazards' rows in `compute_risk()` and go through the unmodified `compute_shock_trajectories()`.
#' @param events_fire fire event rows (event_id, hazard_type, hazard_name, scenario_name,
#'   return_period, event_year, statistic)
#' @return list(rows = tibble, warnings = character)
#' @noRd
build_global_fire_event_factors <- function(assets, events_fire, hazard_configs, hazards_dir,
                                            spatial_separation_data = NULL, base_dir = NULL) {
  if (is.null(events_fire) || nrow(events_fire) == 0) {
    return(list(rows = tibble::tibble(), warnings = character(0)))
  }
  hazard_config <- hazard_configs[[as.character(events_fire$hazard_type[[1]])]]
  attrs <- build_global_fire_asset_attributes(assets, hazards_dir, hazard_config)

  meta_cols <- intersect(
    c("asset", "company", "latitude", "longitude", "country", "asset_category",
      "asset_subtype", "share_of_economic_activity"),
    names(assets)
  )
  asset_meta <- assets |>
    dplyr::select(dplyr::all_of(meta_cols)) |>
    dplyr::mutate(asset = as.character(.data$asset)) |>
    dplyr::distinct(.data$asset, .keep_all = TRUE) |>
    dplyr::left_join(attrs, by = "asset")

  maps_dir <- global_fire_maps_dir(hazards_dir, hazard_config)
  scanned <- scan_global_fire_maps(maps_dir)
  if (nrow(scanned$files) == 0) {
    stop("No global fire maps found at: ", maps_dir)
  }
  cells <- resolve_fire_cells(asset_meta, scanned$files$path[[1]])
  asset_meta <- dplyr::left_join(asset_meta, cells, by = "asset")

  rows <- list()
  for (i in seq_len(nrow(events_fire))) {
    ev <- events_fire[i, ]
    hazard_config <- hazard_configs[[as.character(ev$hazard_type)]]
    event_maps_dir <- global_fire_maps_dir(hazards_dir, hazard_config)
    statistic <- if ("statistic" %in% names(ev) && !is.na(ev$statistic) && nzchar(as.character(ev$statistic))) {
      as.character(ev$statistic)
    } else {
      "median"
    }
    year <- as.numeric(ev$event_year)
    rp <- as.numeric(ev$return_period)

    fire_long <- extract_global_fire_index(
      cells, event_maps_dir, ssp = as.character(ev$scenario_name), statistic = statistic, return_periods = rp
    )
    blended <- blend_global_fire_index(fire_long, year) |> dplyr::select("asset", "fire_index")
    w <- heat_blend_weights(year, unique(fire_long$centre_year))

    rows[[i]] <- asset_meta |>
      dplyr::left_join(blended, by = "asset") |>
      dplyr::mutate(
        applicable = .data$asset_class != "other",
        no_index = .data$applicable & is.na(.data$fire_index),
        damage_factor = dplyr::case_when(
          !.data$applicable ~ NA_real_,
          is.na(.data$fire_index) ~ 0,
          TRUE ~ .data$land_cover_risk_weight * .data$fire_index
        ),
        fire_status = dplyr::case_when(
          !.data$applicable ~ "not applicable (asset category)",
          .data$no_index ~ "no fire-map value at location (no shock)",
          .data$asset_class == "building" & is.na(.data$cost_factor) ~ "no cost factor for country (no shock)",
          .data$asset_class == "agriculture" ~ "applied: yield loss (revenue)",
          TRUE ~ "applied: physical damage (profit)"
        ),
        fire_map_cell = dplyr::case_when(
          .data$fire_cell_match == "nearest valid cell" ~ paste0("nearest valid cell (", round(.data$fire_cell_distance_km), " km)"),
          TRUE ~ .data$fire_cell_match
        ),
        event_id = as.character(ev$event_id),
        hazard_type = as.character(ev$hazard_type),
        hazard_name = as.character(ev$hazard_name),
        scenario_name = as.character(ev$scenario_name),
        hazard_return_period = rp,
        event_year = as.integer(year),
        statistic = statistic,
        fire_map_weights = if (nrow(w) > 0) paste0(w$centre_year, ":", round(w$weight, 4), collapse = "; ") else NA_character_,
        spatial_included = TRUE,
        spatial_multiplier = 1,
        spatial_exposure_status = NA_character_,
        matching_method = "coordinates"
      ) |>
      dplyr::select(-"applicable", -"no_index")
  }

  rows <- dplyr::bind_rows(rows)
  rows <- apply_global_adm_spatial_selection(
    rows, events_fire, hazard_configs, spatial_separation_data, base_dir,
    value_cols = c("fire_index", "damage_factor", "cost_factor"),
    label = "fire"
  )
  # assets outside the selected regions are not shocked, whatever their category would allow
  rows$fire_status[!rows$spatial_included] <- "outside the selected regions (no shock)"

  category_lookup <- if ("asset_category" %in% names(asset_meta)) {
    stats::setNames(as.character(asset_meta$asset_category), asset_meta$asset)
  } else {
    NULL
  }
  list(
    rows = rows,
    warnings = global_fire_attribute_warnings(attrs, cells, category_lookup)
  )
}

# ---------------------------------------------------------------------------
# Probabilistic (AAL) fire
# ---------------------------------------------------------------------------

#' Fire loss per (asset, return period) for one year (internal)
#'
#' @description `damage_factor = land cover weight x fire index` per return period. Agriculture
#'   loses `damage_factor` of its revenue (a rate); buildings lose `damage_factor x cost_factor`
#'   of profit (dollars). An asset without a fire value, or a building without a cost factor,
#'   has zero loss; other asset categories have none.
#' @param fire_by_rp tibble(asset, return_period, fire_index) for one year
#' @param attrs per-asset attributes (`build_global_fire_asset_attributes()`)
#' @return tibble(asset, return_period, fire_index, damage_factor, revenue_loss_rate, profit_loss)
#' @noRd
fire_losses_by_rp <- function(fire_by_rp, attrs) {
  fire_by_rp |>
    dplyr::left_join(
      attrs |> dplyr::select("asset", "asset_class", "land_cover_risk_weight", "cost_factor"),
      by = "asset"
    ) |>
    dplyr::mutate(
      damage_factor = dplyr::case_when(
        .data$asset_class == "other" ~ NA_real_,
        is.na(.data$fire_index) ~ 0,
        TRUE ~ .data$land_cover_risk_weight * .data$fire_index
      ),
      revenue_loss_rate = dplyr::if_else(.data$asset_class == "agriculture", dplyr::coalesce(.data$damage_factor, 0), 0),
      profit_loss = dplyr::if_else(
        .data$asset_class == "building",
        dplyr::coalesce(.data$damage_factor, 0) * dplyr::coalesce(.data$cost_factor, 0),
        0
      )
    ) |>
    dplyr::select("asset", "return_period", "fire_index", "damage_factor", "revenue_loss_rate", "profit_loss")
}

#' Annual average loss of one loss curve, flat from the smallest return period down to RP 1 (internal)
#' @noRd
fire_aal_flat <- function(return_period, loss) {
  o <- order(return_period)
  rp <- return_period[o]
  l <- loss[o]
  calculate_aal(c(1, rp), c(l[[1]], l))
}

#' Fire AAL for every year of the projection horizon (internal)
#'
#' @description For each year the fire maps are blended to that year's climate, the
#'   loss is evaluated at every available return period and each loss curve is integrated into
#'   an Average Annual Loss with `calculate_aal()`. As for heat, the fire index is not zero at the
#'   smallest return period, so the curve is extended flat from RP 2 down to RP 1 instead of
#'   assuming zero loss at RP 1; above the largest return period `calculate_aal()` holds the
#'   loss flat. Two channels: the revenue-loss rate of agriculture (`aal_fire_revenue_rate`)
#'   and the profit loss of buildings in dollars (`aal_fire_profit`).
#' @param event one probabilistic Fire event (scenario_name, statistic)
#' @param years integer vector of projection years
#' @return list(summary = tibble(asset, aal_fire_revenue_rate, aal_fire_profit = mean over years),
#'   yearly = tibble(asset, year, aal_fire_revenue_rate, aal_fire_profit),
#'   detail = tibble(asset, return_period, channel, loss, aep) (mean loss over years),
#'   factors_by_rp = tibble (per asset x return period diagnostics: horizon-mean fire index and
#'   damage factor), warnings = character)
#' @noRd
compute_global_fire_aal <- function(assets, event, hazard_configs, hazards_dir, years) {
  hazard_type <- as.character(event$hazard_type[[1]])
  hazard_config <- hazard_configs[[hazard_type]]
  maps_dir <- global_fire_maps_dir(hazards_dir, hazard_config)
  attrs <- build_global_fire_asset_attributes(assets, hazards_dir, hazard_config)

  statistic <- if ("statistic" %in% names(event) && !is.na(event$statistic[[1]]) && nzchar(as.character(event$statistic[[1]]))) {
    as.character(event$statistic[[1]])
  } else {
    "median"
  }

  asset_pts <- assets |>
    dplyr::mutate(asset = as.character(.data$asset)) |>
    dplyr::distinct(.data$asset, .keep_all = TRUE)
  scanned <- scan_global_fire_maps(maps_dir)
  if (nrow(scanned$files) == 0) {
    stop("No global fire maps found at: ", maps_dir)
  }
  cells <- resolve_fire_cells(asset_pts, scanned$files$path[[1]])
  fire_long <- extract_global_fire_index(
    cells, maps_dir, ssp = as.character(event$scenario_name[[1]]), statistic = statistic
  )

  years <- sort(unique(as.integer(years)))
  yearly <- vector("list", length(years))
  per_rp <- vector("list", length(years))
  for (k in seq_along(years)) {
    blended <- blend_global_fire_index(fire_long, years[[k]])
    losses <- fire_losses_by_rp(blended, attrs)
    per_rp[[k]] <- losses |> dplyr::mutate(year = years[[k]])
    yearly[[k]] <- losses |>
      dplyr::group_by(.data$asset) |>
      dplyr::summarise(
        aal_fire_revenue_rate = fire_aal_flat(.data$return_period, .data$revenue_loss_rate),
        aal_fire_profit = fire_aal_flat(.data$return_period, .data$profit_loss),
        .groups = "drop"
      ) |>
      dplyr::mutate(year = years[[k]])
  }
  yearly <- dplyr::bind_rows(yearly) |>
    dplyr::select("asset", "year", "aal_fire_revenue_rate", "aal_fire_profit")
  per_rp <- dplyr::bind_rows(per_rp)

  summary <- yearly |>
    dplyr::group_by(.data$asset) |>
    dplyr::summarise(
      aal_fire_revenue_rate = mean(.data$aal_fire_revenue_rate),
      aal_fire_profit = mean(.data$aal_fire_profit),
      .groups = "drop"
    )

  mean_by_rp <- per_rp |>
    dplyr::group_by(.data$asset, .data$return_period) |>
    dplyr::summarise(
      fire_index = mean(.data$fire_index),
      damage_factor = mean(.data$damage_factor),
      revenue_loss_rate = mean(.data$revenue_loss_rate),
      profit_loss = mean(.data$profit_loss),
      .groups = "drop"
    )
  detail <- dplyr::bind_rows(
    mean_by_rp |> dplyr::transmute(.data$asset, .data$return_period, channel = "aal_fire_revenue_rate", loss = .data$revenue_loss_rate),
    mean_by_rp |> dplyr::transmute(.data$asset, .data$return_period, channel = "aal_fire_profit", loss = .data$profit_loss)
  ) |>
    dplyr::mutate(aep = 1 / .data$return_period) |>
    dplyr::select("asset", "return_period", "channel", "loss", "aep") |>
    dplyr::arrange(.data$asset, .data$channel, .data$return_period)

  meta_cols <- intersect(
    c("asset", "company", "latitude", "longitude", "country", "asset_category", "asset_subtype",
      "share_of_economic_activity"),
    names(asset_pts)
  )
  factors_by_rp <- asset_pts |>
    dplyr::select(dplyr::all_of(meta_cols)) |>
    dplyr::left_join(attrs, by = "asset") |>
    dplyr::left_join(
      cells |> dplyr::select("asset", "fire_cell_match", "fire_cell_distance_km"),
      by = "asset"
    ) |>
    dplyr::inner_join(
      mean_by_rp |> dplyr::select("asset", "return_period", "fire_index", "damage_factor"),
      by = "asset"
    ) |>
    dplyr::mutate(
      fire_map_cell = dplyr::case_when(
        .data$fire_cell_match == "nearest valid cell" ~ paste0("nearest valid cell (", round(.data$fire_cell_distance_km), " km)"),
        TRUE ~ .data$fire_cell_match
      ),
      hazard_type = hazard_type,
      scenario_name = as.character(event$scenario_name[[1]]),
      statistic = statistic
    ) |>
    dplyr::arrange(.data$asset, .data$return_period)

  category_lookup <- if ("asset_category" %in% names(asset_pts)) {
    stats::setNames(as.character(asset_pts$asset_category), asset_pts$asset)
  } else {
    NULL
  }
  list(
    summary = summary,
    yearly = yearly,
    detail = detail,
    factors_by_rp = factors_by_rp,
    warnings = global_fire_attribute_warnings(attrs, cells, category_lookup)
  )
}

#' Add the revenue adjustment of agriculture to the yearly fire AAL (probabilistic) (internal)
#'
#' @description For each year `baseline_revenue x (-AAL rate)` (negative = revenue lost) for the
#'   yield-loss channel; the summary carries its mean over the horizon. The building channel is
#'   already in dollars (`aal_fire_profit`).
#' @noRd
add_fire_aal_revenue_adjustment <- function(fire_aal, yearly_baseline) {
  base <- yearly_baseline |>
    dplyr::transmute(asset = as.character(.data$asset), year = as.integer(.data$year), baseline_revenue = .data$revenue) |>
    dplyr::distinct(.data$asset, .data$year, .keep_all = TRUE)
  fire_aal$yearly <- fire_aal$yearly |>
    dplyr::mutate(asset = as.character(.data$asset), year = as.integer(.data$year)) |>
    dplyr::left_join(base, by = c("asset", "year")) |>
    dplyr::mutate(fire_revenue_adjustment = -.data$baseline_revenue * .data$aal_fire_revenue_rate)
  avg <- fire_aal$yearly |>
    dplyr::group_by(.data$asset) |>
    dplyr::summarise(avg_annual_fire_revenue_adjustment = mean(.data$fire_revenue_adjustment), .groups = "drop")
  fire_aal$summary <- fire_aal$summary |>
    dplyr::left_join(avg, by = "asset")
  fire_aal
}
