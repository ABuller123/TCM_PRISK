# Synthetic fixtures for the Global fire engine.
#
# A tiny world, lon -4..4 / lat -4..4:
#   <root>/hazards/config_global/Fire.yml
#   <root>/hazards/indicators/fire_maps/fwijoint_rl_<ssp>_<start>-<end>.tif   (25 bands, 2-degree cells)
#       + fwijoint_rl_historical_1995-2014.tif (must never be read)
#   <root>/hazards/indicators/land_cover/Fire_WorldEcosystem.tif   (INT2U codes, 0.5-degree cells)
#       + Fire_Land Cover_Risk Categories.xlsx
#   <root>/hazards/mappings/flood_cost_factors_global.xlsx          (shared flood cost factors)
#
# Fire maps: the cells of the easternmost column (lon 2..4) are empty ("sea"), like the real
# maps' ocean cells. Values are deterministic so results can be computed by hand:
#   rl_<stat>_RP<n> = 0.10 + 0.02 * window_index + 0.005 * rp_index + 0.01 * column + stat_offset + ssp_offset
# (window_index 1..3, rp_index 1..6, column 1..3 counted from the west) with
# stat_offset = 0 (median), 0.05 (mean), -0.05 (p10), 0.10 (p90) and ssp_offset = -0.03 for ssp126.
#
# Land cover codes: 1 (lon < 0, "Alpha Forest", Extreme, 1.0), 2 (lon >= 0, lat >= 0, "Beta Cropland",
# Moderate, 0.5), 3 (lon >= 0, lat < 0, "Gamma Shrub", Low, 0.25); a few pixels hold code 99, which is
# not in the risk table; lon > 2 has no land cover.

fire_test_windows <- function() {
  data.frame(
    start = c(2021L, 2031L, 2041L),
    end = c(2040L, 2050L, 2060L),
    centre = c(2030.5, 2040.5, 2050.5)
  )
}

fire_test_rps <- function() c(2, 5, 10, 25, 50, 100)

#' Fire index of the fixture maps for a statistic, window (1..3), return period, map column (1..3) and ssp
fire_test_value <- function(stat, window_index, rp, column, ssp = "ssp585") {
  offset <- c(median = 0, mean = 0.05, p10 = -0.05, p90 = 0.10)[[stat]]
  ssp_offset <- if (identical(ssp, "ssp126")) -0.03 else 0
  0.10 + 0.02 * window_index + 0.005 * match(rp, fire_test_rps()) + 0.01 * column + offset + ssp_offset
}

make_fire_test_maps <- function(maps_dir, ssps = c("ssp585", "ssp126")) {
  dir.create(maps_dir, recursive = TRUE, showWarnings = FALSE)
  wins <- fire_test_windows()
  rps <- fire_test_rps()
  stats <- c("median", "mean", "p10", "p90")
  band_grid <- expand.grid(rp = rps, stat = stats, stringsAsFactors = FALSE)
  band_names <- c(paste0("rl_", band_grid$stat, "_RP", band_grid$rp), "n_models")

  make_layer <- function(value_fun) {
    r <- terra::rast(nrows = 4, ncols = 4, xmin = -4, xmax = 4, ymin = -4, ymax = 4, crs = "EPSG:4326")
    cols <- terra::colFromCell(r, seq_len(terra::ncell(r)))
    v <- vapply(cols, function(cc) if (cc == 4) NA_real_ else value_fun(cc), numeric(1))
    terra::values(r) <- v
    r
  }
  write_stack <- function(layers, path) {
    stack <- do.call(c, layers)
    names(stack) <- band_names
    terra::writeRaster(stack, path, overwrite = TRUE, datatype = "FLT4S")
  }

  for (ssp in ssps) {
    for (w in seq_len(nrow(wins))) {
      layers <- lapply(seq_len(nrow(band_grid)), function(i) {
        make_layer(function(cc) fire_test_value(band_grid$stat[[i]], w, band_grid$rp[[i]], cc, ssp))
      })
      layers <- c(layers, list(make_layer(function(cc) 22)))
      write_stack(layers, file.path(maps_dir, sprintf("fwijoint_rl_%s_%d-%d.tif", ssp, wins$start[[w]], wins$end[[w]])))
    }
  }
  # The historical map exists in the real data and is not used: a sentinel value proves it.
  hist_layers <- lapply(seq_len(nrow(band_grid) + 1), function(i) make_layer(function(cc) 0.9))
  write_stack(hist_layers, file.path(maps_dir, "fwijoint_rl_historical_1995-2014.tif"))
  invisible(maps_dir)
}

fire_test_risk_table <- function() {
  data.frame(
    ecosystem_code = c(1, 2, 3, 4),
    land_cover_class = c("Forest", "Cropland", "Shrubland", "Settlement"),
    climate = "Test", landform = "Plains",
    ecosystem = c("Alpha Forest", "Beta Cropland", "Gamma Shrub", "Delta Town"),
    pixels_total = 100, pixels_burned_at_least_once = 10, share_burned_pct = 10,
    avg_burns_per_burned_pixel = 1, total_burns_pixel_months = 10, annual_burn_ratio = 0.1,
    land_cover_risk_class = c("Extreme", "Moderate", "Low", "Low"),
    land_cover_risk_weight = c(1, 0.5, 0.25, NA),
    check.names = FALSE
  )
}

make_fire_test_land_cover <- function(lc_dir) {
  dir.create(lc_dir, recursive = TRUE, showWarnings = FALSE)
  r <- terra::rast(nrows = 16, ncols = 16, xmin = -4, xmax = 4, ymin = -4, ymax = 4, crs = "EPSG:4326")
  xy <- terra::xyFromCell(r, seq_len(terra::ncell(r)))
  code <- ifelse(xy[, 1] < 0, 1, ifelse(xy[, 2] >= 0, 2, 3))
  code[xy[, 1] > 2] <- NA # no land cover in the "sea"
  code[xy[, 1] < -3.5 & xy[, 2] < -3.5] <- 99 # a code that is not in the risk table
  terra::values(r) <- code
  terra::writeRaster(r, file.path(lc_dir, "Fire_WorldEcosystem.tif"), overwrite = TRUE, datatype = "INT2U")
  writexl::write_xlsx(fire_test_risk_table(), file.path(lc_dir, "Fire_Land Cover_Risk Categories.xlsx"))
  invisible(lc_dir)
}

fire_test_cost_table <- function() {
  data.frame(
    country = c("Aland", "Bland", "Cland"),
    `commercial building` = c(100000, 150000, 120000),
    `industrial building` = c(200000, 300000, 240000),
    `residential building` = c(30000, 50000, 40000),
    Iso2 = c("AA", "BB", "CC"),
    check.names = FALSE
  )
}

fire_test_config_yaml <- function() {
  c(
    "indicators:",
    "  fire_index:",
    "    file: fire_maps/",
    "    type: global_fire_maps",
    "    variable: fire_index",
    "    index: [scenario_name, return_period, statistic]",
    "    agg: mean",
    "index_indicator: fire_index",
    "spatial_separation_scheme: global_adm",
    "land_cover:",
    "  raster: land_cover/Fire_WorldEcosystem.tif",
    "  risk_table: land_cover/Fire_Land Cover_Risk Categories.xlsx",
    "  default_weight: 0.5",
    "mappings:",
    "  cost_factors_global:",
    "    file: flood_cost_factors_global.xlsx",
    "    variables: [cost_factor]",
    "    join:",
    "      on_assets: [asset_category, country]",
    "shocks:",
    "  revenue:",
    "    equations:",
    "      - name: fire_agriculture_global",
    "        when: \"tolower(asset_category) == 'agriculture'\"",
    "        equation: \"revenue ~ revenue * (1 - damage_factor)\"",
    "  profit:",
    "    equations:",
    "      - name: fire_buildings_global",
    "        when: \"tolower(asset_category) %in% c('commercial building', 'industrial building')\"",
    "        equation: \"profit ~ profit - (damage_factor * cost_factor)\""
  )
}

#' Build the synthetic data root and return its paths and loaded configs
make_fire_test_root <- function(root = withr::local_tempdir(.local_envir = parent.frame())) {
  config_dir <- file.path(root, "hazards", "config_global")
  indicators_dir <- file.path(root, "hazards", "indicators")
  mappings_dir <- file.path(root, "hazards", "mappings")
  dir.create(config_dir, recursive = TRUE)
  dir.create(mappings_dir, recursive = TRUE)
  writeLines(fire_test_config_yaml(), file.path(config_dir, "Fire.yml"))
  make_fire_test_maps(file.path(indicators_dir, "fire_maps"))
  make_fire_test_land_cover(file.path(indicators_dir, "land_cover"))
  writexl::write_xlsx(fire_test_cost_table(), file.path(mappings_dir, "flood_cost_factors_global.xlsx"))
  list(
    root = root,
    config_dir = config_dir,
    indicators_dir = indicators_dir,
    mappings_dir = mappings_dir,
    maps_dir = file.path(indicators_dir, "fire_maps"),
    land_cover_dir = file.path(indicators_dir, "land_cover"),
    configs = load_hazard_configs(config_dir)
  )
}

#' Assets covering every branch of the fire engine (see the header for the geometry)
#'
#' F1 industrial building, land cover 1 (weight 1.0), map column 2, in the ADM fixture's country AAA
#' F2 agriculture, land cover 2 (0.5), map column 3, in country BBB
#' F3 commercial building, land cover 3 (0.25), map column 3, in AAA (south)
#' F4 industrial building in the "sea": no land cover (default weight), empty map cell -> nearest valid cell
#' F5 agriculture without coordinates
#' F6 residential building (not shocked)
#' F7 industrial building on land-cover code 99 (not in the table), country ZZ without a cost factor
fire_test_assets <- function() {
  tibble::tibble(
    asset = paste0("F", 1:7),
    company = c("C1", "C1", "C1", "C2", "C2", "C2", "C3"),
    longitude = c(-1.5, 1.5, 0.5, 3.0, NA, -1.0, -3.8),
    latitude = c(1.0, 1.0, -1.0, 1.0, NA, 3.0, -3.8),
    country = c("AA", "BB", "AA", "AA", "AA", "BB", "ZZ"),
    asset_category = c("industrial building", "agriculture", "commercial building", "industrial building",
                       "agriculture", "residential building", "industrial building"),
    share_of_economic_activity = 1
  )
}

#' Blended fire index of a fixture map cell for a year (independent of the package's blending code)
expected_fire_index <- function(stat, year, rp, column, ssp = "ssp585") {
  w <- heat_blend_weights(year, fire_test_windows()$centre)
  idx <- match(w$centre_year, fire_test_windows()$centre)
  sum(w$weight * vapply(idx, function(i) fire_test_value(stat, i, rp, column, ssp), numeric(1)))
}

#' Trapezoidal AAL over exceedance probability, flat from the smallest RP down to RP 1 and flat above the
#' largest RP -- written out independently of `calculate_aal()`
independent_fire_aal <- function(rps, losses) {
  o <- order(rps)
  rp <- c(1, rps[o])
  l <- c(losses[o][[1]], losses[o])
  aep <- 1 / rp
  sum((l[-length(l)] + l[-1]) / 2 * (aep[-length(aep)] - aep[-1])) + l[[length(l)]] * aep[[length(aep)]]
}
