# build_probabilistic_assets_table(): one panel per probabilistic event, even when a Flood and a
# Heat AAL event were run together (their per-return-period rows are bound into one table).

prob_flood_rows <- function() {
  tibble::tibble(
    asset = rep(c("A1", "A2"), each = 2), company = "C", asset_category = "commercial building",
    share_of_economic_activity = 1, hazard_type = "Flood", return_period = rep(c(5L, 100L), 2),
    flood_depth_cm = c(10, 50, 0, 20), damage_factor = c(0.1, 0.3, 0, 0.2), business_disruption = c(1, 5, 0, 2)
  )
}

prob_heat_rows <- function() {
  tibble::tibble(
    asset = rep(c("A1", "A2"), each = 3), company = "C", asset_category = "commercial building",
    share_of_economic_activity = 1, hazard_type = "Heat", return_period = rep(c(2, 10, 100), 2),
    excess_heat_days = c(10.123456, 20.987654, 30.5, 0, 0, 0), nace_code = rep(c("1.1", "10"), each = 3),
    lp_exposure = rep(c("High", "Medium"), each = 3), lp_loss = rep(c(0.208, 0.10), each = 3), statistic = "median"
  )
}

prob_aal <- function(with_heat = TRUE) {
  s <- tibble::tibble(
    asset = c("A1", "A2"), aal_pd_profit = c(1000, 0), aal_pd_revenue_rate = 0, aal_bd_revenue_rate = c(0.01, 0)
  )
  if (with_heat) s$aal_lp_revenue_rate <- c(0.0123456789, 0)
  s
}

test_that("a flood-only run keeps the original flood table untouched", {
  tbl <- build_probabilistic_assets_table(prob_flood_rows(), prob_aal(with_heat = FALSE))
  expect_equal(nrow(tbl), 2)
  expect_true(all(c(
    "Flood Depth (cm) (RP=5)", "Damage Factor (RP=100)", "Business Disruption (days) (RP=5)",
    "AAL Physical Damage - Profit ($)", "AAL Business Disruption - Revenue Rate"
  ) %in% names(tbl)))
  expect_false(any(grepl("Heat|Labour", names(tbl))))
  expect_equal(tbl[["AAL Physical Damage - Profit ($)"]], c("$1,000", "$0"))
})

test_that("with Flood and Heat bound together each event's panel shows only its own hazard", {
  both <- dplyr::bind_rows(prob_flood_rows(), prob_heat_rows())

  flood_tbl <- build_probabilistic_assets_table(both, prob_aal(), hazard_type_val = "Flood")
  # regression: the all-NA excess_heat_days column from the row-bind must NOT turn this into a heat table
  expect_false(any(grepl("Heat|Labour|lp_|nace", names(flood_tbl))))
  expect_true("Flood Depth (cm) (RP=5)" %in% names(flood_tbl))
  expect_true("AAL Physical Damage - Profit ($)" %in% names(flood_tbl))
  expect_equal(nrow(flood_tbl), 2)
  expect_equal(flood_tbl[["Flood Depth (cm) (RP=100)"]], c(50, 20))

  heat_tbl <- build_probabilistic_assets_table(both, prob_aal(), hazard_type_val = "Heat")
  expect_true(all(c(
    "Excess Heat Days (RP=2)", "Excess Heat Days (RP=10)", "Excess Heat Days (RP=100)",
    "nace_code", "lp_exposure", "lp_loss", "statistic"
  ) %in% names(heat_tbl)))
  expect_false(any(grepl("Flood|Damage|Disruption", names(heat_tbl))))
  expect_equal(nrow(heat_tbl), 2)
  # numbers are rounded for display
  expect_equal(heat_tbl[["Excess Heat Days (RP=2)"]], c(10.1, 0))
  aal_col <- "AAL Labour Productivity - Revenue Rate (mean over years)"
  expect_true(aal_col %in% names(heat_tbl))
  expect_equal(heat_tbl[[aal_col]], c(0.012346, 0))
})

test_that("a hazard type with no rows yields an empty table instead of an error", {
  expect_equal(nrow(build_probabilistic_assets_table(prob_flood_rows(), prob_aal(), hazard_type_val = "Heat")), 0)
  expect_equal(nrow(build_probabilistic_assets_table(NULL, prob_aal())), 0)
  expect_equal(nrow(build_probabilistic_assets_table(tibble::tibble(), prob_aal())), 0)
})

test_that("a heat-only run builds the heat table without a hazard type argument", {
  tbl <- build_probabilistic_assets_table(prob_heat_rows(), prob_aal())
  expect_true("Excess Heat Days (RP=2)" %in% names(tbl))
  expect_false(any(grepl("Damage", names(tbl))))
})

test_that("the heat table shows output change, IMF group and the average annual revenue adjustment (not s)", {
  heat <- prob_heat_rows() |>
    dplyr::mutate(
      country = rep(c("DE", "TH"), each = 3), imf_group = rep(c("Advanced Economies", "Emerging Market and Developing Economies"), each = 3),
      beta_L = rep(c(0.535, 0.399), each = 3), beta_L_source = "IMF_classification",
      s = c(0.0123456789, 0.02, 0.03, 0, 0, 0), output_change_pct = c(-0.0098765432, -0.01, -0.02, 0, 0, 0)
    )
  aal <- prob_aal() |> dplyr::mutate(avg_annual_revenue_adjustment = c(-12345.678, 0))
  tbl <- build_probabilistic_assets_table(heat, aal, hazard_type_val = "Heat")

  expect_true(all(c("country", "imf_group", "beta_L", "beta_L_source") %in% names(tbl)))
  expect_true("Output Change (fraction) (RP=100)" %in% names(tbl))
  # the labour shock s stays in the backend results but is not shown
  expect_false(any(grepl("Labour Shock", names(tbl))))
  expect_equal(tbl[["Output Change (fraction) (RP=2)"]], c(-0.009877, 0))
  expect_equal(tbl[["Average Annual Revenue Adjustment ($)"]], c(-12346, 0))
  # none of the removed Cobb-Douglas columns
  expect_false(any(grepl("^(E0|K0|L0)$|cb_", names(tbl))))
})

test_that("backend-only heat columns are hidden from tables but stay in the results", {
  heat <- tibble::tibble(
    asset = c("A1", "A2"), hazard_type = "Heat", excess_heat_days = c(10, 0), lp_exposure = "High",
    s = c(0.02, 0), baseline_revenue = c(1000, 500), revenue_adjustment = c(-7, 0), nace_level = c("1.1", "1"),
    nace_match = "exact", imf_country = "Germany", imf_match = "iso2", heat_map_weights = "2030.5:1",
    spatial_included = TRUE, output_change_pct = c(-0.007, 0), imf_group = "Advanced Economies"
  )
  shown <- drop_heat_backend_columns(heat)
  expect_false(any(c(
    "s", "baseline_revenue", "revenue_adjustment", "nace_level", "nace_match", "imf_country",
    "imf_match", "heat_map_weights", "spatial_included"
  ) %in% names(shown)))
  expect_true(all(c("asset", "excess_heat_days", "lp_exposure", "output_change_pct", "imf_group") %in% names(shown)))
  expect_equal(shown$excess_heat_days, heat$excess_heat_days)

  # a mixed heat + flood table (the full download) keeps spatial_included for the flood rows
  mixed <- dplyr::bind_rows(heat, tibble::tibble(asset = "F1", hazard_type = "Flood", spatial_included = TRUE))
  mixed_shown <- drop_heat_backend_columns(mixed)
  expect_true("spatial_included" %in% names(mixed_shown))
  expect_false("revenue_adjustment" %in% names(mixed_shown))

  # tables without heat columns (flood, Brazil) are returned untouched
  flood <- tibble::tibble(asset = "F1", hazard_type = "Flood", s = 1, spatial_included = TRUE)
  expect_identical(drop_heat_backend_columns(flood), flood)
  expect_null(drop_heat_backend_columns(NULL))
})

# ---------------------------------------------------------------------------
# Global fire
# ---------------------------------------------------------------------------

prob_fire_rows <- function() {
  tibble::tibble(
    asset = rep(c("F1", "F2"), each = 2), company = "C", asset_category = rep(c("industrial building", "agriculture"), each = 2),
    share_of_economic_activity = 1, country = "AA", hazard_type = "Fire", return_period = rep(c(2, 100), 2),
    fire_index = c(0.123456789, 0.25, 0.1, 0.2), damage_factor = c(0.123456789, 0.25, 0.05, 0.1),
    land_cover = rep(c("Alpha Forest", "Beta Cropland"), each = 2), land_cover_risk_class = rep(c("Extreme", "Moderate"), each = 2),
    land_cover_risk_weight = rep(c(1, 0.5), each = 2), land_cover_source = "raster",
    cost_factor = c(200000.4, 200000.4, NA, NA), fire_map_cell = rep(c("own cell", "nearest valid cell (222 km)"), each = 2),
    statistic = "median", asset_class = rep(c("building", "agriculture"), each = 2), country_code = "AA", land_cover_code = 1L
  )
}

prob_fire_aal <- function() {
  tibble::tibble(
    asset = c("F1", "F2"), aal_pd_profit = 0, aal_pd_revenue_rate = 0, aal_bd_revenue_rate = 0,
    aal_fire_revenue_rate = c(0, 0.0123456789), aal_fire_profit = c(7470.291, 0),
    avg_annual_fire_revenue_adjustment = c(0, -12345.678)
  )
}

test_that("the probabilistic fire table shows land cover, the index / damage factor per return period and the AAL", {
  tbl <- build_probabilistic_assets_table(prob_fire_rows(), prob_fire_aal(), hazard_type_val = "Fire")
  expect_equal(nrow(tbl), 2)
  expect_true(all(c(
    "asset", "asset_category", "land_cover", "land_cover_risk_class", "land_cover_risk_weight", "land_cover_source",
    "cost_factor", "fire_map_cell", "statistic",
    "Fire Risk Indicator (RP=2)", "Fire Risk Indicator (RP=100)", "Fire Damage Factor (RP=2)", "Fire Damage Factor (RP=100)",
    "AAL Fire Yield Loss - Revenue Rate (mean over years)", "Average Annual Revenue Adjustment ($)",
    "AAL Fire Physical Damage - Profit ($, mean over years)"
  ) %in% names(tbl)))
  # backend keys are not shown
  expect_false(any(c("asset_class", "country_code", "land_cover_code", "fire_index", "damage_factor") %in% names(tbl)))
  expect_equal(tbl[["Fire Risk Indicator (RP=2)"]], c(0.1235, 0.1))
  expect_equal(tbl[["Fire Damage Factor (RP=2)"]], c(0.123457, 0.05))
  expect_equal(tbl[["AAL Fire Yield Loss - Revenue Rate (mean over years)"]], c(0, 0.012346))
  expect_equal(tbl[["Average Annual Revenue Adjustment ($)"]], c(0, -12346))
  expect_equal(tbl[["AAL Fire Physical Damage - Profit ($, mean over years)"]], c(7470, 0))
  expect_equal(tbl$cost_factor, c(200000, NA))
  # no flood / heat / drought columns
  expect_false(any(grepl("Flood|Labour|Heat|SPEI|Disruption", names(tbl))))
})

test_that("with Flood and Fire together each event's panel shows only its own hazard", {
  both <- dplyr::bind_rows(prob_flood_rows(), prob_fire_rows())
  aal <- dplyr::bind_rows(prob_aal(with_heat = FALSE)[0, ], prob_aal(with_heat = FALSE)) |>
    dplyr::left_join(prob_fire_aal() |> dplyr::select("asset", dplyr::starts_with("aal_fire"), "avg_annual_fire_revenue_adjustment"), by = "asset")

  flood_tbl <- build_probabilistic_assets_table(both, aal, hazard_type_val = "Flood")
  expect_true("Flood Depth (cm) (RP=5)" %in% names(flood_tbl))
  expect_false(any(grepl("Fire|fire|land_cover|Land", names(flood_tbl))))
  expect_equal(flood_tbl[["AAL Physical Damage - Profit ($)"]], c("$1,000", "$0"))

  fire_tbl <- build_probabilistic_assets_table(both, aal, hazard_type_val = "Fire")
  expect_true("Fire Risk Indicator (RP=2)" %in% names(fire_tbl))
  expect_false(any(grepl("Flood|Disruption", names(fire_tbl))))

  # a heat-only table is not turned into a fire table by NA fire columns bound in from other hazards
  heat_with_na_fire <- dplyr::bind_rows(prob_heat_rows(), prob_fire_rows()[0, ])
  heat_tbl <- build_probabilistic_assets_table(heat_with_na_fire, prob_aal(), hazard_type_val = "Heat")
  expect_true("Excess Heat Days (RP=2)" %in% names(heat_tbl))
  expect_false(any(grepl("Fire", names(heat_tbl))))
})

test_that("backend-only fire columns are hidden from tables but stay in the results", {
  fire <- tibble::tibble(
    asset = c("F1", "F2"), hazard_type = "Fire", fire_status = c("applied: physical damage (profit)", "no cost factor for country (no shock)"),
    asset_class = "building", country_code = "AA", land_cover_code = 1L, cell_lon = 1, cell_lat = 1,
    fire_cell_match = "own cell", fire_cell_distance_km = 0, fire_map_weights = "2030.5:1",
    fire_map_cell = "own cell", land_cover = "Alpha Forest", land_cover_source = "raster", fire_index = 0.2,
    damage_factor = 0.1, cost_factor = c(200000, NA), spatial_included = TRUE, spatial_exposure_status = NA_character_
  )
  shown <- drop_heat_backend_columns(fire)
  expect_false(any(c(
    "asset_class", "country_code", "land_cover_code", "cell_lon", "cell_lat", "fire_cell_match",
    "fire_cell_distance_km", "fire_map_weights", "spatial_included"
  ) %in% names(shown)))
  expect_true(all(c("fire_status", "fire_map_cell", "land_cover", "land_cover_source", "fire_index", "damage_factor", "cost_factor") %in% names(shown)))

  # in a mixed table (e.g. the download) spatial_included stays for the other rows
  mixed <- dplyr::bind_rows(fire, tibble::tibble(asset = "X1", hazard_type = "Flood", spatial_included = TRUE))
  mixed_shown <- drop_heat_backend_columns(mixed)
  expect_true("spatial_included" %in% names(mixed_shown))
  expect_false("fire_map_weights" %in% names(mixed_shown))

  # tables without fire columns are untouched
  flood <- tibble::tibble(asset = "F1", hazard_type = "Flood", spatial_included = TRUE, land_cover_code = 3L)
  expect_identical(drop_heat_backend_columns(flood), flood)
})
