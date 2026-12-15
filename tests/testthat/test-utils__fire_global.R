# Unit tests of the Global fire engine building blocks (see helper-fire-global.R for the fixture).

test_that("map discovery reads scenario / window / bands and ignores the historical map", {
  fx <- make_fire_test_root()
  s <- scan_global_fire_maps(fx$maps_dir)
  expect_equal(nrow(s$files), 6) # 2 scenarios x 3 windows; the historical file is not listed
  expect_setequal(s$files$ssp, c("ssp126", "ssp585"))
  expect_false(any(grepl("historical", s$files$path)))
  expect_equal(sort(unique(s$files$centre_year)), c(2030.5, 2040.5, 2050.5))
  expect_equal(nrow(s$bands), 24)
  expect_setequal(s$bands$statistic, c("median", "mean", "p10", "p90"))
  expect_equal(sort(unique(s$bands$return_period)), c(2, 5, 10, 25, 50, 100))
  expect_false("n_models" %in% s$bands$band)

  expect_equal(nrow(scan_global_fire_maps(withr::local_tempdir())$files), 0)
  expect_equal(nrow(scan_global_fire_maps(NULL)$files), 0)
})

test_that("the fire inventory has one row per scenario x return period x statistic", {
  fx <- make_fire_test_root()
  inv <- suppressMessages(load_hazards_and_inventory(fx$config_dir, fx$indicators_dir, aggregate_factor = 1L))$inventory
  expect_true(all(inv$hazard_type == "Fire"))
  expect_equal(nrow(inv), 2 * 6 * 4)
  expect_true(all(c("scenario_name", "return_period", "statistic", "hazard_name", "hazard_indicator") %in% names(inv)))
  expect_type(inv$return_period, "integer")
  expect_equal(unique(inv$source), "fire_maps")
  expect_equal(length(unique(inv$hazard_name)), nrow(inv))
  expect_true(is_global_fire_config(fx$configs$Fire))
  expect_equal(global_fire_hazard_types(fx$configs), "Fire")
  expect_equal(global_adm_hazard_types(fx$configs), "Fire")
  expect_equal(is_global_fire_event(tibble::tibble(hazard_type = c("Fire", "Flood")), fx$configs), c(TRUE, FALSE))
})

test_that("the land-cover block of the config is passed through and resolved", {
  fx <- make_fire_test_root()
  s <- global_fire_land_cover_settings(fx$config_dir, fx$configs$Fire)
  expect_true(file.exists(s$raster))
  expect_true(file.exists(s$table))
  expect_equal(s$default_weight, 0.5)
  # defaults when the block is absent
  d <- global_fire_land_cover_settings(fx$config_dir, list())
  expect_match(d$raster, "Global_WorldEcosystem\\.tif$")
  expect_match(d$table, "Global_Land Cover_Risk Categories\\.xlsx$")
  expect_equal(d$default_weight, 0.5)
})

test_that("the land-cover risk table is validated", {
  fx <- make_fire_test_root()
  tab <- load_fire_land_cover_table(file.path(fx$land_cover_dir, "Fire_Land Cover_Risk Categories.xlsx"))
  expect_equal(tab$land_cover_code, 1:4)
  expect_equal(tab$land_cover, c("Alpha Forest", "Beta Cropland", "Gamma Shrub", "Delta Town"))
  expect_equal(tab$land_cover_risk_weight, c(1, 0.5, 0.25, NA))
  expect_equal(tab$land_cover_risk_class[[1]], "Extreme")

  bad <- function(modify) {
    d <- fire_test_risk_table()
    d <- modify(d)
    p <- tempfile(fileext = ".xlsx")
    writexl::write_xlsx(d, p)
    p
  }
  expect_error(load_fire_land_cover_table(bad(function(d) { d$ecosystem_code[[2]] <- 1; d })), "duplicate ecosystem_code")
  expect_error(load_fire_land_cover_table(bad(function(d) { d$land_cover_risk_weight[[1]] <- 1.5; d })), "between 0 and 1")
  expect_error(load_fire_land_cover_table(bad(function(d) { d$ecosystem <- NULL; d })), "missing column")
  expect_error(load_fire_land_cover_table(file.path(tempdir(), "nope.xlsx")), "not found")
})

test_that("land cover is read at the asset point; missing cases get the flagged default weight", {
  fx <- make_fire_test_root()
  s <- global_fire_land_cover_settings(fx$config_dir, fx$configs$Fire)
  tab <- load_fire_land_cover_table(s$table)
  a <- fire_test_assets()
  lc <- extract_fire_land_cover(a, s$raster, tab, s$default_weight)

  expect_equal(lc$asset, a$asset)
  expect_equal(lc$land_cover_code, c(1L, 2L, 3L, NA, NA, 1L, NA))
  expect_equal(lc$land_cover[1:3], c("Alpha Forest", "Beta Cropland", "Gamma Shrub"))
  expect_equal(lc$land_cover_risk_class[1:3], c("Extreme", "Moderate", "Low"))
  expect_equal(lc$land_cover_risk_weight, c(1, 0.5, 0.25, 0.5, 0.5, 1, 0.5))
  expect_equal(lc$land_cover_source[c(1, 2, 3, 6)], rep("raster", 4))
  expect_equal(lc$land_cover_source[[4]], "default (0.5): no land cover at location") # sea
  expect_equal(lc$land_cover_source[[5]], "default (0.5): no coordinates")
  expect_equal(lc$land_cover_source[[7]], "default (0.5): land cover code not in risk table") # code 99
  expect_true(is.na(lc$land_cover[[7]]))

  # a code whose weight is missing in the table is also defaulted (and says so)
  edge <- tibble::tibble(asset = "E", longitude = 3.9, latitude = 3.9) # no land cover there
  tab2 <- tab
  tab2$land_cover_risk_weight[tab2$land_cover_code == 1] <- NA
  one <- extract_fire_land_cover(tibble::tibble(asset = "E1", longitude = -1.5, latitude = 1), s$raster, tab2, 0.4)
  expect_equal(one$land_cover_risk_weight, 0.4)
  expect_equal(one$land_cover_source, "default (0.4): no risk weight for land cover code")
  # out-of-range coordinates are treated as missing
  far <- extract_fire_land_cover(tibble::tibble(asset = "Z", longitude = 500, latitude = 95), s$raster, tab, 0.5)
  expect_equal(far$land_cover_source, "default (0.5): no coordinates")
})

test_that("fire-map cells: own cell, nearest valid cell with its distance, no coordinates", {
  fx <- make_fire_test_root()
  ref <- file.path(fx$maps_dir, "fwijoint_rl_ssp585_2021-2040.tif")
  a <- fire_test_assets()
  cells <- resolve_fire_cells(a, ref)

  expect_equal(cells$asset, a$asset)
  expect_equal(cells$fire_cell_match, c("own cell", "own cell", "own cell", "nearest valid cell", "no coordinates", "own cell", "own cell"))
  expect_equal(cells$fire_cell_distance_km[c(1, 2, 3, 6, 7)], rep(0, 5))
  expect_equal(cells$cell_lon[[1]], -1.5) # own cell: the asset's own coordinates
  # F4 at (3, 1) is in an empty cell: the nearest valid cell centre is (1, 1)
  expect_equal(c(cells$cell_lon[[4]], cells$cell_lat[[4]]), c(1, 1))
  expect_equal(cells$fire_cell_distance_km[[4]], haversine_km(3, 1, 1, 1))
  expect_gt(cells$fire_cell_distance_km[[4]], 200)
  expect_true(is.na(cells$cell_lon[[5]]) && is.na(cells$fire_cell_distance_km[[5]]))

  # an asset in the middle of the sea far from everything still resolves, with its distance
  far <- resolve_fire_cells(tibble::tibble(asset = "S", longitude = 3.9, latitude = -3.9), ref)
  expect_equal(far$fire_cell_match, "nearest valid cell")
  expect_equal(c(far$cell_lon, far$cell_lat), c(1, -3))

  expect_equal(resolve_fire_cells(a[0, ], ref)$asset, character(0))
})

test_that("the fire index is read from the cell and blended between window centres", {
  fx <- make_fire_test_root()
  a <- fire_test_assets()
  cells <- resolve_fire_cells(a, file.path(fx$maps_dir, "fwijoint_rl_ssp585_2021-2040.tif"))

  long <- extract_global_fire_index(cells, fx$maps_dir, ssp = "ssp585", statistic = "median", return_periods = 10)
  expect_equal(sort(unique(long$centre_year)), c(2030.5, 2040.5, 2050.5))
  expect_equal(unique(long$return_period), 10)
  f1 <- long[long$asset == "F1", ]
  # the fixture maps are stored as 32-bit floats
  expect_equal(f1$fire_index[order(f1$centre_year)], vapply(1:3, function(w) fire_test_value("median", w, 10, 2), numeric(1)), tolerance = 1e-6)
  expect_true(all(is.na(long$fire_index[long$asset == "F5"])))
  # the historical sentinel (0.9) is never read
  expect_true(all(long$fire_index[!is.na(long$fire_index)] < 0.5))

  # blending: 2035 = 0.55 x 2021-2040 + 0.45 x 2031-2050; 2025 = first map; 2060 = last map
  for (yr in c(2025, 2030, 2035, 2039, 2040, 2045, 2050, 2060)) {
    b <- blend_global_fire_index(long, yr)
    for (id in c("F1", "F2", "F3", "F6", "F7")) {
      col <- if (id %in% c("F1", "F6")) 2 else if (id %in% c("F2", "F3")) 3 else 1
      expect_equal(b$fire_index[b$asset == id], expected_fire_index("median", yr, 10, col), tolerance = 1e-6, info = paste(id, yr))
    }
    # F4 reads the nearest valid cell (column 3, i.e. cell centre (1, 1)); F5 has no value
    expect_equal(b$fire_index[b$asset == "F4"], expected_fire_index("median", yr, 10, 3), tolerance = 1e-6, info = as.character(yr))
    expect_true(is.na(b$fire_index[b$asset == "F5"]))
  }
  expect_equal(
    blend_global_fire_index(long, 2035)$fire_index[blend_global_fire_index(long, 2035)$asset == "F1"],
    0.55 * fire_test_value("median", 1, 10, 2) + 0.45 * fire_test_value("median", 2, 10, 2),
    tolerance = 1e-6
  )

  # other scenario / statistic / return periods
  l2 <- extract_global_fire_index(cells, fx$maps_dir, ssp = "ssp126", statistic = "p90")
  expect_equal(sort(unique(l2$return_period)), c(2, 5, 10, 25, 50, 100))
  v <- l2[l2$asset == "F2" & l2$centre_year == 2040.5 & l2$return_period == 100, "fire_index"][[1]]
  expect_equal(v, fire_test_value("p90", 2, 100, 3, "ssp126"), tolerance = 1e-6)

  expect_error(extract_global_fire_index(cells, fx$maps_dir, ssp = "ssp999"), "no fire maps found")
  expect_error(extract_global_fire_index(cells, fx$maps_dir, ssp = "ssp585", statistic = "max"), "statistic must be one of")
  expect_error(extract_global_fire_index(cells, fx$maps_dir, ssp = "ssp585", return_periods = 7), "no bands")
})

test_that("asset attributes: class, land cover weight and the buildings' cost factor", {
  fx <- make_fire_test_root()
  attrs <- build_global_fire_asset_attributes(fire_test_assets(), fx$config_dir, fx$configs$Fire)

  expect_equal(attrs$asset_class, c("building", "agriculture", "building", "building", "agriculture", "other", "building"))
  expect_equal(attrs$cost_factor, c(200000, NA, 100000, 200000, NA, NA, NA)) # AA industrial / commercial; none for ag, other, ZZ
  expect_equal(attrs$land_cover_risk_weight, c(1, 0.5, 0.25, 0.5, 0.5, 1, 0.5))
  expect_equal(fire_asset_class(c("Agriculture", " commercial building ", "RESIDENTIAL building", NA)),
               c("agriculture", "building", "other", "other"))

  # category / country matching is case-insensitive and trimmed, and the UK alias works
  a <- fire_test_assets()[1, ]
  a$country <- " aa "
  a$asset_category <- "Industrial Building"
  expect_equal(build_global_fire_asset_attributes(a, fx$config_dir, fx$configs$Fire)$cost_factor, 200000)
})

test_that("fallback warnings name the assets and the reason", {
  fx <- make_fire_test_root()
  a <- fire_test_assets()
  attrs <- build_global_fire_asset_attributes(a, fx$config_dir, fx$configs$Fire)
  cells <- resolve_fire_cells(a, file.path(fx$maps_dir, "fwijoint_rl_ssp585_2021-2040.tif"))
  msgs <- global_fire_attribute_warnings(attrs, cells, stats::setNames(a$asset_category, a$asset))

  expect_true(any(grepl("no fire shock for asset\\(s\\) F6 \\(residential building\\)", msgs)))
  dflt <- grep("Default land cover risk weight", msgs, value = TRUE)
  expect_match(dflt, "F4 \\(no land cover at location\\)")
  expect_match(dflt, "F5 \\(no coordinates\\)")
  expect_match(dflt, "F7 \\(land cover code not in risk table\\)")
  expect_true(any(grepl("No cost factor for country code\\(s\\) ZZ \\(asset\\(s\\) F7\\)", msgs)))
  expect_true(any(grepl("nearest cell with a value", msgs) & grepl("F4 \\(2[0-9]{2} km\\)", msgs)))
  expect_true(any(grepl("No coordinates for asset\\(s\\) F5", msgs)))

  # a portfolio without any gap produces no warning
  ok <- a[c(1, 2, 3), ]
  attrs_ok <- build_global_fire_asset_attributes(ok, fx$config_dir, fx$configs$Fire)
  cells_ok <- resolve_fire_cells(ok, file.path(fx$maps_dir, "fwijoint_rl_ssp585_2021-2040.tif"))
  expect_length(global_fire_attribute_warnings(attrs_ok, cells_ok, stats::setNames(ok$asset_category, ok$asset)), 0)
})

test_that("losses per return period: damage factor = weight x index; revenue rate vs profit dollars", {
  fx <- make_fire_test_root()
  a <- fire_test_assets()
  attrs <- build_global_fire_asset_attributes(a, fx$config_dir, fx$configs$Fire)
  by_rp <- tibble::tibble(
    asset = rep(a$asset, each = 2), return_period = rep(c(2, 10), 7),
    fire_index = c(0.1, 0.2, 0.1, 0.2, 0.1, 0.2, 0.1, 0.2, NA, NA, 0.1, 0.2, 0.1, 0.2)
  )
  l <- fire_losses_by_rp(by_rp, attrs)
  g <- function(id, rp, col) l[[col]][l$asset == id & l$return_period == rp]

  expect_equal(g("F1", 10, "damage_factor"), 1.0 * 0.2) # weight 1.0
  expect_equal(g("F1", 10, "profit_loss"), 0.2 * 200000) # building: dollars
  expect_equal(g("F1", 10, "revenue_loss_rate"), 0)
  expect_equal(g("F2", 10, "revenue_loss_rate"), 0.5 * 0.2) # agriculture: a rate
  expect_equal(g("F2", 10, "profit_loss"), 0)
  expect_equal(g("F3", 2, "profit_loss"), 0.25 * 0.1 * 100000)
  expect_equal(g("F5", 2, "damage_factor"), 0) # no fire value -> no loss
  expect_equal(g("F5", 2, "revenue_loss_rate"), 0)
  expect_true(is.na(g("F6", 2, "damage_factor"))) # not applicable
  expect_equal(c(g("F6", 2, "revenue_loss_rate"), g("F6", 2, "profit_loss")), c(0, 0))
  expect_equal(g("F7", 10, "profit_loss"), 0) # no cost factor -> no dollar loss
  expect_gt(g("F7", 10, "damage_factor"), 0) # ... but the damage factor itself is still reported
})

test_that("the AAL curve is flat from the smallest return period down to RP 1", {
  # flat extension: loss at RP 1 equals loss at RP 2; trapezoid in AEP; flat above the largest RP
  rp <- c(2, 5, 10, 25, 50, 100)
  loss <- c(0.02, 0.03, 0.05, 0.08, 0.1, 0.12)
  aep <- 1 / c(1, rp)
  l <- c(loss[[1]], loss)
  expected <- sum((l[-length(l)] + l[-1]) / 2 * (aep[-length(aep)] - aep[-1])) + l[[length(l)]] * aep[[length(aep)]]
  expect_equal(fire_aal_flat(rp, loss), expected)
  # order of the inputs does not matter
  o <- c(3, 1, 6, 2, 5, 4)
  expect_equal(fire_aal_flat(rp[o], loss[o]), expected)
  # a constant loss curve gives that loss
  expect_equal(fire_aal_flat(rp, rep(0.04, 6)), 0.04)
  expect_equal(fire_aal_flat(rp, rep(0, 6)), 0)
  # compared with the flood boundary (zero loss at RP 1) the flat extension is larger
  expect_gt(fire_aal_flat(rp, loss), calculate_aal(rp, loss))
})
