# End-to-end tests of the Global fire engine through compute_risk() and
# compute_risk_probabilistic(), on the synthetic fixture root (see helper-fire-global.R).

make_fire_run_inputs <- function(env = parent.frame(), with_heat = FALSE) {
  fx <- make_fire_test_root(withr::local_tempdir(.local_envir = env))
  if (with_heat) {
    hx <- make_heat_test_root(withr::local_tempdir(.local_envir = env))
    file.copy(file.path(hx$config_dir, "Heat.yml"), fx$config_dir)
    file.copy(hx$maps_dir, fx$indicators_dir, recursive = TRUE)
    for (f in list.files(hx$mappings_dir, full.names = TRUE)) file.copy(f, fx$mappings_dir)
    fx$configs <- load_hazard_configs(fx$config_dir)
  }

  dir.create(file.path(fx$root, "areas"))
  file.copy(get_test_data_dir("areas", "brazil_adm_codes.csv"), file.path(fx$root, "areas", "brazil_adm_codes.csv"))
  input_dir <- file.path(fx$root, "inputs")
  dir.create(input_dir)
  a <- fire_test_assets()
  writexl::write_xlsx(
    data.frame(
      ID = a$company, Name = a$company, `Asset id` = a$asset, Country = a$country,
      Long = a$longitude, Lat = a$latitude, `Asset name` = a$asset, Sector = "1.1",
      `Share of economic activity` = 1, `Asset Category` = a$asset_category,
      check.names = FALSE
    ),
    file.path(input_dir, "assets.xlsx")
  )
  comps <- unique(a$company)
  writexl::write_xlsx(
    data.frame(ID = comps, PD = NA, NPM = 0.07, `D/E` = NA, Volatility = 0.1, Revenue = 1e7, Debt = 3e7, check.names = FALSE),
    file.path(input_dir, "financials.xlsx")
  )
  writexl::write_xlsx(
    data.frame(ID = comps, Name = comps, Sector = "x", Technology = NA, Country = "AA", EAD = 5e6, Term = 5, LGD = 0.4, FI = "Bank"),
    file.path(input_dir, "portfolio.xlsx")
  )
  inv <- suppressMessages(load_hazards_and_inventory(fx$config_dir, fx$indicators_dir, aggregate_factor = 1L))
  list(
    fx = fx,
    assets = suppressMessages(read_assets(input_dir)),
    companies = suppressMessages(read_companies(input_dir)),
    inventory = inv$inventory,
    configs = inv$configs
  )
}

fire_event <- function(inv, id, year, scenario = "ssp585", rp = 10, stat = "median", mode = "deterministic") {
  d <- inv[inv$hazard_type == "Fire", ]
  row <- d[d$scenario_name == scenario & d$return_period == rp & d$statistic == stat, ][1, ]
  tibble::tibble(
    event_id = id, hazard_type = "Fire", hazard_indicator = "fire_index",
    hazard_name = if (mode == "probabilistic") paste0("Fire__AAL__scenario_name=", scenario) else row$hazard_name,
    scenario_name = scenario, return_period = if (mode == "probabilistic") NA_real_ else as.numeric(rp),
    event_year = if (mode == "probabilistic") NA_integer_ else as.integer(year),
    season = NA_character_, statistic = stat,
    spatial_level = "global", spatial_region_codes = NA_character_, spatial_region_labels = NA_character_,
    spatial_scheme = NA_character_, calc_mode = mode
  )
}

run_fire_det <- function(inputs, events, ...) {
  suppressMessages(compute_risk(
    assets = inputs$assets, companies = inputs$companies, events = events,
    hazards = list(dummy = terra::rast(nrows = 1, ncols = 1)),
    hazards_inventory = inputs$inventory,
    precomputed_hazards = data.frame(x = 1), hazard_configs = inputs$configs,
    hazards_dir = inputs$fx$config_dir, cnae_exposure = data.frame(cnae = 1, description = "x"),
    validate_inputs = FALSE, ...
  ))
}

run_fire_prob <- function(inputs, events) {
  suppressMessages(compute_risk_probabilistic(
    assets = inputs$assets, companies = inputs$companies, events = events,
    hazards = list(), hazards_inventory = inputs$inventory, hazard_configs = inputs$configs,
    hazards_dir = inputs$fx$config_dir, precomputed_hazards = data.frame(x = 1)
  ))
}

fire_at <- function(res, asset, scen, yr, col = "revenue") {
  y <- res$assets_yearly
  y[[col]][y$asset == asset & y$scenario == scen & y$year == yr]
}

# map column (1..3) of the fixture asset whose fire cell is used; F4 reads the nearest valid cell (column 3)
fire_test_columns <- c(F1 = 2, F2 = 3, F3 = 3, F4 = 3, F6 = 2, F7 = 1)

test_that("the fire engine is gated on the config type: Brazil's Fire config is not a global fire config", {
  brazil <- load_hazard_configs(get_test_data_dir("hazards", "config"))
  expect_equal(global_fire_hazard_types(brazil), character(0))
  fx <- make_fire_test_root()
  expect_equal(global_fire_hazard_types(fx$configs), "Fire")
})

test_that("compute_risk applies a fire-only event: yield loss for agriculture, profit damage for buildings", {
  inputs <- make_fire_run_inputs()
  res <- run_fire_det(inputs, fire_event(inputs$inventory, "ev1", 2035))
  af <- res$assets_factors
  expect_equal(nrow(af), 7)
  expect_true(all(af$hazard_type == "Fire"))
  expect_true(all(c(
    "fire_index", "land_cover", "land_cover_risk_class", "land_cover_risk_weight", "land_cover_source",
    "damage_factor", "cost_factor", "fire_status", "fire_map_cell", "statistic"
  ) %in% names(af)))
  g <- function(id, col) af[[col]][af$asset == id]

  # fire index (blend of the two bracketing windows) and damage factor = weight x index
  for (id in names(fire_test_columns)) {
    expect_equal(g(id, "fire_index"), expected_fire_index("median", 2035, 10, fire_test_columns[[id]]), tolerance = 1e-6, info = id)
  }
  expect_equal(g("F1", "damage_factor"), 1.0 * g("F1", "fire_index"))
  expect_equal(g("F2", "damage_factor"), 0.5 * g("F2", "fire_index"))
  expect_equal(g("F3", "damage_factor"), 0.25 * g("F3", "fire_index"))
  expect_equal(g("F4", "damage_factor"), 0.5 * g("F4", "fire_index")) # default weight
  expect_equal(g("F4", "land_cover_source"), "default (0.5): no land cover at location")
  expect_match(g("F4", "fire_map_cell"), "^nearest valid cell \\(2[0-9]{2} km\\)$")
  expect_equal(g("F1", "land_cover"), "Alpha Forest")
  expect_equal(g("F1", "cost_factor"), 200000)
  expect_equal(g("F3", "cost_factor"), 100000)
  expect_true(is.na(g("F2", "cost_factor"))) # agriculture: no cost factor
  expect_equal(g("F1", "fire_status"), "applied: physical damage (profit)")
  expect_equal(g("F2", "fire_status"), "applied: yield loss (revenue)")
  expect_equal(g("F5", "fire_status"), "no fire-map value at location (no shock)")
  expect_equal(g("F6", "fire_status"), "not applicable (asset category)")
  expect_equal(g("F7", "fire_status"), "no cost factor for country (no shock)")
  expect_true(is.na(g("F6", "damage_factor")))

  margin <- 0.07
  for (id in c("F1", "F3", "F4")) { # buildings: profit - damage_factor x cost_factor, revenue untouched
    dmg <- g(id, "damage_factor") * g(id, "cost_factor")
    expect_equal(fire_at(res, id, "shock", 2035, "profit"), fire_at(res, id, "baseline", 2035, "profit") - dmg, tolerance = 1e-9, info = id)
    expect_equal(fire_at(res, id, "shock", 2035), fire_at(res, id, "baseline", 2035), info = id)
  }
  # agriculture: revenue x (1 - damage_factor); profit follows the shocked revenue
  expect_equal(fire_at(res, "F2", "shock", 2035), fire_at(res, "F2", "baseline", 2035) * (1 - g("F2", "damage_factor")), tolerance = 1e-9)
  expect_equal(fire_at(res, "F2", "shock", 2035, "profit"), fire_at(res, "F2", "shock", 2035) * margin, tolerance = 1e-9)
  # nothing is applied to: no coordinates (F5), residential (F6), a building without a cost factor (F7)
  for (id in c("F5", "F6", "F7")) {
    expect_equal(fire_at(res, id, "shock", 2035), fire_at(res, id, "baseline", 2035), info = id)
    expect_equal(fire_at(res, id, "shock", 2035, "profit"), fire_at(res, id, "baseline", 2035, "profit"), info = id)
  }
  # a single event-year shock, like every deterministic hazard
  for (id in c("F1", "F2", "F3")) {
    for (yr in c(2034, 2036)) {
      expect_equal(fire_at(res, id, "shock", yr), fire_at(res, id, "baseline", yr), info = id)
      expect_equal(fire_at(res, id, "shock", yr, "profit"), fire_at(res, id, "baseline", yr, "profit"), info = id)
    }
  }
  expect_true(length(res$fire_warnings) > 0)
  expect_true(all(c("company") %in% names(res$companies)))
})

test_that("scenario, return period, statistic and shock year select the map values", {
  inputs <- make_fire_run_inputs()
  idx <- function(ev) run_fire_det(inputs, ev)$assets_factors$fire_index[1:3]
  cols <- c(2, 3, 3)
  one <- function(ssp, rp, stat, yr) {
    vapply(1:3, function(i) expected_fire_index(stat, yr, rp, cols[[i]], ssp), numeric(1))
  }
  expect_equal(idx(fire_event(inputs$inventory, "ev1", 2045, "ssp126", 100, "p90")), one("ssp126", 100, "p90", 2045), tolerance = 1e-6)
  expect_equal(idx(fire_event(inputs$inventory, "ev1", 2028, "ssp585", 2, "mean")), one("ssp585", 2, "mean", 2028), tolerance = 1e-6)
  expect_equal(idx(fire_event(inputs$inventory, "ev1", 2055, "ssp585", 50, "p10")), one("ssp585", 50, "p10", 2055), tolerance = 1e-6)
  # an event without a statistic falls back to the median
  ev <- fire_event(inputs$inventory, "ev1", 2035)
  ev$statistic <- NULL
  expect_equal(idx(ev), one("ssp585", 10, "median", 2035), tolerance = 1e-6)
})

test_that("a regional selection limits the fire shock to the assets inside it", {
  inputs <- make_fire_run_inputs()
  make_adm_test_dir(inputs$fx$root) # AAA lon -2..1, BBB lon 1..2 (lat -2..2), see helper-global-adm.R
  whole <- run_fire_det(inputs, fire_event(inputs$inventory, "ev1", 2035))
  ev <- fire_event(inputs$inventory, "ev1", 2035) |>
    dplyr::mutate(spatial_level = "adm0", spatial_region_codes = "AAA", spatial_region_labels = "Aland", spatial_scheme = "global_adm")
  res <- run_fire_det(inputs, ev, base_dir = inputs$fx$root)
  af <- res$assets_factors
  # F1 (-1.5, 1) and F3 (0.5, -1) are in AAA; F2 (1.5, 1) is in BBB; the others are outside the fixture countries
  expect_setequal(af$asset[af$spatial_included], c("F1", "F3"))
  for (id in c("F1", "F3")) {
    expect_equal(af$damage_factor[af$asset == id], whole$assets_factors$damage_factor[whole$assets_factors$asset == id])
    expect_equal(fire_at(res, id, "shock", 2035, "profit"), fire_at(whole, id, "shock", 2035, "profit"))
  }
  for (id in setdiff(af$asset, c("F1", "F3"))) {
    expect_equal(fire_at(res, id, "shock", 2035), fire_at(res, id, "baseline", 2035), info = id)
    expect_equal(fire_at(res, id, "shock", 2035, "profit"), fire_at(res, id, "baseline", 2035, "profit"), info = id)
  }
  outside <- af[!af$spatial_included, ]
  expect_true(all(is.na(outside$fire_index) & is.na(outside$damage_factor) & is.na(outside$cost_factor)))
  expect_equal(af$spatial_exposure_status[af$asset == "F2"], spatial_status_not_exposed())
  # the status says why nothing was applied, instead of the category rule the asset would otherwise follow
  expect_true(all(outside$fire_status == "outside the selected regions (no shock)"))
  expect_equal(af$fire_status[af$asset == "F1"], "applied: physical damage (profit)")

  # BBB selects the agriculture asset F2 only
  res_b <- run_fire_det(inputs, dplyr::mutate(ev, spatial_region_codes = "BBB", spatial_region_labels = "Bland"), base_dir = inputs$fx$root)
  expect_setequal(res_b$assets_factors$asset[res_b$assets_factors$spatial_included], "F2")
  expect_equal(fire_at(res_b, "F2", "shock", 2035), fire_at(whole, "F2", "shock", 2035))
  expect_equal(fire_at(res_b, "F1", "shock", 2035, "profit"), fire_at(res_b, "F1", "baseline", 2035, "profit"))

  # whole-area events are unchanged by the regional machinery
  plain <- run_fire_det(inputs, fire_event(inputs$inventory, "ev1", 2035))
  expect_equal(plain$assets_yearly, whole$assets_yearly)
  expect_true(all(plain$assets_factors$spatial_included))
})

test_that("a basin level on a fire event is not a regional selection (whole area)", {
  inputs <- make_fire_run_inputs()
  ev <- fire_event(inputs$inventory, "ev1", 2035) |>
    dplyr::mutate(spatial_level = "level4", spatial_scheme = "global_basins", spatial_region_codes = "123")
  res <- run_fire_det(inputs, ev)
  expect_true(all(res$assets_factors$spatial_included))
})

test_that("fire and heat events can be combined in one run", {
  inputs <- make_fire_run_inputs(with_heat = TRUE)
  heat_inv <- inputs$inventory[inputs$inventory$hazard_type == "Heat", ]
  hrow <- heat_inv[heat_inv$scenario_name == "ssp585" & heat_inv$return_period == 10 & heat_inv$statistic == "median", ][1, ]
  hev <- tibble::tibble(
    event_id = "ev2", hazard_type = "Heat", hazard_indicator = hrow$hazard_indicator, hazard_name = hrow$hazard_name,
    scenario_name = "ssp585", return_period = 10, event_year = 2040L, season = NA_character_, statistic = "median",
    spatial_level = "global", spatial_region_codes = NA_character_, spatial_region_labels = NA_character_,
    spatial_scheme = NA_character_, calc_mode = "deterministic"
  )
  res <- run_fire_det(inputs, dplyr::bind_rows(fire_event(inputs$inventory, "ev1", 2035), hev))
  expect_setequal(unique(res$assets_factors$hazard_type), c("Fire", "Heat"))
  fire_rows <- res$assets_factors[res$assets_factors$hazard_type == "Fire", ]
  expect_equal(nrow(fire_rows), 7)
  expect_equal(fire_rows$damage_factor[fire_rows$asset == "F1"], fire_rows$land_cover_risk_weight[fire_rows$asset == "F1"] * fire_rows$fire_index[fire_rows$asset == "F1"])
  # the fire shock in 2035 is unaffected by the heat event in 2040 (different years)
  fire_only <- run_fire_det(inputs, fire_event(inputs$inventory, "ev1", 2035))
  for (id in c("F1", "F2", "F3")) {
    expect_equal(fire_at(res, id, "shock", 2035, "profit"), fire_at(fire_only, id, "shock", 2035, "profit"), info = id)
  }
})

# ---------------------------------------------------------------------------
# Probabilistic
# ---------------------------------------------------------------------------

test_that("probabilistic fire: yearly AAL from the blended maps, flat from RP 2 down to RP 1", {
  inputs <- make_fire_run_inputs()
  res <- run_fire_prob(inputs, fire_event(inputs$inventory, "ev1", NA, mode = "probabilistic"))
  s <- res$aal_channels$summary
  y <- res$aal_channels$fire_yearly
  expect_true(all(c("aal_fire_revenue_rate", "aal_fire_profit", "avg_annual_fire_revenue_adjustment") %in% names(s)))
  years <- sort(unique(y$year))
  expect_gt(length(years), 5)

  rps <- fire_test_rps()
  cost <- c(F1 = 200000, F3 = 100000)
  weight <- c(F1 = 1, F2 = 0.5, F3 = 0.25)
  for (yr in c(years[[1]], 2035, years[[length(years)]])) {
    for (id in c("F1", "F3")) {
      losses <- weight[[id]] * vapply(rps, function(r) expected_fire_index("median", yr, r, fire_test_columns[[id]]), numeric(1)) * cost[[id]]
      got <- y$aal_fire_profit[y$asset == id & y$year == yr]
      expect_equal(got, independent_fire_aal(rps, losses), tolerance = 1e-5, info = paste(id, yr))
      expect_equal(y$aal_fire_revenue_rate[y$asset == id & y$year == yr], 0)
    }
    losses_f2 <- weight[["F2"]] * vapply(rps, function(r) expected_fire_index("median", yr, r, 3), numeric(1))
    expect_equal(y$aal_fire_revenue_rate[y$asset == "F2" & y$year == yr], independent_fire_aal(rps, losses_f2), tolerance = 1e-5)
    expect_equal(y$aal_fire_profit[y$asset == "F2" & y$year == yr], 0)
  }
  # the AAL changes over the horizon (maps are blended to each year's climate)
  expect_gt(length(unique(round(y$aal_fire_profit[y$asset == "F1"], 6))), 3)
  # summary = mean over the years
  expect_equal(s$aal_fire_profit[s$asset == "F1"], mean(y$aal_fire_profit[y$asset == "F1"]))
  expect_equal(s$aal_fire_revenue_rate[s$asset == "F2"], mean(y$aal_fire_revenue_rate[y$asset == "F2"]))
  # nothing for no coordinates, residential, buildings without a cost factor
  for (id in c("F5", "F6", "F7")) {
    expect_equal(c(s$aal_fire_revenue_rate[s$asset == id], s$aal_fire_profit[s$asset == id]), c(0, 0), info = id)
  }
  # F4: default land-cover weight and the nearest valid cell
  l4 <- 0.5 * vapply(rps, function(r) expected_fire_index("median", 2035, r, 3), numeric(1)) * 200000
  expect_equal(y$aal_fire_profit[y$asset == "F4" & y$year == 2035], independent_fire_aal(rps, l4), tolerance = 1e-5)
})

test_that("probabilistic fire: revenue and profit trajectories apply the yearly AAL to every year", {
  inputs <- make_fire_run_inputs()
  res <- run_fire_prob(inputs, fire_event(inputs$inventory, "ev1", NA, mode = "probabilistic"))
  y <- res$aal_channels$fire_yearly
  margin <- 0.07
  for (yr in c(2026, 2035, 2045)) {
    r_f2 <- y$aal_fire_revenue_rate[y$asset == "F2" & y$year == yr]
    expect_equal(fire_at(res, "F2", "shock", yr), fire_at(res, "F2", "baseline", yr) * (1 - r_f2), tolerance = 1e-9, info = as.character(yr))
    for (id in c("F1", "F3", "F4")) {
      p <- y$aal_fire_profit[y$asset == id & y$year == yr]
      expect_equal(fire_at(res, id, "shock", yr, "profit"), fire_at(res, id, "baseline", yr, "profit") - p, tolerance = 1e-6, info = paste(id, yr))
      expect_equal(fire_at(res, id, "shock", yr), fire_at(res, id, "baseline", yr), info = paste(id, yr))
    }
    for (id in c("F5", "F6", "F7")) {
      expect_equal(fire_at(res, id, "shock", yr), fire_at(res, id, "baseline", yr), info = id)
      expect_equal(fire_at(res, id, "shock", yr, "profit"), fire_at(res, id, "baseline", yr, "profit"), info = id)
    }
  }
  # average annual revenue adjustment (agriculture) = mean of -baseline revenue x AAL rate
  s <- res$aal_channels$summary
  expect_lt(s$avg_annual_fire_revenue_adjustment[s$asset == "F2"], 0)
  expect_equal(s$avg_annual_fire_revenue_adjustment[s$asset == "F1"], 0)

  # per-return-period diagnostics for the Asset Analysis table
  fb <- res$assets_factors
  expect_true(all(fb$hazard_type == "Fire"))
  expect_true(all(c("fire_index", "damage_factor", "land_cover", "fire_map_cell", "statistic") %in% names(fb)))
  expect_equal(sort(unique(fb$return_period)), fire_test_rps())
  expect_true(any(grepl("nearest valid cell", fb$fire_map_cell)))
  expect_true(length(res$fire_warnings) > 0)

  # a probabilistic run is rejected with two fire events (one per hazard type)
  two <- dplyr::bind_rows(fire_event(inputs$inventory, "ev1", NA, mode = "probabilistic"), fire_event(inputs$inventory, "ev2", NA, mode = "probabilistic"))
  expect_error(run_fire_prob(inputs, two), "only one Probabilistic")
})

# ---------------------------------------------------------------------------
# AAL trajectories (shared engine)
# ---------------------------------------------------------------------------

test_that("compute_aal_shock_trajectories subtracts the fire channels per year and leaves other runs unchanged", {
  base <- tibble::tibble(
    asset = rep(c("A", "B"), each = 3), company = "C", year = rep(2030:2032, 2),
    revenue = c(1000, 1100, 1200, 2000, 2100, 2200), profit = NA_real_
  )
  companies <- tibble::tibble(company = "C", net_profit_margin = 0.1)
  aal <- tibble::tibble(asset = c("A", "B"), aal_pd_profit = c(5, 0), aal_pd_revenue_rate = 0, aal_bd_revenue_rate = c(0.01, 0))
  fire <- tibble::tibble(
    asset = rep(c("A", "B"), each = 3), year = rep(2030:2032, 2),
    aal_fire_revenue_rate = c(0, 0, 0, 0.02, 0.03, 0.04), aal_fire_profit = c(10, 20, 30, 0, 0, 0)
  )

  without <- compute_aal_shock_trajectories(base, aal, companies)
  with <- compute_aal_shock_trajectories(base, aal, companies, aal_fire_yearly = fire)
  a <- function(d, id, yr, col) d[[col]][d$asset == id & d$year == yr]

  # asset A (building): revenue only loses the business-disruption rate; profit also loses the yearly fire dollars
  expect_equal(a(with, "A", 2031, "revenue"), 1100 * (1 - 0.01))
  expect_equal(a(with, "A", 2031, "profit"), 1100 * 0.99 * 0.1 - 5 - 20)
  expect_equal(a(with, "A", 2030, "profit"), 1000 * 0.99 * 0.1 - 5 - 10)
  # asset B (agriculture): the fire yield-loss rate joins the revenue rates
  expect_equal(a(with, "B", 2032, "revenue"), 2200 * (1 - 0.04))
  expect_equal(a(with, "B", 2032, "profit"), 2200 * 0.96 * 0.1)
  # without a fire channel the result is exactly the earlier behaviour
  expect_equal(a(without, "A", 2031, "profit"), 1100 * 0.99 * 0.1 - 5)
  expect_equal(a(without, "B", 2032, "revenue"), 2200)
  expect_equal(compute_aal_shock_trajectories(base, aal, companies, aal_fire_yearly = NULL), without)
  expect_equal(compute_aal_shock_trajectories(base, aal, companies, aal_fire_yearly = fire[0, ]), without)

  # fire columns in the summary are not mistaken for flood channels
  aal_with_fire <- dplyr::mutate(aal, aal_fire_revenue_rate = 0.5, aal_fire_profit = 999, avg_annual_fire_revenue_adjustment = -1)
  expect_equal(compute_aal_shock_trajectories(base, aal_with_fire, companies, aal_fire_yearly = fire), with)
})
