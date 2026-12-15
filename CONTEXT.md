# Climate Risk Tool - AI Agent Context

## Project Overview

R package built with {golem} framework for Shiny apps. Performs climate risk analysis on assets and companies using geospatial hazard data.

## Core Architecture

### Data Pipeline

The tool processes climate risk through a multi-step pipeline orchestrated by `compute_risk()`:

**PHASE 0: Input Preparation**
1. **State Assignment**: Assign states to assets without state data (via coordinates or municipality)
2. **Input Validation**: Validate data coherence (if `validate_inputs=TRUE` and `base_dir` provided)
3. **Asset Filtering**: Filter assets to only include those with matching companies

**PHASE 1: Geospatial Processing**
4. **Geospatial Extraction**: Assign hazard values to assets using priority cascade (coordinates → municipality → state)
5. **Hazard-Damage Mapping**: Join damage cost factors based on hazard intensity and asset characteristics

**PHASE 2: Financial Modeling**
6. **Baseline Trajectories**: Compute revenue and profit projections without climate shocks
7. **Shock Application**: Apply acute climate event shocks to revenue and profits
8. **Scenario Building**: Combine baseline and shock trajectories
9. **Discounting**: Apply present value discounting to future cash flows

**PHASE 3: Risk Aggregation**
10. **Company Aggregation**: Roll up asset-level to company-level metrics
11. **Risk Metrics**: Compute NPV, PD (Merton), Expected Loss
12. **Result Formatting**: Pivot to wide format for reporting

### Hazard Assignment Priority Cascade

Assets are assigned hazard values using this priority:
1. **Coordinates** (lat/lon) → Spatial extraction from raster files
2. **Municipality** (ADM2) → Precomputed lookup from `precomputed_adm_indicators.csv`
3. **Province** (ADM1) → Precomputed lookup from `precomputed_adm_indicators.csv`
4. **None** → Error with informative message

This is handled automatically by `extract_hazard_statistics()`.

### Hazard Configuration System

The tool uses a **unified hazard configuration architecture** that supports both single-indicator and multi-indicator hazards transparently.

#### Hazard Types

**Single-Indicator Hazards** (1 data source per hazard):
- **Flood**: Flood depth (cm)
- **Compound**: Compound climate index
- **Drought**: Drought index (seasonal)

**Multi-Indicator Hazards** (multiple data sources combined):
- **Fire**: Combines 3 indicators:
  - `land_cover`: Static land cover classification (TIF or NetCDF, depending on the dataset)
  - `FWI`: Fire Weather Index max value (NetCDF)
  - `days_danger_total`: Days with significant fire weather (NetCDF)

#### Configuration Registry

Defined via `{base_dir}/hazards/config/<HazardName>.yml` files and loaded by `load_hazard_configs()` in `R/utils__hazard_config_io.R`.

Each hazard config YAML declares:
- optional `primary_indicator` (indicator used for hazard-specific logic)
- optional `index_indicator` (indicator used to populate UI indexing/filter dropdowns)
- `indicators` (file, variable, index, fixed, agg, categorical)
- `mappings` (file + join contracts using `on_indicator_index`/`on_indicator_intensity` + optional `variables` to select mapping columns)
- `shocks` (equations for revenue/profit, optional `when` filters, optional `constants`)

Shock equations are evaluated by `evaluate_hazard_shock()` during acute shock application.

Hazard name is derived from the YAML filename (e.g., `Flood.yml` → `Flood`).

Overrides:
- Optional central overrides file at `{base_dir}/hazards/config/config_overrides.yml`
- Structure: top-level keys are hazard names (e.g., `Flood`, `Fire`)
- Deep-merged into each hazard config, so only specified keys are replaced
- Resetting (wiping the file to empty) or removing it restores defaults

**R/CLI usage (without the app):** When calling `load_hazards_and_inventory(hazards_dir, hazard_indicators_dir)` without `hazards_override_path`, the override path defaults to `{hazards_dir}/config_overrides.yml`. If that file exists, it is applied automatically; if it is missing, it is ignored (no overrides). The "input folder" in the app is only for asset/company Excel files; the override file always lives under `{base_dir}/hazards/config/` (i.e. `hazards_dir`). For programmatic runs, pass `hazards_dir` (typically `file.path(base_dir, "hazards", "config")`); any `config_overrides.yml` there is used automatically.

Settings UI:
- Settings open from a header **gear button** in a modal (no dedicated main tab)
- Editable fields: indicator `agg`/`categorical`/`fixed`
- Saving writes `{base_dir}/hazards/config/config_overrides.yml` and triggers hazard reload
- Reset wipes the override file (writes empty) to restore defaults

Helper functions (config-driven):
- `is_multi_indicator_hazard(hazard_configs, hazard_type)` → TRUE/FALSE
- `get_primary_indicator(hazard_configs, hazard_type)` → indicator key
- `get_index_indicator(hazard_configs, hazard_type)` → indicator key
- `get_required_indicators(hazard_configs, hazard_type)` → vector of indicators

### Refactor Notes (File Splits)

- **Input validation**: `validate_input_coherence()` remains in `R/utils__validate_inputs.R`; helper validators moved to `R/utils__validate_geography.R`, `R/utils__validate_config_and_events.R`, and `R/utils__validate_companies_cnae.R`.
- **Input reading**: asset/company readers remain in `R/utils__read_inputs.R`; hazard/mapping readers moved to `R/utils__read_hazards_and_mapping.R`.
- **Hazard extraction**: `extract_hazard_statistics()` in `R/geospatial__extract_hazard_statistics.R`, with extraction implementations split to `R/geospatial__extract_spatial_statistics.R` and `R/geospatial__extract_precomputed_statistics.R`.
- **Hazard config IO**: config loading/normalization now in `R/utils__hazard_config_io.R`; query helpers stay in `R/utils__hazard_config.R`.
- **Settings module**: server helpers extracted to `R/mod_settings_helpers.R`.
- **Hazards events module**: helper logic extracted to `R/mod_hazards_events_helpers.R`.
- **NetCDF dimension helpers**: shared dimension normalization in `R/utils__nc_index_utils.R`.

#### UI Inventory Filtering

The UI only shows:
- **Hazard Type** (e.g., "Fire", "Flood")
- **GWL** (e.g., "present", "1.5", "2")
- **Return Period** (e.g., 10, 50, 100 years)

The `hazard_indicator` dimension is **completely hidden** from users.

Implementation:
1. `load_hazards_and_inventory()` loads full inventory (all indicators)
2. `filter_inventory_for_ui()` filters to only index indicators
3. UI dropdowns populated from filtered inventory
4. Multi-indicator complexity handled internally

#### NetCDF hazard loading/extraction notes (performance-critical)

- **Pre-aggregated NetCDFs**: when `aggregate_factor > 1`, the loader prefers files named `__agg{aggregate_factor}.nc` (and can fall back to aggregated-only hazards when the non-aggregated original is absent; common in `tests/tests_data`).
- **Label normalization**: some NetCDFs store categorical dimensions as indices (e.g., `GWL = 1..4`, `season = 1..4`). These are mapped to canonical labels used across the pipeline (`GWL`: `present, 1.5, 2, 3`; `season`: `Summer, Autumn, Winter, Spring`) so that `hazard_name` strings remain stable.
- **Spatial extraction performance**: coordinate-based extraction uses vectorized `terra::extract()` over all asset geometries per hazard layer (instead of per-asset crop/mask loops), which is the main lever for matching GeoTIFF-era performance.

#### Event Expansion

When users select a multi-indicator hazard (e.g., Fire), the system automatically expands it:

**User Selection:**
```
Event: Fire, GWL=2.0, RP=10, year=2030
```

**Internal Expansion (by `expand_multi_indicator_events()`):**
```
Event 1: Fire/land_cover,  present,   RP=0,  year=2030
Event 2: Fire/fwi,         2.0,       RP=10, year=2030
Event 3: Fire/days_danger_total, 2.0, RP=10, year=2030
```

All three events:
- Share same `event_id` and `event_year`
- Each has correct `hazard_name` from inventory
- Static indicators (land_cover) use their own scenario/RP
- Dynamic indicators (FWI, days_danger_total) use user-selected scenario/RP

This expansion happens in `compute_risk()` before hazard extraction.

#### Adding New Hazard Types

To add a new hazard type:

1. **Add config YAML** `{base_dir}/hazards/config/<HazardName>.yml` with indicator + mapping declarations
2. **Place mapping tables** in `{base_dir}/hazards/mappings/`
3. **Add indicator data** under `{base_dir}/hazards/indicators/`
   - NetCDF files at the root
   - TIFs inside indicator-named subfolders
   - Add `metadata.csv` in each TIF indicator folder
4. **Add hazard-specific economics** in `R/shock__apply_acute_*.R` if needed

## Data Requirements

### Directory Structure

```
{base_dir}/
├── hazards/
│   ├── indicators/
│   │   ├── hi.nc
│   │   ├── spi3.nc
│   │   ├── flood_depth/
│   │   │   ├── metadata.csv
│   │   │   ├── global_pc_h10glob.tif
│   │   │   └── ...
│   │   └── land_cover/
│   │       ├── metadata.csv
│   │       └── 2024_brazil_land_cover.tif
│   ├── config/
│   │   ├── Flood.yml
│   │   ├── Heat.yml
│   │   └── Fire.yml
│   └── mappings/
│       ├── damage_and_cost_factors.csv
│       ├── exposure_factors.csv
│       ├── ignition_factors.csv
│       └── land_cover_legend.csv
│   └── precomputed_adm_indicators.csv
└── areas/
    ├── state/
    └── municipality/

{input_folder}/  (user-selected folder)
├── asset_information.xlsx (or asset_information.csv)
└── company_information.xlsx (or company_information.csv)
```

### Required Input Files

#### 1. `asset_information.xlsx` or `asset_information.csv`
Location: User-selected input folder
Format: Excel (.xlsx) or CSV (.csv) - only one format should be present
Columns: asset_id, company_id, asset_category, size_in_m2, location info (lat/lon OR municipality OR state)
Notes: 
- CSV files automatically detect separator (comma or semicolon) by analyzing the first line.
- If both Excel and CSV formats exist, an error is raised requiring only one format.

#### 2. `company_information.xlsx` or `company_information.csv`
Location: User-selected input folder (same folder as asset_information file)
Format: Excel (.xlsx) or CSV (.csv) - only one format should be present
Columns: company_id, company_name, equity, debt, other financial data
Notes:
- CSV files automatically detect separator (comma or semicolon) by analyzing the first line.
- If both Excel and CSV formats exist, an error is raised requiring only one format.

#### 3. Hazard configuration + mapping tables
Location:
- `{base_dir}/hazards/config/` for hazard config YAML files
- `{base_dir}/hazards/mappings/` for mapping tables
Files:
- `<HazardName>.yml` (indicator definitions + mapping joins)
- Mapping tables referenced in the YAML (CSV/XLSX)

#### 4. `precomputed_adm_indicators.csv`
Location: `{base_dir}/hazards/precomputed_adm_indicators.csv`
Columns: region, adm_level (ADM1/ADM2), gwl, return_period, indicator_file, indicator_variable,
ensemble, season, scenario_name, min, max, mean, median, p2_5, p5, p10, p90, p95, p97_5

Pre-aggregated hazard statistics for administrative regions. Eliminates need for GeoJSON boundary files.

- Incremental refresh logic: `data-raw/precompute_hazards.py` drops any existing rows sharing the same (`region`, `adm_level`, `hazard_type`, `hazard_indicator`, `scenario_name`, `return_period`, `ensemble`, `season`) keys before appending newly computed results. This guarantees a clean overwrite when hazards are reprocessed.
- Metadata alignment: `load_hazards_metadata(metadata_path)` (Python helper in `data-raw/precompute_hazards.py`) loads indicator-level `metadata.csv` files and enforces that GeoTIFF-derived scenario names and indicators use the curated metadata instead of filename heuristics.
- Spatial index optimization: For each spatial chunk, uses `adm_gdf.sindex.intersection(chunk_bbox)` to find only overlapping regions (typically 5-10) instead of joining against all 5570 regions. Accumulates point→region mappings across chunks, then aggregates once at the end. This reduces spatial join overhead by ~1000x for large region datasets.
- Coordinate cache helper: `build_coordinate_region_lookup(lats, lons, adm_gdf)` (Python helper in `data-raw/precompute_hazards.py`) constructs a reusable `lon`/`lat` → `region` lookup before iterating dimension chunks; it returns a DataFrame with columns (`lon`, `lat`, `region`) when the grid has ≤5M points and otherwise falls back to chunk-level spatial joins. This keeps spatial joins constant cost across every hazard dimension slice while staying memory-bounded.

#### 5. `metadata.csv`
Location: `{base_dir}/hazards/indicators/<indicator_folder>/metadata.csv`
Columns: hazard_file, hazard_type, hazard_indicator, scenario_name, return_period

Maps GeoTIFF indicators to metadata for UI display and filtering.

### Hazard Data Files

The tool supports NetCDF + GeoTIFF indicator sources:

#### GeoTIFF Files (.tif)
Location: `{base_dir}/hazards/indicators/<indicator_folder>/`

Naming convention: `global_{scenario_code}_h{return_period}glob.tif`

Examples:
- `global_pc_h10glob.tif` - Current climate, 10-year return period
- `global_rcp85_h100glob.tif` - RCP8.5, 100-year return period

**Metadata:** Defined in `{base_dir}/hazards/indicators/<indicator_folder>/metadata.csv`

**Extraction:** Polygon-based (crop/mask with aggregation function)

#### NetCDF Files (.nc)
Location: `{base_dir}/hazards/indicators/`

Examples:
- `hi.nc`
- `spi3.nc`

**Metadata:** Extracted from NC dimensions and hazard config YAML
- `GWL` (Global Warming Level): From NC dimensions (e.g., "present", "1.5", "2", "3")
- `return_period`: From NC dimensions (e.g., 5, 10, 25, 50, 100)
- `ensemble`: Fixed to `mean` unless overridden in the hazard config YAML

**Georeferencing:** NC files store lat/lon as cell centers. Loader calculates resolution and extends extent by half-pixel to create proper raster edges.

**Extraction:** Polygon-based (crop/mask with aggregation function)

## Key Functions

### Main Orchestrator

**`compute_risk(assets, companies, events, hazards, hazards_inventory, precomputed_hazards, hazard_configs, hazards_dir, growth_rate, discount_rate)`**
- Returns: `list(assets, companies, assets_yearly, companies_yearly)`
- Orchestrates entire pipeline from raw inputs to final risk metrics
- Filters assets to only those with matching companies
- Validates hazard events have unique `event_id` values before processing
- Uses priority cascade for hazard assignment
- Uses company-specific net profit margins from the companies data frame

### Input Data Validation

**`validate_input_coherence(assets_df, companies_df, hazards_dir, hazard_configs, precomputed_hazards_df, adm1_names, adm2_names)`**
- Performs comprehensive validation checks on all input data for coherence and consistency
- Called automatically by `compute_risk()` if `base_dir` and `validate_inputs=TRUE` are provided
- Can be called manually before running analysis to catch data issues early
- Stops execution if validation errors are found; returns list with `errors` and `warnings` vectors

**Validation Checks:**

1. **State Names in Assets**: All asset state names must match ADM1 boundary names
2. **Municipality Names in Assets**: All asset municipality names must match ADM2 boundary names
3. **State Names in Precomputed Hazards**: All state-level (ADM1) regions must match ADM1 boundary names
4. **Municipality Names in Precomputed Hazards**: All municipality-level (ADM2) regions must match ADM2 boundary names
5. **Share of Economic Activity**: For each company, asset shares must sum to 1.0 (±0.01 tolerance)

**ASCII Normalization**: All state and municipality names are normalized using `stringi::stri_trans_general("Latin-ASCII")` to remove accents (e.g., "Espírito Santo" → "Espirito Santo"). This ensures consistent matching between data sources.

**Helper Functions**:
- `load_adm1_state_names(base_dir)` → Character vector of normalized ADM1 state names
- `load_adm2_municipality_names(base_dir)` → Character vector of normalized ADM2 municipality names

**Implementation**: `R/utils__validate_inputs.R` (orchestrator), helpers in `R/utils__validate_geography.R`, `R/utils__validate_config_and_events.R`, `R/utils__validate_companies_cnae.R`
**Tests**: `tests/testthat/test-utils__validate_inputs.R`, `tests/testthat/test-utils__validate_required_input_columns.R`

### Data Loading

**`read_assets(folder_path)`** → data.frame
- Reads from `{folder_path}/asset_information.xlsx` or `{folder_path}/asset_information.csv` (only one format should exist)
- For CSV files, automatically detects separator (comma or semicolon) by analyzing the first line
- Raises error if both Excel and CSV formats exist in the folder
- ASCII-normalizes state and municipality names
- **Does NOT assign states to assets** - this is now done in `compute_risk()` or can be called separately
- Accepts either a folder containing asset_information file directly, or a base_dir with user_input subdirectory
- Optional column `cost_factor` overrides mapping cost factors when provided (non-NA)

**`assign_state_to_assets(assets_df, base_dir)`** → data.frame
- Assigns states to assets without state data using spatial matching
- Strategy 1: Uses coordinates (lat/lon) for spatial join with ADM1 boundaries
- Strategy 2: Uses municipality name to look up state
- Called automatically by `compute_risk()` if `base_dir` is provided
- Can be called manually: `assets <- assign_state_to_assets(assets, base_dir)`

**`read_companies(file_path)`** → data.frame
- Reads company data from specified Excel (.xlsx) or CSV (.csv) file path or folder path
- If given a folder path, looks for company_information.xlsx or company_information.csv in that folder (only one format should exist)
- For CSV files, automatically detects separator (comma or semicolon) by analyzing the first line
- Raises error if both Excel and CSV formats exist in the folder
- If given a file path, reads that file directly (format determined by file extension)

**`read_precomputed_hazards(base_dir)`** → data.frame
- Reads from `{base_dir}/hazards/precomputed_adm_indicators.csv`
- Builds `indicator_key`/`hazard_name` using config index dims (gwl vs scenario_name)


### Hazard Loading Workflow

**1. `load_hazards_and_inventory(hazards_dir, hazard_indicators_dir, aggregate_factor = 1L)`** → list(hazards, inventory, configs)
- Reads hazard configs from `{base_dir}/hazards/config/*.yml`
- Loads NetCDF indicators from `{base_dir}/hazards/indicators/`
- Loads GeoTIFF indicators from `{base_dir}/hazards/indicators/<indicator_folder>/`
- Returns: `list(hazards = ..., inventory = tibble(...), configs = list(...))`
- Inventory includes `scenario_name`, `return_period`, `agg`, `categorical`, `source`

**Application Usage:**
```r
# In mod_control_server:
hazard_data <- load_hazards_and_inventory(
  hazards_dir = file.path(base_dir, "hazards", "config"),
  hazard_indicators_dir = file.path(base_dir, "hazards", "indicators"),
  aggregate_factor = 1L
)
# Access hazards (for compute pipeline):
hazards <- hazard_data$hazards
# Access inventory (for UI dropdowns):
inventory <- hazard_data$inventory
# Access configs (for primary indicators):
configs <- hazard_data$configs
```

**Naming Convention:**
- NC: `{hazard_type}__{indicator}__scenario_name={scenario_name}__RP={rp}__ensemble=mean` (e.g., `Drought__CDD__GWL=present__RP=10__ensemble=mean`)
- With season: `{hazard_type}__{indicator}__scenario_name={scenario_name}__RP={rp}__season={season}__ensemble=mean` (e.g., `Drought__SPI3__GWL=1.5__RP=10__season=Summer__ensemble=mean`)

### Geospatial Processing

**`create_asset_geometries(assets_df, default_buffer_size_m, output_crs)`** → sf object
- Creates point geometries with buffers for assets WITH coordinates only
- Uses `size_in_m2` for buffer sizing
- Raises error if coordinates missing

**`extract_hazard_statistics(assets_df, hazards, hazards_inventory, precomputed_hazards, aggregation_method)`** → long format data.frame
- **Main orchestrator** that dispatches to specialized extraction functions:
  - **Coordinate-based assets** → `extract_spatial_statistics()` for spatial extraction (NetCDF)
  - **Administrative-based assets** → `extract_precomputed_statistics()` for lookup (matches hazards by `indicator_key`)
- **Priority cascade** for asset location:
  1. Coordinates → spatial extraction (polygon-based for NetCDF)
  2. No coordinates + municipality → precomputed ADM2 lookup
  3. No coordinates + state → precomputed ADM1 lookup
  4. None → Error
- Returns long format with indicator-specific columns (e.g., `depth`, `hi`, `spi3`, `fwi`), plus `matching_method`, etc.
- Includes diagnostic logging to show asset routing and matching method summary

**`extract_spatial_statistics(assets_df, hazards, hazards_inventory, aggregation_method)`** → long format data.frame (internal)
- Batched terra-based raster extraction for NetCDF and TIF hazards with persistent progress logging
- Used for assets WITH coordinates
- Returns `matching_method = "coordinates"`
- Includes `season` and `ensemble` columns for traceability
- Reuses cached asset geometries per raster CRS and dispatches to separate point vs polygon extraction helpers

**`extract_precomputed_statistics(assets_df, precomputed_hazards, hazards_inventory, aggregation_method)`** → long format data.frame (internal)
- Uses exact string equality matching against the inventory; output `hazard_name` is always emitted using the inventory hazard name so downstream joins stay consistent.
- Lookup from precomputed administrative hazard data
- Used for assets WITHOUT coordinates
- Priority: municipality (ADM2) > state (ADM1)
- Validates required hazards from events against available precomputed data
- Raises explicit errors listing any missing hazards when precomputed data is incomplete for an asset
- Returns `matching_method = "municipality"` or `"state"`
- Raises detailed errors if region or hazard combo not found

**`join_damage_cost_factors(assets_with_hazards, hazard_configs, hazards_dir)`** → data.frame
- Joins mapping tables defined in hazard config YAML files
- Uses explicit join keys: `on_indicator_intensity`, `on_indicator_index`, `on_assets`
- Applies `intensity_match` when configured (e.g., closest match)

### Financial Calculations

**`filter_assets_by_companies(assets, companies)`** → filtered assets
- Filters assets to only include those with companies in companies data

**`compute_baseline_trajectories(baseline_assets, companies, growth_rate)`** → yearly baseline
- Computes baseline revenue and profit trajectories over time
- Uses company-specific net profit margins from the companies data frame

**`compute_shock_trajectories(yearly_baseline, assets_with_factors, events, companies)`** → shocked yearly
- Applies acute shocks to revenue and profits
- Uses company-specific net profit margins from the companies data frame

**`concatenate_baseline_and_shock(baseline_yearly, shocked_yearly)`** → combined scenarios
- Concatenates baseline and shock trajectories

**`discount_yearly_profits(yearly_scenarios, discount_rate)`** → discounted yearly
- Applies present value discounting

**`aggregate_assets_to_company(assets_discounted_yearly)`** → company yearly
- Aggregates asset yearly data to company level

**`compute_companies_financials(company_yearly, assets_yearly, discount_rate)`** → list(assets, companies)
- Computes final NPV, PD (Merton), Expected Loss metrics

**`gather_and_pivot_results(df_companies)`** → companies_pivot
- Transforms company scenario data into wide format for reporting
- Adds percentage change columns:
  - `NPV_change_pct`: Percentage change from baseline to shock NPV
  - `Expected_loss_change_pct`: Percentage change from baseline to shock expected loss
- Output columns: company, NPV_baseline, NPV_shock, NPV_change_pct, PD_baseline, PD_shock, Expected_loss_baseline, Expected_loss_shock, Expected_loss_change_pct

## Shiny Application

### Structure
- `app_ui()` / `app_server()` orchestrate modules
- Uses {golem} framework conventions

### Modules

**`mod_control`** - Control panel
- Folder selection (for asset_information.xlsx and company_information.xlsx), parameter inputs, run button
- Uses shinyFiles package for native folder browser dialog

**`mod_hazards_events`** - Event configuration
- Three cascading dropdowns:
  1. Hazard Type (flood, heat, etc.)
  2. GWL (present, 1.5, 2, 3)
  3. Return Period (10, 100, 1000 years)
- Shock year input
- Add button, configured events table
- Output: events dataframe with event_id, hazard_type, scenario_name, event_year

**`mod_results_assets`** - Asset-level results display

**`mod_results_companies`** - Company-level results display
- Displays pivoted company results with formatted columns:
  - Percentage change columns: formatted as "X.XX%"
  - PD columns: multiplied by 100 and formatted as "X.XXXX%"
  - NPV and loss columns: formatted as currency "$X,XXX"

**`mod_status`** - Processing status indicator

### Running the App

**Development:**
```r
golem::run_dev()
```

**Production:**
```r
run_app(base_dir = "path/to/data")
```

## Testing

### Test Structure
- Location: `tests/testthat/`
- Test data: `tests/tests_data/`
- Naming: `test-{function_name}.R`

### Test Requirements
- EVERY new function MUST have a corresponding test file
- Use TDD: Write tests first, then implement
- Test both success and failure cases
- Use `devtools::test()` to run all tests
- Use `devtools::test_file("tests/testthat/test-function_name.R")` for specific tests

### Recent Updates
- Added `test-utils__validate_required_input_columns.R` to cover helper validation of required asset/company columns.
- Added `test-mod_profit_pathways.R` to cover log-scale clipping logic for non-positive asset profits so charts remain informative.
- Added drought zero-flooring regression test in `test-shock__apply_acute_revenue_shock.R` to lock revenue at or above zero for extreme damage factors across hazards.
- Added regression coverage in `test-geospatial__extract_hazard_statistics.R` ensuring `extract_precomputed_statistics()` fails fast with explicit hazard names when precomputed data is missing.

### Environment Variables for Testing
```bash
SKIP_SLOW_TESTS=TRUE devtools::test()
```

### Aggregation in Tests
- Tests use `aggregate_factor = 16` for speed
- App uses `aggregate_factor = 1` for full resolution
- Pre-aggregated test files: `global_pc_h10glob__agg16.tif`

## File Organization

### R Functions (`R/` directory)
- `app_*.R` - Main application files
- `mod_*.R` - Golem modules
- `assets__*.R` - Asset-level calculations
- `companies__*.R` - Company-level calculations
- `geospatial__*.R` - Geospatial processing
- `shock__*.R` - Shock application logic
- `utils__*.R` - Utility functions
- `compute_risk.R` - Main orchestrator

#### Key Utility Functions
- **`filter_hazards_by_events(hazards, events)`** - Filters hazard rasters by event requirements
  - For TIF hazards: exact name matching
  - For NC hazards: automatically expands to ALL ensemble variants (mean, median, p10, p90, etc.)
  - Ensures complete statistics extraction for NC files
  - See: `R/utils__filter_hazards_by_events.R`
- **`load_hazards_and_inventory(hazards_dir, aggregate_factor)`** - Loads all hazards (TIF + NC) with metadata inventory
  - Returns: `list(hazards = list(tif = ..., nc = ...), inventory = tibble(...))`
  - For NC: loads ALL ensemble variants as separate rasters
  - See: `R/utils__load_hazards.R`

### Documentation
- `man/` - Auto-generated documentation (DO NOT edit manually)
- `DESCRIPTION` - Package metadata and dependencies
- `NAMESPACE` - Auto-generated exports (DO NOT edit manually)
- Use roxygen2 tags (@export, @param, @return, @examples)
- Run `devtools::document()` to regenerate documentation

## Development Workflow

### Commands
- `golem::run_dev()` - Run app in development mode
- `devtools::test()` - Run all tests
- `devtools::test_file("path/to/test.R")` - Run specific test
- `devtools::load_all()` - Reload package changes
- `devtools::document()` - Update documentation and NAMESPACE
- `devtools::check()` - Run full package checks

### TDD Workflow
1. Write test first (red)
2. Implement minimal code to pass (green)
3. Refactor while keeping tests green
4. Run `devtools::document()` to update docs
5. Run full test suite before commit

### No Backwards Compatibility Policy
- Make changes directly, no compatibility layers
- Update ALL dependent code immediately
- Delete old implementations completely
- Use grep/codebase_search to find all usages

## Data Processing Pipeline

### Brazil Hazard Extraction

**Script:** `data-raw/process_flood_maps_brazil.R`

**Purpose:** Extract Brazil-specific subsets from global hazard data

**Workflow:**
1. Reads global rasters from `workspace/hazards_world/{hazard_type}/`
2. Loads Brazil administrative boundaries
3. Crops and masks to Brazil extent
4. Saves to `tests/tests_data/hazards/config/{hazard_type}/`
5. Maintains directory structure and naming

**Output naming:** `{scenario}_brazil.tif`

## Current Status

### Complete Features
- ✅ Precomputed administrative hazards (ADM1/ADM2)
- ✅ Priority cascade for hazard assignment
- ✅ Metadata-driven hazard loading
- ✅ Three-dropdown cascading UI for event selection
- ✅ Asset filtering by companies
- ✅ Complete financial calculation pipeline
- ✅ Company-level risk aggregation
- ✅ Result pivoting for reporting

### Placeholder Features (Pass-through)
- 🔄 Shock functions (acute) - maintain interface, return baseline values
- Logic to be implemented based on events dataframe

## Key Concepts

### Aggregation Factor
- Controls raster resolution for performance
- Tests: factor 16 (fast)
- Production: factor 1 (full resolution)
- Separate from return period (years)

### Return Period
- Climate event frequency (10, 100, 1000 years)
- Part of hazard metadata
- Used for event filtering

### GWL
- Global Warming Level (present, 1.5, 2, 3)
- Defined by indicator dimensions or indicator-level `metadata.csv` for GeoTIFFs

### ADM Levels
- ADM1 = Province/State level
- ADM2 = Municipality/County level

### Event Types
- **Acute**: One-time shock in specific year

## Dependencies

### Required Packages (Imports)
- shiny, golem
- terra (raster processing)
- sf (spatial operations)
- dplyr, tidyr (data manipulation)
- exactextractr (fast raster extraction)

### Optional Packages (Suggests)
- testthat (testing framework)
- shinytest2 (E2E testing)

## Performance Considerations

### Optimizations
- Aggregation factor reduces raster resolution for speed
- Precomputed administrative hazards eliminate spatial joins
- Single CSV instead of multiple GeoJSON files
- Batch processing by municipality/province groups

### Trade-offs
- Higher aggregation = faster processing, lower spatial accuracy
- Precomputed data = consistency but less flexibility
- Memory usage scales with number of hazard scenarios loaded

## Error Handling

### Console Error Logging
The app includes clean, minimal console error logging to help with debugging:

- **Main App Errors**: Simple error logging in `app_server.R` with error message and location
- **Module Errors**: Module-specific error logging in control, status, and hazards events modules
- **Utility Functions**: `log_error_to_console()`, `log_module_error()`, `log_reactive_error()` for consistent error reporting

**Error Log Format**:
```
=== ERROR ===
Message: [error details]
Context: [module/function context]
Location: [exact line where error occurred]
=============
```

**Benefits**:
- Errors appear in both UI and console
- Shows exact line where error occurred
- Minimal, focused output
- Module and function identification

### Informative Errors
- Asset with no location data (no coords, municipality, or province)
- Missing hazard files referenced in mapping
- Duplicate hazard definitions on filter columns
- Assets without matching companies

### Validation
- File existence checks
- Column name validation
- Data type verification
- Referential integrity (asset → company, hazard → damage factors)

## Hazard-Specific Implementations

### Drought (SPI3) for Agriculture

**Overview**: Drought impacts are calculated using SPI3 (Standardized Precipitation Index, 3-month) droughts that affect agriculture assets only. The user selects the season when the drought occurs (Summer, Autumn, Winter, Spring).

**Damage Factor Matching**:
- **Crop Type**: Coffee, Corn, Soybean, Sugarcane, or "Other" (default for missing subtypes)
- **Province**: Uses asset province or falls back to "Other" if not found
- **Multi-Season Crops** (NEW): Some crops have multiple growing seasons (e.g., Sugarcane in Alagoas has Winter 37% and Autumn 35%)
  - System finds ALL growing seasons for the crop at the matched intensity level
- **Season Matching Logic**:
  - **Exact Match**: User-selected season matches one of the crop's growing seasons
    - Use that specific season's damage_factor directly
    - `growing_season` column shows the matched season (e.g., "Winter")
  - **No Match**: User-selected season doesn't match any growing season (off-season)
    - Calculate: `avg_damage_factor = mean(all growing season damage factors)`
    - Calculate: `avg_off_window = mean(all growing season off_windows)`
    - Apply: `final_damage_factor = avg_damage_factor × avg_off_window`
    - `growing_season` column shows "Averaged (Season1, Season2, ...)" with seasons sorted alphabetically
- **Intensity Capping**:
  - SPI3 < -3: capped to -3 (maximum damage)
  - SPI3 > -1: damage_factor = 0 (no damage)
  - -3 ≤ SPI3 ≤ -1: use actual intensity

**Output Columns** (NEW):
Assets output now includes drought metadata:
- `season`: User-selected drought season
- `growing_season`: Matched growing season name or "Averaged (...)" for off-season
- `off_window`: Off-window coefficient value used
- `damage_factor`: Final applied damage factor

**Revenue Shock Formula**:
- Exact season match: `Revenue × (1 - damage_factor)`
- Off-season/averaged: `Revenue × (1 - avg_damage_factor × avg_off_window)`

**Example - Sugarcane in Alagoas**:
- Growing seasons: Winter (37%, off=30%), Autumn (35%, off=30%)
- User selects Winter → damage_factor = 0.37, growing_season = "Winter"
- User selects Autumn → damage_factor = 0.35, growing_season = "Autumn"
- User selects Summer → avg_damage = 0.36, avg_off = 0.30, final damage = 0.108 (36% × 30%), growing_season = "Averaged (Autumn, Winter)"

**Implementation Files**:
- UI: `R/mod_hazards_events.R` - Season dropdown for Drought events
- Matching: `R/geospatial__join_damage_cost_factors.R` - `join_drought_damage_factors()`
- Shock Application: `R/shock__apply_acute_revenue_shock.R` - `apply_drought_shock()`

### Compound (Heat) for All Assets

**Overview**: Compound (heat) impacts affect all asset categories through labor productivity loss calculated using Cobb-Douglas production function. Damage factors vary by province, Global Warming Level (GWL), and sector-based labor productivity exposure (high/median/low).

**Damage Factor Matching**:
- **Province**: Uses asset province for geographic matching
- **Scenario**: Uses scenario_name from events (matches scenario_name column in mapping tables)
- **Metric Selection** (new): Based on sector CNAE code:
  - If asset has sector (CNAE code) and found in CNAE exposure file → use corresponding LP exposure value (high/median/low)
  - If sector is missing/NA → use "median" (default)
  - Exception: If sector is missing AND `asset_category == "agriculture"` → use "high"
- **Join**: Matches on `hazard_type`, `province`, `scenario_name`, AND `metric` (not hardcoded to "median")

**Revenue Shock Formula**:
- Uses Cobb-Douglas production function to calculate labor productivity loss
- Formula: `weighted_lp_loss = (hi / 365) × damage_factor`
- Then adjusts labor input and calculates output change

**Implementation Files**:
- Data Loading: `R/utils__read_inputs.R` - `load_mapping_from_config()` (generalized config-based loader)
- Matching: `R/geospatial__join_damage_cost_factors.R` - `join_damage_cost_factors()` (loads mappings from config automatically)
- Shock Application: `R/shock__apply_acute_revenue_shock.R` - `apply_compound_shock()` (unchanged)

**Data Requirements**:
- `damage_and_cost_factors.csv` must include rows with:
  - `hazard_type = "Compound"`, `metric` in ("high", "median", "low")
  - Columns: `province`, `scenario_name`, `metric`, `damage_factor`
- `cnae_labor_productivity_exposure.xlsx` with columns: `cnae` (numeric), `sector`/`description`, `decision`/`lp_exposure` ("High"/"Median"/"Low" normalized to lowercase)
- Assets should have `sector` column with numeric CNAE codes (no leading zeros, e.g., 6 not 06)

**Data Requirements**:
- `damage_and_cost_factors.csv` must include rows with:
  - `hazard_type = "drought"`, `hazard_indicator = "SPI3"`, `metric = "mean"`
  - Columns: `province`, `subtype`, `season`, `damage_factor`, `off_window`
- Events must include `season` column (Summer/Autumn/Winter/Spring)

### Global Heat (Labour Productivity) -- Global mode only

Brazil's Heat hazard above is untouched. Global mode has its own heat engine, implemented in
`R/utils__heat_global.R` and activated by `hazards/config_global/Heat.yml` (indicator
`type: global_heat_maps`; Brazil's `config/Heat.yml` has no such marker).

**Hazard data** (`hazards/indicators/Heat Global/global_hazard_change_maps/`): 28 GeoTIFFs
`hi35_change_<ssp>_<start>-<end>.tif` (4 SSPs x 7 twenty-year windows), 29 bands each. Only the
`excess_<median|mean|p10|p90>_RP<2|5|10|25|50|100>` bands are used: days/year with heat index >= 35C
*above the historical baseline* (negative values are clamped to 0). There is no RP 1000.

**Why not the generic loader**: the generic TIF loader requires single-band files with a
`metadata.csv`. Heat maps are read lazily at compute time; `load_hazards_and_inventory()` only
registers inventory rows (one per scenario x return period x statistic, via
`build_global_heat_inventory()`), no rasters. The inventory's `statistic` column exists only for the UI
dropdown (median is the default) and is dropped by the compute entry points
(`drop_heat_ui_inventory_columns()`) so it never leaks into other hazards' output.

**Time blending** (`heat_blend_weights()`): each window represents its centre year ((start+end)/2, e.g.
2021-2040 -> 2030.5). Years <= the first centre use the first map unchanged; years >= the last centre use the
last map; otherwise the two bracketing maps are blended linearly,
`w = (year - earlier centre) / (later centre - earlier centre)`. Blending is done on the per-asset values
extracted from each window, which equals blending the maps for point assets.

**Impact chain**: asset sector -> NACE code (`Nace_exposure.xlsx`, `resolve_nace_exposure()`: exact code, parent
levels, sector description, default Medium) -> exposure class Low/Medium/High -> LP loss per extreme heat day 3% / 10% / 20.8%
(hardcoded, `HEAT_LP_LOSS_BY_EXPOSURE`). High = Foster et al. (2021) heat-index PWC function at HI = 35C
(PWC 79.2% -> loss 20.8%); Medium/Low = High x 0.47 / 0.14, the ratios of the Lancet Countdown (indicator 1.1.3,
Kjellstrom) 300 W / 200 W vs 400 W work-loss functions at the shade WBGT equivalent to HI = 35C (26.5C, Liljegren
2008). Sensitivity (Lancet read at WBGT where heavy loss = 21%): Medium 13%, Low 5%. `Sector` in Global inputs holds NACE codes; Excel float artefacts
(`1.1000000000000001`) and standard NACE forms (`01.11`) are normalised by `normalize_nace_code()`.

**Output change (labour-only)**: no full Cobb-Douglas. When only labour is shocked, A, K, E, beta_K and beta_E appear
identically in baseline and heat-adjusted output and cancel, so
`s = excess_days / 365 x LP loss`, `output_change_pct = (1 - s)^beta_L - 1` (a fraction; -0.006923 = -0.6923%),
`revenue_adjustment = baseline_revenue x output_change_pct`. The shock applied is `revenue * (1 + output_change_pct)`
(= baseline + adjustment). `beta_L` depends on the asset country's IMF group
(`IMF_classification.xlsx`): **Advanced Economies 0.535, Emerging Market and Developing Economies 0.399**; a country
that is missing/not in the file defaults to EMDE and is flagged `beta_L_source = "default_EMDE"`. The two values are
the named constants `beta_L_advanced` / `beta_L_emde` of the revenue equation in `config_global/Heat.yml` (swap them
there for sensitivity runs). Source: Songur, M. (2019), Ankara Haci Bayram Veli Universitesi Iktisadi ve Idari
Bilimler Fakultesi Dergisi 21(3), 757-784, Table 5, p. 774 (AMG estimator; labour = employment x Penn World Table
human capital index).

*Country matching*: the IMF file has names only. ISO codes are attached by exact (case-insensitive, no accent
folding, no fuzziness) name match against `CB_function_data_per_country.xlsx` (identifier columns only; its
labour/capital/energy data is no longer used) and otherwise through the explicit, reviewable alias file
`hazards/mappings/imf_country_aliases.csv` (columns imf_name, iso2, iso3, basis: 20 spelling aliases plus 22 IMF
countries absent from the code table). An asset country is matched by ISO2, ISO3, IMF name, then code-table name.
Countries in the code table that are not in the IMF file (Bermuda, Cayman Islands, Montserrat, British Virgin Islands)
get the EMDE default.

**Asset Analysis display**: the heat tables (and the CSV/Excel downloads) hide the backend-only columns `s`,
`baseline_revenue`, `revenue_adjustment`, `nace_level`, `nace_match`, `imf_country`, `imf_match`, `heat_map_weights`
and (when every row is a heat row) `spatial_included` (`drop_heat_backend_columns()`); the probabilistic heat table has
no `s` columns. They remain in `results$assets_factors`.

**Deterministic**: `compute_risk()` splits global-heat events off before raster extraction/spatial separation
(`is_global_heat_event()`), builds their rows with `build_global_heat_event_factors()` and appends them to the
shock inputs; the single-event-year shock logic is shared with every other hazard.

**Probabilistic**: `compute_global_heat_aal()` blends the maps for *every year* of the horizon, evaluates the loss
at each return period and integrates with `calculate_aal()`, extending the curve flat from RP 2 down to RP 1
(heat has excess days in almost every year, so flood's "zero loss at RP 1" would understate it). The result is a
yearly AAL series applied per year (`compute_aal_shock_trajectories(aal_heat_yearly =)`); the mean over years
is shown as the single summary value; the **average annual revenue adjustment** is the mean over years of
`baseline_revenue_t x (-AAL rate_t)` (negative = revenue lost). One probabilistic event per hazard type per run (Flood and Heat may be combined
and are added).

### Global Drought (Crop Yield) -- Global mode only

Brazil's Drought hazard (SPI-3, `config/Drought.yml`, seasons Summer/Autumn/...) is untouched. Global mode has its
own drought engine in `R/utils__drought_global.R`, activated by `hazards/config_global/Drought.yml` (indicator
`type: global_drought_maps`). Agriculture assets only (`asset_category == "agriculture"`, case-insensitive);
other assets get `damage_factor = 0`, `drought_status = "not applicable (non-agriculture asset)"` and no shock.

**Hazard data** (`hazards/indicators/Drought Global/`): 48 GeoTIFFs `spei3_rl_<ssp>_<start>-<end>_<season>.tif`
(4 SSPs x 3 windows 2021-2040 / 2031-2050 / 2041-2060 x seasons DJF/MAM/JJA/SON), bands `rl_<median|mean|p10|p90>_RP<2..100>`
= SPEI-3 return level (lower = drier; values capped at -5 in the source). Read lazily like the heat maps; the inventory
has one row per scenario x season x return period x statistic (`build_global_drought_inventory()`). Time blending reuses
`heat_blend_weights()` (centre years 2030.5 / 2040.5 / 2050.5; years after 2050.5 use the 2041-2060 map).

**Crop** (`resolve_drought_crop()`): `asset_subtype` normalised by `normalize_drought_crop()` -- Maize = Corn; "Maize 2" /
second maize / safrinha -> Maize.2 calendar; "Winter wheat" -> Wheat.Winter calendar (both only when stated explicitly);
Soy / Soya beans / Soybean(s) -> Soybeans. Anything else (Rice, Banana, blank, ...) -> the country's most produced of
wheat/soy/maize from `hazards/mappings/Most used Crop Country List_WSM.xlsx` (ISO2 / ISO3 / name); country without a proxy
-> Maize. `crop_source` = input / country_proxy / default.

**Growing period** (`hazards/indicators/Drought Global Crop Calendar/<Crop>.crop.calendar.nc`, 0.5 deg): the `grow.season`
flags of the asset's cell; a cell with no growing season for that crop -> nearest cell that has one (great-circle,
`calendar_match = "nearest_cell"`, `calendar_distance_km`). Calendars are cached per file.

**Damage** (`hazards/mappings/drought_damage_function_global.xlsx`: SPEI3, damage factor, crop Corn/Soybean/Wheat(/Rice
unused), off_window): closest 0.1 SPEI step of the crop curve (ties -> drier step; below -3 -> -3; >= 0 -> 0), negative
factors clamped to 0. `damage_factor = in-window factor` when the event season is a growing season, else
`in-window factor x off_window` (0.15). Shock: `revenue * (1 - damage_factor)` in the event year (config equation).
Assets without coordinates / outside the map: 0 damage + warning. Results carry `spei3`, `spei3_matched`, `crop`,
`crop_source`, `growing_seasons`, `in_growing_period`, `damage_factor_in_window`, `off_window`, `drought_status`,
`calendar_*`, `drought_revenue_adjustment` (= -baseline revenue x damage factor); backend-only columns are hidden in the
Asset Analysis table (`DROUGHT_BACKEND_ONLY_COLS`). Warnings are returned as `results$drought_warnings`.

**Deterministic**: events carry scenario, season, return period, statistic (default median), event year; split off in
`compute_risk()` like heat (`is_global_drought_event()`), built by `build_global_drought_event_factors()`; optional
ADM0/1/2 selection through the shared `apply_global_adm_spatial_selection()` (also used by heat).

**Probabilistic** (`compute_global_drought_aal()`): per year, all four seasons are blended; per asset x season the loss
curve over RP 2..100 (in-window full / off-window x 0.15) is integrated with `calculate_aal()` (zero loss at RP 1, flat
beyond RP 100; evaluated through the equivalent linear weights `aal_weights_for_rps()`), and the annual drought AAL is the
mean over the four seasons -- longer growing periods mean higher AAL. Yearly series applied per year
(`compute_aal_shock_trajectories(aal_drought_yearly =)`), added to flood / heat AAL. No season is chosen in the UI.

**UI**: season dropdown ordered DJF, MAM, JJA, SON (`order_drought_seasons()`, Brazil labels unaffected); Probabilistic
hides season and return period; Global Drought uses the administrative-region panel like Global Heat
(`global_adm_hazard_types()`).

### Global Basin Spatial Separation (Flood, deterministic)

`R/utils__global_basins.R`; shapefiles in `spatial_separation/global_basins/hybas_global_named/`
(`named_level2_global.shp` 62 basins, `named_level4_global.shp` 1,342 basins; attributes `HYBAS_ID`,
`BASIN_NAME`, `MACRO_REG`). UI: basin level (Global/level 2/level 4) -> macro region ("Global (all basins)" lists
every basin; the dropdown is labelled "Continental region", values are the shapefile's `MACRO_REG`, e.g. Europe /
South America) -> multi-select of basins; none selected = whole area. Events store `spatial_level`
(`global`/`level2`/`level4`), `spatial_scheme = "global_basins"`, basin ids in `spatial_region_codes` and names in
`spatial_region_labels` (labels may contain commas, so labels split only on `|`/`;`). Assets are included when their
coordinates fall inside a selected basin (point-in-polygon); assets without coordinates are flagged
"insufficient location data". Selected basins are highlighted on the Global status map (one toggle per event).

Loading is two-stage: attributes only at app start (~0.3 s); polygons are repaired (most shipped polygons are
invalid) and normalised to MULTIPOLYGON on first use, then cached in memory and on disk under
`tools::R_user_dir("climate.risk.tool", "cache")` (first load ~14 s per level, ~0.2 s afterwards).

The Global status map always shows the whole world (`keep_status_global_map_world_view()`): plotly's `add_sf()`
stores each polygon layer's bounding box on the trace and `plotly_build()` would zoom the map to it (overriding any
`layout(geo = ...)` setting), so the boxes are dropped after building and the full-world axis ranges are set. Selected
areas are only coloured in.

### Global Administrative Spatial Separation (Heat, Drought, Fire, deterministic)

`R/utils__global_adm.R`; geoBoundaries CGAZ shapefiles in `spatial_separation/global_adm_regions/
geoBoundariesCGAZ_ADM{0,1,2}/` (ADM0 218 polygons, ADM1 3,224, ADM2 49,349; fields `shapeGroup` = ISO3, `shapeName`,
`shapeID`). `Heat.yml` sets `spatial_separation_scheme: global_adm`. UI (Heat, deterministic, Global): granularity
(Global / Countries ADM0 / ADM1 / ADM2) -> countries (multi) -> regions of those countries (multi; ADM1/ADM2 only; the
ADM2 list is built only for explicit countries). `build_global_adm_selection()` turns the inputs into the stored event:
regions chosen -> exactly those; countries but no regions -> the countries as an ADM0 selection; nothing -> whole area
(`global`). Events store `spatial_level` (`adm0`/`adm1`/`adm2`), `spatial_scheme = "global_adm"`, region ids
(ISO3 for ADM0, `shapeID` for ADM1/ADM2) in `spatial_region_codes`, display labels in `spatial_region_labels`.

Matching is point-in-polygon on the asset coordinates (same as basins); assets without coordinates are flagged
"insufficient location data". In `compute_risk()` the heat rows of every event pass through
`apply_heat_spatial_selection()` (reusing `evaluate_spatial_separation()`): assets outside the selection stay in
`assets_factors` with `spatial_included = FALSE`, `spatial_multiplier = 0`, `spatial_exposure_status = "not exposed
to selected hazard event"` and blank heat values, and are not shocked. Only the administrative levels apply to Heat;
any other level on a heat event is ignored (whole area) with a console message. Probabilistic (AAL) heat has no
spatial separation (like flood).

Data notes: ADM1/ADM2 names repeat inside countries (601 of Brazil's 5,570 ADM2), so labels are "Name (ISO3)" for ADM1
and "Name in Parent-ADM1 (ISO3)" for ADM2 (parent = the ADM1 polygon containing the region's interior point), with a
stable " [n]" suffix if still identical; region ids are always the unique key. Labels contain no `|;,` (stored
label lists are split on them). 37 ADM2 regions have no name (shown as "(unnamed)"). The ADM0 file also contains 19
disputed-area polygons with numeric codes 111-129 (Abyei, Aksai Chin, Gaza Strip, ...), which appear in the country
list. Loading is lazy: attributes at app start (~4 s together with the basins), polygons read per country with an OGR
attribute filter (~0.3-1 s for Brazil's ADM2), repaired if invalid and cached for the session.

### Global Fire (Physical Damage / Yield Loss) -- Global mode only

Brazil's Fire hazard (below: FWI + days-danger NetCDF, Brazil land cover, ignition factors) is untouched. Global mode has
its own fire engine in `R/utils__fire_global.R`, activated by `hazards/config_global/Fire.yml` (indicator
`type: global_fire_maps`; Brazil's `config/Fire.yml` has no such marker).

**Hazard data** (`hazards/indicators/Fire Global/`): `fwijoint_rl_<ssp>_<start>-<end>.tif` (4 SSPs x 7 twenty-year windows,
2.5 degree, 25 bands: `rl_<median|mean|p10|p90>_RP<2|5|10|25|50|100>` plus `n_models`). The band value is the fire risk
indicator itself: `H = min(FWImax / 50, 1) x fire-weather days / 365` (0-1; the same linear FWI curve as Brazil's ignition
factors times days/365), absolute (not a change versus the historical map). `fwijoint_rl_historical_1995-2014.tif` exists
but is not read. Windows are blended by shock year exactly like heat and drought (`heat_blend_weights()`: centre years
2030.5, 2040.5, ...; years before the first / after the last centre use that map). The maps hold land only (27% of the
cells; all maps share one mask), so an asset in an empty cell (coast, island) reads the **nearest valid cell** (great-circle
distance to the cell centre, reported as `fire_map_cell` and in the warnings); `resolve_fire_cells()`.

**Land cover** (`hazards/indicators/land_cover/`): `Global_WorldEcosystem.tif` (ecosystem code per ~250 m cell, 56S-83.6N) is
read at the asset's point and matched to `Global_Land Cover_Risk Categories.xlsx` (431 codes: `ecosystem_code`,
`ecosystem` = land cover name, `land_cover_risk_class` Low / Moderate / High / Extreme, `land_cover_risk_weight`
0.25 / 0.5 / 0.75 / 1; columns are matched by header name). An asset with no coordinates, on a pixel without land cover (sea,
outside the raster) or on a code that is not in the table gets the **default weight 0.5** (config `land_cover.default_weight`),
flagged in `land_cover_source` ("default (0.5): ...") and in the warnings.

**Impact**: `damage_factor = land_cover_risk_weight x fire index`.
- agriculture: `revenue x (1 - damage_factor)` (yield loss, no cost factor, as for flood);
- commercial / industrial buildings: `profit - damage_factor x cost_factor` (physical damage);
- other categories (residential, ...) are not shocked (`fire_status = "not applicable (asset category)"`); there is no
  business-disruption channel.
`cost_factor` is the global flood cost factor (`flood_cost_factors_global.xlsx`, country ISO2 x asset category;
`load_global_cost_factors_long()`), buildings only. A building without a cost factor, or an asset without a fire value,
gets no shock (`fire_status` says why). The cost factors are in USD (the file's Albania industrial value 243,581 is the
EUR value 208,189 x 1.17). Config equations live in `Fire.yml` and run through the unmodified shock engine.

**Deterministic**: `compute_risk()` splits fire events off like heat and drought (`is_global_fire_event()`), builds their rows
with `build_global_fire_event_factors()` and appends them to the shock inputs. Spatial separation uses the administrative
regions (`global_adm`, see below) through `apply_global_adm_spatial_selection()`.

**Probabilistic**: `compute_global_fire_aal()` blends the maps for every year of the horizon, evaluates the loss at each return
period (agriculture: revenue-loss rate = damage factor; buildings: dollars = damage factor x cost factor) and integrates with
`calculate_aal()`, extending the curve flat from RP 2 down to RP 1 (as heat: the fire index is not zero at RP 2). Two yearly
channels are applied: `aal_fire_revenue_rate` (revenue, added to the other revenue-rate channels) and `aal_fire_profit`
(dollars, deducted from profit each year; `compute_aal_shock_trajectories(aal_fire_yearly =)`). The summary carries the mean
over years, the **average annual revenue adjustment** for agriculture (`avg_annual_fire_revenue_adjustment`) and the dollar AAL
for buildings. One probabilistic event per hazard type; Flood, Heat, Drought and Fire add. No spatial separation (like the
other probabilistic hazards).

**Asset Analysis display**: the fire table shows `statistic`, `fire_index`, `land_cover`, `land_cover_risk_class`,
`land_cover_risk_weight`, `land_cover_source`, `damage_factor`, `cost_factor`, `fire_map_cell`, `fire_status`; the asset class,
raw land-cover code, map-cell coordinates / distance and window weights stay in the results object
(`drop_fire_backend_columns()`). Fire is not part of the TRISK-PRISK mode.

### Fire for Buildings and Agriculture

**Overview**: Fire impacts use a compound indicator approach combining land cover risk, maximum Fire Weather Index (FWI), and days with significant fire weather. Fire affects both buildings (profit shock) and agriculture (revenue shock).

**Hazard Indicators** (all three used simultaneously - unique multi-indicator approach):
- `land_cover`: Categorical raster (2024_brazil_land_cover.tif), extracted using mode (most common value)
- `FWI`: Fire Weather Index maximum value from `FWI/ensemble_return_period.nc`, capped at 50
- `days_danger_total`: Number of days per year with significant fire risk from `days_danger_total/ensemble_return_period.nc`

**Note**: Fire is unique in requiring three hazard indicators to compute a single damage value. Unlike other hazards (Flood, Drought, Compound) which use one indicator per hazard type, Fire combines all three indicators in its damage calculation.

**Damage Formula**:
- **Commercial/Industrial buildings** (profit shock):
  ```
  Fire Damage = land_cover_risk × damage_factor(FWI) × (days_danger_total / 365) × cost_factor
  Profit_shocked = Profit - Fire Damage
  ```
- **Agriculture assets** (revenue shock):
  ```
  Fire Damage = land_cover_risk × damage_factor(FWI) × (days_danger_total / 365)
  Revenue_shocked = Revenue × (1 - Fire Damage)
  ```

**Land Cover Risk Determination**:
- Assets **with coordinates**: Extract mode (most common) land cover code from raster within asset buffer
- Join extracted code with `land_cover_legend_and_index.xlsx` to get risk metric (0.25, 0.50, 0.75, or 1.00)
- Assets **without coordinates**: Default to 0.50 (50% risk)
- Land cover categories: Forest (0.50), Grassland (1.00), Urban Area (0.25), Agriculture (0.50-0.75), etc.

**FWI Capping**: FWI values are capped at maximum 50 before damage factor lookup. Higher values use the damage factor for FWI=50.

**Shock Application Order**:
- **Revenue shock phase** (agriculture): Applied in event_id order alongside Drought and Compound shocks
- **Profit shock phase** (buildings): Applied in event_id order alongside Flood shocks
- Profits can become negative from Fire damage (as with other profit shocks)

**Implementation Files**:
- Data loading: `R/utils__read_inputs.R` - `load_mapping_from_config()` (generalized config-based loader)
- Extraction: `R/geospatial__extract_hazard_statistics.R` - mode aggregation for categorical land cover
- Damage factors: `R/geospatial__join_damage_cost_factors.R` - `join_damage_cost_factors()` (loads mappings from config automatically)
- Revenue shock: `R/shock__apply_acute_revenue_shock.R` - `apply_fire_revenue_shock()`
- Profit shock: `R/shock__apply_acute_profit_shock.R` - Fire case in event loop

**Data Requirements**:
- `damage_and_cost_factors.csv` must include rows with:
  - `hazard_type = "Fire"`, `hazard_indicator = "FWI"`, `fwi` = 0 to 50
  - Columns: `asset_category` (commercial building/industrial building/agriculture), `damage_factor`, `cost_factor`
- `land_cover_legend_and_index.xlsx` with columns: `Code`, `Class`, `Category`, `Risk`
- Hazard files:
  - `hazards/Fire/land_cover/2024_brazil_land_cover.tif`
  - `hazards/Fire/FWI/ensemble_return_period.nc`
  - `hazards/Fire/days_danger_total/ensemble_return_period.nc`

**Multi-Indicator Architecture**:
Fire is unique in requiring three hazard indicators simultaneously. The existing hazard loading system supports this naturally through the folder structure. During damage factor calculation, the three indicators are pivoted from long format (3 rows per asset) to wide format (1 row with 3 columns) for the combined damage calculation.

**Unified Hazard Behavior**:
The system supports both single-indicator and multi-indicator hazards through a unified interface where **hazard_indicator is completely hidden from the user**:

**User Interface (UI)**:
- User selects: Hazard Type → GWL → Return Period
- NO hazard_indicator dropdown visible
- For all hazards (Flood, Drought, Compound, Fire), the selection process is identical

**Internal System Behavior**:

1. **Single-Indicator Hazards** (Flood, Drought, Compound):
   - User selects: Flood + CurrentClimate + 100 years
   - System internally finds: 1 indicator (depth(cm))
   - Extracts: That 1 indicator
   - Damage calculation: Uses that indicator directly

2. **Multi-Indicator Hazards** (Fire):
   - User selects: Fire + GWL=2.0 + 50 years
   - System internally finds: Representative indicator (e.g., FWI)
   - `expand_fire_events()` creates 3 events: land_cover, FWI, days_danger_total
   - Extracts: ALL 3 indicators
   - Damage calculation: Combines all 3 indicators into single damage value

**Implementation Details**:
- **UI Module** (`mod_hazards_events`): Completely removed hazard_indicator dropdown; cascading is now hazard_type → scenario → return_period
- **Event Creation**: Internally stores hazard_indicator but user never sees it
- **Event Expansion**: `expand_fire_events()` detects Fire and creates 3 internal events from 1 user selection
- **Extraction**: Each indicator extracted separately, identified by hazard_type + hazard_indicator + scenario + return_period
- **Damage Joining**: Fire-specific logic (`join_fire_damage_factors()`) pivots 3 indicators to wide format and combines them
- **Shock Application**: Final damage_factor column works identically for all hazards

**Key Benefits**:
- **UI Simplicity**: User interface is identical for all hazards - no special Fire handling visible
- **Internal Flexibility**: System handles 1-to-N indicator mapping transparently
- **Extensibility**: Future multi-indicator hazards follow the same pattern
- **Backward Compatibility**: Existing single-indicator hazards work exactly as before, just without visible indicator selection

## Recent Changes

### Settings Navigation UX (2026-03-24)
- Moved hazard settings access from the main tabset to a header gear button in `app_ui()`, opening `mod_settings_ui("settings")` in a modal.
- Added app-level modal behavior in `app_server()`: click gear to open settings; selecting any main analysis tab closes the modal.
- Added dedicated CSS for the header settings action and settings modal sizing/scrolling in `inst/app/www/custom.css`.

### Hazard Events Export (2026-01-29)
- Trimmed the saved hazard events configuration to exclude `hazard_indicator` and `hazard_name`, relying on `load_config()` to reconstruct them from index columns; added coverage in `tests/testthat/test-mod_hazards_events.R`.

### Input Folder Selection (2025-11-25)
- **Replaced file upload with folder selection**: Users now select a folder containing both `asset_information.xlsx` and `company_information.xlsx` files instead of uploading individual files
- **Native folder browser**: Implemented using `shinyFiles` package with `shinyDirChoose` for cross-platform folder selection dialog
- **Automatic file detection**: App displays status showing which required files are found/missing in selected folder
- **Backward compatibility**: `read_assets()` and `read_companies()` functions support both direct folder paths and legacy `user_input` subdirectory structure
- **Updated data flow**: Assets are now loaded from the selected input folder at analysis runtime, not from `base_dir/user_input`
- **UI improvements**: 
  - Replaced file input with "Select Input Folder" button
  - Added real-time folder status display showing found/missing files
  - Clear visual feedback with ✓/✗ indicators
- **Dependencies**: Added `shinyFiles` package to DESCRIPTION Imports
- **Tests updated**: Modified `test-mod_control.R` and `test-app_server.R` to reflect folder selection instead of file upload

### UI & Configuration Enhancements (2025-11-12)
- Relocated hazard configuration upload from `mod_hazards_events` to the Data Upload section in `mod_control` (below the company file input), keeping the download button in the Hazard Events section; wired the upload through a `load_config()` function exposed by `mod_hazards_events_server` so analysts can load pre-configured event lists early in the workflow; coverage updated in `tests/testthat/test-mod_control.R` and `tests/testthat/test-mod_hazards_events.R`.
- Added Excel-based hazard configuration download button (styled with `btn-info` for clear differentiation from the `Add hazard` action) to the Hazard Events section, enabling analysts to save and share hazard event selections.
- Alphabetized hazard panels in the asset exposure view to improve scanability and updated the corresponding expectations in `tests/testthat/test-mod_results_assets.R`.
- Retitled the growth rate slider to `Revenue Growth (%)` so the financial parameter reflects the business terminology used in stakeholder reviews.
- Alphabetized hazard type dropdown choices in `mod_hazards_events` to match the sorted asset exposure panels.

### UI & Visualization Enhancements (2025-11-06)
- Rebranded the interface as the **Physical Risk Analysis Tool**, refreshed the subtitle, reordered the primary analysis tabs (Asset Analysis → Profit Pathways → Company Analysis → Company Results → Parameters & Status), and simplified the growth rate control label in the sidebar.
- Refined `mod_results_assets` to present hazard-specific asset tables via collapsible panels, restore original province/municipality names, surface company/sector metadata (using CNAE descriptions for sector names and retaining sector codes), expose `event_id` with formatted economic share values, and add CSV/XLSX downloads for the full asset dataset; supporting coverage added in `tests/testthat/test-mod_results_assets.R`.
- Enriched profit pathway analytics by merging company, sector, and economic-share metadata into trajectory data, preferring sector names in the selection table, and exposing CSV/XLSX downloads (`download_profit_pathways_csv`, `download_profit_pathways_excel`); validated in the new `tests/testthat/test-mod_profit_pathways.R`.
 - Enriched profit pathway analytics by merging company, sector, and economic-share metadata into trajectory data, preferring sector names in the selection table, exposing CSV/XLSX downloads (`download_profit_pathways_csv`, `download_profit_pathways_excel`), and documenting the log-scale handling of zero/negative profits directly in the UI; validated in the new `tests/testthat/test-mod_profit_pathways.R`.
- Ensured Profit Pathways renders sector names using CNAE labor descriptions while the asset results continue to surface numeric sector codes alongside the resolved descriptions, leveraging the preloaded CNAE exposure lookup; tightened coverage in `tests/testthat/test-mod_results_assets.R` and `tests/testthat/test-mod_profit_pathways.R`.
- Relocated company financial results into the `mod_company_analysis` module (removing the standalone Company Results tab), added CSV/XLSX downloads, and refreshed table/chart styling to use the Brazil palette.
- Updated the status view to show Event IDs directly in the configured hazard list, validated by the strengthened checks in `tests/testthat/test-mod_status.R`.
- Applied a Brazil-themed palette (green, yellow, blue, white) across CSS, plotly visuals, and helper utilities to align the UI and charts with the national identity.
- Enhanced portfolio-level expected loss summary to show percentage change in total expected loss (baseline to shock) in the hover tooltip of the "Difference" bar, computed by `compute_portfolio_summary()` and displayed in `create_portfolio_summary_plot()`.

### Bug Fixes
- **Auto-repaired invalid spatial separation geometries and surfaced the warning in analysis status** (2026-04-21): `load_spatial_separation_data()` now validates ADM and hydro region layers on load, repairing invalid polygons with `sf::st_make_valid()` using the GEOS path (temporarily disabling `s2` for the repair step). When repairs happen, the code emits explicit `[spatial_separation] ...` warnings so the data issue is not hidden, and the app appends those warnings to the final analysis status text after a successful run. Added regression coverage in `test-utils__spatial_separation.R`.
- **Preloaded spatial separation data once at app load instead of lazily reloading it in the event UI** (2026-04-21): `app_server()` now loads and caches `spatial_separation_data` alongside the other static files, including any geometry-repair warnings. `mod_control_server()` and `mod_hazards_events_server()` can now consume a preloaded spatial-data reactive, so region dropdowns reuse the cached repaired layers instead of re-reading shapefiles on demand. The final analysis status still includes any cached spatial-separation warnings. Added regression coverage in `test-mod_hazards_events.R`.
- **Refactored spatial extraction around vectorized geometries and CRS-aware helper pipelines** (2026-04-21): `create_asset_geometries()` now builds all point buffers in a single vectorized `sf` pipeline instead of row-by-row mapping. `extract_spatial_statistics()` now resolves hazard execution plans up front, groups hazards by extraction mode and raster CRS, caches transformed geometry views, and routes work through dedicated point/polygon extraction helpers. Spatial batching is now engine-side and adaptive per hazard raster: point extraction uses larger batches, while polygon extraction derives a larger default batch size from raster cell count and only recursively splits dispersed assets when the crop footprint would exceed a cell threshold. Benchmarked on `workspace/demo_inputs_spatial_separation`, the `compute_risk()` demo scenario with drought + flood completed with the flood extraction finishing in about 2 seconds and the whole extraction phase in about 5.5 seconds. Added regression coverage in `test-geospatial__create_asset_geometries.R` and expanded the progress-log assertions in `test-geospatial__extract_hazard_statistics.R`.
- **Added persistent hazard extraction progress + smaller spatial batches** (2026-04-21): Updated `extract_spatial_statistics()` to process all raster hazards (both NetCDF-derived rasters and TIF rasters) in small asset batches, logging per-batch elapsed time and ETA so long-running extractions leave readable progress history in the console. Each polygon batch now crops the raster to the batch extent before calling `terra::extract()`, which reduces work when assets are geographically dispersed. Added regression coverage in `tests/testthat/test-geospatial__extract_hazard_statistics.R` for the new batch progress messages.
- **Fixed NetCDF "closest" extraction returning empty values** (2026-01-27): Corrected geometry handling in `extract_spatial_statistics()` for the "closest" aggregation method. Previously, when extracting NetCDF values using `agg: closest`, the code incorrectly tried to use `sf::st_as_sf()` on an already-sf object with a `centroid` column, which resulted in extracting from the wrong geometry and returning empty/default values (e.g., -1 for SPI3, 0 for heat index). Now uses `sf::st_set_geometry()` to properly set the centroid as the active geometry before extraction. This ensures coordinate-based assets get actual hazard values from NetCDF files when using point-based extraction. TIF files were unaffected as they used the polygon geometry correctly.
- **Fixed Windows path parsing in hazard loading**: Replaced fragile absolute path parsing with robust cross-platform relative path parsing in `load_nc_hazards_with_metadata()` and `load_csv_hazards_with_metadata()`. Previously, path parsing relied on finding the "hazards" directory in absolute paths, which failed on Windows due to differences in `normalizePath()` behavior and path separators. Now uses `normalizePath(..., winslash = "/")` to ensure consistent forward slashes across platforms, then computes relative paths from the known `hazards_dir` parameter. This ensures hazard_type and hazard_indicator are parsed correctly on all platforms. (2025-10-30)
- **Fixed drought damage factor matching with province fallback**: Enhanced `join_drought_damage_factors()` to handle provinces without specific drought damage data. When a province doesn't have drought factors for a crop (e.g., Amapá province), the function now falls back to the first available province that has data for that crop type. This ensures all agriculture assets affected by drought get proper damage factors, growing_season, and off_window columns. Previously, assets in provinces without drought data would get damage_factor=0 with NA metadata. (2025-10-30)
- **Fixed NC hazard scenario extraction**: Corrected parsing logic in `load_nc_cube_with_terra()` to properly handle both GIRI-style files (explicit scenario indices like `scenario=_1`) and ensemble-style files (combination indices). Files now correctly extract all scenarios instead of defaulting to "present" only.
- **Fixed hazard selection validation**: Added proper validation to require at least one hazard event selection before running analysis. Previously, the app would run with a default hazard when none were selected, which could lead to unexpected results. Now shows clear error message: "Please select at least one hazard event before running the analysis. Use the 'Add hazard' button to configure hazard events."
- Fixed encoding issues in Brazilian flood map processing
