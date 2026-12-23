# Work plan — vegetation-class vs. inundation metrics

## Goal

For each of the 5 sites with water-logger data (`rr`, `wes`, `wel`,
`peg`, `ess`), sample a colleague's per-site vegetation-classification
map at every logger's plot location, add the result to the cross-site
inundation-metrics dataset, and build a report of sina plots (one per
inundation metric) showing the metric's distribution by vegetation
class, points colored by site.

## Input data (confirmed)

- Vegetation maps: `U:/projects/uas_veg/sites/<site>/maps/
  map_<site>_<id>_all.tif` -- a single-band categorical
  (factor/color-table) raster. `<id>` varies unpredictably by site
  (1756/1753/1757/1752/1751), so it must be resolved by globbing
  `map_<site>_*_all.tif`, not hardcoded.
- All 5 sites' maps share the same 4 classes, confirmed by reading
  each raster's levels:
  `[101] Water`, `[102] Low marsh`, `[103] Intermediate marsh`,
  `[104] High marsh`. CRS is EPSG:26986 (checked on `rr`'s map);
  logger coordinates in `sites_combined.Rds` are EPSG:26919 -- needs
  reprojection before sampling, same as `fill_height` already does in
  `01_calculate_metrics_and_combine.R`.
- `oth` has no `maps/` directory yet -- consistent with it having no
  processed loggers either (see `dev/pending.md`). Code should skip a
  site with no map (message, not error), the same way `01` already
  skips a site with no deployments.
- Logger locations + metrics: `inundation_metrics/Data/
  sites_combined.Rds` (`Easting`/`Northing`, EPSG:26919). Candidate
  metric columns: `Proportion_Time_Inundated`, `Median_Time_Inundated`,
  `Median_Inundation_Level`, `Elevation`, `Percentile_80_Depth`,
  `Percentile_95_Depth`, `Wet_75_Percentile_Depth`, `fill_height`.

## Decisions made with the user

- **Metrics to plot**: the 6 inundation-outcome metrics --
  `Proportion_Time_Inundated`, `Median_Time_Inundated`,
  `Median_Inundation_Level`, `Percentile_80_Depth`,
  `Percentile_95_Depth`, `Wet_75_Percentile_Depth`. `Elevation` and
  `fill_height` are topographic predictors, not outcomes, and are
  left out of the sina-plot report (still present in the saved
  dataset for anyone who wants them).
- **Code location**: extends `inundation_metrics/`, as the next
  numbered scripts, rather than a new top-level topic directory --
  this reuses `sites_combined.Rds` and the same site/logger data
  directly.
- **Sina-plot library**: `ggforce::geom_sina()` (the plot the user
  asked for by name). Used directly in the Rmd via `library(ggforce)`,
  not added to `DESCRIPTION` -- mirrors the existing precedent of
  `02_hydrology_regression_and_plots.Rmd`'s `library(mblm)`, an
  Rmd-only dependency that isn't in `DESCRIPTION` either.

## Resolved: filter out the `Water` vegetation class

The user confirmed the sina-plot report should exclude loggers whose
sampled `veg_class` is `Water` (`filter(veg_class != "Water")`,
applied after sampling, in the Rmd) -- this is the focus of interest
(non-water marsh zonation) and incidentally drops creek/pond loggers
that land in open water on the map, without needing a separate filter
on the logger's own `Type` column. The saved dataset
(`sites_combined_with_veg_class.*`) still keeps the `Water` rows --
only the report filters them out.

## Concrete steps

### 1. `R/resolve_veg_class_map.R`

New function, `resolve_veg_class_map(site, maps_dir =
pathtools::get_path("veg_maps_dir", site = site))`: globs
`map_<site>_*_all.tif` in `maps_dir` and returns the single matching
path; errors with a clear message on 0 or >1 matches (mirrors
`resolve_deployment_file()`'s "found 0 or >1, error" shape). Add
`veg_maps_dir: {@sites_data_root}/{site}/maps` to
`inundation_metrics/paths.yml` (and `lidar/paths.yml`, since both
files already carry their own copy of `sites_data_root` as a template
root -- keeps them in sync the way `sites_data_root` itself already
is).

Test: `tests/testthat/test-resolve_veg_class_map.R`, using a
`tempdir()` with empty placeholder files (no real raster needed since
this function only resolves a path) -- covers the 1-match, 0-match,
and >1-match cases.

### 2. `R/sample_veg_class.R`

New function, `sample_veg_class(veg_map, points, output_csv = NULL,
overwrite = FALSE)`, structurally mirroring `R/sample_dtm.R` (same
skip-if-exists CSV cache, same "accept a `SpatRaster`/path and an
`sf`/data-frame-with-easting-northing" input shape, same CRS
reprojection via `sf::st_transform()`), but:

- Uses `terra::extract()`'s default nearest-cell sampling (no
  `method = "bilinear"` -- that's only valid for continuous rasters
  like a DTM, not a categorical class map).
- `terra::extract()` on a categorical `SpatRaster` already returns the
  category label as a factor (confirmed:
  `"[104] High marsh"`-style labels). Splits that into two output
  columns: `veg_class` (clean label, e.g. `"High marsh"`, as an
  **ordered factor** low-to-high in the elevation/zonation gradient
  found in the raster's own category table -- `Water < Low marsh <
  Intermediate marsh < High marsh`) and `veg_class_code` (integer,
  e.g. `104`).
- A point falling outside the raster's extent or on a `NA` cell gets
  `veg_class = NA`, with a message reporting the count (matching
  `sample_dtm()`'s existing `n_missing` message).

Test: `tests/testthat/test-sample_veg_class.R`, using a small
synthetic in-memory categorical `SpatRaster` (`terra::rast(nrows=,
ncols=, ...)` + `terra::levels()<-`, same style as
`test-crop_to_footprint.R`) -- covers label/code extraction, ordered
factor levels, the CRS-reprojection path, and the CSV cache
skip-if-exists/overwrite behavior.

### 3. `inundation_metrics/04_sample_vegetation_class.R`

New driver script (plain script, like `01`/`03`, not wrapped in an
`R/` function):

1. Source `R/`, set the `inundation_metrics/paths.yml` path scheme.
2. Read `inundation_metrics/Data/sites_combined.Rds`.
3. For each unique `Site` in the data: resolve its map via
   `resolve_veg_class_map()`; on failure (no map found, e.g. future
   `oth`), skip with a message, matching `01`'s "skip a site with
   nothing to process" pattern. Build an `sf` object of that site's
   rows (`Easting`/`Northing`, EPSG:26919, same as `01`'s
   `fill_height` block) and call `sample_veg_class()`, caching to
   `inundation_metrics/Data/veg_class_samples/<site>_veg_class.csv`
   (committed, per `CLAUDE.md`'s "Inundation-metrics data ... is
   committed" convention).
4. Row-bind every site's augmented subset back together (reconstructs
   the full table with `veg_class`/`veg_class_code` columns added) and
   write it to both `inundation_metrics/Data/
   sites_combined_with_veg_class.Rds` and a sibling `.csv` (the "full
   cross-site dataset" deliverable -- CSV alongside Rds since this
   result is likely to be shared outside R, e.g. with the colleague
   who made the maps).
5. Render `05_vegetation_metrics_report.Rmd` (see below) to
   `inundation_metrics/05_vegetation_metrics_report.html`.

### 4. `inundation_metrics/05_vegetation_metrics_report.Rmd`

Reads `sites_combined_with_veg_class.Rds` (not recomputed -- same
"Rmd reads a prior script's saved output" shape as `02`). Pivots the 6
metric columns to long form (`metric`, `value`), then for each metric
in turn (a loop with explicit `print()`, since each gets its own
standalone chunk-like output rather than one faceted plot): a sina
plot, `x = veg_class` (the ordered factor), `y = value`, points
colored by `Site` via `ggforce::geom_sina()`, titled with the metric
name.

Before writing the plotting code: load the `dataviz` skill for the
categorical site-color palette and general chart-construction
guidance (axis labels, point sizing/alpha for overplotting, legend
placement) -- this project has no precedent categorical palette to
match, so it'll follow that skill's default guidance.

### 5. Docs

- `NEWS.md`: one bullet once this lands (`veg_class`/
  `veg_class_code` added to the cross-site dataset; new vegetation-
  metrics sina-plot report).
- `README.md`: short addition to the `inundation_metrics/` section
  describing `04`/`05`, matching the existing bullet style for
  `01`-`03`.
- Lint only the new/changed files (`lintr::lint()`) right before
  committing, per `CLAUDE.md`.

## Decision points still open for you (not blocking a start, but flag before I render the final report)

- Whether to exclude any logger `Type`s (e.g. `Pond`, `Creek`) from
  the sina plots once you've seen the first draft (see "Open
  assumption" above).
- Point size/alpha/jitter width defaults will follow whatever the
  `dataviz` skill recommends for this point count (~50-ish loggers per
  site x 5 sites) -- flag here if you want something specific instead.
