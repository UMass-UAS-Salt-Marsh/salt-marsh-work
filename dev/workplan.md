# Work plan — elevation/sink-fill regression revisit + raster prediction

## Goal

Revisit the `inundation_metrics` regression of hydrology metrics
against elevation and sink-fill (`fill_height`): add AIC to the
per-model table, add a per-site "best model" summary (R2 only, no
cross-site AIC comparison), use each site's best model to predict a
raster of each metric (clipped to the site footprint), and write the
whole thing up in `inundation_metrics/report.md`.

## Phase 0 — renumber so prerequisite order matches (done, `b6848e5`)

`03_sink_fill.R` (old name) produced `fill_height_{ground_source}.tif`,
which both the metrics-combine driver and the regression report
consume, so it needed to run first. Renumbered: `03_sink_fill.R` ->
`01_sink_fill.R`, `01_calculate_metrics_and_combine.R` ->
`02_calculate_metrics_and_combine.R`,
`02_hydrology_regression_and_plots.{Rmd,html}` ->
`03_hydrology_regression_and_plots.{Rmd,html}`. All internal
references updated (`README.md`, `dev/breach_roads.md`,
`dev/make_qgis_project.md`, `dev/pending.md`, two roxygen docs);
`dev/worklog.md`'s historical entries deliberately left alone.

## Phase 1 & 2 — AIC, fixed type filter, best-model summary (done)

In `03_hydrology_regression_and_plots.Rmd`:
- Three early scatter-plot chunks and the "fit models" chunk all now
  use one fixed logger-type filter throughout: `!Type %in%
  c("Creek", "Pond", "Ditch")` (matches `05_vegetation_metrics_
  report.Rmd`'s filter). Replaces the old per-response `"Plat"`/
  `"Plat,Edge"` ad hoc filters on the scatter plots and the
  three-way `type` grid (`Plat`/`Plat,Edge`/`Plat,Edge,Ditch`) on the
  model table -- comparing the latter by AIC wasn't valid anyway
  (different N per `type`, not nested models). Scatter plots keep
  their `aes(color = Type)` mapping.
- Response set expanded from 3 to the same 4 metrics the veg-class
  regression retains: `Proportion_Time_Inundated`,
  `Median_Time_Inundated`, `Wet_75_Percentile_Depth`,
  `Percentile_95_Depth`.
- `models` table gained `AIC`, `Adj_R_Squared`, `R_Squared` columns
  (written to `Model_Coefficients.csv`).
- New "best models" chunk: per site/response, picks the better of
  the two `predictors` choices (`Elevation` vs. `Elevation +
  fill_height`) by AIC -- valid here since both are fit to the exact
  same data (fixed type filter, same site/response). Writes
  `Best_Model_Summary.csv` (`Adj_R_Squared`/`R_Squared` only, no AIC
  column -- not comparable across different sites/responses) and
  `Best_Models.Rds` (winning `lm` objects, fit with `model = FALSE,
  x = FALSE, y = FALSE` to stay lean, plus each site's training
  `Elevation`/`fill_height` values for Phase 3's extrapolation
  flagging).
- Both new chunk's writes are guarded by `!single_deployment`, same
  as the existing `Model_Coefficients.csv` write, and need their own
  `setwd(here::here())` (each knitr chunk resets the working
  directory to the Rmd's own folder).
- Rendered end-to-end against the real `sites_combined.Rds` to
  confirm it works (5 sites x 4 responses, 20 rows in
  `Best_Model_Summary.csv`/`Best_Models.Rds`).

## Addendum — per-coefficient significance (p-values) (done)

Add a significance check to both tables in
`03_hydrology_regression_and_plots.Rmd`, based on each `lm()`'s own
coefficient p-values (`summary(model)$coefficients[, "Pr(>|t|)"]`):
- `display_table` (per-model table): `Elevation_P` next to
  `Elevation`, `Fill_Height_P` next to `Fill_Height`. Intercept
  p-value omitted -- not of interest here.
- `best_model_summary`: same two p-value columns, carried over from
  `models` (already computed before `slice_min()`, so no extra work).
- `Elevation_P`/`Fill_Height_P` are `NA` when a model doesn't include
  that predictor (single-predictor "Elevation"-only models), via the
  same `bind_rows()`-fills-missing-column pattern already used for
  the coefficient estimates themselves.

## Addendum — drop fill_height from selection and rasters (done)

`fill_height`'s own coefficient was never significant (p >= 0.12
across all 20 site/response fits), and where AIC nominally preferred
adding it, that win was either marginal (`peg`/`Percentile_95_Depth`,
AIC improves by only 0.55) or not a valid comparison at all
(`ess`/`Wet_75_Percentile_Depth`: 6 of 24 rows have missing
`fill_height`, so `lm()` silently fits the two-predictor model to
only 18 rows -- not the same-N nested comparison the AIC column
assumes).
- `display_table`/`Model_Coefficients.csv` (first table): unchanged
  -- still fits and shows both model families, for transparency.
- `best_model_summary`/`Best_Model_Summary.csv` (second table): no
  longer picks the better-by-AIC model; always keeps the
  `Elevation`-only fit (`filter(predictors == "Elevation")` instead
  of `slice_min(AIC, ...)`). `Fill_Height_P` column dropped (would
  always be `NA` now).
- `Best_Models.Rds`: same -- always the `Elevation`-only model;
  `training_data` trimmed to just `Elevation` (no longer needs
  `fill_height`).
- `06_predict_metric_rasters.R`: no longer loads `fill_height_raster`
  at all -- simplifies the script and removes a now-pointless failure
  mode (a site missing that raster would otherwise be skipped even
  though its prediction never needed it).
- Re-rendered `03`, reran `06` end-to-end against real data (still 20/20
  site/response rasters written), reran the full test suite, relinted
  both changed files -- all clean.

## Addendum — report narrative + GIS-ready raster output (done)

Two small follow-ups:
- `03_hydrology_regression_and_plots.Rmd` gained a "Why Sink-Fill
  Depth Was Not Retained" markdown section (report prose, not a code
  comment) between the per-model table and the "best models" chunk,
  summarizing the significance/AIC findings above for a reader of the
  rendered report rather than the code.
- `06_predict_metric_rasters.R` now runs both output rasters through
  `rasterPrep::makeNiceTif()` (LZW compression, tiling, overviews,
  stats) before they land at their final path -- `terra::writeRaster()`
  writes to a temp file first, since `makeNiceTif()` takes an existing
  file as `source`, not a `SpatRaster`. Hit a bug in the installed
  `rasterPrep` (duplicate `-stats` GDAL argument when `stats = TRUE`,
  the default) -- not our code, flagged to its author (also this
  project's maintainer) and fixed upstream; re-verified end-to-end
  (20/20 rasters written, confirmed LZW/tiled/overviews/stats via
  `gdalinfo`) after the fix landed.

## Phase 3 — raster prediction per site/metric (done)

For each site/response in `Best_Models.Rds`, predicts that metric
across the whole site from its winning model, clipped to the site
footprint, plus a companion extrapolation-flag raster.

- **Resolved — extrapolation:** output two rasters per site/metric,
  not one. `predicted_{metric}_{ground_source}.tif`: the full
  extrapolated prediction everywhere inside the footprint, not
  masked or clamped to a metric's valid range (e.g. `[0, 1]` for a
  proportion) even where that means an out-of-range value.
  `extrapolated_{metric}_{ground_source}.tif`: `1` where any
  predictor at that cell falls outside the `[min, max]` range
  observed at that site's loggers, `0` where it doesn't, `NA` outside
  the footprint -- lets the two be assessed together (e.g. in QGIS)
  rather than silently masking or clamping the predictions.
- **Resolved — output location:** `paths.yml` gained:
  - `metric_dir`: `{@sites_data_root}/{site}/hydrology/metrics`
  - `predicted_metric_raster`: `{@metric_dir}/predicted_{metric}_
    {ground_source}.tif`
  - `extrapolation_flag_raster`: `{@metric_dir}/extrapolated_
    {metric}_{ground_source}.tif`
  - `metric` added as a new free-form (unenumerated) parameter.
- New `R/` functions (one per file, each with a roxygen doc and a
  `tests/testthat/test-*.R`):
  - `predictor_raster_stack(model, predictors)`: resolves/stacks only
    the raster layers a model's formula actually uses, named to
    match.
  - `predict_metric_raster(model, predictors, footprint)`: builds the
    stack, `terra::predict()`s, clips to `footprint`.
  - `flag_extrapolated_cells(model, predictors, training_data,
    footprint)`: `1`/`0`/`NA` extrapolation flag per cell, described
    above.
- New driver `inundation_metrics/06_predict_metric_rasters.R`: loops
  `Best_Models.Rds`'s 20 rows, `ground_source = "usgs"` hardcoded,
  skips a site with a message (not a hard failure) if its footprint
  or sink-fill rasters aren't resolvable -- matching `01_sink_fill.
  R`'s pattern.
- Ran end-to-end against the real site rasters: all 20 site/metric
  combinations wrote successfully. Spot-checked `rr`/
  `Proportion_Time_Inundated`: predicted values do range outside
  `[0, 1]` (confirming the extrapolation concern was real), ~31% of
  in-footprint cells flagged as extrapolated, and a small number of
  out-of-`[0,1]` predictions fall *inside* the flagged-safe range too
  -- expected, since the flag is a per-predictor marginal range, not
  a guarantee the model's output stays in bounds even in-sample;
  worth a caveat in the Phase 4 write-up.
- `README.md` updated: `03`'s bullet (new columns/chunks/fixed
  filter), new `06` bullet, and two new numbered steps (10-11) in
  "Running this for a new site".

## Phase 4 — write-up in `inundation_metrics/report.md` (in progress)

`report.md` already exists (committed, rough draft) with placeholder
bullets. Filling in the "Regression against elevation and ponding"
section, outline agreed 2026-12-29:
1. Intro: 20 models (5 sites x 4 responses), two candidate predictor
   sets each (`Elevation` vs. `Elevation + fill_height`).
2. Why sink-fill depth was dropped — adapted from the Rmd's "Why
   Sink-Fill Depth Was Not Retained" section into report voice.
3. **Resolved — table placement:** best-model summary table
   (`Best_Model_Summary.csv`, 20 rows) in the main text; full
   per-model table (`Model_Coefficients.csv`, 40 rows, sink-fill
   columns included) moved to an appendix.
4. Raster-prediction methodology (Phase 3): footprint-clipped
   prediction + companion extrapolation-flag raster, what each
   checks.
5. Extrapolation caveat: flag is a per-predictor marginal check, not
   a guarantee — out-of-`[0, 1]` predictions can occur even in
   non-flagged cells (`rr`/`Proportion_Time_Inundated` example).
6. Figures: predicted-metric raster maps will be embedded
   (resolved — yes). **Still open — which maps:** draft with a
   placeholder first, then pick the actual layout/selection (one
   site x 4 metrics vs. one metric x 5 sites vs. a full appendix
   grid) once there's a draft to look at.

Draft text for items 1-5 written into `report.md` (new "Regression
Against Elevation and Ponding" section, between "Calculating
Metrics" and "Comparison with Vegetation Classification"), plus a
new "## Appendix" section with the full per-model table (A1). Both
tables use real numbers from `Best_Model_Summary.csv`/
`Model_Coefficients.csv`, not placeholders. Still open:
- Item 6 (figure selection), as above.
- One `[XXX ...]` left in the "Best-fit models" prose: why elevation
  explains so little at Peggotty Beach (proportion/median-duration)
  and not at all at Westport (median duration, p = 0.62) — flagged
  for a follow-up look (tidal restriction? narrow logger elevation
  range?) rather than answered here.
- `NEWS.md`: add a bullet once this ships.

## Carried over from the previous plan (not yet done)

Small leftover items from the vegetation-class/inundation-metrics
work, not part of this task but not yet closed out either:
- `NEWS.md`: bullet for `veg_class`/`veg_class_code` + the
  vegetation-metrics report (regression + figures).
- `README.md`: short bullet describing what `04`/`05` do, matching
  the existing `01`–`03` style (only the metrics table was added so
  far).
