# Work plan — elevation/sink-fill regression revisit + raster prediction

## Goal

Revisit the `inundation_metrics` regression of hydrology metrics
against elevation and sink-fill (`fill_height`): add AIC to the
per-model table, add a per-site "best model" summary (R2 only, no
cross-site AIC comparison), use each site's best model to predict a
raster of each metric (clipped to the site footprint), and write the
whole thing up in `inundation_metrics/report.md`.

## Phase 0 — renumber so prerequisite order matches (done, `b6848e5`)

`03_sink_fill.R` (current name) produces
`fill_height_{ground_source}.tif`, which both
`01_calculate_metrics_and_combine.R` (samples it onto loggers, lines
~81-99) and `02_hydrology_regression_and_plots.Rmd` (fits it as an
optional second predictor) consume — so sink-fill is a prerequisite
of both, not a successor. Renumber so file order matches run order:

- `inundation_metrics/03_sink_fill.R` → `inundation_metrics/
  01_sink_fill.R`
- `inundation_metrics/01_calculate_metrics_and_combine.R` →
  `inundation_metrics/02_calculate_metrics_and_combine.R`
- `inundation_metrics/02_hydrology_regression_and_plots.{Rmd,html}` →
  `inundation_metrics/03_hydrology_regression_and_plots.{Rmd,html}`
  (and the existing `...-pre-recalibation.html` sibling alongside it)
- `04_sample_vegetation_class.R` and `05_vegetation_metrics_report.*`
  are unaffected (already after all three).

Files that reference the old names and need updating:
- `inundation_metrics/02_calculate_metrics_and_combine.R` (post-
  rename) — hardcoded `rmarkdown::render("inundation_metrics/
  02_hydrology_regression_and_plots.Rmd", ...)` path (line ~129) needs
  to point at the renamed `03_hydrology_regression_and_plots.Rmd`.
- `README.md` — several mentions in the `inundation_metrics/`
  structure section and numbered workflow steps.
- `dev/breach_roads.md`, `dev/make_qgis_project.md`, `dev/pending.md`
  — mentions of `03_sink_fill.R` (→ `01_sink_fill.R`) and
  `01_calculate_metrics_and_combine.R` (→
  `02_calculate_metrics_and_combine.R`).
- `dev/worklog.md` is **not** touched — it's a historical log; past
  entries correctly describe what the files were named at the time.

## Phase 1 — add AIC to the per-model table

In `03_hydrology_regression_and_plots.Rmd`'s "fit models" chunk:
add an `AIC` column (via `AIC(m)` alongside the existing
`Adj_R_Squared` column) to `models`/`display_table` and to the
written `Model_Coefficients.csv`.

## Phase 2 — per-site best-model summary table

**Resolved:** drop the three-way `type` exploration (`Plat`,
`Plat,Edge`, `Plat,Edge,Ditch`) from this revisit. Fix a single
logger-type filter per response, matching the one already used in the
veg-class regression (`05_vegetation_metrics_report.Rmd`): `!Type %in%
c("Creek", "Pond", "Ditch")` (keeps everything else, same filter for
every response/site). With `type` fixed, comparing `predictors`
(`Elevation` vs `Elevation + fill_height`) by AIC within a given
site/response is valid (same data, nested models).

**Resolved:** expand the response set to the four metrics already
retained in the veg-class regression —
`Proportion_Time_Inundated`, `Median_Time_Inundated`,
`Wet_75_Percentile_Depth`, `Percentile_95_Depth` — replacing `03`'s
current three (drops the `type` grid entirely, so this is a
simplification of the "fit models" chunk, not just an addition).

- Build a summary table: one row per site × response, showing the
  winning `predictors`, `Adj_R_Squared` (and raw R2), with **no AIC
  column** in this table — AIC values aren't comparable across sites
  with different N, so the table is scoped to "which model won, and
  how well did it fit" rather than ranking sites against each other.
- Save it as `inundation_metrics/Data/Best_Model_Summary.csv`.
- Persist the winning fitted `lm` objects themselves (not just
  coefficients) to an `.Rds`, keyed by site/response — Phase 3 needs
  the actual model objects for `terra::predict()`, not just the
  coefficient table.
- **Open question:** the three early exploratory scatter-plot chunks
  (above the "fit models" chunk) still use ad hoc per-response type
  filters (`"Plat"`, `"Plat,Edge"`) left over from before this
  revisit. Leaving them as-is (out of scope -- this revisit only
  touches the model table/summary/prediction, not the scatter plots)
  unless you'd rather make them consistent with the new fixed filter
  too.

## Phase 3 — raster prediction per site/metric

For each site and each metric, use that site's winning model
(Phase 2) to predict a raster surface, clipped to the site footprint.

- Predictor rasters: `filled_usgs.tif` (as "Elevation") and, where
  the winning model uses it, `fill_height_usgs.tif` — both already
  produced by `01_sink_fill.R` (post-renumber), `ground_source =
  "usgs"` (resolved — matches the default already in `01_sink_fill.R`
  and in `02_calculate_metrics_and_combine.R`'s fill_height sampling).
- Stack the predictor raster(s), rename layers to match the model's
  term names (`Elevation`, `fill_height`), and run `terra::predict()`
  against the saved `lm` object.
- Clip to the site footprint the same way `01_sink_fill.R` already
  does (`crop_to_footprint()`, `lidar/paths.yml`'s `site_footprint`).
- **Resolved — output location:** a new sibling directory to
  `sink_fill_dir`, not nested under it (these are a distinct derived
  product -- model predictions -- not another sink-fill output). Added
  to `paths.yml`:
  - `metric_dir`: `{@sites_data_root}/{site}/hydrology/metrics`
  - `predicted_metric_raster`: `{@metric_dir}/predicted_{metric}_
    {ground_source}.tif`
  - `metric` added as a new free-form (unenumerated) parameter,
    matching `ground_source`'s style.
- New driver script `inundation_metrics/06_predict_metric_rasters.R`
  (keeps the existing numbering scheme, since it depends on both `02`
  and `03`/their outputs and runs after `04`/`05` in the sense of
  "final step", though it doesn't depend on `04`/`05` directly —
  confirm numbering is fine, or whether it should slot in earlier).
- Extract the reusable prediction logic into `R/` (one function per
  file, per `CLAUDE.md`'s convention) rather than leaving it inline in
  the driver — e.g. `R/predict_metric_raster.R` — with a test.
- **Open question — extrapolation:** several retained metrics are
  bounded (e.g. `Proportion_Time_Inundated` in `[0, 1]`), but a linear
  model predicted across the *entire* site raster will extrapolate
  well beyond the elevation/fill_height range any logger actually
  sampled, and can produce values outside that bound (negative
  proportions, depths, etc.). Options: (a) predict everywhere and
  leave it, noting the caveat in the report; (b) mask/NA out pixels
  outside the convex hull or simple min/max range of the predictors
  observed at that site's loggers before predicting there; (c) clip
  the predicted values themselves to each metric's valid range
  (e.g. `pmax(0, pmin(1, x))` for a proportion) without masking the
  extent. (b) is more defensible statistically (visibly shows where
  the model is extrapolating rather than silently producing a
  plausible-looking but unsupported number); (c) is simpler but can
  paper over bad predictions. Need a decision before implementing.
- **Open question — model-object persistence:** `lm` objects retain
  their model frame/call environment by default, which would
  duplicate the (filtered) input data inside `Best_Models.Rds`
  unnecessarily. Plan to fit with `model = FALSE, x = FALSE, y =
  FALSE` to keep the saved object lean — safe here since all
  predictors are numeric (no factor levels that `predict()` would
  need the original frame to re-derive). Flagging as an
  implementation note, not a decision needed from you.

## Phase 4 — write-up in `inundation_metrics/report.md`

`report.md` already exists (currently uncommitted) with placeholder
bullets. Fill in the "Regression against elevation and ponding"
section:
- Narrative description of the two model families and the AIC-based
  selection within site/response.
- The per-model table (Phase 1) and/or the best-model summary table
  (Phase 2) — probably the summary table in the main text, with the
  full per-model table as a reference/appendix.
- Description of the raster-prediction step (Phase 3): what's
  predicted, from which rasters, clipped how.
- Predicted-metric raster maps will be embedded as figures (resolved
  — yes, embed them); exact layout/selection of maps to defer and
  decide when actually drafting the report text.
- `NEWS.md`: add a bullet once this ships.

## Carried over from the previous plan (not yet done)

Small leftover items from the vegetation-class/inundation-metrics
work, not part of this task but not yet closed out either:
- `NEWS.md`: bullet for `veg_class`/`veg_class_code` + the
  vegetation-metrics report (regression + figures).
- `README.md`: short bullet describing what `04`/`05` do, matching
  the existing `01`–`03` style (only the metrics table was added so
  far).
