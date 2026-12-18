# Work plan — hydrology analysis, 6 sites

Working on branch `five-site-hydrology` (created 2026-12-15; branch
name predates the 6-site update, not renamed mid-plan).

## Goal

Run the hydrology analysis (logger recalibration quantification +
inundation metrics + elevation regressions) on six sites: RED, OTH,
WES, WEL, PEG, ESS. Extend the inundation-metrics regressions to
include DEM fill height (from `fill_sinks()`) as a second predictor
alongside elevation, as an indicator of surface ponding potential.

ESS was added and OTH is being deprioritized going forward, but OTH
stays in the working set for now since it's already migrated and
working.

## Data-layout convention

Per-site NAS layout is `U:/projects/uas_veg/sites/<site>/water_logger/
<date_deployed>/{raw,calibrated}/`, where `<date_deployed>` is
`YYYY_MM_DD` (the raw-file folder was renamed from `uncalibrated` to
`raw` universally on 2026-12-15; `raw_dir` in
`inundation_metrics/paths.yml` reflects this). Within a deployment
folder:

- Raw/calibrated logger files keep whatever name and format the
  logger software delivered them in — no enforced renaming. Code
  glob/pattern-matches within the folder rather than assuming an
  exact filename.
- `<site>_<date_deployed>_deployments.csv` **or** `.xlsx` is the one
  exactly-named file per deployment.
- A site can have multiple deployment folders (PEG and WES each have
  two).

**Decisions**:

- Inundation metrics (Phase 0/2) stacks every deployment found for a
  site into one combined table per site, tagged by `deployment_date`
  — one shared path per site.
- Logger recalibration (Phase 1) outputs instead live **per
  deployment, on the NAS, near the source data** —
  `{water_logger_root}/{date_deployed}/analysis/`, a sibling of
  `calibrated/`/`raw/`. Not combined across deployments, not
  committed to the repo. Cross-site review is console-only (the
  driver prints a rollup as it runs); nothing aggregated is written
  to disk.

The user is migrating data into this layout manually, independently
of this repo/plan.

## Migration status (as of 2026-12-15)

| site | status                                                                                                                                                                                                                                                                                                                                 |
| ---- | -------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------- |
| OTH  | migrated, `2022_07_07` — working end to end                                                                                                                                                                                                                                                                                            |
| WEL  | migrated, `2022_10_19` — working end to end; a second deployment (Nov 2025 field data) exists on the NAS but isn't yet in a `YYYY_MM_DD` folder with `deployments.*` naming, so it isn't discovered.  2025 data hasn't been fully calibrated yet so is excluded from the anlaysis for now.                                             |
| PEG  | migrated, both `2023_08_03` and `2025_10_28` — working end to end                                                                                                                                                                                                                                                                      |
| RED  | migrated, `2022_09_15` — through Phase 1; not yet Phase 2                                                                                                                                                                                                                                                                              |
| WES  | migrated, both `2022_08_15` and `2025_10_21` — through Phase 1; not yet Phase 2                                                                                                                                                                                                                                                        |
| ESS  | migrated, `2023_07_07` (as of 2026-12-16) — working end to end (Phase 1 and Phase 2); deployment sheet's `Date Pulled`/`Time Pulled` trimmed to 7/28/2023 15:00 to cut off a barometric-compensation artifact found that day (originals preserved in `Original Date Pulled`/`Original Time Pulled`) — see `dev/worklog.md`, 2026-12-16 |

See `dev/worklog.md` for the verification history behind this table.

## Context / decisions made with the user

- **Fill-height / ground-raster readiness**: only RED (`rr`) has a
  finished, validated lidar ground raster. WEL, WES, and PEG have no
  `runs.yml` entry yet; OTH has no raw point cloud (photogrammetry DEM
  only). Fill height is scoped to RED only this round; rolling the
  others out is deferred (see "Deferred" below).
- **Logger recalibration**: quantify only for now — report per-logger
  offset/SD, don't wire a correction into the inundation-metrics
  regression yet.

## Phase 0 — Path infrastructure for hydrology data

Done — see `dev/worklog.md`, 2026-12-15, "Phase 0: hydrology path
infrastructure, plus bugs found verifying it against real PEG data".

## Phase 1 — Logger recalibration, quantify

Done, including ESS. `recalibration_report.Rmd` generalized
(site/date_deployed params, `pathtools` path resolution);
`01_quantify_recalibration.R` added as its driver and reworked to
write per-deployment output to each deployment's NAS `analysis_dir`
(no more combined repo-committed CSV). Ran clean for every migrated
deployment: OTH, WEL, RED, PEG × 2, WES × 2, ESS. See `dev/worklog.md`,
2026-12-15 and 2026-12-16 entries, for full detail.

- [x] Run ESS once its migration lands — migration landed
  (`2023_07_07`), `ess` added to `inundation_metrics/paths.yml`'s
  `site` parameter and to `selected_sites` in both drivers; quantify
  runs clean (31 loggers, 8 excluded via the deployment file's
  `Exclude` column). See `dev/worklog.md`, 2026-12-16.

## Phase 2 — Inundation metrics, 6 sites

- [x] Extend `01_calculate_metrics_and_combine.R`'s site loop to
  include RED and ESS alongside OTH, WES, WEL, PEG — RED's loop entry
  landed as part of the lowercase site-code standardization
  (`cfbcde8`); ESS is still skipped at runtime (`water_logger/` empty
  on the NAS) rather than hardcoded out, so it'll pick up automatically
  once its migration starts.
- [x] Renamed the output to `sites_combined.Rds` (count-free, per the
  decision below) in both the driver and the Rmd.
- [x] Updated `02_hydrology_regression_and_plots.Rmd` to read the
  renamed file; confirmed via a scratch script that all 5 migrated
  sites join to `site_name` with no unmatched rows.
- [x] Re-ran the driver end to end: 281 rows across 7 deployments
  (rr 39, oth 41, wes 42 + 40, wel 41, peg 40 + 38) — same per-
  deployment logger-drop counts as the prior verification pass, now
  under the new filename. `lintr::lint()` clean on the changed driver
  file.
- [x] Fully knitted `02_hydrology_regression_and_plots.Rmd` (not just
  the data-loading chunk) — surfaced the Phase 2b crash below, fixed
  by it, then re-ran and re-knit to confirm: 280 final rows (two
  `Baro` loggers now excluded), `Model_Coefficients.csv` has all 5
  sites × 3 responses × 3 type combos (45 rows), no errors.

## Phase 3 — Fill-height predictor plumbing (RED only, this round)

- [ ] Add `filled_ground_raster` / `fill_height_raster` path
  templates to `lidar/paths.yml` (siblings of the existing
  `ground_raster` template) instead of the ad hoc
  `E:/uas_scratch/hydro/rr/...` path shown in `fill_sinks()`'s
  example — formalize it as a real template.
- [ ] Run `fill_sinks()` (`R/fill_sinks.R`) on RED's production
  ground raster (resolved via `build_ground_raster()`) to produce the
  filled DTM and fill-height raster.
- [ ] Sample the fill-height raster at each RED logger's
  easting/northing. `sample_dtm()` (`R/sample_dtm.R`) already does
  exactly this shape of work (bilinear sample + cache to CSV) for ECP
  points; reuse it directly since logger deployments already carry
  `easting`/`northing` columns — no new function needed.
- [ ] Join the resulting `fill_height` column onto RED's rows in the
  Phase 2 combined table.

## Phase 4 — Extend the regression with fill height

- [ ] In `02_hydrology_regression_and_plots.Rmd`'s model-fitting chunk
  (currently builds one model per site × response × type off
  `~ Elevation`), add a second model family using
  `~ Elevation + fill_height` for sites where `fill_height` is
  available (RED only, this round), keeping the elevation-only models
  for the rest. Needs a clean conditional in the `models` table build
  (currently `expand.grid(site, formula, type)`) rather than erroring
  on sites with no `fill_height` column.
- [ ] Re-run, regenerate `inundation_metrics/Data/Model_Coefficients.csv`.

## Phase 2b — Canonical logger types (new, from the fit-models crash)

Triggered by Phase 2's knit: the `fit models` chunk in
`02_hydrology_regression_and_plots.Rmd` crashed with `lm.fit(): 0
(non-NA) cases`. Root cause: `Type` is read verbatim from each site's
deployment sheet (`calculate_inundation_metrics.R:147`, no
normalization), and casing/wording isn't consistent across sites —
PEG's platform loggers are `"plat"` (lowercase) while every other
site uses `"Plat"`, so any model restricted to `Type == "Plat"` gets
zero PEG rows. Full raw-value survey across the 5 migrated sites:
`Plat`, `plat`, `Platform`, `Edge`, `Edge/Shrub`, `Ditch`, `Creek`,
`chan`, `Pond`, `baro`.

**Decided with the user**:

- `chan` is a synonym of `Creek` (not a separate category).
- `baro` (barometric/atmospheric-pressure reference logger, not a
  marsh position) gets its own canonical type, documented in the
  types table — *and* is excluded from downstream analysis.
- `plat`/`Platform` → `Plat`, `Edge/Shrub` → `Edge` (obvious
  variants, matches the canonical 5 already documented in
  `calculate_inundation_metrics()`'s roxygen).

**Plan**:

1. Add `inundation_metrics/Data/types.txt` (tsv, like `sites.txt`):
   columns `type`, `label`, `description`. Canonical rows: `Plat`,
   `Edge`, `Ditch`, `Creek`, `Pond`, `Baro` (the last documented as
   excluded from analysis).
2. Add `inundation_metrics/Data/type_synonyms.txt` (tsv): columns
   `type` (canonical), `synonym` (exact raw string as it appears in a
   deployment sheet, case preserved) — includes a self-mapping row for
   every already-canonical value (e.g. `Plat`/`Plat`) so lookup never
   needs a fallback branch. Not yet exhaustive for ESS, whose raw
   values are unknown until its migration lands; extend this table
   then if it introduces new raw strings.
3. New `R/canonicalize_logger_type.R`: pure function, takes a raw
   `type` character vector + a `type_synonyms` data frame, returns
   canonical values, `stop()`s with the offending value(s) if
   anything doesn't match a synonym (so a future unmapped ESS value
   fails loudly instead of silently producing `NA` that surfaces as a
   confusing `lm()` crash later). New test file,
   `tests/testthat/test-canonicalize_logger_type.R`.
4. Wire it into `read_water_logger_deployments()` (the shared
   chokepoint both pipelines already call): add a required
   `type_synonyms` parameter, canonicalize the `type` column right
   after the existing column cleanup, then drop rows whose canonical
   type is `Baro` (with a `message()` reporting how many/which serials
   were excluded and why) before returning.
5. Update all 4 call sites to read `type_synonyms.txt` once (same
   pattern as how `sites.txt` is read directly in driver scripts, not
   resolved via `pathtools`) and thread it through:
   `calculate_inundation_metrics()` (gains a `type_synonyms` param,
   passes to `read_water_logger_deployments()`),
   `01_calculate_metrics_and_combine.R`,
   `logger_recalibration/01_quantify_recalibration.R`,
   `logger_recalibration/recalibration_report.Rmd`.
6. Update `tests/testthat/test-read_water_logger_deployments.R` for
   the new required parameter + a case covering `Baro` exclusion.
7. Re-run `01_calculate_metrics_and_combine.R`, re-knit
   `02_hydrology_regression_and_plots.Rmd` to confirm the crash is
   gone and `baro` rows don't reach the regressions.
8. `lintr::lint()` every changed/new `.R` file.

**Out of scope for this pass**: making the model-fitting loop itself
skip zero-row site/type combos defensively (a separate robustness gap
noted while debugging the crash) — not needed once the casing root
cause is fixed, and not asked for.

**Status**: done. See `dev/worklog.md`, 2026-12-16, for the full
change record (files touched, test updates, re-run/knit
verification).

## Unresolved issues

1. **OTH logger count mismatch**: OTH has roughly 40 deployed loggers,
   but only 22 made it into the Phase 1 recalibration summary. Need to
   understand why so many are dropped — doesn't look fully explained
   by the usual missing-deployment-time skips.

2. **WES `2025_10_21` has notes flagging some loggers for exclusion**
   from analysis. Confirmed by inspection of
   `wes_2025_10_21_deployments.csv`'s `Notes` column: 4 rows read
   `"discard - ... do not use"` — Map ID 002 (SN 21384665), 014b (SN
   21440247), 016 (SN 21410928), 035 (SN 21410933). No other migrated
   deployment file (OTH, WEL, PEG × 2, RED, WES `2022_08_15`) has
   similar discard notes, so this is WES-`2025_10_21`-only for now.
   
   **Decided with the user**: header `Exclude`; `TRUE` means exclude,
   blank/`FALSE` means include; numeric `1` means exclude, blank/`0`
   means include (both conventions coexist since different sheets
   may use either). The user will populate
   `wes_2025_10_21_deployments.csv`'s `Exclude` column by hand — **do
   not edit deployment data files**.
   
   **Plan**:
   
   1. [x] `R/read_water_logger_deployments.R`: optional `exclude`
      column check added after the Baro-exclusion block. See
      `dev/worklog.md`, 2026-12-16, "Added optional `Exclude` column
      support to deployment files".
   2. [x] `tests/testthat/test-read_water_logger_deployments.R`: two
      new cases added (character and numeric `Exclude` values); all
      tests pass, `lintr::lint()` clean.
   3. [x] User populated `wes_2025_10_21_deployments.csv`'s `Exclude`
      column by hand. Re-ran
      `inundation_metrics/01_calculate_metrics_and_combine.R`:
      confirmed via the console message (`4 logger(s) excluded via
      deployment file's \`Exclude\` column: SN 21384665, 21440247,
      21410928, 21410933`) and the combined-table row count — WES's
      `2025_10_21` deployment dropped from 40 to 36 rows, total across
      all sites/deployments now 276 (was 280). See `dev/worklog.md`,
      2026-12-16, for the full record.
   
   **Status**: done.

3. **ESS `2023_07_07`'s Phase 2 run crashes**: `calculate_inundation_metrics()`
   errors in `quantile(data$depth[data$wet], probs = c(.75))` ("missing
   values and NaN's not allowed if 'na.rm' is FALSE"). Root cause:
   nearly every non-excluded ESS logger (spot-checked ~28 of them) has
   a block of blank `Sensor Depth` readings *mid*-deployment — e.g. SN
   20388822 (deployed 7/7–9/1/2023) reads fine through 7/31 16:46,
   then goes blank for an extended stretch while still inside its
   nominal deployment window. NA fraction of in-window readings ranges
   roughly 4%–60% across loggers. OTH/WEL/RED (spot-checked) have zero
   such gaps, so this looks specific to this ESS deployment (equipment
   issue, mid-deployment disconnect, etc.) rather than a code bug or
   something `read_water_logger_deployments()`/the new `Exclude`
   column should handle.
   
   **Investigation** (user + assistant, cross-checked independently):
   the NA block is a trailing run, not scattered gaps — once a
   logger's depth reads `NA`, it stays `NA` through the rest of the
   file (confirmed for all 24 affected loggers). `last_obs` clusters
   within a 50-minute window (2023-07-31 15:50–16:40) across all of
   them, and the 4 loggers with zero `NA` were all pulled before that
   window (7/28–7/31). Conclusion: a shared logger storage/capacity
   limit was hit around 2023-07-31 ~16:00 — the deployment sheet's
   "Date Pulled" (into August/September for most loggers) reflects
   physical retrieval, not when recording actually stopped.
   
   **Decided with the user**: fix this as a general case in
   `read_water_logger_data()` (the shared chokepoint for both
   pipelines), not as an ESS-specific patch — trim any trailing run
   of `NA` depth to the last valid reading, rather than `na.rm = TRUE`
   in `calculate_inundation_metrics()` (which would conflate "ran out
   of storage" with "briefly missing readings during a live
   deployment").
   
   **Implemented**: `read_water_logger_data()` now finds the last
   non-`NA` depth row after the existing deployment-window filter and
   drops everything after it, with a `message()` reporting the
   serial, row count dropped, and last-valid timestamp. Errors
   clearly if a logger has zero valid readings. Added
   `@details`/`@return` roxygen documenting the behavior. Two new
   tests in `tests/testthat/test-read_water_logger_data.R` (trailing
   trim; all-`NA` error) — full suite passes, `lintr::lint()` clean
   on both changed files.
   
   Re-ran both drivers: Phase 1 unaffected (same 31-logger quantify
   result), Phase 2 now processes ESS with **zero errors** — 32 rows
   (40 loggers − 8 excluded). Combined total across all sites/
   deployments is now 308 rows (was 276). See `dev/worklog.md`,
   2026-12-16, for the full record.
   
   **Status**: done.

## Phase 5 — Simplify `recalibration_report.Rmd` to read 01's output

`01_quantify_recalibration.R` already builds the final `spatial`
summary table (via `assess_water_logger_errors()` +
`prep_spatial_data()`) and writes it to each deployment's
`{analysis_dir}/recalibration_summary.csv`. `recalibration_report.Rmd`
independently recomputes the exact same `spatial` table instead of
reading that file — this phase removes that duplication.

The Rmd still needs `deployments`, `common_high_tides`, and
`selected_files` for its plots (`map_logger_error()`,
`plot_high_tides()`, `plot_all_loggers_with_high_tides()`), so
`read_water_logger_deployments()` and `find_common_high_tides()` stay
in the Rmd — only the `assess_water_logger_errors()` /
`prep_spatial_data()` call that builds `spatial` is replaced.

**Decided with the user**: drop `site`/`deployment_date` (added by 01
before writing the CSV) from the final displayed table, since they're
redundant within a single-site/deployment report. If the CSV doesn't
exist yet (01 hasn't been run for that site/deployment),
`stop()` with a message pointing at `01_quantify_recalibration.R`
rather than falling back to recomputing.

**Plan**:

- [x] `logger_recalibration/recalibration_report.Rmd`, "process data"
  chunk: keep `calibrated_dir`, `deployment_file`, `deployments`, and
  the `find_common_high_tides()` call + its three extracted outputs
  (`common_high_tides`, `selected_files`, `all_peak_times`). Remove
  `d <- assess_water_logger_errors(...)` and
  `spatial <- prep_spatial_data(d, deployments)`; replace with
  resolving `analysis_dir` via `pathtools::get_path("analysis_dir",
  site = site, date_deployed = date_deployed)` and reading
  `recalibration_summary.csv` from it with `readr::read_csv()`,
  `stop()`-ing with a clear message if the file is missing.
- [x] Final display chunk (`knitr::kable(spatial)`): drop `site` and
  `deployment_date` columns before display (`select(-site,
  -deployment_date)`).
- [x] `R/spatial_plotting.R`'s `map_logger_error()` (line 49): fix
  `if(!all(c("lat", "lon") %in% names(d)))` to check its own
  `selected_data` argument instead of a global `d` — it currently
  "works" only because the Rmd happened to leave a global `d` around
  from `assess_water_logger_errors()`; once that's removed this would
  error with `object 'd' not found`.
- [x] `lintr::lint()` on `R/spatial_plotting.R` (the only changed `.R`
  file; the Rmd isn't covered by lintr) — no new hits from the change
  itself (pre-existing style debt in the rest of the file left alone).
- [x] Render the report for one already-working deployment
  (`wel`/`2022_10_19`) via a direct `rmarkdown::render()` call to
  confirm it knits clean and reads `recalibration_summary.csv`
  correctly — succeeded with no errors.

**Status**: done. See `dev/worklog.md`, 2026-12-16, for the full
change record.

## Phase 6 — Filter consensus high tides by proportion of peak elevation

From looking at PEG `2025_10_28`'s per-logger drill-down reports: the
discrepancy between a logger's water surface elevation and the
consensus looks smaller on higher (spring-like) high tides and bigger
on lower (neap-like) ones. This phase adds a pre-filter on *which*
common high tides get counted in the per-logger error stats, based on
how close each tide's consensus elevation is to the deployment's peak
— prior to, and independent from, the separate adjustment-criteria
discussion (n > 8, ratio threshold, geographic pattern) for deciding
whether to actually shift a logger's elevation.

**Requested behavior**: a new `min_tide_fraction` parameter (default
`0`, meaning "keep everything," i.e. today's behavior unchanged). A
value like `0.9` keeps only common high tides whose consensus
elevation is at least 90% of the deployment's peak consensus
elevation, dropping lower tides from the per-logger stats entirely.

**Decided with the user**: peak is `max(mean_wse)` over *all* retained
`common_high_tides` rows, including the ±2 padding points (not
restricted to "official" tide instants) — and filtering applies
per-instant (each `date_time` row kept/dropped independently by
comparing its own `mean_wse` to that max), not per official-tide
cluster. This avoids threading `find_common_high_tides()`'s
official/padding distinction into `assess_water_logger_errors()` at
all, keeping the signature change to just the one new parameter.
Name: `min_tide_fraction`.

**Where it fits**: in `R/assess_water_logger_errors.R`, after the
existing `group_by(date_time) |> mutate(mean_wse = ..., sd_wse = ...,
difference_wse = ...)` step (line ~91) and before the `consensus`
data frame is built (line ~96) — so the filter applies consistently
to both the persisted `consensus` output and the per-logger
`mean_wse_diff`/`sd_wse_diff`/`n`/`ratio` summary, which are both
derived from `data` after this point.

```r
if (min_tide_fraction > 0) {
   peak_wse <- max(data$mean_wse, na.rm = TRUE)
   data <- filter(data, mean_wse >= min_tide_fraction * peak_wse)
}
```

The `min_tide_fraction > 0` guard (rather than relying on `mean_wse >=
0 * peak_wse` to be a no-op at the default) makes `0` an exact,
behavior-preserving no-op regardless of whether elevations happen to
be negative at a given site.

**Plan**:

1. `R/assess_water_logger_errors.R`: add `min_tide_fraction = 0`
   parameter; insert the filter above; update roxygen `@param`/
   `@details`.
2. `logger_recalibration/01_quantify_recalibration.R`: add a
   top-level `min_tide_fraction` variable (next to `min_depth`) and
   pass it through to `assess_water_logger_errors()`.
3. `R/rerun_recalibration.R`: add a `min_tide_fraction = 0` parameter,
   passed through the same way as `min_depth`.
4. Tag the summary/consensus CSVs with the `min_tide_fraction` value
   used (alongside the existing `site`/`deployment_date` tagging in
   `01_quantify_recalibration.R`/`rerun_recalibration()`), so a reader
   of `recalibration_summary.csv` later can tell whether/how this
   filter was applied for that run.
5. `tests/testthat/test-assess_water_logger_errors.R`: extend the
   existing 2-high-tide fixture with a third, lower-elevation common
   high tide, and add a case asserting that a `min_tide_fraction`
   high enough to exclude it drops that tide from both `summary`
   (lower `n`) and `consensus`, while `min_tide_fraction = 0`
   (default) keeps all 3 (unchanged from current behavior).
6. `lintr::lint()` the 3 changed/touched `.R` files; re-run the full
   test suite.
7. Not changing: `recalibration_report.Rmd`/`logger_detail_report.Rmd`
   — both only read already-computed/written CSVs, so nothing in them
   depends on how those CSVs were filtered upstream.

**Status**: done. See `dev/worklog.md`, 2026-12-17, for the full
change record.

**Update**: after comparing `0.7`/`0.8`/`0.9` side by side for PEG
`2025_10_28`, the user picked `0.9` as the new default (was `0`). See
`dev/worklog.md`, 2026-12-17, "Made min_tide_fraction = 0.9 the
default...".

## Phase 7 — Incorporate recalibration into the inundation-metrics regression (sketch, not started)

`logger_recalibration/` now produces a `use` column per logger per
deployment (`recalibration_summary.csv`) saying whether that logger's
elevation should get a correction (see `README.md`'s "Method"
section), but nothing reads it yet — `inundation_metrics/` still uses
each logger's raw surveyed `elevation` unconditionally. This phase is
a design sketch for wiring that in, written up for discussion/sign-off
before any code changes — not yet decided or implemented.

**Manual-review status (as of 2026-12-17): only PEG has completed the
third, manual criterion** (checking for a geographic pattern in the
bias via `map_logger_error()` — see README). PEG's
`do_not_recalibrate.csv` files reflect that review (11 serials blocked
for `2023_08_03`); no other site/deployment has a
`do_not_recalibrate.csv` yet, which today just means `blocked` is
`FALSE` for everything there -- **not** that those loggers have been
reviewed and cleared. For every site/deployment except PEG, `use ==
candidate` right now is unreviewed, not vetted. Any wiring into the
regression needs to either gate on review having happened, or the
rollout needs to happen deployment-by-deployment as each one's review
completes -- see "Open questions" below.

**Mechanism** (the arithmetic, independent of where it's wired in):
`calculate_water_surface_elevation()`
(`R/calculate_water_surface_elevation.R:34`) computes
`water_surface_elevation = elevation + depth`. A logger with
`mean_wse_diff > 0` is reading, on average, `mean_wse_diff` higher
than the consensus at common high tides -- since `depth` comes from
the sensor and isn't adjustable, the correction assumes `elevation`
is too high by that amount. So for a `use == TRUE` logger:

```r
corrected_elevation <- elevation - mean_wse_diff
```

**Decided with the user (2026-12-17, corrected after an initial
mix-up on file naming/shape, then finalized around who writes the
recalibrated file and a third flag)**: rather than
`inundation_metrics/` reading `recalibration_summary.csv` directly,
recalibration resolves to its own deployment-level data file -- same
idea as `do_not_recalibrate.csv`, not a column bolted onto the
field-data deployments file. Two new files per deployment, both
living in the deployment folder (sibling of
`<site>_<date_deployed>_deployments.csv`, *not* `analysis_dir` --
they're peer data artifacts, not analysis output):

1. **`<site>_<date_deployed>_recalibrated.csv`** -- same prefix
   convention as `deployments.csv`. Has *every* column the real
   deployments file has (confirmed header for PEG `2023_08_03`: `Map
   ID,Northings,Eastings,Elevation,Serial,Type,Water,Date
   Deployed,Time Deployed,Date Pulled,Time Pulled,Notes,Calibrated,
   Exclude`) plus one more: `Original Elevation` (space, Title Case,
   matching the existing multi-word columns like `Date Deployed`).
   `Elevation` holds the *calibrated* value; `Original Elevation`
   preserves the surveyed one. One row per logger in the deployment
   (covering every logger, not just the ones recalibration actually
   scored -- anything not corrected just repeats the original
   elevation in both columns). Structurally this is a drop-in
   replacement for `deployments.csv` -- `inundation_metrics/`'s
   resolution step picks between the two rather than reading
   elevation out of a separate narrow file and joining it on.
2. **`recalibration_parameters.yml`** -- no site/date prefix (the
   folder already scopes that; renamed from the working name
   `parameters.yml` since `recalibrate()` itself generates this file,
   so a more descriptive name earns its keep). Three flags, all
   defaulting to `false`:

   ```yaml
   no_manual_exclusion: false
   no_recalibration: false
   recalibration_complete: false
   ```

**Who writes `<site>_<date_deployed>_recalibrated.csv`, and when**
(this replaced the earlier "separate finalize step" idea -- writing
inside `recalibrate()` itself was chosen over a standalone finalize
function; revised once more on 2026-12-18 to gate the write by flag
rather than writing unconditionally):

- `recalibrate()` writes `<site>_<date_deployed>_recalibrated.csv`
  on a call **only if `recalibration_complete: true` and
  `no_recalibration: false`** -- i.e. only once a human has reviewed
  and signed off, and recalibration wasn't explicitly waived for this
  deployment. Every other call (the common case today, since only
  PEG has finished manual review) skips the write entirely -- no
  stale or premature file is produced. When it does write, it copies
  `deployments.csv` verbatim into the new file, adds `Original
  Elevation` (a copy of `Elevation`), then overwrites `Elevation`
  with `original_elevation - mean_wse_diff` for `use == TRUE`
  serials.
- `recalibrate()` also manages `recalibration_parameters.yml` itself,
  handling three cases so the file stays forward-compatible as flags
  get added over time:
  - **Missing entirely** -- create it with all three flags set to
    their defaults (`false`).
  - **Exists, but missing one or more of the three flags** -- add
    just the missing flags with their default values and write the
    file back; flags already present are left untouched.
  - **Exists with all three flags present** -- do nothing. A human's
    `recalibration_complete: true` (or either other flag) is never
    clobbered by a later rerun.
- Because the write is now gated the same way `inundation_metrics/`'s
  trust check is gated, the recalibrated file's mere existence is
  itself a reliable signal that it was reviewed and approved -- there
  is no window where the file exists but shouldn't yet be trusted.

**How the three flags are used**:

- `recalibration_complete` is the real gate: when resolution is asked
  to apply recalibration (see `apply_recalibration` below), it reads
  `recalibration_parameters.yml` and only returns
  `<site>_<date_deployed>_recalibrated.csv` if
  `recalibration_complete: true`. Otherwise it requires
  `no_recalibration: true` to fall back to `deployments.csv` --
  if neither is `true`, it errors clearly ("recalibration for this
  deployment hasn't been marked complete; set
  `recalibration_complete: true` in `recalibration_parameters.yml`
  once reviewed, or `no_recalibration: true` to use raw surveyed
  elevations").
- `no_manual_exclusion` doesn't gate the recalibrated-file write
  itself (that's `recalibration_complete` and `no_recalibration`'s
  job) -- instead it feeds a **consistency check** inside
  `recalibrate()`: if `recalibration_parameters.yml` says
  `recalibration_complete: true` but `do_not_recalibrate.csv` is
  missing *and* `no_manual_exclusion` isn't `true`, `recalibrate()`
  throws an **error** (not a warning -- this combination claims
  review is done while also showing no sign the manual
  geographic-pattern check happened, so it shouldn't be allowed to
  proceed/write silently) along the lines of "recalibration_complete
  is TRUE but no do_not_recalibrate.csv was found and
  no_manual_exclusion is not TRUE -- was the manual
  geographic-pattern review actually done?".
- `no_recalibration` is the explicit opt-out: "this deployment has no
  recalibration at all, don't look for one." Distinct from
  `recalibration_complete: false`, which means recalibration exists
  but isn't signed off yet (the common/default state for every site
  but PEG).

**One function, an opt-in parameter, not two functions**:
`resolve_deployment_file()` already has three callers --
`recalibrate()` itself (to find the raw file it corrects),
`recalibration_report.Rmd`, and `logger_detail_report.Rmd` -- so it
can't simply start returning the recalibrated file unconditionally:
`recalibrate()` must always read the raw `deployments.csv` as its own
input, never `<site>_<date_deployed>_recalibrated.csv`, or each
rerun would apply the correction on top of an already-corrected
elevation, compounding it. Resolved by adding an opt-in parameter
rather than a second function:

```r
resolve_deployment_file(site, date_deployed, apply_recalibration = FALSE)
```

- Default `FALSE` preserves today's exact behavior (raw file,
  csv-then-xlsx) -- `recalibrate()` and both `.Rmd` reports keep
  calling it unchanged, with no changes needed at those call sites.
- `01_calculate_metrics_and_combine.R` is the only caller that passes
  `apply_recalibration = TRUE`, which triggers the
  `recalibration_complete`/`no_recalibration` flag check above and
  returns the recalibrated or raw path accordingly (erroring if
  neither flag licenses a clear choice).

This means `recalibration_parameters.yml`'s absence or
`recalibration_complete: false` (the common case right now, since
manual review is only done for PEG) makes `inundation_metrics/`
hard-error for every other site/deployment rather than silently using
uncorrected elevations -- a deliberate defensive default, per the
user, rather than a silent fallback.

**Resolved (2026-12-18)**:

1. ~~Exact name/location for the new `inundation_metrics/`-side
   resolution function~~ -- no new function; `resolve_deployment_file()`
   itself gains the `apply_recalibration` parameter (see above), called
   from `01_calculate_metrics_and_combine.R` with `apply_recalibration
   = TRUE`.
2. ~~Whether `read_water_logger_deployments()` needs any change to
   tolerate the extra `Original Elevation` column~~ -- confirmed no
   change needed. It normalizes column names, checks
   `required_deployment_cols` as a *subset* (not an exact match), and
   finishes with `select(deployments, all_of(final_cols))`, which
   silently drops any extra column. `original_elevation` is simply
   ignored on read, which is fine since `elevation` already holds the
   calibrated value.

**Still open before implementing**:

1. Test coverage shape: likely covers `recalibrate()`'s gated write
   (both the write and skip-write branches), all three
   `recalibration_parameters.yml` handling cases (missing entirely,
   present-but-partial, fully present), the consistency-check error,
   and `resolve_deployment_file()`'s new `apply_recalibration` branch
   (`recalibration_complete` / `no_recalibration` / neither -> error),
   on top of its existing csv/xlsx tests.

**Parked, not part of this plan**: how (or whether) to track and
surface that recalibration was applied further downstream in
`inundation_metrics/`'s regression. The user wants reports to
eventually indicate recalibration took place, with a bit more detail
-- but not a lot of machinery for it. No mechanism chosen yet;
revisit later rather than deciding now.

**Status**: implemented (2026-12-18). See `dev/worklog.md`,
2026-12-18, for the full rundown: `R/read_recalibration_parameters.R`,
`R/write_recalibrated_deployments.R`, `resolve_deployment_file()`'s
new `apply_recalibration` parameter, `recalibrate()`'s gated write
and consistency check, the two new `pathtools` templates, and
`01_calculate_metrics_and_combine.R`'s updated call site.

Every deployment's `recalibration_complete` is still `false` (nobody
has signed off yet, including PEG -- its manual geographic-pattern
review informed `do_not_recalibrate.csv`, but that's a separate step
from marking `recalibration_complete: true`), so
`01_calculate_metrics_and_combine.R` now hard-errors for every
deployment until a human reviews and either sets
`recalibration_complete: true` (once satisfied) or
`no_recalibration: true` (to explicitly skip) in each deployment's
`recalibration_parameters.yml`. This is the deliberate defensive
default decided above, but it does mean the regression driver
produces no output at all until at least one deployment is signed
off -- worth doing before the next real run of
`01_calculate_metrics_and_combine.R`.

## Deferred (tracked, not part of this plan)

- Equivalent `pathtools` rewiring for
  `logger_recalibration/recalibrate_sites.R` — out of scope since the
  Rmd is canonical and `recalibrate_sites.R` is intentionally
  redundant with it.
- Full lidar CSF-tuning + ground-reference rollout for WEL, WES, PEG
  (no `runs.yml` entry) and OTH (no point cloud, photogrammetry DEM
  only) — needed before fill height can extend past RED.
- Deciding whether/how to apply logger-recalibration offsets to
  adjust elevations feeding the regression. The `do_not_recalibrate.csv`
  file-layout decision and its wiring into `logger_recalibration/`
  (producing `candidate`/`blocked`/`use`) are both done -- see
  `dev/worklog.md`, 2026-12-17. What's left is wiring `use` into
  `inundation_metrics/` itself: see Phase 7 above for the sketch
  (mechanism, where it could go, open questions) -- not started.
- Removing the repo-committed `inundation_metrics/Data/<SITE>/` raw
  copies once the NAS migration is confirmed complete.
