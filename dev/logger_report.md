Plan: per-logger drill-down report

**Status: implemented, 2026-12-16.** See `dev/worklog.md`, 2026-12-16,
"Implemented the per-logger drill-down report", for the full change
record (what landed, how it was verified). See also the earlier
2026-12-16 entries for the recalibration-report simplification and
bug fixes this builds on.

## Context

The recalibration report (`logger_recalibration/recalibration_report.Rmd`)
shows one aggregated mean/SD/ratio per logger, which is enough to flag
an anomalous logger but not to diagnose it -- you can't see *when*
in the deployment the offset happened or whether it drifted, jumped,
or was constant. The user wants to drill into one flagged logger's
full time series.

Discussed and rejected two heavier options:

- A Shiny app -- more interactive, but a new dependency/runtime, and
  overkill for "investigate specific anomalies this report already
  flagged" rather than continuous exploration.
- A `recalibration_detail.csv` with one row per logger per common
  high tide, written by `01_quantify_recalibration.R` -- would let a
  per-logger report just filter by serial, but the file grows with
  `n_loggers x n_tides` and duplicates the consensus `mean_wse`/
  `sd_wse` once per logger.

**Decided with the user**: persist only the per-date_time *consensus*
(`mean_wse`, `sd_wse` across all loggers at each common high tide --
one row per tide, not per logger per tide) as a second small output
from `01_quantify_recalibration.R`. The per-logger report then reads
just that one logger's own calibrated file plus the saved consensus,
and computes the difference on the fly. This keeps the heavy
"read every logger's file" work in `01` (already done once there) and
keeps the new output small regardless of logger count.

**Also decided**: the full-deployment depth plot (Plot 1 below) uses
`dygraphs` instead of `ggplot2`, for drag-to-zoom + a range-selector
overview -- confirmed feasible: `dygraphs` and `xts` are both
installed, and it's an htmlwidget like the `leaflet` map
`map_logger_error()` already embeds in this same report family, so it
knits into self-contained HTML the same way. This needs the
*official* (un-padded) common high tide instants persisted too, since
marking every point in `consensus$date_time` (which includes the ±2
10-minute padding points around each official tide, from
`find_common_high_tides()`) would clutter a `dyEvent()` overlay --
see step 3 below.

## Plan

### 1. `R/assess_water_logger_errors.R` -- expose the per-tide consensus

Currently (`R/assess_water_logger_errors.R:78-99`) the function computes
a per-`date_time` `mean_wse`/`sd_wse`/`difference_wse` for every
logger reading, then immediately collapses it to a per-`serial`
summary (`logger_data`) and returns only that (`return(data)` at
line 135). The per-`date_time` consensus is computed but discarded.

Change:

- Right after the `group_by(date_time) |> mutate(mean_wse = ..., sd_wse = ..., difference_wse = ...)`
  step (current lines 78-85), capture the distinct per-tide consensus
  into its own variable:
  ```r
  consensus <- data |>
     distinct(date_time, mean_wse, sd_wse) |>
     arrange(date_time)
  ```
- Keep the rest of the function (the `dropped_due_to_depth` logger
  re-add, `missing_serials` check, messages) unchanged -- it all
  operates on the per-serial summary, not on `consensus`.
- Change the return value (line 135) from `return(data)` to
  `return(list(summary = data, consensus = consensus))`.
- Update the roxygen `@return` (currently line 16: "A data frame
  combining water surface elevation and logger stats for all valid
  files.") to document the new list shape.

**Breaking change, one caller**: `recalibration_report.Rmd` no longer
calls this function directly (it reads `recalibration_summary.csv`
instead, per the simplification done earlier today), so the only
caller to update is `01_quantify_recalibration.R`.

### 2. `tests/testthat/test-assess_water_logger_errors.R` -- update for the new return shape

The existing test (added earlier today) does
`result <- assess_water_logger_errors(...)` and indexes
`result[result$serial == "11111111", ]` directly. Update to
`result$summary[result$summary$serial == "11111111", ]`, and add a
new assertion on `result$consensus`: for the fixture's 2 common high
tides, `consensus` should have exactly 2 rows (one per `date_time`),
with `mean_wse` matching the hand-computed values from the plan
discussion (11 and 11.5) and `sd_wse` matching
(`sd(c(10, 12))` and `sd(c(11, 12))`).

### 3. `logger_recalibration/01_quantify_recalibration.R` -- write the consensus CSV

In the per-deployment `tryCatch` block (`01_quantify_recalibration.R:54-71`):

- Change `d <- assess_water_logger_errors(...)` to
  `results <- assess_water_logger_errors(...)`, and have the
  `tryCatch`'s return value be
  `list(spatial = prep_spatial_data(results$summary, deployments), consensus = results$consensus)`
  instead of bare `spatial`.
- After the `tryCatch` (currently line 73's
  `if (is.null(spatial)) next`), unpack:
  `if (is.null(result)) next`, then
  `spatial <- result$spatial; consensus <- result$consensus`.
- Tag `consensus` with `site`/`deployment_date` the same way
  `spatial` already is (lines 75-76), for consistency.
- Add an `is_official` logical column marking which rows are
  official high tides rather than the ±2 padding points around them:
  `consensus$is_official <- consensus$date_time %in% tides$official_common_high_tides_clean`.
  `tides` (from `find_common_high_tides()`, line 61) already computes
  `official_common_high_tides_clean` -- it's just not used downstream
  currently, so this needs no new computation, only persisting a
  field already in hand. (A handful of official instants could in
  principle have no surviving logger reading at exactly that
  timestamp after depth-filtering, and so be absent from `consensus`
  entirely -- harmless, they just won't get marked; no row ever has a
  dangling `is_official = TRUE` with no data.)
- Write it next to `recalibration_summary.csv` (lines 81-87):
  `readr::write_csv(consensus, file.path(analysis_dir, "recalibration_consensus.csv"))`.

### 4. New `logger_recalibration/logger_detail_report.Rmd`

Parameterized by `site`, `date_deployed`, and `serial` (one more
param than `recalibration_report.Rmd`). Structure, closely mirroring
`recalibration_report.Rmd`'s existing setup:

- **Setup chunks**: same library loads, `pathtools::set_path_scheme()`,
  `sites.txt`/`type_synonyms.txt` lookups, param-to-object assignment
  as `recalibration_report.Rmd:11-64`, plus `library(dygraphs)` and
  `library(xts)` for Plot 1.
- **Process-data chunk**:
  - Resolve `calibrated_dir`, `deployment_file`, `deployments` (same
    calls as the main report).
  - Resolve `analysis_dir`; read `recalibration_summary.csv` and
    `recalibration_consensus.csv`. `stop()` with a message pointing at
    `01_quantify_recalibration.R` if either is missing (same pattern
    as the main report's existing CSV-missing check).
  - Look up this `serial`'s row in the summary table; `stop()` with a
    clear message if not found (covers typos, and loggers excluded as
    `Baro` or via the deployment file's `Exclude` column).
  - Find this logger's own calibrated file: filter
    `list.files(calibrated_dir, pattern = logger_data_file_pattern, full.names = TRUE)`
    to the one whose basename starts with `serial` (same matching
    convention `find_common_high_tides()`/`assess_water_logger_errors()`
    use). `stop()` if zero or more than one match.
  - Full-deployment series: `process_logger(file, deployments)` (all
    readings in the deployment window, unwindowed -- not just the
    first two days like the main report's plot).
  - Tide-matched series:
    `calculate_water_surface_elevation(file, consensus$date_time, deployments)`.
    No need to recompute `find_common_high_tides()` -- the saved
    `consensus$date_time` values *are* the common-high-tide timestamps
    (every logger's tide-matched data, after depth filtering, lands
    only at those times, so `consensus`'s distinct `date_time`s
    reconstruct the same set). This also skips `find_common_high_tides()`'s
    own I/O (reading the 5 lowest-elevation loggers' full files),
    which the main report still has to do for its own plots.
  - Join the tide-matched series to `consensus` by `date_time`;
    compute `difference_wse = water_surface_elevation - mean_wse` and
    `n_sd = difference_wse / sd_wse` on the fly.
- **Header/summary**: site name, serial, type, elevation, lat/lon,
  deployed/pulled window (from `deployments`), plus this logger's
  `mean_wse_diff`/`sd_wse_diff`/`ratio`/`n` (from
  `recalibration_summary.csv`).
- **Plot 1 -- full-deployment depth, zoomable (`dygraphs`)**: this
  logger's entire depth record (from the unwindowed `process_logger()`
  output), built as an `xts::xts(depth, order.by = date_time)` object
  and passed to `dygraphs::dygraph()`. Adds `dyRangeSelector()` (the
  draggable overview strip for zoom/pan) and one `dyEvent()` per
  *official* high tide -- `consensus$date_time[consensus$is_official]`
  -- rather than every padded point, to keep the overlay readable.
  Replaces the earlier plan's static wide ggplot; the zoom/pan
  interaction makes a fixed plot width/window moot (decision point 3
  below is now resolved by this choice).
- **Plot 2 -- difference from consensus over time**: `difference_wse`
  (or `n_sd`) vs. `date_time`, one point per common high tide -- the
  actual anomaly-spotting view (drift, step change, isolated
  outliers), which the aggregated mean/SD in the main report can't
  show.
- **Detail table**: `date_time`, `depth`, `water_surface_elevation`,
  `mean_wse`, `sd_wse`, `difference_wse`, `n_sd` for this logger, for
  exact inspection.

### 5. Ad hoc invocation

Unlike `recalibration_report.Rmd` (always batch-rendered for every
migrated site/deployment by `02_render_recalibration_reports.R`),
this report is requested per flagged logger, not for every logger
every time. Proposed: a small unnumbered script,
`logger_recalibration/render_logger_detail.R`, with `site`,
`date_deployed`, and `serial` as variables at the top to edit before
sourcing, calling `rmarkdown::render()` with
`output_file = paste0("logger_detail_", serial, ".html")` into the
same `analysis_dir`. Not part of the `01`/`02` numbered sequence
since it's not a batch step.

### 6. `DESCRIPTION` -- declare the new dependencies

Add `dygraphs` and `xts` to `Imports:` (alongside `leaflet`, the
other htmlwidget already listed there).

### 7. Verification

- `lintr::lint()` on `R/assess_water_logger_errors.R`,
  `logger_recalibration/01_quantify_recalibration.R`, and
  `logger_recalibration/render_logger_detail.R`.
- Full test suite (`testthat::test_dir("tests/testthat")`, with
  `tidyverse` attached).
- Re-run `01_quantify_recalibration.R` for all 6 sites/8 deployments;
  confirm `recalibration_consensus.csv` appears alongside
  `recalibration_summary.csv` in each `analysis_dir`, with the
  expected row count (one per common high tide) and a sensible mix
  of `is_official` `TRUE`/`FALSE` values.
- Render `logger_detail_report.Rmd` for at least one real logger
  (e.g. pick one from `wel`/`2022_10_19`) and confirm it knits clean,
  including the `dygraphs` widget (zoom/pan + official-tide event
  marks) actually works in the rendered HTML.

## Decision points for sign-off

1. **Return-shape change to `assess_water_logger_errors()`** (bare
   data frame -> `list(summary, consensus)`) -- confirm OK given it's
   a breaking change to that function's contract, even though only
   one caller needs updating.
2. **File naming**: `recalibration_consensus.csv` next to
   `recalibration_summary.csv`, and `render_logger_detail.R` as an
   unnumbered ad hoc script (vs. e.g. `03_render_logger_detail.R` if
   you'd rather keep it in the numbered sequence for discoverability).
