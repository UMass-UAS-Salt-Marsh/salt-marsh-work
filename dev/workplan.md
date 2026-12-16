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

| site | status |
|------|--------|
| OTH  | migrated, `2022_07_07` — working end to end |
| WEL  | migrated, `2022_10_19` — working end to end; a second deployment (Nov 2025 field data) exists on the NAS but isn't yet in a `YYYY_MM_DD` folder with `deployments.*` naming, so it isn't discovered |
| PEG  | migrated, both `2023_08_03` and `2025_10_28` — working end to end |
| RED  | migrated, `2022_09_15` — through Phase 1; not yet Phase 2 |
| WES  | migrated, both `2022_08_15` and `2025_10_21` — through Phase 1; not yet Phase 2 |
| ESS  | not started (`water_logger/` exists, empty) |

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

Done except ESS. `recalibration_report.Rmd` generalized
(site/date_deployed params, `pathtools` path resolution);
`01_quantify_recalibration.R` added as its driver and reworked to
write per-deployment output to each deployment's NAS `analysis_dir`
(no more combined repo-committed CSV). Ran clean for every migrated
deployment: OTH, WEL, RED, PEG × 2, WES × 2. See `dev/worklog.md`,
2026-12-15 entries, for full detail.

- [ ] Run ESS once its migration lands — still blocked,
  `water_logger/` is empty on the NAS.

## Phase 2 — Inundation metrics, 6 sites

- [ ] Extend `01_calculate_metrics_and_combine.R`'s site loop to
  include RED and ESS alongside OTH, WES, WEL, PEG (ESS blocked until
  its NAS migration starts; RED and WES are migrated and ready but
  haven't been run through this driver yet).
- [ ] Rename the output — `four_sites.Rds` is wrong now that it's not
  four sites. **Decision point**: proposing a name that doesn't bake
  in a site count (e.g. `sites_combined.Rds`), so it doesn't need
  renaming again as sites get added or dropped. Defaulting to the
  count-free name unless you object.
- [ ] Update `02_hydrology_regression_and_plots.Rmd` to read the
  renamed file and confirm every available site flows through the
  existing plots unchanged.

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

## Unresolved issues

1. **OTH logger count mismatch**: OTH has roughly 40 deployed loggers,
   but only 22 made it into the Phase 1 recalibration summary. Need to
   understand why so many are dropped — doesn't look fully explained
   by the usual missing-deployment-time skips.
2. **WES `2025_10_21` has notes flagging some loggers for exclusion**
   from analysis. Need a way to represent this. Proposal: an optional
   `exclude` column (0/1 or `TRUE`/`FALSE`) in the deployments file —
   if 1/`TRUE`, drop that logger's row on read in
   `read_water_logger_deployments()`. Not decided or implemented yet.

## Deferred (tracked, not part of this plan)

- Equivalent `pathtools` rewiring for
  `logger_recalibration/recalibrate_sites.R` — out of scope since the
  Rmd is canonical and `recalibrate_sites.R` is intentionally
  redundant with it.
- Full lidar CSF-tuning + ground-reference rollout for WEL, WES, PEG
  (no `runs.yml` entry) and OTH (no point cloud, photogrammetry DEM
  only) — needed before fill height can extend past RED.
- Deciding whether/how to apply logger-recalibration offsets to
  adjust elevations feeding the regression.
- Removing the repo-committed `inundation_metrics/Data/<SITE>/` raw
  copies once the NAS migration is confirmed complete.
