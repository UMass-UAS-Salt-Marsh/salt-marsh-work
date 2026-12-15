# Work plan — hydrology analysis, 5 sites

Working on branch `five-site-hydrology` (created 2026-12-15).

## Goal

Run the hydrology analysis (logger recalibration quantification +
inundation metrics + elevation regressions) on all five sites: OTH,
PEG, WEL, RED, WES. Extend the inundation-metrics regressions to
include DEM fill height (from `fill_sinks()`) as a second predictor
alongside elevation, as an indicator of surface ponding potential.

## Progress so far (2026-12-15)

Done, committed on `five-site-hydrology`:

- **Testing infrastructure added** (not part of the original plan,
  but set up along the way): `tests/testthat/`, run via
  `testthat::test_dir("tests/testthat")` or `devtools::test()`. See
  `CLAUDE.md`'s "Testing" section for the policy (add/update tests as
  code changes, no wholesale backfill).
- **Repo converted to an informal package**: `DESCRIPTION` +
  `NAMESPACE` (hand-written, not roxygen-generated) +
  `.Rbuildignore` added so `devtools::load_all()` /
  `devtools::test()` work against `R/`. Workflow directories stay
  excluded via `.Rbuildignore` and keep running exactly as before.
  `pathtools` and `VulnToolkit` got installed to
  `U:/system/R_library/4.5` as part of getting this working (were
  missing). See `README.md`'s new "In transition..." note.
- **`read_water_logger_deployments()` now accepts `.xlsx`** as well
  as `.csv` (`R/read_water_logger_deployments.R`), with a test. This
  is prerequisite work for Phase 0 below, since the data-layout
  convention decided on (next section) allows deployment info as
  either format.
- Fixed a latent bug found along the way: two unqualified `is.Date()`
  calls in `read_water_logger_deployments()` that only worked because
  another loaded package happened to attach `lubridate` as a side
  effect.

Not started yet: everything else below (Phase 0's `paths.yml`
scaffolding is next).

## Data-layout convention (decided 2026-12-15, supersedes the stalled
migration doc)

Per-site NAS layout is `U:/projects/uas_veg/sites/<site>/water_logger/
<date_deployed>/{uncalibrated,calibrated}/`, where `<date_deployed>` is
`YYYY_MM_DD` (not a date range, as the old stalled-migration doc had
it). Within `calibrated/`:

- Raw/calibrated logger files keep whatever name and format the
  logger software delivered them in — no enforced renaming. Code
  should glob/pattern-match within the folder rather than assume an
  exact filename (this is already how `calculate_inundation_metrics()`
  finds calibrated files today).
- `<site>_<date_deployed>_deployment_info.csv` **or** `.xlsx` is the
  one exactly-named file per deployment (hence the xlsx-reading work
  above).

The user is moving files into this layout manually, independently of
this repo/plan; see "Context" below for how that gates each site.

## Context / decisions already made with the user (2026-12-14)

- **PEG water-logger data** doesn't exist yet in the repo or on the
  NAS (`U:/projects/uas_veg/sites/peg/water_logger/` is an empty
  placeholder folder, same as for RED/OTH/WES/WEL). The user is
  moving a stalled data migration along independently, outside this
  plan/repo, to get raw logger files for all five sites into the
  canonical `U:/projects/uas_veg/sites/<site>/water_logger/` NAS
  layout (mirroring how lidar point clouds are already organized).
  **This plan's job is to make the code resolve paths against that
  canonical layout** (via `pathtools`, like the lidar pipeline
  already does) — not to perform the data migration itself. Until a
  given site's data lands there, that site stays blocked.
- **Fill-height / ground-raster readiness**: only RED (`rr`) has a
  finished, validated lidar ground raster (`lidar/runs.yml`). WEL,
  WES, and PEG have no `runs.yml` entry yet (no CSF tuning or
  ground-reference decision done); OTH has no raw point cloud at all
  (photogrammetry DEM only). Doing the full lidar rollout for those
  four sites is real, separate work (this is what
  `dev/rollout_workplan.md` was tracking, now stale). **Decision**:
  this plan wires up fill height for RED first; extending it to the
  other four sites is deferred to a follow-on (tracked in
  `dev/backlog.md` once this plan closes), not blocking this round.
- **Logger recalibration**: quantify only for now. Run it across all
  five sites and report the per-logger offset/SD, but do **not** wire
  recalibrated elevations into the inundation-metrics regression yet
  — whether/how to apply any correction is a separate decision made
  after seeing the numbers.

## Phase 0 — Path infrastructure for hydrology data

Currently `inundation_metrics/01_calculate_metrics_and_combine.R`
(lines 23–34) hardcodes `selected_sites <- c("RED", "OTH", "WES",
"WEL")` and a parallel hand-typed `deployment_file_name` vector,
reading from repo-committed copies under `inundation_metrics/Data/
<SITE>/`. `logger_recalibration/recalibrate_sites.R` (lines 33–38)
duplicates the same pattern.

- [ ] Add `inundation_metrics/paths.yml`, a `pathtools` path scheme
  mirroring `lidar/paths.yml`'s structure (roots block + templates),
  reusing the existing `sites_data_root: "U:/projects/uas_veg/sites"`
  root. Templates needed, matching the data-layout convention decided
  above:
  - `calibrated_dir` → `{@sites_data_root}/{site}/water_logger/
    {date_deployed}/calibrated` (files inside keep their native
    name/format — glob within this folder, don't template individual
    filenames)
  - `deployment_info` → `{@sites_data_root}/{site}/water_logger/
    {date_deployed}/calibrated/{site}_{date_deployed}_deployment_info.{ext}`
    where `ext` is `csv` or `xlsx` — needs whatever `pathtools`'
    mechanism is for trying alternate extensions (check its docs/
    other usages), or a small wrapper that tries both.
  - Still open: what `date_deployed` value to pass for each site
    until files actually land — this template can't be exercised for
    real until at least one site's migration completes.
  - **Decision point** (unresolved): separate
    `inundation_metrics/paths.yml` vs. folding into `lidar/paths.yml`
    since the `sites_data_root` root overlaps — proposing separate
    files (topics are organizationally distinct per `CLAUDE.md`),
    loaded independently per pipeline. Flag if you'd rather share one
    scheme.
- [ ] Update `01_calculate_metrics_and_combine.R` and
  `logger_recalibration/recalibrate_sites.R`/`recalibration_report.Rmd`
  to resolve `calibrated_dir` / `deployment_file` via
  `pathtools::get_path()` against this scheme, looping over all 5
  sites. For a site whose data hasn't landed on the NAS yet, skip it
  with a `message()` (matching the `tryCatch`-and-fall-back pattern
  `get_run_config()` uses in the lidar pipeline) rather than erroring
  the whole run.
- [ ] Leave the existing `inundation_metrics/Data/<SITE>/` repo
  copies in place and unreferenced once the switchover lands, pending
  a separate decision on removing them (not this plan's call — your
  migration is independent).

## Phase 1 — Logger recalibration, quantify across 5 sites

- [ ] Generalize `logger_recalibration/recalibration_report.Rmd` (the
  canonical/latest one per `logger_recalibration/README.md`) to take
  `site` as a parameter and loop/iterate over all 5 sites instead of
  the current single hand-edited site.
- [ ] Run it for RED, OTH, WES, WEL now; PEG once Phase 0's data
  dependency is satisfied.
- [ ] Produce a combined summary (mean WSE-diff and SD per logger,
  per site) for your review. No elevation adjustment applied.

## Phase 2 — Inundation metrics, 5 sites

- [ ] Extend `01_calculate_metrics_and_combine.R`'s site loop to
  include PEG (blocked on Phase 0 data landing) alongside RED, OTH,
  WES, WEL.
- [ ] Rename the output — `four_sites.Rds` is wrong once PEG is
  included. **Decision point**: proposing `five_sites.Rds`, or a
  name that doesn't bake in a site count (e.g.
  `sites_combined.Rds`) so it doesn't need renaming again later. Say
  which you'd prefer; defaulting to the count-free name unless you
  object.
- [ ] Update `02_hydrology_regression_and_plots.Rmd` to read the
  renamed file and confirm all 5 sites flow through the existing
  plots unchanged.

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

## Deferred (tracked, not part of this plan)

- Full lidar CSF-tuning + ground-reference rollout for WEL, WES, PEG
  (no `runs.yml` entry) and OTH (no point cloud, photogrammetry DEM
  only) — needed before fill height can extend past RED.
- Deciding whether/how to apply logger-recalibration offsets to
  adjust elevations feeding the regression.
- Removing the repo-committed `inundation_metrics/Data/<SITE>/` raw
  copies once the NAS migration is confirmed complete.
