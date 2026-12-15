# Work plan — hydrology analysis, now 6 sites

Working on branch `five-site-hydrology` (created 2026-12-15; branch
name predates the 6-site update below, not renamed mid-plan).

## Goal

Run the hydrology analysis (logger recalibration quantification +
inundation metrics + elevation regressions) on all six sites: OTH,
PEG, WEL, RED, WES, ESS. Extend the inundation-metrics regressions to
include DEM fill height (from `fill_sinks()`) as a second predictor
alongside elevation, as an indicator of surface ponding potential.

**Update (2026-12-15, site list change)**: ESS is now in the standard
site set and OTH is being deprioritized going forward -- but since
OTH is already migrated and working, keep running it for now rather
than tearing it back out. So the working site list for this plan is
all 6: RED, OTH, WES, WEL, PEG, ESS -- ESS is new and not migrated
yet (see migration status below), so it's currently a no-op in every
loop that discovers sites from the NAS, same as RED/WES were earlier
today before their data landed.

## Progress so far (2026-12-15)

Done on `five-site-hydrology`:

- **Canonical northing/easting naming decided**: singular `easting`/
  `northing`, not plural, per the user's explicit preference. Survey
  of real input files found plural is actually more common in the
  raw data (all 4 legacy sites' array sheets, plus PEG's
  `2023_08_03` sheet, use `Northings`/`Eastings`; only PEG's
  `2025_10_28` sheet uses singular `Northing`/`Easting` — likely just
  an inconsistency in that one spreadsheet, not a deliberate new
  convention). Canonical form is a separate choice from input
  prevalence, so this doesn't change which inputs are supported —
  `read_water_logger_deployments()` still accepts both, now
  normalizing plural to singular (flipped from the prior
  singular-to-plural normalization). Propagated the singular
  convention through `calculate_inundation_metrics()`'s
  `deployments2` join and `R/spatial_plotting.R`'s
  `prep_spatial_data()` (the one function there that reads
  `easting`/`northing` directly), since both consume
  `read_water_logger_deployments()`'s output. Added a
  `tests/testthat/test-spatial_plotting.R` test for
  `prep_spatial_data()` (previously untested). Left the rest of
  `spatial_plotting.R`'s pre-existing lint debt alone — it's other
  functions than the one touched, untested, and "another
  collaborator's" exploratory code per `CLAUDE.md`, so a full
  mechanical reformat felt like more risk than this change
  warranted. Also noticed (not fixed): `plot_logger_error()`
  references `Eastings`/`Northings` (capitalized, plural) columns
  that don't exist in its input `d` regardless of this naming
  decision — a pre-existing, unrelated bug.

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
- **Phase 0 done for `01_calculate_metrics_and_combine.R`** (the
  `logger_recalibration/` half of Phase 0 is deferred to Phase 1 --
  see note there): added `inundation_metrics/paths.yml`,
  `R/list_deployment_dates.R`, and `R/resolve_deployment_file.R`;
  rewrote the driver to resolve paths via `pathtools` and loop over
  all 5 sites x every deployment date found per site, skipping
  (via `message()`) a site with no NAS data yet or a single
  deployment that errors (e.g. a mid-migration folder whose
  deployment file isn't renamed to convention yet), rather than
  failing the whole run.
- **Found and fixed while verifying Phase 0 against real PEG data**
  (none of these were anticipated in the original plan):
  - `read_water_logger_data()` only read `.xlsx` via `read_excel()`;
    PEG's calibrated files are all `.csv` (same HOBOware header
    layout, different export format). Added a csv-reading branch.
  - PEG's depth column is sometimes labeled `"Water Level, meters"`
    rather than `"Sensor Depth"` -- confirmed by value range (tracks
    near 0 regardless of each logger's platform elevation, unlike an
    absolute elevation would) that it's the same depth-above-sensor
    quantity under HOBOware's other barometric-compensation label.
    Added `water_level` to `alternative_depth_names`.
  - `read_water_logger_deployments()` required `northings`/`eastings`;
    PEG's 2025_10_28 deployment file uses singular
    `Northing`/`Easting`. Added the same singular-to-plural rename
    already used for `Serial`/`Serial #`.
  - `calculate_inundation_metrics()`'s per-logger skip logic was
    broken (typo `skkipped` instead of `skipped`, and `serial_number`
    referenced before assignment): a logger that failed to read
    didn't actually get skipped, it silently reused the previous
    iteration's stale `data`, corrupting the result with a duplicate/
    wrong row instead of a clean drop. Fixed; now skipped loggers are
    tracked by serial and correctly excluded.
  - Added a clear `stop()` in `read_water_logger_data()` for a logger
    with a missing deployed/pulled date or time (a blank "Time
    Deployed"/"Time Pulled" cell in the deployment sheet -- a real
    data-entry gap, not a code bug) instead of letting it crash
    deep in `VulnToolkit`-adjacent logic with a cryptic
    "missing value where TRUE/FALSE needed".
  - Ran `lintr::lint()` on every changed/new R file per `CLAUDE.md`
    and fixed all hits (the pre-existing files had many pre-existing
    style violations, not just ones on touched lines).
  - Verified end-to-end against real PEG data (both deployments):
    40 + 38 = 78 rows combined, matching expected logger counts minus
    cleanly-skipped loggers with missing deployment times.

Not started yet: Phase 1's `logger_recalibration/` path-resolution
work, and everything in Phase 2 onward.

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
- `<site>_<date_deployed>_deployments.csv` **or** `.xlsx` is the
  one exactly-named file per deployment (hence the xlsx-reading work
  above). Renamed from `deployment_info` to `deployments` 2026-12-15
  after PEG's migration landed with that name already.
- A site can have **multiple deployment folders** (multiple
  `<date_deployed>` dates) — PEG now has two (`2023_08_03`,
  `2025_10_28`). Decision (2026-12-15): process every deployment
  folder found for a site, run `calculate_inundation_metrics()` per
  deployment, and stack the results with a `deployment_date` column
  added, rather than picking just one.

The user is moving files into this layout manually, independently of
this repo/plan; see "Context" below for how that gates each site.

**Update (2026-12-15, data migration status check)**: three sites now
ingest cleanly end-to-end via the canonical NAS layout, verified by
running the real production driver:

- **PEG** — `2023_08_03` (40/40 loggers) and `2025_10_28` (38/41; 3
  loggers cleanly skipped for a genuinely blank deployed/pulled time
  in the deployment sheet, not a path issue).
- **OTH** — `2022_07_07` (41/41 loggers). Was mid-migration earlier
  today (deployment file not yet renamed to convention, one logger's
  calibrated file had a stray second sheet with a mismatched header);
  both fixed by the user and reverified.
- **WEL** — `2022_10_19` (41/41 loggers). Was mid-migration earlier
  today (deployment file missing the `wel_` prefix); fixed by the
  user and reverified.

`inundation_metrics/Data/four_sites.Rds` has been regenerated and
committed to reflect this (160 rows: OTH 41, WEL 41, PEG 78).

**Update (2026-12-15, later -- RED migrated, WES partially, ESS not
started)**: checked the NAS again later in the day, since the user
said RED and WES should both be migrated now:

- **RED (`rr`)** — genuinely migrated: `water_logger/2022_09_15/` has
  `calibrated/`, `uncalibrated/`, and `rr_2022_09_15_deployments.csv`,
  matching the canonical layout exactly. Not yet run through the
  pipeline end-to-end (that's next, alongside Phase 2).
- **WES** — a deployment's worth of data exists at
  `water_logger/2025/` (with its own `calibrated/`, `uncalibrated/`,
  and `wes_2025_10_21_deployments.csv` inside), but the *folder* is
  named `2025`, not `2025_10_21` -- `list_deployment_dates()` only
  matches `YYYY_MM_DD` folder names, so this deployment won't be
  auto-discovered until the user renames that one folder. Same class
  of mid-migration fix as OTH/WEL had earlier today -- flagging it,
  not fixing it (that's NAS reorganization, the user's side of this
  plan).
- **ESS** — `water_logger/` exists but is completely empty. Not
  started.

Still blocked: **WES** (pending the folder rename above) and **ESS**
(not started).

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
  sites and report the per-logger offset/SD, but do **not** wire
  recalibrated elevations into the inundation-metrics regression yet
  — whether/how to apply any correction is a separate decision made
  after seeing the numbers.

**Decisions (2026-12-15, later -- output location and per-deployment
independence, revisiting Phase 1)**:

- **Recalibration outputs live per-deployment, on the NAS, near the
  source data** — not combined across deployments, and not committed
  into the repo. `recalibration_summary.csv` (and anything similar
  added later) belongs at
  `{water_logger_root}/{date_deployed}/analysis/`, a sibling
  directory to that deployment's existing `calibrated/` and
  `uncalibrated/` — fully self-contained per deployment, no filename
  collisions, no `site`/`deployment_date` tagging needed since the
  path itself scopes it. This needs a new `analysis_dir` template in
  `inundation_metrics/paths.yml` (`{@deployment_dir}/analysis`).
  **Supersedes** what Phase 1 actually did below (wrote one combined
  `logger_recalibration/Data/recalibration_summary.csv` into the
  repo, stacking every site/deployment into one file) — that needs
  reworking; see the new Phase 1 follow-up task.
- **Inundation metrics (Phase 0/2) stays as originally decided —
  unreversed**: a site's multiple deployments still stack into one
  combined table per site (tagged by `deployment_date`), one shared
  path per site. The "independent deployments" discussion was about
  recalibration's output location specifically, not about reopening
  Phase 0's stacking decision. Phase 0 and Phase 2 need no changes
  from this.

## Phase 0 — Path infrastructure for hydrology data

Currently `inundation_metrics/01_calculate_metrics_and_combine.R`
(lines 23–34) hardcodes `selected_sites <- c("RED", "OTH", "WES",
"WEL")` and a parallel hand-typed `deployment_file_name` vector,
reading from repo-committed copies under `inundation_metrics/Data/
<SITE>/`. `logger_recalibration/recalibrate_sites.R` (lines 33–38)
duplicates the same pattern.

- [x] Add `inundation_metrics/paths.yml`, a `pathtools` path scheme
  mirroring `lidar/paths.yml`'s structure (roots block + templates),
  with its own `sites_data_root: "U:/projects/uas_veg/sites"` root
  (kept separate from `lidar/paths.yml`, decided below). Templates:
  `water_logger_root`, `deployment_dir`, `calibrated_dir`,
  `uncalibrated_dir`, `deployment_file_csv`/`deployment_file_xlsx`
  (tried in turn by `resolve_deployment_file()`, since `pathtools`
  has no alternate-extension mechanism). `date_deployed` is
  deliberately not enumerated as a parameter -- a site can have
  multiple deployment dates (PEG has `2023_08_03` and `2025_10_28`),
  discovered on disk per site via `list_deployment_dates()`.
  - **Decided (2026-12-15)**: separate `inundation_metrics/paths.yml`,
    not folded into `lidar/paths.yml`, even though `sites_data_root`
    is duplicated between them — topics stay organizationally
    distinct per `CLAUDE.md`.
- [x] Update `01_calculate_metrics_and_combine.R` to resolve
  `calibrated_dir` / `deployment_file` via `pathtools::get_path()`
  against this scheme, looping over all 5 sites **and all deployment
  dates found for each site**, combining results with a
  `deployment_date` column added. A site with no NAS data yet, or a
  single deployment whose resolution/processing errors (e.g. a
  mid-migration folder not yet renamed to convention), is skipped via
  `message()` rather than failing the whole run.
- [ ] **Deferred to Phase 1**: do the equivalent update for
  `logger_recalibration/recalibrate_sites.R`/`recalibration_report.Rmd`
  — folded in there since Phase 1 already generalizes
  `recalibration_report.Rmd` to loop over sites, and doing the
  pathtools rewiring twice (once now, once during that
  generalization) would be redundant.
- [x] Leave the existing `inundation_metrics/Data/<SITE>/` repo
  copies in place and unreferenced — the new driver no longer reads
  them at all (it resolves everything via `pathtools` against the
  NAS layout now). Removing them is still a separate decision, not
  this plan's call.

## Phase 1 — Logger recalibration, quantify across 5 sites

- [x] Generalize `logger_recalibration/recalibration_report.Rmd` (the
  canonical/latest one per `logger_recalibration/README.md`) to take
  `site` (now the lowercase pathtools code, e.g. `"wel"`) and
  `date_deployed` as params, resolving `calibrated_dir` /
  `deployment_file` via `inundation_metrics/paths.yml` and
  `resolve_deployment_file()` (same pattern as Phase 0's
  `01_calculate_metrics_and_combine.R`) instead of the old hardcoded
  `inundation_metrics/Data/<SITE>/` paths and hand-typed
  `deployment_file_name` vector. `recalibrate_sites.R` is untouched
  (not in scope -- the Rmd is the canonical/latest script per the
  README, and the two are already "intentionally redundant").
- [x] Added `logger_recalibration/01_quantify_recalibration.R`, a
  driver mirroring `01_calculate_metrics_and_combine.R`'s loop/skip
  pattern: loops over all 5 sites x every deployment date
  `list_deployment_dates()` finds, calling `find_common_high_tides()`
  / `assess_water_logger_errors()` / `prep_spatial_data()` directly
  (same 3-call chain the Rmd uses -- kept as a separate literal call
  chain rather than a new shared function, consistent with this
  topic's existing "intentionally redundant" scripts per
  `logger_recalibration/README.md`). A site/deployment with no data or
  a processing error is skipped via `message()`, not fatal.
- [x] Ran it for OTH, WEL, and both PEG deployments (RED and WES still
  have no NAS water-logger data -- see "Still blocked" above, this is
  unchanged from Phase 0). Verified the generalized Rmd itself
  end-to-end too (via `knitr::purl()` + direct execution, since this
  shell has no pandoc to actually knit HTML -- the person should
  confirm `rmarkdown::render()` works in RStudio, which normally
  bundles pandoc).
- [x] **Found and fixed while verifying** (none anticipated in the
  original plan -- all pre-existing bugs predating this round, only
  surfaced because PEG is csv-based and partly has data-entry gaps):
  - `find_common_high_tides()` and `assess_water_logger_errors()` (its
    module-level `logger_data_file_pattern`) only matched `_cal.xlsx`
    filenames -- broke for PEG's `.csv` exports entirely, and for
    PEG's `2023_08_03` deployment specifically (calibrated files there
    are named `<serial>_calSalt.csv`, not `<serial>_cal.csv`). Fixed
    both to match on the leading 8-digit serial number only, same
    convention `read_water_logger_data()` already uses, rather than
    assuming a fixed suffix.
  - `recalibration_report.Rmd`'s "high tides all loggers" chunk did
    `start <- min(deployments$date_time_deployed)` with no `na.rm`;
    PEG's `2025_10_28` deployment has 3 loggers with a blank deployed
    time (same data-entry gap Phase 0 already found and skips
    elsewhere), which made `min()` return `NA` and silently emptied
    the whole plot's data. Added `na.rm = TRUE`.
- [x] Produced the combined summary (mean WSE-diff and SD per logger,
  per site/deployment) for review:
  `logger_recalibration/Data/recalibration_summary.csv` (138 logger
  rows: OTH 22, WEL 38, PEG `2023_08_03` 40, PEG `2025_10_28` 37 -- not
  all loggers per deployment make it into the summary; the function
  chain drops loggers with too few high-tide observations above
  `min_depth`, separately from Phase 0's missing-deployment-time
  skips). Aggregated per site/deployment:

  | site | deployment_date | n_loggers | mean_abs_diff | mean_sd |
  |------|------------------|-----------|---------------|---------|
  | OTH  | 2022_07_07       | 22        | 0.0324        | 0.0293  |
  | WEL  | 2022_10_19       | 38        | 0.0267        | 0.0226  |
  | PEG  | 2023_08_03       | 40        | 0.0461        | 0.0244  |
  | PEG  | 2025_10_28       | 37        | 0.0538        | 0.0252  |

  No elevation adjustment applied -- quantify only, per the
  2026-12-14 decision above.

- [ ] **Follow-up (2026-12-15, supersedes the item above's output
  location)**: rework where the summary lands, per the new decision
  recorded above -- per-deployment, on the NAS, not combined in the
  repo:
  - Add an `analysis_dir` template to `inundation_metrics/paths.yml`
    (`{@deployment_dir}/analysis`), a sibling of `calibrated_dir`/
    `uncalibrated_dir`.
  - Change `01_quantify_recalibration.R` to write each
    site/deployment's `spatial` result to its own
    `recalibration_summary.csv` under that deployment's
    `analysis_dir`, instead of rbinding everything into one table.
  - Decide how the cross-site "for review" view still gets produced
    now that there's no single combined file to read -- e.g. the
    driver prints/returns an in-memory combined view without writing
    it anywhere, or it's left as an ad hoc read of the per-deployment
    files when wanted. Not decided yet.
  - Remove the now-superseded `logger_recalibration/Data/
    recalibration_summary.csv` committed to the repo (and the
    `logger_recalibration/Data/` directory it lives in, if nothing
    else ends up there) once the per-deployment version replaces it.
  - Also run RED's `2022_09_15` deployment through this once reworked
    -- it's migrated now (see migration status above) but hasn't been
    run through recalibration yet.

## Phase 2 — Inundation metrics, 6 sites

- [ ] Extend `01_calculate_metrics_and_combine.R`'s site loop to
  include ESS alongside RED, OTH, WES, WEL, PEG (ESS blocked until
  its NAS migration starts; WES blocked until its one deployment
  folder is renamed to convention -- see migration status above). PEG
  is already in the loop (Phase 0 covered it); RED now has migrated
  data (`2022_09_15`) but hasn't been run through this driver yet.
- [ ] Rename the output — `four_sites.Rds` is wrong now that it's not
  four sites. **Decision point**: proposing a name that doesn't bake
  in a site count (e.g. `sites_combined.Rds`), so it doesn't need
  renaming again as sites get added or dropped (already happened once
  today, with OTH/ESS). Defaulting to the count-free name unless you
  object.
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

## Deferred (tracked, not part of this plan)

- Full lidar CSF-tuning + ground-reference rollout for WEL, WES, PEG
  (no `runs.yml` entry) and OTH (no point cloud, photogrammetry DEM
  only) — needed before fill height can extend past RED.
- Deciding whether/how to apply logger-recalibration offsets to
  adjust elevations feeding the regression.
- Removing the repo-committed `inundation_metrics/Data/<SITE>/` raw
  copies once the NAS migration is confirmed complete.
