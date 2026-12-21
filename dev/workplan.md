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
`YYYY_MM_DD`. Within a deployment folder:

- Raw/calibrated logger files keep whatever name and format the
  logger software delivered them in — no enforced renaming. Code
  glob/pattern-matches within the folder rather than assuming an
  exact filename.
- `<site>_<date_deployed>_deployments.csv` **or** `.xlsx` is the one
  exactly-named file per deployment.
- A site can have multiple deployment folders (PEG and WES each have
  two).

**Decisions**:

- Inundation metrics stacks every deployment found for a site into
  one combined table per site, tagged by `deployment_date` — one
  shared path per site.
- Logger recalibration outputs live **per deployment, on the NAS,
  near the source data** — `{water_logger_root}/{date_deployed}/
  analysis/`, a sibling of `calibrated/`/`raw/`. Not combined across
  deployments, not committed to the repo.

The user is migrating data into this layout manually, independently
of this repo/plan.

## Migration status (as of 2026-12-16)

| site | status                                                                                                                                                                                                                                       |
| ---- | ----------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------- |
| OTH  | migrated, `2022_07_07` — working end to end                                                                                                                                                                                                 |
| WEL  | migrated, `2022_10_19` — working end to end; a second deployment (Nov 2025 field data) isn't yet in a `YYYY_MM_DD` folder with `deployments.*` naming, so it isn't discovered; not fully calibrated yet either                             |
| PEG  | migrated, both `2023_08_03` and `2025_10_28` — working end to end                                                                                                                                                                           |
| RED  | migrated, `2022_09_15` — through Phase 1; not yet Phase 2                                                                                                                                                                                   |
| WES  | migrated, both `2022_08_15` and `2025_10_21` — through Phase 1; not yet Phase 2                                                                                                                                                             |
| ESS  | migrated, `2023_07_07` — working end to end; deployment sheet's `Date Pulled`/`Time Pulled` trimmed to cut off a barometric-compensation artifact (originals preserved in `Original Date Pulled`/`Original Time Pulled`)                   |

See `dev/worklog.md` for the verification history behind this table.

## Logger recalibration status by deployment (as of 2026-12-18)

Quantify (`logger_recalibration/01_quantify_recalibration.R`) has been
run for all 8 deployments below -- each already has a
`recalibration_summary.csv`/`recalibration_consensus.csv`/
`recalibration_report.html` in its `analysis/` dir. What's gating
`recalibration_complete` is manual review (the user, not Claude) of
each deployment's report for the geographic-pattern check described
in `README.md`'s `logger_recalibration/` section.

| site | date_deployed | manual review | recalibration_complete | notes |
| ---- | ------------- | -------------- | ----------------------- | ----- |
| peg  | 2023_08_03    | done            | `yes`                    | `do_not_recalibrate.csv` present; `peg_2023_08_03_recalibrated.csv` written and verified against `inundation_metrics/` (2026-12-18) |
| oth  | 2022_07_07    | pending         | --                       | |
| wel  | 2022_10_19    | pending         | --                       | |
| peg  | 2025_10_28    | pending         | --                       | |
| rr   | 2022_09_15    | pending         | --                       | |
| wes  | 2022_08_15    | pending         | --                       | |
| wes  | 2025_10_21    | pending         | --                       | |
| ess  | 2023_07_07    | pending         | --                       | |

All seven pending deployments now have a `recalibration_parameters.yml`
on the NAS (created 2026-12-18 by re-running
`logger_recalibration/01_quantify_recalibration.R`), all flags at
their `FALSE` default -- they're uniformly "not yet reviewed" rather
than partway through; flip `recalibration_complete`/`no_recalibration`
per deployment once reviewed.

## Context / decisions made with the user

- **Fill-height / ground-raster readiness**: only RED (`rr`) has a
  finished, validated lidar ground raster. WEL, WES, and PEG have no
  `runs.yml` entry yet; OTH has no raw point cloud (photogrammetry DEM
  only). Fill height is scoped to RED only this round; rolling the
  others out is deferred (see "Deferred" below).
- **Logger recalibration**: quantify/report/candidate-blocked-use
  wiring into the regression is done (see Phase 7) — what's gating
  actual use is each deployment's manual sign-off, tracked under
  "Deferred" below.

## Phases 0–2, 2b, 5, 6, 7, 8 — done

All implemented and verified; full detail (design discussion, plan,
file-by-file changes, test/lint/render verification) lives in
`dev/worklog.md`, not duplicated here.

- **Phase 0** — path infrastructure for hydrology data (`pathtools`,
  `inundation_metrics/paths.yml`). See `dev/worklog.md`, 2026-12-15.
- **Phase 1** — logger recalibration quantify, generalized and run for
  all 6 sites/8 deployments. See `dev/worklog.md`, 2026-12-15/16.
- **Phase 2** — inundation metrics for all 6 sites, combined into
  `sites_combined.Rds`. See `dev/worklog.md`, 2026-12-16.
- **Phase 2b** — canonical logger-type tables (`types.txt`/
  `type_synonyms.txt`, `canonicalize_logger_type()`), fixing a
  zero-row `lm()` crash from inconsistent `Type` casing across sites.
  See `dev/worklog.md`, 2026-12-16.
- **Phase 5** — simplified `recalibration_report.Rmd` to read `01`'s
  `recalibration_summary.csv` instead of recomputing it. See
  `dev/worklog.md`, 2026-12-16.
- **Phase 6** — `min_tide_fraction` filter on which common high tides
  count toward each logger's error stats (default `0.9`). See
  `dev/worklog.md`, 2026-12-17.
- **Phase 7** — wired logger recalibration into the inundation-metrics
  regression: `recalibrate()` writes `<site>_<date_deployed>_
  recalibrated.csv` once a deployment's `recalibration_parameters.yml`
  says `recalibration_complete: true`/`no_recalibration: false`;
  `resolve_deployment_file(..., apply_recalibration = TRUE)` reads it
  from `01_calculate_metrics_and_combine.R`. Full design and mechanism
  are documented in `README.md`'s `logger_recalibration/` section; see
  `dev/worklog.md`, 2026-12-17/18, for the design discussion and
  implementation record. Remaining real-world rollout (per-deployment
  sign-off) is tracked under "Deferred" below.
- **Phase 8** — per-deployment hydrology report
  (`analysis_dir/hydrology_report.html`) and metrics CSV
  (`analysis_dir/inundation_metrics.csv`, via new
  `write_deployment_metrics()`), alongside the existing
  cross-deployment report/`Model_Coefficients.csv`. Runs
  unconditionally, independent of recalibration sign-off. See
  `dev/worklog.md`, 2026-12-18.

## Phase 3 — Fill-height predictor plumbing (revised 2026-12-18)

Supersedes the original RED-only/`build_ground_raster()`-only plan
below. Two things prompted the revision: `build_ground_raster()`
dispatches on whatever `ground_reference.method` is already recorded
in `lidar/runs.yml` for a site, which doesn't let sink-fill pick a
method independently of each site's committed veg-height
ground-truth decision; and the lidar scratch drive (`E:`) is
currently unmounted, which blocks only the lidar-derived ground
rasters (CSF / `usgs_plus_floor`, materialized under
`E:/uas_scratch/lidar/...`) — the USGS mosaic (`usgs_root`) and the
orthophoto DEMs (`photo_dem`, under `legacy_data_root`) both live on
`U:`, which is mounted, so those two sources are usable/testable
right now.

- [x] New function `resolve_ground_source(site, method, date = NULL,
  photo_dem_source = NULL, target_epsg = 6491L)` in
  `R/resolve_ground_source.R` — read-only, returns an in-memory,
  reprojected `terra::SpatRaster` (no on-disk reprojected
  intermediate; `fill_sinks()` already accepts a `SpatRaster`
  directly). Dispatches on `method`:
  - `"usgs"` — `merge_usgs_tiles(site)` + `terra::project()`. No
    scratch dependency.
  - `"photo_dem"` — `pathtools::get_path("photo_dem", site = ,
    source = photo_dem_source)` + `terra::project()`. No scratch
    dependency.
  - `"csf"` — reads the already-built flight DTM via
    `get_run_config(site, date)$flight$best_csf` +
    `pathtools::get_path("ground_raster", ...)`. Requires `E:` and a
    prior `lidar/tuning/01_csf_tuning.R` run; errors with a clear
    message (pointing at that driver) if missing.
  - `"usgs_plus_floor"` — reads
    `pathtools::get_path("corrected_ground_raster", ...)`. Same
    scratch dependency as `"csf"`.
- [x] New path templates in `inundation_metrics/paths.yml` (not
  `lidar/paths.yml` — hydrology output, per the existing
  organizational split), rooted under `sites_data_root` (on `U:`,
  independent of the scratch drive):
  `{sites_data_root}/{site}/hydrology/sink_fill/filled_<label>.tif` /
  `fill_height_<label>.tif`, where `<label>` disambiguates variants
  (e.g. `usgs`, `photo_dem_spring_hesai`, `csf_2022_05_14`).
- [x] New driver `inundation_metrics/03_sink_fill.R`: loops over the
  six hydrology sites (rr, oth, wes, wel, peg, ess), calling
  `resolve_ground_source(site, method = "usgs")` then `fill_sinks()`
  for each, `tryCatch`-skipping (with a message) any site whose
  footprint/USGS-tile lookup fails — same failure-tolerant pattern
  `lidar/tuning/02_ground_reference_selection.R` already uses for its
  `usgs_source`. `oth` and `ess` both had no `site_footprint` on disk
  at first, resolved 2026-12-21 (see `dev/worklog.md`): copied each
  site's pre-migration footprint shapefile (`ESS_100ac_Mask_27Mar23`/
  `OTH_100ac_Mask_24Mar23`, found under `U:/projects/uas_veg/to_file/
  Data_AllSites/Original Vector/Site Footprint/`) to the canonical
  `<site>_footprint.*` name under `sites_data_root`; `ess` also needed
  adding to `lidar/paths.yml`'s `site` enum (it was missing entirely,
  `oth` wasn't).
- [x] Ran it for `method = "usgs"` across all six sites -- every site
  now succeeds (skip-recompute on rerun), no skips remain.
  `"photo_dem"` spot-checked for `rr` only (resolves, already in
  EPSG:6491) -- not run as part of the driver loop.
  `"csf"`/`"usgs_plus_floor"` remain deferred until the scratch drive
  is back — see "Deferred" below.
- [ ] Sample the fill-height raster at each site's logger
  easting/northing. `sample_dtm()` (`R/sample_dtm.R`) already does
  exactly this shape of work (bilinear sample + cache to CSV) for ECP
  points; reuse it directly since logger deployments already carry
  `easting`/`northing` columns — no new function needed.
- [ ] Join the resulting `fill_height` column onto each site's rows
  in the Phase 2 combined table.

No automated test for `resolve_ground_source()` is planned, matching
the existing precedent for its sibling functions
(`merge_usgs_tiles()`, `build_ground_raster()`, `fill_sinks()`, none
of which have a `tests/testthat/` entry) — all depend on external
NAS data, GDAL, or the WhiteboxTools binary. Verify by manual smoke
test instead (as `fill_sinks()` itself was — see `dev/worklog.md`,
2026-09-16), logged in the worklog.

### Phase 3 addendum — road/culvert breaching + footprint clip (2026-12-21)

`03_sink_fill.R`'s per-site loop now runs `read_road_breaches()` ->
`breach_roads()` before `fill_sinks()`, and `crop_to_footprint()`
after it -- see `dev/breach_roads.md` for the full design, decision
history, and implementation record (not duplicated here).

- [x] `R/breach_roads.R`, `R/read_road_breaches.R`,
  `R/crop_to_footprint.R`, plus a new `road_breaches_file` path
  template in `inundation_metrics/paths.yml`
  (`{sites_data_root}/{site}/hydrology/{site}_breaches.gpkg`).
- [x] `filled_ground_raster`/`fill_height_raster` are now clipped to
  `site_footprint` (from `lidar/paths.yml`) and overwritten in place
  as the final product -- no separate unclipped copy is kept.
- [x] Ran the full breach + fill + clip pipeline live for `peg` (the
  only site with digitized breach lines so far): breaching lowered
  81 cells by up to 1.77 m at the two digitized crossings, and
  dropped max fill height from 3.83 m (pre-breach reference, saved by
  the user as `sink_fill_no_breach/`) to 0.89 m -- confirms the road
  was damming a meaningful upstream area.
- [ ] Digitize breach lines for the other five sites
  (`<site>_breaches.gpkg`) as needed -- a site with none runs
  unbreached, with a warning, so this can happen incrementally.

### Original plan (superseded, kept for reference)

- Add `filled_ground_raster` / `fill_height_raster` path templates to
  `lidar/paths.yml` (siblings of the existing `ground_raster`
  template).
- Run `fill_sinks()` on RED's production ground raster (resolved via
  `build_ground_raster()`).
- Sample + join, RED only.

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

2. ~~WES `2025_10_21` discard-flagged loggers~~ — done via the
   `Exclude` column. See `dev/worklog.md`, 2026-12-16.

3. ~~ESS `2023_07_07` Phase 2 crash~~ — done; trailing-NA depth trim
   in `read_water_logger_data()`. See `dev/worklog.md`, 2026-12-16.

## Deferred (tracked, not part of this plan)

- Equivalent `pathtools` rewiring for
  `logger_recalibration/recalibrate_sites.R` — out of scope since the
  Rmd is canonical and `recalibrate_sites.R` is intentionally
  redundant with it.
- Full lidar CSF-tuning + ground-reference rollout for WEL, WES, PEG
  (no `runs.yml` entry) and OTH (no point cloud, photogrammetry DEM
  only) — needed before fill height can extend past RED.
- Each deployment's manual sign-off: `recalibration_complete` is
  `false` for every deployment right now (the wiring itself is done,
  see Phase 7 above), so `01_calculate_metrics_and_combine.R`
  hard-errors until a human reviews and sets
  `recalibration_complete: true` or `no_recalibration: true` per
  deployment.
- How (or whether) to track and surface that recalibration was
  applied further downstream in `inundation_metrics/`'s regression
  output/reports. No mechanism chosen yet.
