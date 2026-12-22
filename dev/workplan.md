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
| WES  | migrated, both `2022_08_15` and `2025_08_22` — through Phase 1; not yet Phase 2                                                                                                                                                             |
| ESS  | migrated, `2023_07_07` — working end to end; deployment sheet's `Date Pulled`/`Time Pulled` trimmed to cut off a barometric-compensation artifact (originals preserved in `Original Date Pulled`/`Original Time Pulled`)                   |

See `dev/worklog.md` for the verification history behind this table.

## Logger recalibration status by deployment (as of 2026-12-21)

Quantify (`logger_recalibration/01_quantify_recalibration.R`) has
been run for all 8 deployments below -- each has a
`recalibration_summary.csv`/`recalibration_consensus.csv`/
`recalibration_report.html` in its `analysis/` dir.
`recalibration_complete` is gated on manual review (the user, not
Claude) of each deployment's report for the geographic-pattern check
described in `README.md`'s `logger_recalibration/` section. Done
means that review happened and `<site>_<date_deployed>_
recalibrated.csv` exists and is picked up by
`01_calculate_metrics_and_combine.R`.

| site | date_deployed | recalibration_complete | recalibrated.csv | notes |
| ---- | ------------- | ----------------------- | ----------------- | ----- |
| rr   | 2022_09_15    | `yes`                    | yes                | done |
| oth  | 2022_07_07    | `no`                     | --                 | **pending** -- only site not yet reviewed; OTH is being deprioritized (see Goal), so this may stay pending |
| wel  | 2022_10_19    | `yes`                    | yes                | done (`no_manual_exclusion: yes`) |
| peg  | 2023_08_03    | `yes`                    | yes                | done (`do_not_recalibrate.csv` present) |
| peg  | 2025_10_28    | `yes`                    | yes                | done (`do_not_recalibrate.csv` present) |
| wes  | 2022_08_15    | `yes`                    | yes                | done (`no_manual_exclusion: yes`) |
| wes  | 2025_08_22    | `yes`                    | yes                | done (`do_not_recalibrate.csv` present); supersedes an earlier, incorrect `2025_10_21` date in this table |
| ess  | 2023_07_07    | `yes`                    | yes                | done as of 2026-12-21 -- see Unresolved issue 4 (resolved) for the fix |

Effectively done except `oth`. See `dev/worklog.md`, 2026-12-15/16/18
and 2026-12-21, for the review/rollout history.

## Context / decisions made with the user

- **Fill-height / ground-raster readiness**: all six sites now have a
  `fill_height_usgs.tif` (Phase 3), but the fill-height predictor is
  only actually *used* in the regression for sites that have been
  reviewed for road/culvert breaching -- `peg`, `rr`, `ess`, `wes`,
  and `wel` as of 2026-12-21; `oth` still isn't assessed. See
  "Breach assessment status" below.
- **Logger recalibration**: effectively done -- see the table above.

## Phases 0–8 — done

All implemented and verified; full detail (design discussion, plan,
file-by-file changes, test/lint/render verification) lives in
`dev/worklog.md` and, for Phase 3's breaching sub-feature,
`dev/breach_roads.md` -- not duplicated here. Phase 3/4's remaining
work is data review, not code -- see "Breach assessment status"
below.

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
- **Phase 3** — `resolve_ground_source()` dispatches on a
  `ground_source` method (`usgs`/`photo_dem`/`csf`/
  `usgs_plus_floor`, independent of each site's lidar veg-height
  decision); `inundation_metrics/03_sink_fill.R` runs the full
  per-site pipeline (resolve -> breach -> fill -> clip) for all six
  sites; fill height is sampled at each logger location (CRS-aware:
  loggers are EPSG:26919, the raster is EPSG:6491) and joined onto
  `sites_combined.Rds`, scoped to `sites_with_fill_height` (`peg`,
  `rr`, `ess`, `wes`, `wel` as of 2026-12-21 -- see "Breach assessment
  status" below for why, and for how that list grows).
  Breaching/clipping design, decision history,
  and the "empty GeoPackage = reviewed, no breach needed" convention
  are in `dev/breach_roads.md`. See `dev/worklog.md`, 2026-12-18
  through 2026-12-21.
- **Phase 4** — `02_hydrology_regression_and_plots.Rmd` fits both
  `~ Elevation` (every site) and `~ Elevation + fill_height` (only
  sites in `sites_with_fill_height`) model families, distinguished by
  a `Predictors` column in `Model_Coefficients.csv`. See
  `dev/worklog.md`, 2026-12-21, for the two real bugs this surfaced
  (a stale `Model_Coefficients.csv` -- the driver never actually
  triggers a full cross-site render -- and a crash rendering
  single-deployment reports for sites without `fill_height`) and how
  they were fixed.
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

No automated test for `resolve_ground_source()` is planned, matching
the existing precedent for its sibling functions
(`merge_usgs_tiles()`, `build_ground_raster()`, `fill_sinks()`, none
of which have a `tests/testthat/` entry) — all depend on external
NAS data, GDAL, or the WhiteboxTools binary. Verify by manual smoke
test instead (as `fill_sinks()` itself was — see `dev/worklog.md`,
2026-09-16), logged in the worklog.

## Breach assessment status

Per-site review of whether a `fill_height_usgs.tif` needs road/culvert
breach lines (`<site>_breaches.gpkg`) before its data is trustworthy
enough to feed the fill-height predictor (`sites_with_fill_height` in
`01_calculate_metrics_and_combine.R` and the Rmd). This review is on
the user, not code -- the main remaining work in this plan.

Two ways to mark a site reviewed (see `dev/breach_roads.md`'s
decision points):
- **Breach(es) needed** — digitize them into `<site>_breaches.gpkg`.
- **No breach needed** — create `<site>_breaches.gpkg` anyway, but
  as a valid, empty (zero-feature) GeoPackage. `read_road_breaches()`
  tells this apart from a missing file: missing -> warning ("not yet
  assessed"); empty -> message, not a warning ("assessed, no breach
  needed").

A site with neither yet is **not assessed** -- `03_sink_fill.R` runs
it unbreached with a warning, and it stays out of
`sites_with_fill_height` until it's one or the other.

| site | status | notes |
| ---- | ------ | ----- |
| peg  | breached | `peg_breaches.gpkg`, 2 digitized crossings; run live 2026-12-21 (see `dev/worklog.md`) -- in `sites_with_fill_height` |
| ess  | no breach needed | reviewed 2026-12-21; `ess_breaches.gpkg` created empty to record it -- in `sites_with_fill_height` |
| rr   | breached | `rr_breaches.gpkg`, 1 digitized crossing; run live 2026-12-22 (see `dev/worklog.md`) -- in `sites_with_fill_height` |
| wes  | no breach needed | reviewed 2026-12-21; `wes_breaches.gpkg` created empty to record it -- in `sites_with_fill_height` |
| wel  | no breach needed | reviewed 2026-12-21; `wel_breaches.gpkg` created empty to record it -- in `sites_with_fill_height` |
| oth  | not assessed | |

To bring a site into the regression once it's assessed: add it to
`sites_with_fill_height` in
`inundation_metrics/01_calculate_metrics_and_combine.R`, then rerun
`03_sink_fill.R` (if breached) and `01_calculate_metrics_and_combine.R`.
`02_hydrology_regression_and_plots.Rmd` needs no change -- its own
`sites_with_fill_height` lookup is derived straight from `data`,
picking up whichever sites actually have a non-`NA` `fill_height`.

## Unresolved issues

1. **OTH logger count mismatch**: OTH has roughly 40 deployed loggers,
   but only 22 made it into the Phase 1 recalibration summary. Need to
   understand why so many are dropped — doesn't look fully explained
   by the usual missing-deployment-time skips.

2. ~~WES `2025_10_21` discard-flagged loggers~~ — done via the
   `Exclude` column. See `dev/worklog.md`, 2026-12-16.

3. ~~ESS `2023_07_07` Phase 2 crash~~ — done; trailing-NA depth trim
   in `read_water_logger_data()`. See `dev/worklog.md`, 2026-12-16.

4. ~~ESS `2023_07_07` recalibration-parameter inconsistency~~ — done;
   `recalibration_complete: yes` with `no_manual_exclusion: no` and no
   `do_not_recalibrate.csv` tripped `recalibrate()`'s guard clause
   (surfaced by the full
   `logger_recalibration/01_quantify_recalibration.R` rerun, 2026-12-21
   — see `dev/worklog.md`). Resolved by setting `no_manual_exclusion:
   true`; rerunning produced `ess_2023_07_07_recalibrated.csv`
   successfully. See the recalibration status table above.

## Deferred (tracked, not part of this plan)

- Equivalent `pathtools` rewiring for
  `logger_recalibration/recalibrate_sites.R` — out of scope since the
  Rmd is canonical and `recalibrate_sites.R` is intentionally
  redundant with it.
- Full lidar CSF-tuning + ground-reference rollout for WEL, WES, PEG
  (no `runs.yml` entry) and OTH (no point cloud, photogrammetry DEM
  only) — `"csf"`/`"usgs_plus_floor"` `resolve_ground_source()`
  methods stay untested until the scratch drive (`E:`) is back.
- Each deployment's manual recalibration sign-off: effectively done
  (see the recalibration status table above) except `oth`, which is
  being deprioritized (see Goal) and may stay pending.
- How (or whether) to track and surface that recalibration was
  applied further downstream in `inundation_metrics/`'s regression
  output/reports. No mechanism chosen yet.
