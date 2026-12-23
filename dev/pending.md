# Pending tasks

Standing to-do list for concrete, not-yet-done items that fall out of
a closed-out `workplan.md` plan. Separate from `worklog.md`, which is
a history of what happened, not a task list -- an item here
shouldn't need to be dug out of old worklog entries to be found.

Add an entry when closing out a plan that still has open items.
Remove an entry once it's done, optionally noting which worklog entry
records the outcome.

---

## OTH logger-count mismatch

OTH has roughly 40 deployed loggers, but only 22 made it into the
Phase 1 recalibration summary
(`logger_recalibration/01_quantify_recalibration.R`'s
`recalibration_summary.csv`). Doesn't look fully explained by the
usual missing-deployment-time skips.

**Why it matters:** blocks confidence in OTH's recalibration review
until it's understood.
**Status:** not investigated.

## OTH breach assessment

`oth` has a `fill_height_usgs.tif` (via `03_sink_fill.R`) but hasn't
been reviewed for whether road/culvert crossings need breach lines
(`oth_breaches.gpkg`) -- see `README.md`'s `inundation_metrics/`
"Running this for a new site" steps 6-7 and `dev/breach_roads.md`.
Until reviewed, `oth` stays out of `sites_with_fill_height` in
`01_calculate_metrics_and_combine.R`.

**Status:** not assessed; OTH is being deprioritized (see
`dev/worklog.md`'s five-site-hydrology entries), so this may stay
pending indefinitely.

## OTH recalibration sign-off

OTH's one deployment (`2022_07_07`) hasn't had its
`recalibration_report.html` manually reviewed for the geographic-
pattern check (`README.md`'s `logger_recalibration/` section, step
5), so `recalibration_complete` is still `false` in its
`recalibration_parameters.yml` and it isn't picked up by
`01_calculate_metrics_and_combine.R` yet.

**Status:** pending; OTH is being deprioritized, so this may stay
pending indefinitely.

## lidar CSF-tuning rollout for WEL, WES, PEG

No `runs.yml` entry yet for these sites' point-cloud ground-raster
tuning; OTH has no point cloud at all (photogrammetry DEM only). The
`"csf"`/`"usgs_plus_floor"` `resolve_ground_source()` methods stay
untested for these sites until this is done.

**Status:** blocked on the `E:` scratch drive being available.

## Downstream recalibration visibility

No mechanism chosen yet for whether/how to surface, further
downstream in `inundation_metrics/`'s regression output or reports,
that a site's loggers were recalibrated.

**Status:** undecided -- no plan yet, just a known gap.
