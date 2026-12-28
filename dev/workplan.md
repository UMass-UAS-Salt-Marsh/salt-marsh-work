# Work plan — vegetation-class vs. inundation metrics

## Goal

For each of the 5 sites with water-logger data (`rr`, `wes`, `wel`,
`peg`, `ess`), sample a colleague's per-site vegetation-classification
map at every logger's plot location, add the result to the cross-site
inundation-metrics dataset, and build a report relating inundation
metrics to vegetation class.

## Done

- `R/resolve_veg_class_map.R` + `R/sample_veg_class.R`: resolve each
  site's categorical vegetation-class raster and sample it at every
  logger location (ordered factor `veg_class` + integer
  `veg_class_code`), with tests. Committed `83d3400`.
- `inundation_metrics/04_sample_vegetation_class.R`: driver script
  that runs the above per site, caches each site's sample to
  `inundation_metrics/Data/veg_class_samples/<site>_veg_class.csv`,
  and writes the combined
  `sites_combined_with_veg_class.{Rds,csv}`. Committed `83d3400`.
- `inundation_metrics/05_vegetation_metrics_report.Rmd`: sina plots of
  all 6 inundation metrics by `veg_class` (site-colored and pooled
  versions), filtering out `veg_class == "Water"` and
  `Type %in% c("Creek", "Pond", "Ditch")` loggers. Committed `d32bd33`.
- Regression analysis added on top of the report: `lm(metric ~
  veg_class + Site)` with a nested F-test vs. `Site`-only and
  BH-adjusted p-values, for the 4 metrics retained after discussing
  the multiple-comparison tradeoff (`Proportion_Time_Inundated`,
  `Median_Time_Inundated`, `Wet_75_Percentile_Depth`,
  `Percentile_95_Depth`); a standalone four-panel summary figure; and
  a site-colored supplementary figure for `Wet_75_Percentile_Depth`
  explaining its Simpson's-paradox-style site confounding. Both
  figures also export to standalone PNGs. `README.md` documents all 6
  metrics. Committed `cdcb140`; full detail in `dev/worklog.md`
  (2026-12-28).

## Still open

- `NEWS.md`: add a bullet for this feature (`veg_class`/
  `veg_class_code` added to the cross-site dataset; new
  vegetation-metrics report with regression and figures) -- not yet
  added.
- `README.md`: the `inundation_metrics/` section still needs a short
  bullet describing what `04`/`05` do (matching the existing
  `01`-`03` style) -- only the metrics table has been added so far,
  not this script-level description.
