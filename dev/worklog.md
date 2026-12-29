# Worklog

Running log of changes made in this repo: code edits, doc edits, config
tweaks, exploratory findings, memory/settings updates, build fiddling.
More detailed than any user-facing changelog — include enough context
that a reader can reconstruct what happened without diffing.

Newest entries on top. Group by `## YYYY-MM-DD — branch <name>`
headers, then `### <short scope>` sub-headers under them. If today's
date and current branch already have a heading, append a new
sub-heading rather than starting a new date block.

No rotation — this is a single running log, never split into an
archive. Read it with an offset/limit for recent history instead of
reading it in full.

---

## 2026-12-29 — branch five-site-hydrology

### report.md Word-rendering verification and handoff

Ethan reported RStudio's "Preview" button made report.md's figures
look low-resolution, and asked whether an Rmd-side setting needed
adjusting before handing the report off as Word or a Google Doc.
Diagnosed that report.md is plain Markdown (no YAML, no knitr
chunks) and its figures are pre-rendered 300-dpi PNGs referenced via
plain image links, so no fig.width/dpi chunk setting is involved at
all -- RStudio's Preview button uses a lightweight on-screen viewer,
not the real pandoc/Word pipeline, so its appearance is not
representative of final output quality.

Verified this by test-rendering report.md to .docx via
`rmarkdown::render(output_format = "word_document()")` in a scratch
copy, then unzipping the resulting docx and checking
`word/media/*.png` pixel dimensions directly: all matched the source
PNGs exactly (5400x3000 for the main figure and all four A2 appendix
composites), with no downsampling. Pandoc's embedded display width
(about 5.8 in, per the document.xml drawing extents) works out to
well over 900 effective ppi -- plenty sharp for print or screen.
Recommended rendering to Word first (not building directly in Google
Docs), then uploading the resulting .docx to Google Drive if
collaborative editing in Google Docs is wanted later, since that
import is lossless.

Ethan then rendered via RStudio and handed the Word doc off directly.
Follow-up housekeeping:

- `report.md` gained a YAML front matter block (`output:
  word_document: default / html_document: default`), added by
  RStudio during the knit, enabling the Knit button/dropdown for this
  file going forward. Committed as-is.
- Two new untracked files appeared from the local render/handoff:
  `inundation_metrics/Inundation_metric_report.docx` (the rendered
  handoff copy) and `inundation_metrics/Thumbs.db` (Windows Explorer's
  thumbnail cache). Added `.gitignore` entries for both
  (`/inundation_metrics/*.docx` and a general `Thumbs.db` rule) rather
  than committing them, consistent with the existing convention that
  regenerable report outputs (PNGs, and now the Word doc) stay out of
  version control.
- Committed the YAML addition and `.gitignore` changes together
  (commit 3a82fd6).

No code or figure changes this round -- purely a rendering-pipeline
question and repo housekeeping. The report.md content itself (main
figure, A2 appendix, Discussion section, Limitations) is unchanged
from the prior entries' commits.

### Logger-placement limitation added to the Discussion section

User-supplied domain knowledge, added as two new points in `report.md`'s
"Limitations" subsection:

- Loggers were deployed along elevation-gradient transects rather
  than to comprehensively sample each site's full extent, so they
  are somewhat spatially clustered. Concrete example given: at
  Peggotty Beach, the predicted-metric maps include areas upslope of
  two roads (the same two roads `dev/breach_roads.md`'s
  `peg_breaches.gpkg` digitizes for sink-fill breaching) that likely
  restrict tidal flow to some degree, but no logger was placed in
  either area, so predictions there are pure extrapolation from a
  network that never sampled a tidally-restricted regime. New
  paragraph inserted after the existing raster-extrapolation-coverage
  paragraph.
- Loggers are also not evenly distributed among vegetation classes
  within a given site (not just unevenly across sites, which the
  supplementary figure already covered) -- appended as a sentence to
  the existing vegetation-class-regression limitation paragraph.

Checked `dev/breach_roads.md` to confirm Peggotty Beach's road count
(two digitized breach features in `peg_breaches.gpkg`) before writing
the example. Verified wrap width, em-dash escaping, and no stray
contractions before committing ("Add logger-placement coverage
limitation to discussion section").

### Beige-floor treatment extended to the remaining two metrics

User asked whether Wet_75_Percentile_Depth and Median_Time_Inundated
had similarly wasted color-scale range. Checked both metrics' shared
predicted-raster limits:

- Wet_75_Percentile_Depth: shared limits -0.81 to 1.85, ~3.7% of
  cells negative -- same character as Percentile_95_Depth (logically
  non-negative; negative tail eats a disproportionate scale share).
  Beige floor applied.
- Median_Time_Inundated: a bigger problem than a natural bound.
  Shared limits were -14.2 to **155.3 hours**, driven almost entirely
  by Westport (its own p99/max is 155 hours; every other site tops
  out under 15), and Westport's elevation model for this metric is
  the one case in the whole report that isn't even statistically
  significant (p = 0.62, Table 1). Its wild, meaningless extrapolation
  was stretching the shared scale so far that the other four sites'
  real variation was likely close to invisible.

Asked the user how to handle the Westport/duration problem
specifically (exclude it from the shared-limit calculation, flag an
upper bound like the proportion metric, or leave it) and whether to
add the beige floor to both remaining metrics. Chose: exclude
Westport from the limit calculation (recommended option) for both
questions.

Implementation in `07_report_figures.R`:

- `metric_fill_limits()` gained a `limit_sites` argument (defaults to
  all five); the per-metric loop now passes `setdiff(sites, "wes")`
  only for `Median_Time_Inundated`. Westport's own panel still
  renders against the resulting tighter scale via the existing
  `oob = scales::squish` -- it just reads as the ramp's darkest
  color almost everywhere, which is an intentional visual flag given
  the non-significant model behind it, not a bug.
- `make_fill_scale()`'s dispatch extended: `Wet_75_Percentile_Depth`
  and `Median_Time_Inundated` now get the same `valid_range = c(0,
  Inf)` beige-floor treatment already used for `Percentile_95_Depth`;
  `Proportion_Time_Inundated` keeps its separate beige/dark-navy
  bounded treatment. Every metric now goes through
  `make_bounded_fill_scale()` (the old plain-ramp fallback branch is
  unreachable now, left in place defensively).
- Re-ran the script, checked the Median_Time_Inundated and Wet_75_
  Percentile_Depth appendix composites and confirmed Percentile_95_
  Depth/Proportion_Time_Inundated were unchanged. Updated the A2.2/
  A2.3 captions in `report.md` to describe the beige floor and,
  for A2.2, the Westport exclusion and why. Linted clean before
  committing ("Extend beige-floor treatment to remaining metrics;
  tighten Westport's duration scale").

### Out-of-range color treatment for the predicted-metric maps

Follow-up to the raster-map figures: the user noticed Percentile_95_
Depth's shared blue ramp spent a disproportionate share of its range
on negative values (a real but visually rare long tail), and asked
for negative cells to be a flat beige instead, so the ramp is
devoted to the 0-to-max range that actually varies across the map.
Then asked for the same for Proportion_Time_Inundated, plus a
distinct dark-navy flat color for predictions above 1 (its valid
range is \[0, 1\], but extrapolation pushes some cells past both
ends -- Westport especially, ~24% of its cells over 1 for this
metric).

Implementation in `07_report_figures.R`:

- New `make_bounded_fill_scale()`: builds a `scale_fill_gradientn()`
  where values inside a metric's `valid_range` get the normal
  sequential ramp, and values outside it get a flat `below_color`/
  `above_color` instead, via extra flat colour stops at the
  `valid_range` boundary (two identical colour stops create a flat
  span, not a gradient, between them). `make_fill_scale()` now
  dispatches to it for `Percentile_95_Depth` (`valid_range = c(0,
  Inf)`, beige below) and `Proportion_Time_Inundated` (`valid_range =
  c(0, 1)`, beige below, dark navy above); the other two metrics keep
  the plain ramp.
- A real wrinkle: Proportion_Time_Inundated's actual headroom above 1
  is tiny (shared limits topped out around 1.01) relative to its full
  range (down to about -1.1), so the >1 flat color was only a sliver
  of the legend bar -- technically correct but illegible. Added
  `pad_needed()`/`min_frac` padding: the *rendered* domain passed to
  `scale_fill_gradientn()` is widened on a flagged side only as much
  as needed to give it at least 8% of the legend, entirely separate
  from the *true* data limits used to decide whether a side is
  flagged at all -- so no actual cell's color changes, only how much
  of the legend bar its flat color visibly occupies. Percentile_95_
  Depth's beige side already had ample natural width and needed no
  padding.
- Re-ran the script after each change and visually checked the main
  figure, an appendix composite, and a standalone PNG; cropped the
  legend specifically to confirm the dark-navy band was visible
  after the padding fix (`png::readPNG()`/`writePNG()`, since
  `magick` isn't installed here).
- Updated both affected figure captions in `report.md` (main-text
  Percentile_95_Depth figure, Appendix A2.1) to describe the new
  color treatment. Linted `07_report_figures.R` clean before each
  commit; two commits ("Floor negative Percentile_95_Depth
  predictions to a beige color", "Flag out-of-range
  proportion-inundated predictions with beige/dark-navy fills").

### Discussion section (synthesis + limitations) for report.md

Closed the last open item from the earlier gap-analysis: `report.md`
ended abruptly after Table A1 with nothing tying the elevation/
ponding regression and the vegetation-classification regression
together, and no limitations discussion. Agreed scope with the user:
synthesis + limitations only, no recommendations section (left to the
full report's author, like the other deferred gap items).

Wrote the outline to `dev/workplan.md` first and got sign-off before
drafting prose. Added a new `## Discussion` section (between
"Comparison with Vegetation Classification" and "## Appendix") with
two subsections:

- **Synthesis across the two regressions**: elevation is the
  dominant explanatory variable in both analyses (per-site elevation
  models fit well at four of five sites; the vegetation-class
  ordering Low > Intermediate > High marsh likely reflects the same
  elevation gradient). Median duration of inundation events is
  flagged as the one metric weak or absent in *both* analyses
  (weakest elevation fit at Peggotty Beach, no significant elevation
  relationship at all at Westport, zero vegetation-class
  relationship) — two independent analyses agreeing is stronger
  evidence of a non-elevation driver (local drainage, creek
  proximity, tidal asymmetry) than either alone.
- **Limitations**: raster extrapolation coverage (verified the
  flagged-cell fraction is identical across all four metrics at a
  given site, since extrapolation depends only on the shared
  `Elevation` predictor's training range, not the response — ranges
  24-35% across the five sites) and its already-documented caveat
  (Red River's out-of-range predictions aren't limited to flagged
  cells); the two weak-fitting sites (Peggotty Beach, Westport) and
  why predictions there deserve more caution; the elevation-only
  model's blind spot (sink-fill never significant; a deployment-
  season covariate was spot-checked at Westport earlier this session
  and found inconclusive, so it was not pursued or added to any
  model); and the vegetation regression's reliance on a single
  predicted U-Net classification map per site plus the pooling
  caveat already illustrated by the supplementary figure.

Checked the new prose against project conventions before committing:
wrapped to 72 columns, em-dashes escaped (`\--`), numbers under 10
spelled out in prose (table/p-value/R²/percentile-ordinal digits
exempt), no contractions, no double spaces. Committed in one commit
("Add discussion section tying regressions together and listing
limitations").

This closes out the report.md gap-analysis items the user chose to
address (2 and 4); items 1, 3, and 5 (intro/background,
vegetation-classification methods, forward-looking/application
section) remain explicitly deferred to the full report's author.

### Predicted-metric raster-map figures for report.md

Built `inundation_metrics/07_report_figures.R` and used it to fill in
the `report.md` figure placeholder that had been left open in
"Predicting metrics across each site."

- For each of the four retained metrics, the script renders one
  ggplot/tidyterra panel per site: the predicted-metric raster as a
  sequential blue fill (the `dataviz` skill's validated default
  ramp), with a stippled overlay marking cells flagged as
  extrapolated. Color-scale limits are shared across a metric's five
  site panels (1st/99th percentile of in-footprint predicted values,
  `oob = scales::squish`) so magnitudes are comparable site to site.
- Outputs: a main 6-panel figure (five sites plus a 6th-panel locus
  map, for Percentile_95_Depth only, now embedded in the report
  body), four appendix composites (five site panels, no locus map,
  one per metric, in a new "A2. Predicted-metric raster maps"
  appendix section), and twenty standalone single-site PNGs under
  `inundation_metrics/predicted_maps/` (every site x metric
  combination, including the five already shown elsewhere).
- The locus map uses the base `maps` package (MA/RI/NH/CT outline,
  no network fetch) plus site-footprint centroids, colored and
  shaped to match `05_vegetation_metrics_report.Rmd`'s
  `site_colors`/`site_shapes`/`site_labels` constants, so its visual
  language matches the vegetation-classification figures already in
  the report.
- Debugged two rendering issues before finalizing. First, the
  initial render's stipple overlay looked far denser than the true
  flagged-cell fraction (roughly 24-35% per site, confirmed against
  the raw flag rasters) because composite panels were much smaller
  (10x7 in for 6 panels) than the standalone panels (6x5 in) while
  the stipple dot size stayed fixed — a fixed physical dot size
  looks proportionally larger in a smaller panel. Fixed by
  introducing shared `panel_width`/`panel_height` constants and
  sizing every composite so each panel matches the standalone
  panel's physical size exactly. Second, the composite PNGs had
  black margins wherever no subplot was drawn (the empty cell in the
  appendix's 5-into-6 grid, and the blank space around any
  oddly-shaped site footprint within its grid cell), because
  `theme_void()` leaves `plot.background`/`panel.background`
  transparent and whatever rendered the PNG showed that as black.
  Fixed by setting both to opaque white in every panel's theme and
  passing `bg = "white"` to every `ggsave()` call.
- Extended `.gitignore` with `/inundation_metrics/predicted_maps/`
  so the new standalone-PNG subfolder follows the same convention
  already in place for `regression-figure.png` and
  `supplementary-site-colored.png`: report figures are regenerable
  build artifacts, not committed to git.
- Linted `07_report_figures.R` clean (`lintr::lint`) before
  committing. Committed `07_report_figures.R`, `report.md`, and
  `.gitignore` together.
- Next planned work (not started): item 2 from the earlier
  gap-analysis — a conclusion/discussion section tying the two
  regressions together, since the report currently ends abruptly
  after Table A1.

### Report.md weak-elevation-fit explanation and prose fixes; found a real raster-prediction bug along the way

Finished reviewing and writing the "Regression Against Elevation and
Ponding" section of `inundation_metrics/report.md`.

- Fixed grammar in the "Why sink-fill depth was dropped" paragraphs
  (missing article, missing possessive, double space, missing comma
  before a participial phrase, missing comma after an introductory
  clause) -- `7cbda9f`. Verified the user's "the two cases" edit
  against `Model_Coefficients.csv`: exactly 2 of 20 site/response
  fits have `AIC(Elevation + fill_height) < AIC(Elevation)` (`ess`/
  `Wet_75_Percentile_Depth`, `peg`/`Percentile_95_Depth`).

- Investigated the `[XXX -- worth a sentence on why these particular
  site/metric combinations are weak]` placeholder. Found Peggotty
  Beach's weak metrics (proportion of time inundated, median duration
  of inundation) are largely explained by a cluster of loggers the
  user had excluded from recalibration for being "high in the
  watershed" with a consistent, apparently-real elevation bias
  (`peg_2023_08_03_do_not_recalibrate.csv`: 11 loggers;
  `peg_2025_10_28_do_not_recalibrate.csv`: 2 more) -- refitting
  without that cluster lifts proportion of time inundated's adjusted
  R2 from 0.07 to 0.49 and median duration of inundation's from 0.12
  to 0.26. For Westport's one non-significant fit (median duration of
  inundation, p = 0.62), attributed it to the narrowest logger
  elevation range of any site (0.44 m span) combined with duration
  being an inherently noisier metric. Also tested, at the user's
  suggestion, whether a `deployment_date` covariate (peg and wes each
  combine two field seasons) explained the weakness -- it has real,
  significant effects at Westport for three metrics, but not for the
  one metric that's actually weak there (p = 0.35), so the user
  decided not to pursue it. Wrote the finding into the report
  (`b323f9b`), then dropped a tidal-restriction/breach-line tie-in
  the user pointed out was both unexplained this early in the report
  and factually inapplicable -- the flagged loggers all sit below
  Peggotty Beach's two digitized breach segments (`a3b9977`).

- Fixed a run-on sentence, a stray contraction (the document's only
  one), and trailing whitespace in the "Predicting metrics across
  each site" section (`405020d`).

- **Real bug, not just a report fix:** that section's "bare-earth
  elevation raster" claim turned out to be false --
  `06_predict_metric_rasters.R` was sampling `filled_ground_raster`
  (the `fill_sinks()`-depression-filled DEM) as the Elevation
  predictor for every site-wide raster prediction. Traced the full
  pipeline to check how far this went: the regression training data's
  `Elevation` column comes straight from the deployments table (field
  survey, recalibration-corrected) and never touches any raster, and
  `fill_height` is sampled from `fill_height_raster` as intended --
  only the raster-prediction step had the problem. At logger
  locations specifically the filled and raw rasters barely differ
  (mean 1-2 mm, 1-9 of each site's loggers sit in a filled cell at
  all, max 1.3-4.3 cm), so the regression fits are unaffected: this
  only matters for the predicted maps, away from loggers, where real
  depressions get filled. Fixed `06_predict_metric_rasters.R` to use
  `resolve_ground_source(site, method = ground_source)` (the raw
  ground raster) instead, updated its header comment accordingly, and
  relinted clean (`117782b`). No report.md change was needed --
  "bare-earth elevation raster" is now actually accurate.

## 2026-12-28 — branch five-site-hydrology

### Elevation/sink-fill regression revisit: report narrative + rasterPrep post-processing

Two follow-ups after dropping `fill_height` from model selection
(below):

1. **Report narrative.** Added a "Why Sink-Fill Depth Was Not
   Retained" markdown section to
   `03_hydrology_regression_and_plots.Rmd`, between the full per-model
   table and the "best models" chunk -- written as report prose (not
   a code comment) for a reader of the rendered report, in the tone
   of a final deliverable: explains that `fill_height` was tested for
   every site/metric, was never statistically significant (p 0.12-
   0.92), and that its nominal AIC "wins" were either marginal or an
   artifact of a sample-size mismatch (the `ess` case from the
   previous entry) -- so the elevation-only model was adopted
   throughout, including the raster predictions.

2. **GIS-ready raster output.** `06_predict_metric_rasters.R` now
   post-processes both output rasters with `rasterPrep::makeNiceTif()`
   (LZW compression, internal tiling, overviews, embedded stats)
   instead of writing the final GeoTIFF directly --
   `terra::writeRaster()` lands each one at a `tempfile()` path first
   (`write_nice_tif()`, a small local helper, not extracted to `R/`
   since nothing else uses it yet -- see `lidar/tuning/
   veg_height_check.R`'s `evaluate_veg_height()` for the same
   inline-helper pattern in a workflow script), then `makeNiceTif()`
   builds the real output from that temp file and the temp file is
   `unlink()`ed. Hit a real bug partway through: the installed
   `rasterPrep` (`0.2.0.9003`) added `-stats` to its internal
   `gdal_translate` call unconditionally, then added it a second time
   whenever its own `stats` argument was `TRUE` (the default) --
   GDAL rejects the duplicate flag with `GDAL Error 1: Duplicate
   argument -stats` / `translate: options error`. Confirmed this with
   a minimal repro (a synthetic 5x5 raster) before suspecting our own
   code. This is Ethan's own package, so flagged it to him directly
   with the repro file's path rather than working around it; he
   patched and reinstalled it (now `0.2.0.9005`) in the same session.
   Reran the repro and the full `06_predict_metric_rasters.R` driver
   against real site data afterward: 20/20 site/response rasters
   written with no skips, and spot-checked one output via `gdalinfo`
   to confirm LZW compression, 256x256 tiling, an `.ovr` overview
   pyramid, and embedded `STATISTICS_*` metadata are all actually
   present.

Re-rendered `03`, reran `06` end-to-end, reran the full test suite,
and relinted both changed files after these changes -- all clean
(only the same pre-existing, untouched-line lint hits in the Rmd
remain). `README.md`'s `03`/`06` bullets updated to mention the new
narrative section and the `rasterPrep` post-processing step.
`dev/workplan.md` gained a new addendum.

### Elevation/sink-fill regression revisit: drop fill_height from model selection and rasters

Follow-up to the significance-column addition just below: after
adding `Elevation_P`/`Fill_Height_P` p-values to both tables in
`03_hydrology_regression_and_plots.Rmd`, checked whether
`fill_height` was worth keeping anywhere it "won" by AIC (2 of 20
site/response fits: `ess`/`Wet_75_Percentile_Depth` and
`peg`/`Percentile_95_Depth`). Its own coefficient p-value was never
below 0.12 across all 20 fits. Digging into the two AIC "wins"
specifically: `peg`'s is real but marginal (both models fit to the
same 68 rows; AIC improves by only 0.55, and `peg`'s p=0.12 is close
to AIC's own implicit ~0.16 threshold for one extra parameter).
`ess`'s is not a valid comparison at all -- 6 of its 24 rows have
missing `fill_height`, and `lm()` silently drops those rows for the
`Elevation + fill_height` formula but not the `Elevation`-only one,
so the two models being compared by AIC are fit to 18 vs. 24 rows,
not the same data. Confirmed with a scratch script (fit both formulas
directly against `sites_combined.Rds`, filtered the same way as
`model_data`) rather than relying on `nobs()` on the already-saved
`Best_Models.Rds`, since that only has the winning model per row, not
both competitors.

Decision: keep `fill_height` in the first table
(`display_table`/`Model_Coefficients.csv`) for transparency -- it's
useful to show it was tested -- but stop using it anywhere a single
model gets picked or used downstream:
- "best models" chunk: `best_models <- models |> filter(predictors ==
  "Elevation")`, replacing `group_by(site, response) |>
  slice_min(AIC, n = 1, with_ties = FALSE)`. Comment rewritten to
  explain why (the significance + N-mismatch findings above), with a
  pointer from the "fit models" chunk's AIC comment too (it previously
  claimed the two `predictors` choices always share the same N, which
  the `ess` case disproves whenever `fill_height` has missingness).
- `best_model_summary`/`Best_Model_Summary.csv`: dropped
  `Fill_Height_P` (always `NA` now, since every retained model is
  `Elevation`-only).
- `best_model_objects`/`Best_Models.Rds`: `training_data` trimmed
  from `select(any_of(c("Elevation", "fill_height")))` to
  `select(any_of("Elevation"))`.
- `06_predict_metric_rasters.R`: stopped loading `fill_height_raster`
  and building a two-layer `predictors` list -- simplifies the script
  and removes a failure mode where a site missing that raster would
  get skipped even though its (now `Elevation`-only) prediction never
  needed it. Updated its header comment and dependency list (no
  longer depends on `01_sink_fill.R`'s `fill_height_{ground_source}
  .tif` output, only `filled_{ground_source}.tif`).

Re-rendered `03` and reran `06` end-to-end against the real site data
after each change (still 20/20 site/response rasters written
successfully); reran the full test suite (`devtools::test()`, all
passing); relinted both changed files (`03`'s Rmd and `06`'s R
script) -- clean except the same pre-existing, untouched-line hits in
the Rmd noted in the entry below. `README.md`'s `03`/`06` bullets and
the "Running this for a new site" step 10 updated to match (no more
"winning model by AIC" language for the second table/raster step).
`dev/workplan.md` gained a new addendum documenting this.

### Elevation/sink-fill regression revisit: table styling and significance columns

Two follow-up requests against `03_hydrology_regression_and_plots.Rmd`'s
first table (`display_table`/`Model_Coefficients.csv`), after Phases
1-3 (below) had already landed:

1. **Grouping and sort order.** Rows within each `Site`/`Response`
   group are now sorted by `AIC` ascending (best model first), via
   `arrange(Site, Response, AIC)` (was `arrange(Site, Response,
   Predictors)`). Added `kableExtra::row_spec()` borders to make the
   `Site`/`Response` grouping visible in the rendered HTML table: a
   heavy black `border-bottom` at each `Site` boundary, a lighter gray
   one at each `Response` boundary within a site. Boundary row indices
   are computed from adjacent-row comparisons on the already-sorted
   `display_table` (`site_group_end`/`response_group_end`). This
   needed `kableExtra`, not previously used anywhere in the repo or
   listed in `DESCRIPTION` -- installed it, but didn't add it to
   `DESCRIPTION` since `knitr` (also used directly in this Rmd) isn't
   listed there either; `Imports`/`Suggests` track what `R/`'s
   package code needs, not what workflow scripts/`Rmd`s `library()`
   or call via `::`.

2. **Per-coefficient significance.** Added `Elevation_P`/
   `Fill_Height_P` columns (each predictor's own `lm()` coefficient
   p-value, from `summary(model)$coefficients[, "Pr(>|t|)"]`) to both
   `display_table`/`Model_Coefficients.csv` and `best_model_summary`/
   `Best_Model_Summary.csv`. Intercept p-value omitted -- not of
   interest here. `Fill_Height_P` is `NA` for elevation-only models,
   via the same `bind_rows()`-fills-missing-column pattern already
   used for the coefficient estimates themselves (see the "fit
   models" chunk's existing `fill_height` guard). `best_model_summary`
   gets these for free -- it's a `slice_min()` subset of `models`,
   which already has the p-value columns by that point, so no
   separate computation needed there.

Rendered end-to-end against the real `sites_combined.Rds` after each
change to confirm (5 sites x 4 responses, 40-row
`Model_Coefficients.csv`); re-linted the Rmd (only pre-existing,
untouched-line hits remain: `sites.txt` read line 21, its `select()`
indent line 22, trailing blank line at EOF). `README.md`'s `03`
bullet updated to mention the new p-value columns.

### Elevation/sink-fill regression revisit: AIC, best-model summary, raster prediction (Phases 1-3)

Implemented Phases 1-3 of `dev/workplan.md`'s elevation/sink-fill
regression revisit (Phase 0, the script renumbering, landed earlier
today). Two decisions came in mid-session, answered by the user
directly rather than via the earlier open questions I'd written into
the plan: raster output location (`{@metric_dir}/predicted_{metric}_
{ground_source}.tif`, `metric_dir` = `sites/<site>/hydrology/
metrics/`) and extrapolation handling (write two files: the full
extrapolated prediction, and a separate `0`/`1`/`NA` extrapolation-
flag raster, rather than masking or clamping the predictions
themselves). Also asked to fix the exploratory scatter plots to use
a consistent `Type` filter while at it, keeping their existing
`color = Type` mappings.

**`inundation_metrics/03_hydrology_regression_and_plots.Rmd`:**
- The three early scatter-plot chunks (previously ad hoc `"Plat"`/
  `"Plat,Edge"`/`!= "Pond"` filters, one with no color mapping at
  all) now all use the same filter as the model-fitting chunk below
  and as `05_vegetation_metrics_report.Rmd`: `!Type %in% c("Creek",
  "Pond", "Ditch")`. Kept each chunk's existing `aes(color = Type)`
  (or lack of it, for the first chunk) rather than adding color
  where it wasn't already there. Dropped stale ", Platform" wording
  from titles now that the filter is broader. Note: the first two
  "Proportion of Time Inundated" chunks are now functionally
  identical except for their title -- pre-existing duplication (they
  used different ad hoc filters before), not something I collapsed,
  since only the filter inconsistency was asked to be fixed.
- "fit models" chunk rewritten: dropped the three-way `type` grid
  (`Plat`/`Plat,Edge`/`Plat,Edge,Ditch`) entirely in favor of the one
  fixed filter above -- comparing across the old `type` grid by AIC
  was never valid anyway (different N, not nested models). Response
  set expanded from 3 to the same 4 metrics
  `05_vegetation_metrics_report.Rmd` retains
  (`Proportion_Time_Inundated`, `Median_Time_Inundated`,
  `Wet_75_Percentile_Depth`, `Percentile_95_Depth`). Added `AIC`,
  `Adj_R_Squared`, `R_Squared` columns to `models`/
  `Model_Coefficients.csv`. Models now fit with `lm(..., model =
  FALSE, x = FALSE, y = FALSE)` to keep the fitted objects lean (no
  stored model frame/design matrix) since every predictor is purely
  numeric.
- New "best models" chunk: per site/response, picks the better of
  `Elevation` vs. `Elevation + fill_height` by AIC (valid here --
  same data, nested models) and writes `Best_Model_Summary.csv`
  (`Adj_R_Squared`/`R_Squared` only, deliberately no AIC column,
  since AIC isn't comparable across different sites/responses) and
  `Best_Models.Rds` (the winning fitted models plus each site's
  training `Elevation`/`fill_height` values, for the raster-
  prediction step). Needed its own `setwd(here::here())` -- each
  knitr chunk resets the working directory back to the Rmd's own
  folder, not the project root, a gotcha already called out in
  `dev/workplan.md`'s "project-rmd-chunk-cwd-reset" note but easy to
  forget when adding a *new* chunk (the existing "fit models" chunk
  already had its own `setwd()`, which doesn't carry over).
  Both new writes guarded by `!single_deployment`, matching
  `Model_Coefficients.csv`'s existing guard.
- Rendered end-to-end against the real `sites_combined.Rds`:
  `Best_Model_Summary.csv`/`Best_Models.Rds` both come out with the
  expected 20 rows (5 sites x 4 responses); `Best_Models.Rds` is
  ~449 KB.

**New `R/` functions** (one per file, roxygen docs, each with a
`tests/testthat/test-*.R` using small synthetic rasters in the
`crs = "local"` style `test-crop_to_footprint.R` already uses):
`predictor_raster_stack()` (resolves/names only the raster layers a
model's formula actually uses -- shared by the two below),
`predict_metric_raster()` (builds the stack, `terra::predict()`s,
clips to the site footprint via the existing `crop_to_footprint()`),
`flag_extrapolated_cells()` (flags a cell `1` if any of its
predictors falls outside the `[min, max]` range observed in the
model's training data, `0` otherwise, `NA` outside the footprint).
Caught two bugs in my own first draft of the `flag_extrapolated_
cells()` tests before committing: an expected-vector I'd transposed
relative to my own test comment, and a test that silently reported
as "empty" (zero expectations ran) because its only assertion was
inside an `if (!is.na(corner_cell))` guard and the chosen geometry
(a rectangular footprint matching its own bounding box) meant that
guard's condition was always false after `crop_to_footprint()`
cropped the raster down to the footprint's extent -- switched to a
triangular footprint so a masked-but-in-extent cell actually exists,
and asserted unconditionally.

**New driver `inundation_metrics/06_predict_metric_rasters.R`**:
loops `Best_Models.Rds`'s rows, `ground_source = "usgs"` hardcoded,
loads `filled_usgs.tif`/`fill_height_usgs.tif` and the site footprint
(`lidar/paths.yml`, same `with_path_scheme()` pattern `01_sink_fill.
R` uses), predicts + flags, writes both under the new `metric_dir`
paths, and skips a site with a message (not a hard failure) if
anything's unresolvable -- matching `01_sink_fill.R`'s pattern. Ran
it against the real data: all 20 site/response combinations wrote
successfully. Spot-checked `rr`/`Proportion_Time_Inundated`:
predicted values do range outside `[0, 1]` (confirms the
extrapolation concern raised earlier was a real, not hypothetical,
issue), ~31% of in-footprint cells flagged as extrapolated, and
22,940 cells have an out-of-`[0, 1]` prediction *without* being
flagged -- expected, since the flag only checks each predictor's
marginal range independently, not a true joint prediction interval,
so it can't catch every case where the fitted line's output drifts
outside a metric's valid range even inside the "trusted" box. Noted
as a caveat to carry into the Phase 4 report write-up.

`paths.yml`: added `metric_dir`, `predicted_metric_raster`,
`extrapolation_flag_raster` (all three described above), plus a new
free-form `metric` parameter.

`README.md`: rewrote `03`'s bullet for the new columns/chunks/fixed
filter and the response-set change; added a `06` bullet (placed
after `05`, in file-number order, not immediately after `03` where I
first drafted it); added two new numbered steps (10-11) to "Running
this for a new site" covering `06` and assessing the prediction/flag
raster pair together in QGIS.

Ran `lintr::lint()` on every changed/new `.R` file (clean after two
small indentation fixes and rewording one comment that
`commented_code_linter` false-positived on) and `devtools::test()`
for the full suite (all passing, including the three new test files
after the fixes above). `dev/workplan.md` updated to mark Phases 1-3
done with implementation notes; Phase 4 (the report write-up) is the
only phase still open.

### Elevation/sink-fill regression revisit: workplan + renumbering (Phase 0)

Started a new workplan (replacing the vegetation-class one, which was
finished) for revisiting the `inundation_metrics` regression of
hydrology metrics against elevation and sink-fill: add AIC to the
per-model table, add a per-site best-model summary table (R2 only, no
cross-site AIC comparison since each site has different N), use each
site's best model to predict a metric raster clipped to the site
footprint, and write it up in `inundation_metrics/report.md`. Full
plan lives in `dev/workplan.md`; carried its two small leftover items
(`NEWS.md` bullet for the veg-class feature, `README.md` bullet for
`04`/`05`) into the new plan's "Carried over" section rather than
losing them.

Resolved several decision points with the user before implementing:
the per-site "best model" comparison will fix a single logger-type
filter per response — the same one already used in
`05_vegetation_metrics_report.Rmd` (`!Type %in% c("Creek", "Pond",
"Ditch")`), dropping the old three-way `type` exploration, since AIC
isn't valid across different-N subsets; the response set expands from
the current three to the same four metrics retained in the veg-class
regression (`Proportion_Time_Inundated`, `Median_Time_Inundated`,
`Wet_75_Percentile_Depth`, `Percentile_95_Depth`); `ground_source =
"usgs"` confirmed as the raster-prediction variant; and predicted
raster maps will be embedded in the report, with the exact
layout/selection deferred to drafting time.

Two small prerequisite commits, each kept separate per the user's
request to keep the working tree clean before starting: `d18f464`
(the workplan update itself) and `6e7f810` (added
`inundation_metrics/report.md`, a rough draft that had been sitting
untracked since an earlier session).

**Phase 0 (`b6848e5`):** renumbered `inundation_metrics` scripts so
`sink_fill` runs first — it produces `fill_height_{ground_source}.tif`,
which both the metrics-combine driver (samples it onto loggers) and
the regression report (fits it as a second predictor) consume, so it
was a prerequisite masquerading as a successor. `03_sink_fill.R` ->
`01_sink_fill.R`, `01_calculate_metrics_and_combine.R` ->
`02_calculate_metrics_and_combine.R`,
`02_hydrology_regression_and_plots.{Rmd,html}` ->
`03_hydrology_regression_and_plots.{Rmd,html}` (`git mv` for the
tracked `.R`/`.Rmd` files; plain `mv` for the two gitignored `.html`
siblings, including the `...-pre-recalibation.html` one, which aren't
tracked so `git mv` doesn't apply). Updated every internal reference
to the old names: the hardcoded `rmarkdown::render()` path in
`02_calculate_metrics_and_combine.R`; three self-referential comments
(in `01_sink_fill.R`, `03_hydrology_regression_and_plots.Rmd`,
`04_sample_vegetation_class.R`); `README.md`'s `inundation_metrics/`
structure section (reordered the bullet list to match the new file
order, plus every numbered step in "Running this for a new site");
`dev/breach_roads.md`, `dev/make_qgis_project.md`, `dev/pending.md`;
and two roxygen docs (`R/resolve_deployment_file.R`,
`R/write_deployment_metrics.R`) that named the old script by name.
Deliberately left `dev/worklog.md`'s own historical entries
untouched — they correctly describe what the files were named at the
time they were written. Ran `lintr::lint()` on every changed `.R`
file (clean, since the renumber only touched comments/paths, not
logic).

One hiccup along the way: a first attempt to batch-edit
`dev/breach_roads.md` via a PowerShell `Get-Content -raw | -replace |
Set-Content` pipeline corrupted its em-dash encoding (mojibake plus
an added BOM) — caught via `git diff` before committing, reverted
with `git checkout -- dev/breach_roads.md`, and redone correctly with
targeted `Edit` calls instead. No lasting damage, but worth
remembering for next time: don't use PowerShell text substitution on
UTF-8 files with non-ASCII characters (em dashes, etc.) on this
machine — it mangles the encoding even when the command looks
correct.

Remaining phases of the plan (1 — AIC column; 2 — best-model summary
table; 3 — raster prediction; 4 — report write-up) are not yet
started.

### Vegetation-class regression and site-colored supplementary figure

Continued `inundation_metrics/05_vegetation_metrics_report.Rmd`
(started 2026-12-23). Added a regression analysis and two new
figures, leaving the earlier sina-plot and exploratory `lme4`/`lm`
chunks untouched.

- Discussed method choice before implementing: `lm(metric ~
  veg_class + Site)` with `Site` as a fixed effect, not `lmer()` with
  `Site` as a random intercept — only 5 sites makes random-effect
  variance-component estimation unreliable, confirmed empirically via
  a singular fit for `Median_Time_Inundated` under `lmer()`. Used a
  nested-model F-test (`anova(reduced, full)` comparing `metric ~
  Site` vs. `metric ~ veg_class + Site`) in place of `car::Anova()`
  (not installed), which is order-independent and equivalent to a
  Type II test with no interaction term.
- Discussed and reduced the 6 inundation metrics to 4 before running
  any regression, to limit the multiple-comparison burden:
  `Proportion_Time_Inundated`, `Median_Time_Inundated`,
  `Wet_75_Percentile_Depth` (kept over the correlated
  `Median_Inundation_Level`), and `Percentile_95_Depth`. Documented
  what each of the 6 metrics represents (grounded in
  `R/calculate_inundation_metrics.R`) as a new table in `README.md`.
- Added a `Type`-based filter alongside the existing `veg_class !=
  "Water"` filter, dropping loggers sited in Creek/Pond/Ditch
  features even when the map's pixel happens to classify as non-Water
  (narrower than the raster's resolution); `Edge` loggers are kept
  since it's ambiguous whether "Edge" means the marsh-zonation
  gradient or a water's edge.
- New `regression-figure` chunk: four-panel sina-plot figure (one
  panel per retained metric), black median crossbars, and
  `ggsignif::geom_signif()` brackets for Tukey-significant pairwise
  contrasts only where the metric's BH-adjusted omnibus p-value
  clears 0.05. Combined via `patchwork::wrap_plots()`. Caption written
  to stand alone, since the figure will be copied into a separate
  write-up without this Rmd's other figures.
- Diagnosed why `Wet_75_Percentile_Depth` shows nearly identical
  pooled medians for Intermediate vs. High marsh despite a highly
  significant pairwise difference: a Simpson's-paradox-style site
  confound. `wes` (mostly Intermediate-marsh loggers) sits at a
  middling depth at every class; `peg` (mostly High-marsh loggers)
  runs comparatively deep at every class — within any single site the
  classes separate cleanly, but uneven class/site composition cancels
  the gap out when pooled.
- New `supplementary-site-colored` chunk to show this directly: same
  `Wet_75_Percentile_Depth` sina plot, points colored/shaped by site,
  each site's own median drawn as a colored bar matching its point
  color. Iterated through several approaches before landing on the
  final one:
  - `stat_summary(geom = "crossbar")` + `position_dodge()` looked
    clean but `ggplot2` 4.0.1 silently ignores `alpha` on
    crossbar/rect geoms (confirmed via minimal repro), and the dodge
    width was actually too narrow for the bar width — adjacent sites'
    bars were truly overlapping, just hidden by opaque stacking (the
    "non-overlapping x intervals" warning was a real correctness
    issue, not cosmetic).
  - Replaced with a manually computed per-(`veg_class`, `Site`)
    median data frame plus explicit `xmin`/`xmax` offsets and
    `geom_segment()`, which does respect `alpha` and made the overlap
    issue visible and controllable. Bars are deliberately left wide
    enough to sometimes overlap between sites (acceptable since sites
    rarely share a y-value), 2.5× the original crossbar width, with
    30% transparency and no crossbar glyph in the legend.
  - Legend uses full site names (`site_labels`, sourced from
    `inundation_metrics/Data/sites.txt`'s `site_name` column, with
    `peg`'s shortened to "Peggotty Beach"); tried an inset top-right
    position but it overlapped data points, so it's back to the
    default outside-right position.
  - Median-bar linewidth went through several passes (0.5 to match
    the main figure's crossbar, then explicitly set to 1, then 1.25)
    to get a visual weight that reads clearly against the sina points
    without dominating them.
  - All of the above was iterated via standalone scratch scripts
    (`.R` files + `ggsave()` to PNG, viewed directly) rather than
    full Rmd re-knits, per request, until the figure was finalized;
    only then was it copied into the Rmd and the full document
    re-rendered to confirm.
- Both new figures are now also exported as standalone PNGs
  (`inundation_metrics/regression-figure.png` and
  `inundation_metrics/supplementary-site-colored.png`) via `ggsave()`
  calls added to their chunks, using `here::here()` rather than a
  project-root-relative path — `rmarkdown::render()` resets the
  working directory to the Rmd's own directory
  (`inundation_metrics/`) at the start of each chunk, so the
  `setwd(here::here())` done in `setup` only holds for that one
  chunk. Each export uses the same `width`/`height` (inches) as its
  chunk's `fig.width`/`fig.height`, so line widths, point sizes, and
  text scale identically to the copy embedded in the HTML report;
  only `dpi` (300, vs. knitr's default) differs, for a crisper
  standalone file. Added `/inundation_metrics/*.png` to `.gitignore`
  as a regenerable rendering artifact, alongside the existing
  `*.html` rule.
- Ran `lintr::lint()` on the Rmd before committing, fixing only the
  hits inside this session's new/changed lines (hanging-indent and a
  trailing blank line before a chunk's closing fence); left the
  pre-existing lint hits in the untouched `sina-plots`/`lme4`/`lm`
  chunks alone, per the "don't lint files this commit didn't touch"
  rule.
- Committed `.gitignore`, `README.md`, and the Rmd together (commit
  `cdcb140`); left the `rmarkdown::render()`-generated
  `inundation_metrics/report.md` intermediate file untracked, at the
  user's request.

## 2026-12-23 — branch five-site-hydrology

### Vegetation-class sampling: `resolve_veg_class_map()`, `sample_veg_class()`, `04` driver

Implemented the vegetation-class-vs-inundation-metrics plan from
`dev/workplan.md` (started 2026-12-21, interrupted mid-session, then
continued with some exploratory stats added directly by the user).

- `R/resolve_veg_class_map.R`: globs
  `map_<site>_*_all.tif` under a site's `maps/` directory (the file's
  numeric id segment varies unpredictably by site), erroring on 0 or
  >1 matches, mirroring `resolve_deployment_file()`'s shape. Added
  `veg_maps_dir` to `inundation_metrics/paths.yml`
  (`{sites_data_root}/{site}/maps`); not added to `lidar/paths.yml`'s
  copy of `sites_data_root` since nothing in `lidar/` resolves this
  path, so leaving its copy unchanged doesn't actually desync
  anything in practice -- flagged in case that changes later.
- `R/sample_veg_class.R`: nearest-cell-samples a categorical
  vegetation-class raster at each point's easting/northing (no
  bilinear interpolation, unlike `sample_dtm()`, since the raster is
  categorical), returning `veg_class` (an ordered factor, levels
  taken from the raster's own category table) and `veg_class_code`
  (integer). Same skip-if-exists CSV cache pattern as `sample_dtm()`.
  Both get `tests/testthat/test-*.R` coverage (16 tests total).
- `inundation_metrics/04_sample_vegetation_class.R`: drives the
  above across all 5 sites with logger data (skipping a site with no
  map yet, e.g. `oth`), writing per-site caches to
  `inundation_metrics/Data/veg_class_samples/<site>_veg_class.csv`
  and the combined result to `sites_combined_with_veg_class.Rds`/
  `.csv`. Result: 269 rows across `ess`/`peg`/`rr`/`wel`/`wes`; 19 end
  up with `veg_class = NA` (outside a map's extent, or on an
  unclassified cell) -- worth checking isn't concentrated in one site
  before drawing conclusions from the report.
- Fixed `resolve_veg_class_map()`'s `maps_dir` default from an inline
  `pathtools::get_path(...)` call (which `lintr`'s
  `indentation_linter` couldn't satisfy without exceeding the
  80-character line limit) to a `NULL` default resolved inside the
  function body -- matches the pattern already used by
  `resolve_ground_source.R`, `recalibrate.R`, etc.
- `inundation_metrics/05_vegetation_metrics_report.Rmd` had two
  chunks both labeled `sina-plots`, which made `knitr` error out
  ("Duplicate chunk label") and blocked any render. Renamed the
  second (the user's own exploratory variant, with median crossbars
  and a log-scaled y-axis) to `sina-plots-median` so the report
  renders end to end again. Left its exploratory content (that
  variant plus the `lmer`/`lm` + `emmeans` model-fitting chunks that
  follow it) untouched for now -- the user wants to revisit editing
  the report's content in a separate pass, after these commits.
- Deleted `dev/scratch_plot.R`/`dev/scratch_plot.png`: the user's own
  ad hoc exploration from the interrupted session, superseded by the
  report itself.
- Committing in two steps per the user's request: everything above
  except the `.Rmd`, then the `.Rmd` alone.

## 2026-12-21 — branch five-site-hydrology

### Close out five-site-hydrology plan; start vegetation-class analysis plan

`dev/workplan.md`'s five-site-hydrology plan (Phases 0-8) is done --
all the implemented/verified work is already detailed across this
file's entries from 2026-12-15 through 2026-12-21. Closed it out:
moved its remaining open items (OTH logger-count mismatch, OTH breach
assessment, OTH recalibration sign-off, the lidar CSF-tuning rollout
for WEL/WES/PEG, and the undecided downstream-recalibration-
visibility question) into a new `dev/pending.md` -- a standing to-do
list for open items orphaned by a closed-out plan, kept separate from
this worklog (a history of what happened, not a task list) per the
user's preference. The `recalibrate_sites.R`/pathtools-rewiring item
was left out of `pending.md` since it was a decision (intentionally
out of scope, not an open task), not a to-do.

`workplan.md` was reset to its placeholder, then immediately
repopulated with a new plan: sampling a colleague's per-site
vegetation-class maps (`U:/projects/uas_veg/sites/<site>/maps/
map_<site>_*_all.tif`) at each water-logger plot and building a
cross-site sina-plot report relating vegetation class to inundation
metrics. See `workplan.md` for that plan's detail; this entry only
records the closure of the prior one.

### Breach assessment wrap-up (rr, ess, wes, wel), sink-fill bugfix reruns, and full regression rerun

Built QGIS hydrology review projects for `wel`, `wes`, and `ess`
(per `dev/make_qgis_project.md`, cloned from `rr_hydrology.qgz`),
skipping `oth` since its one deployment (`2022_07_07`) hasn't been
through `01_calculate_metrics_and_combine.R` yet (recalibration not
marked complete). `wes_hydrology.qgz` loads both of its deployments
(`2022_08_15` and `2025_08_22`) side by side, via duplicated
layer-tree/legend/maplayer XML blocks with fresh UUIDs and
disambiguated display names. Essex Bay's `to_file` tree uses
`Orthos & DEMs` (with an ampersand, unlike other sites'
`Orthos and DEMs`), which needed `&amp;`-escaping in the `.qgs` XML.

Created `wes_breaches.gpkg` as a valid, empty (zero-feature)
GeoPackage (matching `ess_breaches.gpkg`'s precedent: layer
`wes_breaches`, EPSG:6491, `geom` column, integer `id` field) to
record "reviewed, no breach needed" for Westport, since a missing
file and an empty file mean different things to
`read_road_breaches()` (missing -> not yet assessed; empty ->
assessed, none needed). `wel_breaches.gpkg` was already present,
empty, from earlier review.

`03_sink_fill.R`'s output rasters for `wes`, `wel`, `ess`, `rr`, and
`peg` all predated commit `86248f2` (switch to
`FillDepressionsWangAndLiu`, 2026-12-21 16:52:04), so all five were
rerun (scoped `sites <-` + forced `unlink()` of old outputs +
`overwrite = TRUE`, reverted after each run -- not a permanent change
to `03_sink_fill.R`). One transient WhiteboxTools write failure on
the first `wes` attempt cleared on an immediate retry with no code
change; not investigated further as it didn't recur for any other
site.

With the user confirming breach assessment done for `peg`, `wel`,
`wes`, `rr`, and `ess`, added all five to `sites_with_fill_height` in
`01_calculate_metrics_and_combine.R` (was `c("peg")` only; `oth`
stays out, not yet assessed). Ran the full, unscoped
`01_calculate_metrics_and_combine.R` (all 6 sites) to refresh
`sites_combined.Rds`, every deployment's `inundation_metrics.csv` /
`{site}_inundation_metrics.gpkg` / `hydrology_report.html`. The first
two attempts failed partway through on `wel_inundation_metrics.gpkg`
with a GDAL "already exists" / OS-level "Device or resource busy"
error -- diagnosed as a genuine external file lock (most likely QGIS
with `wel_hydrology.qgz` open against that GeoPackage), not the
earlier transient issue; the run completed cleanly once the file was
closed.

Rendered `02_hydrology_regression_and_plots.Rmd` directly (no
params, so `single_deployment` is `FALSE` and the cross-site
`Model_Coefficients.csv` write actually runs -- the automated
per-deployment driver never triggers this path) to regenerate the
full cross-site regression report and `Model_Coefficients.csv`
reflecting the expanded `sites_with_fill_height`. Needed
`RSTUDIO_PANDOC` set to RStudio's bundled pandoc
(`C:/Program Files/RStudio/resources/app/bin/quarto/bin/tools`)
since pandoc isn't installed system-wide.

Updated `dev/workplan.md`'s "Breach assessment status" table (`wes`
and `wel` now "no breach needed"; corrected the `peg`/`rr` notes that
said "only site currently in..."/"not yet added to
`sites_with_fill_height`", since all five are now in it) and the two
other stale "currently just peg" references (the "Context /
decisions" bullet and the Phase 3 bullet). Updated the stale comment
in `02_hydrology_regression_and_plots.Rmd` above
`sites_with_fill_height` (previously said "scoped to peg for now,
pending ESS's recalibration fix..." -- both conditions are resolved;
reworded to point at the workplan's status table since the Rmd's
own list is derived from `data`, not hardcoded).

Committed `01_calculate_metrics_and_combine.R` (the
`sites_with_fill_height` expansion), `sites_combined.Rds`, and
`Model_Coefficients.csv` together, since all three reflect the same
run across the same five newly-assessed sites.

### Document the QGIS-project cloning process (peg -> rr)

Added `dev/make_qgis_project.md`, a runbook for building a new
site's `<site>_hydrology.qgz` by cloning an existing one (we used
`peg_hydrology.qgz` as the template to build `rr_hydrology.qgz`
earlier this session) rather than building one from scratch in QGIS.
Not tied to any R code -- this is a manual, scripted-edit process
using Python (not R: plain `readLines()` and a couple of unrelated
package-introspection calls segfaulted against this `.qgs` in this
R environment, so the doc steers a fresh session straight to Python
instead of re-discovering that the hard way), since `.qgz` is just a
zip of a `.qgs` XML file plus a small style-db resource.

The doc covers: extracting the template; a checklist of every
category of site-specific reference found in the XML (footprint,
breach-lines layer, recalibrated-logger CSV, inundation-metrics
GeoPackage -- including an easy-to-miss absolute-path copy inside
`<ProjectGpsSettings>` -- and the optional orthophoto context layer);
confirming the sink-fill raster paths need *no* edit at all since
they're already site-generic; gathering the new site's real paths
before editing (deployment date, footprint file format/extension,
which varies by site); picking an orthophoto via
`U:\projects\uas_veg\unity\pars\sites.txt`'s `standard` column
(flagged as low-stakes, since that layer is off by default and purely
for visual context); an ordered list of exact full-string
substitutions to make (not a blanket site-code find/replace, since
footprint format and ortho filename genuinely change shape, not just
spelling); repackaging into a `.qgz` with Python's `zipfile`; and a
verification checklist -- every real path resolves on disk, the
breaches GeoPackage correctly does *not* exist yet (never pre-create
an empty one just to make the layer "valid," since an empty breaches
file has the specific meaning "reviewed, no breach needed" --
creating one here would falsely claim that review happened), no
residual old-site-code references remain, and the XML still parses.

### Fix FillDepressions ponding bug in fill_sinks(); regenerate rr and peg sink-fill

User noticed RR's fill_height raster looked wrong -- almost the
entire marsh read as flooded, with a huge uniform ~2.6 m plateau
extending right to the edge of the ground raster. Diagnosed by
plotting raw ground elevation (smooth natural gradient, no visible
dam/ridge) against fill height (a massive uniform plateau), which
pointed away from a missing road breach and toward something wrong
with the fill algorithm itself. A synthetic single-cell-pit test of
`whitebox::wbt_fill_depressions()` (plain `FillDepressions`)
unexpectedly failed to fill even that trivial case, which, combined
with the user finding external reports of a known WhiteboxTools
`FillDepressions` bug, pointed at the tool itself rather than our
code or data. Confirmed via `whitebox::wbt_fill_depressions_wang_and_liu()`
(a separate, dedicated implementation of the same cited Wang & Liu
2006 algorithm) on RR's real ground raster: cells with `fill_height
> 0.02 m` dropped from 51.7% to 17.9% of the raster, and the uniform
~2.6 m plateau disappeared entirely, with max fill height dropping
from ~7.0 m to ~6.8 m but now concentrated in localized spots rather
than one giant artifact.

Changed `R/fill_sinks.R` to call
`whitebox::wbt_fill_depressions_wang_and_liu()` instead of
`whitebox::wbt_fill_depressions()` -- same call shape, so the change
is small. Dropped the `max_depth` parameter entirely, since
`FillDepressionsWangAndLiu`'s R wrapper doesn't expose it and no
caller passed a non-default value. Updated the roxygen doc to explain
why the dedicated tool is used instead of the plainly-named one
(documented here as the known-bug citation). Updated `README.md`'s
one reference to the old function name. Lint clean on the changed
file; no existing test file for `fill_sinks()` to update (never had
one -- it's whitebox-integration-only).

Regenerated sink-fill output for both sites so far assessed:
- **RR**: first run (unbreached, since no `rr_breaches.gpkg` existed
  yet) dropped max fill height from 7.04 m to 1.10 m and
  cells-with-fill from the majority of the raster down to 9.1% (on
  the final footprint-clipped output). The user then digitized
  `rr_breaches.gpkg` (1 crossing) and closed QGIS; rerunning with
  that breach applied dropped max fill height further to 0.29 m and
  cells-with-fill to 5.1% -- now dominated by plausible marsh
  microtopography rather than any artifact. `dev/workplan.md`'s
  breach-assessment table updated: rr is now "breached" (not yet
  added to `sites_with_fill_height`, since the user hasn't asked for
  that yet).
- **PEG**: re-ran for consistency even though it was already
  breached -- max fill height came out at 0.888 m, essentially
  unchanged from the pre-fix value of 0.89 m, confirming PEG's
  already-breached DTM wasn't meaningfully affected by this bug (the
  bug's giant-plateau failure mode needs a large un-pour-pointed low
  area to trigger, which breaching had already prevented).

Ran `inundation_metrics/01_calculate_metrics_and_combine.R`
afterward (full six-site driver) to refresh PEG's fill_height
sampling/CSV/GeoPackage/`sites_combined.Rds` and re-render its
`hydrology_report.html` with the corrected raster -- confirmed via
`sites_combined.Rds` that all 79 PEG rows still have non-NA
`fill_height` (max 0.475, unchanged) and RR rows correctly still show
0 non-NA (rr isn't in `sites_with_fill_height` yet). This run hit
the same NAS file-lock pattern as earlier sessions twice in a row
(`rr_inundation_metrics.gpkg` open, presumably in the RR QGIS
project while the user was reviewing it) before finally succeeding
cleanly once QGIS was closed -- not a bug, just a repeat of the
known external-lock issue.

Nothing committed yet.

### Update README with current recalibration/regression methods and new-site how-to checklists

Updated `README.md` to catch up with code that had drifted out of
sync with its descriptions, and added the two practical checklists
the user asked for.

Fixed stale/missing descriptions:
- The `inundation_metrics` overview bullet called `fill_height`
  "(anticipated)" -- it's implemented now (for breach-assessed
  sites), so reworded to reflect that.
- `01_calculate_metrics_and_combine.R`'s bullet didn't mention the
  `fill_height` sampling step (`sites_with_fill_height` allowlist) or
  the new `{site}_inundation_metrics.gpkg` export -- added both.
- `02_hydrology_regression_and_plots.Rmd`'s bullet didn't mention the
  two model families (`~Elevation` vs `~Elevation + fill_height`) or
  the `Predictors`/`Fill_Height` columns in `Model_Coefficients.csv`
  -- added.
- `03_sink_fill.R`'s bullet said a missing breaches file "runs
  unbreached, with a warning" with no mention of the empty-GeoPackage
  "no breach needed" convention added earlier this session -- added
  that distinction (warning vs. message) and noted its own site list
  is hardcoded, not read from `sites.txt`.
- Confirmed `logger_recalibration`'s existing "Method." prose section
  was already accurate against the current code (`recalibrate.R`,
  `read_recalibration_parameters.R`, `resolve_deployment_file.R`,
  `assess_water_logger_errors.R`'s actual default values) -- no
  changes needed there.

Added two new "Running this for a new site" checklists (numbered,
terse, user-facing -- what to create/set/run/assess, not what the
code does internally), one under `logger_recalibration/` and one
under `inundation_metrics/`:
- `logger_recalibration`'s 8-step list covers: adding the site to
  `sites.txt`/`selected_sites`, the raw/calibrated file layout, the
  deployment-info file's required columns, running
  `01_quantify_recalibration.R` (or `recalibrate()` directly),
  reviewing `recalibration_report.html`'s map for geographic bias
  patterns, the optional `do_not_recalibrate.csv`, setting
  `recalibration_complete`/`no_manual_exclusion`/`no_recalibration`
  in `recalibration_parameters.yml`, and the final rerun that
  produces the `_recalibrated.csv` `inundation_metrics` reads.
- `inundation_metrics`'s 9-step list covers: the
  `logger_recalibration` prerequisite, adding the site to `01`'s
  `selected_sites`, running `01` and assessing its `.gpkg`/
  `hydrology_report.html` output, then the optional `fill_height`
  path -- adding the site to `03_sink_fill.R`'s `sites` vector,
  assessing the fill-height raster in QGIS for implausible pooling,
  digitizing breach lines (or saving an empty GeoPackage for "no
  breach needed"), adding the site to `sites_with_fill_height`, and
  the `Model_Coefficients.csv` staleness caveat (`01`'s per-
  deployment renders never trigger the full-combine write that
  refreshes it).

No code changes -- `README.md` only. Not yet committed.

### Condense workplan; add breach-assessment tracking; empty-GeoPackage convention

Three things, all per direct request.

1. Added a convention for marking a site "reviewed, no breach needed"
   distinct from "not yet assessed": `R/read_road_breaches.R` now
   checks `nrow(lines) == 0L` right after reading the GeoPackage and,
   if so, emits a `message()` (not a `warning()`) and returns `NULL`
   -- "exists but has no features -- treating this as a reviewed site
   with no breaches needed." A missing file still warns ("not yet
   assessed"); an empty-but-valid GeoPackage at the same path is now a
   deliberate, distinguishable "assessed, no breach needed" signal,
   created via `sf::st_write()` on a zero-row `sf` object (or by
   digitizing nothing in QGIS and saving). Added a regression test
   (`read_road_breaches() messages, not warns, on an empty file`)
   asserting `expect_message()`/`expect_no_warning()`/`expect_null()`.
   Updated the function's roxygen doc,
   `inundation_metrics/03_sink_fill.R`'s header comment, and
   `dev/breach_roads.md`'s decision point 1 and status section to
   document this. Created
   `U:/projects/uas_veg/sites/ess/hydrology/ess_breaches.gpkg` as an
   empty GeoPackage (CRS EPSG:6491, matching `peg_breaches.gpkg`'s
   CRS) to record that ESS has been reviewed and doesn't need a
   breach line -- verified end to end against the real file
   (`read_road_breaches()` messages and returns `NULL` as designed).
   Full test suite green (181 passed) and `lintr` clean on both
   changed files after fixing one overlong `test_that()` title.

2. Refreshed the recalibration status: reran
   `logger_recalibration/01_quantify_recalibration.R` (the user had
   already fixed ESS's `recalibration_parameters.yml`, setting
   `no_manual_exclusion: true`) -- this produced
   `ess_2023_07_07_recalibrated.csv` for the first time, resolving
   `dev/workplan.md`'s Unresolved issue 4. Checked every deployment's
   `recalibration_parameters.yml` plus
   `do_not_recalibrate.csv`/`recalibrated.csv` existence directly on
   the NAS to build an accurate status table: 7 of 8 deployments are
   done, only `oth`/2022_07_07 remains pending (not yet manually
   reviewed). Also caught and fixed a stale date in two tables -- WES's
   second deployment is `2025_08_22` on disk, not `2025_10_21` as
   previously recorded.

3. Rewrote `dev/workplan.md`: condensed the long, now-largely-duplicate
   Phase 3 (plus its "addendum" and "Original plan" sub-sections) and
   Phase 4 sections down to short summary bullets inside the existing
   "done phases" list (all of their full detail already lives in
   `dev/worklog.md` and `dev/breach_roads.md`, so nothing was lost).
   Replaced the old single "[ ] Digitize breach lines for the other
   five sites" bullet with a new "## Breach assessment status"
   section: explains the two ways to mark a site reviewed (digitize
   real breach lines, or an empty GeoPackage for "no breach needed"),
   and a per-site table (`peg`: breached; `ess`: no breach needed;
   `rr`/`oth`/`wes`/`wel`: not assessed) with instructions for bringing
   a newly-assessed site into `sites_with_fill_height`. Updated the
   "Logger recalibration status by deployment" table and the "Context
   / decisions made with the user" bullets to reflect current reality
   (recalibration effectively done except `oth`; fill height no longer
   "RED only" but gated on breach-assessment status instead). Struck
   through Unresolved issue 4 as resolved. Updated two stale "Deferred"
   bullets (lidar CSF/`usgs_plus_floor` rollout framing; the old
   "`recalibration_complete` is `false` for every deployment" line,
   which hasn't been true since Phase 7 rolled out).

### Wire fill height into the regression, scoped to peg

Implemented Phase 3's remaining sample+join step and Phase 4's
regression extension (both previously only planned in
`dev/workplan.md`), scoped to `peg` per direct instruction to develop
and run on `peg` first, holding off on the other five sites until the
ESS recalibration inconsistency clears and their fill rasters are
assessed for missing breaches.

`inundation_metrics/01_calculate_metrics_and_combine.R`: added
`sites_with_fill_height <- c("peg")` near the top (comment explains
the scoping rationale and what expands it later). In the
per-deployment loop, right after `im` is built and before
`write_deployment_metrics()`, set `im$fill_height <- NA_real_`
unconditionally, then for sites in the allowlist: build
`sf::st_as_sf(im, coords = c("Easting", "Northing"), crs = 26919,
remove = FALSE)` (loggers are EPSG:26919; `fill_height_usgs.tif` is
EPSG:6491 -- `sample_dtm()`'s `sf` branch reprojects automatically via
`sf::st_transform()`), sample via `sample_dtm(fill_height_path,
loggers_sf, output_csv = "<analysis_dir>/fill_height_samples.csv",
overwrite = TRUE)`, assign `sampled$predicted` into `im$fill_height`.
Wrapped in `tryCatch` per site/deployment so a missing raster just
leaves `fill_height` `NA` with a message rather than crashing the
whole combine run. No changes needed to `write_deployment_metrics()`
-- extra columns pass through both the CSV and GeoPackage writer
unchanged.

`inundation_metrics/02_hydrology_regression_and_plots.Rmd`: rewrote
the "fit models" chunk. Builds two formula families (`~Elevation` for
every site, `~Elevation + fill_height` only for sites in a
data-derived `sites_with_fill_height` -- `data |> group_by(Site) |>
summarise(has_fill_height = any(!is.na(fill_height))) |>
filter(has_fill_height) |> pull(Site)`) as two separate
`expand.grid()` tables `rbind()`'d together, rather than one grid with
a formula list, so a site with no `fill_height` data never gets a
`~Elevation + fill_height` model attempted. Replaced `do.call(rbind,
lapply(models$model, coefficients))` with
`dplyr::bind_rows(lapply(models$model, function(m)
as.list(coefficients(m))))`, since the two families have different
coefficient names (`(Intercept)`/`Elevation` vs.
`(Intercept)`/`Elevation`/`fill_height`) -- `bind_rows()` fills the
missing `fill_height` column with `NA` for elevation-only rows instead
of erroring on plain `rbind()`. Added a `Predictors` column
(`"Elevation"` vs. `"Elevation + fill_height"`) to
`display_table`/`Model_Coefficients.csv`.

Two real bugs found while verifying against live data, both fixed:

1. `01_calculate_metrics_and_combine.R` only ever renders the Rmd in
   per-deployment (`single_deployment`) mode -- there's no call that
   renders the full cross-site combine, so `Model_Coefficients.csv`
   was stale (dated 2026-12-16, predating this entire session) until
   rendered directly via
   `rmarkdown::render("inundation_metrics/02_hydrology_regression_and_plots.Rmd")`
   with no params. Not wired into the driver -- flagged in
   `dev/workplan.md` but not treated as blocking, since regenerating
   it by hand works.
2. In `single_deployment` mode for any site other than `peg` (e.g.
   `rr`), `sites_with_fill_height` comes back empty for that one-site
   subset, so `bind_rows()` never adds a `fill_height` column at all,
   and `select(..., Fill_Height = fill_height, ...)` crashed with
   "Can't select columns that don't exist." This halted the very first
   full pipeline rerun partway through report rendering. Fixed with a
   guard right after `cbind(models, coef)`: `if (!"fill_height" %in%
   names(models)) models$fill_height <- NA_real_`.

Also hit a second Windows file lock (GDAL "already exists" on
`peg_inundation_metrics.gpkg`, from `delete_dsn = TRUE` failing to
remove a file QGIS had open) -- same class of issue as the earlier CSV
lock; resolved once QGIS was closed, no code change needed.

Verified: `lintr::lint()` clean on both changed files (0 hits in the
new/changed "fit models" chunk -- pre-existing lint hits in untouched
chunks of the Rmd were left alone per the project's
don't-lint-untouched-code convention). Full `devtools::load_all()` +
`testthat::test_dir()` suite green, 178 passed, no regressions (no
`R/` functions changed this round). Live-verified against real data:
`peg`'s 79 logger rows all got a non-NA `fill_height` (0 to 0.475 m,
median 0); every other site's rows stayed `NA`. Regenerated
`Model_Coefficients.csv` shows both model families for `peg` (e.g.
`Percentile_95_Depth`, `"Plat,Edge,Ditch"`: adjusted R² 0.768 -> 0.863
with `fill_height` added) and only the elevation-only family for
every other site. `sites_combined.Rds` and `Model_Coefficients.csv`
are both regenerated and modified in git, not yet committed.

### Plan fill-height regression wiring; flag ESS recalibration inconsistency

Drafted (plan only, not implemented) a detailed design for Phase 3's
remaining sample+join step and Phase 4's regression extension,
written directly into `dev/workplan.md`'s Phase 3/Phase 4 sections:
CRS reprojection requirement (logger `Easting`/`Northing` are
EPSG:26919, `fill_height_usgs.tif` is EPSG:6491, and `sample_dtm()`'s
`data.frame` branch does not reproject, so an `sf` object with
`crs = 26919` must be built first); the join point
(`01_calculate_metrics_and_combine.R`, right after `im` is built and
before `write_deployment_metrics()`, so one join feeds the CSV, the
GeoPackage, and `sites_combined.Rds` at once); `sample_dtm()`'s
caching risk (needs `overwrite = TRUE` or a dedicated cache path);
and a coefficient-table wrinkle in `02_hydrology_regression_and_plots.
Rmd` (`do.call(rbind, lapply(models$model, coefficients))` will break
once elevation-only and `elevation + fill_height` models coexist with
different coefficient names -- needs `dplyr::bind_rows()` instead).
Flagged two explicit decision points for the user: (A) whether to use
all six sites' current `fill_height` now even though only `peg` has
been through the Phase 3 addendum's breach-correction, or wait for
the rest to be digitized; (B) that Phase 4's old "RED only, this
round" text is stale since Phase 3 already produced
`fill_height_usgs.tif` for all six sites.

Also added "Unresolved issue 4" to `dev/workplan.md`: ESS
`2023_07_07`'s `recalibration_parameters.yml` has
`recalibration_complete: yes` but `no_manual_exclusion: no` and no
`do_not_recalibrate.csv` on disk -- `recalibrate()`'s guard clause
errors on this combination (surfaced by the full
`logger_recalibration/01_quantify_recalibration.R` rerun below).
Needs a human decision: add a `do_not_recalibrate.csv` or set
`no_manual_exclusion: true`.

### Full recalibration workflow rerun, all sites

Ran `logger_recalibration/01_quantify_recalibration.R` across all 8
deployments, per direct instruction to just run the existing driver
and let its own `tryCatch`/guard clauses surface problems, rather
than pre-auditing `recalibration_parameters.yml` files by hand.
`wes`/2022_08_15 -- previously missing its `recalibrated.csv` -- now
has one for the first time (`no_manual_exclusion: yes`, so
`recalibrate()`'s stricter manual-review guard didn't block it).
`oth`/2022_07_07 ran fine with no `recalibrated.csv`, expected since
`recalibration_complete` is still `false` there (pending manual
review, not an inconsistency). `ess`/2023_07_07 hit the guard clause
described above as a real parameter inconsistency (see Unresolved
issue 4). Per-logger serial-mismatch messages (not parameter
inconsistencies) also surfaced for several sites (`rr`, both `wes`
deployments, `peg`/2025_10_28, `ess`) -- the same kind of mismatch
already seen in earlier metrics runs, not new.

### Export GeoPackage alongside inundation-metrics CSV

`write_deployment_metrics()` (`R/write_deployment_metrics.R`) now
writes both the existing CSV and a new
`<site>_inundation_metrics.gpkg` (`sf::st_as_sf()` on
`Easting`/`Northing`, `crs = 26919`, `delete_dsn = TRUE`) in the same
`analysis/` folder, named with the site code so QGIS shows which site
is loaded. Rows missing `Easting`/`Northing` are dropped from the
GeoPackage (with a warning) but kept in the CSV. Errors if `im$Site`
isn't a single, consistent value. Updated the roxygen doc and
`tests/testthat/test-write_deployment_metrics.R` (3 `test_that()`
blocks, 16 assertions: writes both outputs correctly with matching
coordinates/CRS; drops no-coordinate rows from the GeoPackage only;
errors on an inconsistent `Site`). Fixed lint hits (line length,
hanging indent) before considering it done; full suite green after
`devtools::load_all()` + `testthat::test_dir()`.

Reran `inundation_metrics/01_calculate_metrics_and_combine.R` across
all deployments to generate the new GeoPackages. First attempt failed
with "Cannot open file for writing" on
`peg/2023_08_03/analysis/inundation_metrics.csv` -- diagnosed as an
OS-level file lock (confirmed via a direct `file(path, open = "w")`
attempt returning `Permission denied`), not a code bug; the user
closed whatever had it open and the rerun succeeded. 5 deployments
produced CSV+GeoPackage (`rr`/2022_09_15, `wes`/2025_08_22,
`wel`/2022_10_19, `peg`/2023_08_03, `peg`/2025_10_28); spot-checked
`peg`/2023_08_03's GeoPackage (40 rows, EPSG:26919, expected
columns). 3 deployments were skipped for pre-existing, unrelated
recalibration-signoff reasons (`oth`/2022_07_07, `ess`/2023_07_07,
`wes`/2022_08_15 was missing its `recalibrated.csv` at the time --
fixed by the recalibration rerun above).
`inundation_metrics/Data/sites_combined.Rds` was regenerated by the
run and is modified in git but not yet committed.

### Update workplan.md / README.md for breaching + footprint clip

User asked whether `dev/workplan.md` and `README.md` were up to
date after the breaching/clipping work (previous two sub-entries
below). They weren't:

- `dev/workplan.md`'s Phase 3 described `03_sink_fill.R` as just
  `resolve_ground_source()` -> `fill_sinks()` across all six sites,
  with no mention of the new breach/clip steps, `dev/breach_roads.md`,
  or the current peg-only real-world status. Added a "Phase 3
  addendum" sub-section recording all three.
- `README.md`'s `inundation_metrics/` section never documented
  `03_sink_fill.R` at all (a gap predating this session -- Phase 3
  itself was done 2026-12-18 per the workplan, also undocumented
  there). Added a bullet covering the full pipeline: resolve ->
  breach -> fill -> clip, pointing at `dev/breach_roads.md`.

### Run breach + fill + clip pipeline live for peg

First live run of the new breaching/clipping pipeline (previous
sub-entry below). The user renamed the pre-breach
`sites_data_root/peg/hydrology/sink_fill/` to `sink_fill_no_breach/`
first, as a reference, then asked to run `03_sink_fill.R`'s logic for
`peg` alone.

Ran it (`resolve_ground_source("peg", "usgs")` ->
`read_road_breaches()` -> `breach_roads()` -> `fill_sinks()` ->
`crop_to_footprint()`, each step matching `03_sink_fill.R`'s per-site
loop) and wrote `filled_usgs.tif`/`fill_height_usgs.tif` to the fresh
`sink_fill/`.

Verified the breach actually did something, not just ran without
error: `breach_roads()` lowered 81 cells by up to 1.77 m (the two
digitized crossings' sampled midpoint elevations dropped by 1.59 m
and 0.74 m respectively). More importantly, compared the new
fill-height raster against the `sink_fill_no_breach/` reference
(cropped/resampled to the same grid first, since the new one is also
footprint-clipped): max fill height dropped from 3.83 m to 0.89 m,
139,373 cells had their fill height reduced by more than 5 cm (only
35 increased, likely clip/resample edge noise), and total fill
volume (sum of fill-height cells) dropped by roughly 10x (171,699 ->
18,459, arbitrary units). Confirms the road was damming a
meaningfully-sized upstream area pre-breach, and that breaching
fixes it as intended.

Not committed yet -- NAS raster writes only, nothing in the repo
changed by this run itself.

### Implement road/culvert breaching + footprint clip for sink-fill

Implemented the plan in `dev/breach_roads.md` (design discussion
happened earlier this session; see that file for the full rationale
and decision history, not duplicated here).

New functions:

- `R/breach_roads.R` -- `breach_roads(dtm, segments, all_touched =
  TRUE, only_lower = TRUE, sample_method = "bilinear")`. Lowers a
  `terra::SpatRaster` along one or more straight-line segments
  (`data.frame(x1, y1, x2, y2)`, already in the raster's CRS):
  samples the DTM at each segment's two endpoints, rasterizes the
  segment with `terra::cells(..., touches = all_touched)` (terra's
  `ALL_TOUCHED` equivalent), and linearly interpolates elevation
  along the touched cells by projecting each cell center onto the
  segment. `only_lower = TRUE` takes `pmin(original, interpolated)`
  so a cell is never raised. Stays file-I/O-free and CRS-agnostic --
  purely a raster operation.
- `R/read_road_breaches.R` -- `read_road_breaches(path, raster_crs)`.
  Reads a per-site GeoPackage of breach line features, validates and
  normalizes them, reprojects to `raster_crs` (via
  `sf::st_transform()`, matching `sample_dtm()`'s existing CRS-
  reprojection precedent), and returns the `segments` data frame
  `breach_roads()` expects. Missing file -> `warning()` + `NULL` (lets
  the caller proceed unbreached so the fill-height raster can be
  inspected for implausible pooling, rather than hard-erroring).
  Validation rejects a feature with more than one part or more than
  two distinct vertices (a real multi-segment line), but **accepts
  single-part `MULTILINESTRING`** and **collapses duplicated
  consecutive vertices** -- both added after testing against the
  user's real `peg_breaches.gpkg` (see below).
- `R/crop_to_footprint.R` -- `crop_to_footprint(raster, footprint)`.
  `terra::crop()` + `terra::mask()` against a footprint polygon
  (reprojecting it to the raster's CRS if needed); accepts either
  object or a path to either, for both arguments.

Path/driver wiring:

- `inundation_metrics/paths.yml`: new `road_breaches_file` template,
  `{sites_data_root}/{site}/hydrology/{site}_breaches.gpkg`.
- `inundation_metrics/03_sink_fill.R`: per site, after
  `resolve_ground_source()` and before `fill_sinks()`, reads and
  applies breach lines if `<site>_breaches.gpkg` exists; after
  `fill_sinks()` writes its outputs, crops/masks both
  (`filled_ground_raster`/`fill_height_raster`) to `site_footprint`
  (resolved from `lidar/paths.yml` via
  `pathtools::with_path_scheme()`, same pattern
  `resolve_ground_source()` already uses) and overwrites them in
  place via a temp file + copy (writing straight back to the path
  being read from risks terra/GDAL read/write interleaving) --
  confirmed with the user that these paths are the canonical final
  product, not an intermediate worth preserving unclipped.

Tests: `tests/testthat/test-breach_roads.R` (9 assertions, synthetic
rasters, no NAS/WhiteboxTools dependency so these run as real
automated tests), `test-read_road_breaches.R` (now 16 assertions
across 8 `test_that()` blocks), `test-crop_to_footprint.R` (4
assertions). Full suite green via `devtools::load_all()` +
`testthat::test_dir("tests/testthat")`. Linted all new/changed files
with `lintr::lint()` against the project's `.lintr` -- clean after
fixing a few line-length/hanging-indent hits.

Real-data validation: the user had started digitizing breach lines
(`U:/projects/uas_veg/sites/peg/hydrology/peg_breaches.gpkg`, 2
features) while this was being implemented. Ran `read_road_breaches()`
against it directly and found two things the original design hadn't
anticipated: both features were typed `MULTILINESTRING` with a single
part each (QGIS/GDAL commonly declares a line layer "Multi" even when
every feature is a single part), and one feature had a duplicated
trailing vertex (3 coordinates, last two identical -- a likely
double-click-to-end digitizing artifact). Fixed `read_road_breaches()`
to handle both cases rather than rejecting them, added regression
tests for each, and reconfirmed it now resolves `peg_breaches.gpkg`
to two correct segments.

Not yet done: no breach lines have been run through the full live
pipeline (`breach_roads()` + `fill_sinks()` + footprint clip) -- next
step is an actual `inundation_metrics/03_sink_fill.R` run for `peg`.
Nothing committed yet.

### Resolve oth's missing site_footprint too

Same fix as `ess` below, for `oth`: the user copied both
`OTH_100ac_Mask_24Mar23.*` and `OTH_200ac_Mask_24Mar23.*` from their
pre-migration location onto `sites_data_root/oth/site_footprint/`;
copied the `100ac` set's six sidecar files to the canonical
`oth_footprint.*` name in the same directory (`oth` was already in
`lidar/paths.yml`'s `site` enum, unlike `ess`, so no config change
needed here).

Verified `resolve_ground_source("oth", method = "usgs")` resolves
(4 USGS tiles, 2 newly downloaded via `download_usgs_tile()`) and
re-ran `03_sink_fill.R` across all six sites: every site now
succeeds, no skips remain. `oth`'s `fill_height`/`filled` rasters
written to `U:/projects/uas_veg/sites/oth/hydrology/sink_fill/`.
Not committed yet (NAS file copy only, nothing in the repo changed).

### Commit Phase 3 work; resolve ess's missing site_footprint

Committed the previous session's sink-fill ground-source work
(`f67d6a8`): `R/resolve_ground_source.R`,
`inundation_metrics/03_sink_fill.R`, the `inundation_metrics/
paths.yml` path templates, and the `dev/workplan.md`/`worklog.md`/
`backlog.md` updates -- staged only those files, leaving unrelated
pre-existing unstaged changes (`logger_recalibration/*`, the deleted
`02_hydrology_regression_and_plots.html`) alone since they're another
in-progress edit, not this session's work.

Then chased down why `ess` was skipping `03_sink_fill.R`: its
`sites_data_root/ess/site_footprint/` directory was empty, and
separately `lidar/paths.yml`'s enumerated `site` parameter didn't
list `"ess"` at all. Traced `ess`'s footprint to its pre-migration
location -- `U:/projects/uas_veg/to_file/Data_AllSites/Original
Vector/Site Footprint/ESS_100ac_Mask_27Mar23.shp` (plus a `200ac`
sibling) -- the root `sites.txt`'s legacy `footprint` column paths
resolve against, confirming every other migrated site's footprint
came from the same tree. The user moved both `ESS_*ac_Mask_27Mar23.*`
shapefiles onto `sites_data_root/ess/site_footprint/` directly, then
asked for a copy of the `100ac` one under the canonical name (matching
`wel`/`nor`/`bar`/`esx`'s `<site>_footprint.*` convention) so the
default `site_footprint` template resolves it with no override
needed: copied all six sidecar files (`.shp/.shx/.dbf/.prj/.cpg/.qmd`)
to `ess_footprint.*` in the same directory. Added `ess` to `lidar/
paths.yml`'s `site` enum (`[rr, oth, wel, nor, peg, bar, esx, wes,
ess]`).

Verified: `resolve_ground_source("ess", method = "usgs")` now resolves
(one USGS tile, `be_19TCH354723.tif`, sensible elevation range) and
`03_sink_fill.R` now succeeds for `ess` too -- wrote
`U:/projects/uas_veg/sites/ess/hydrology/sink_fill/filled_usgs.tif`/
`fill_height_usgs.tif`. Re-ran the full driver across all six sites:
`rr`/`wes`/`wel`/`peg`/`ess` all skip-recompute or succeed; `oth` is
now the only remaining skip (still no `site_footprint` on disk --
same unmigrated-footprint issue as `ess` had, not yet addressed).
Not committed yet -- `lidar/paths.yml`'s enum change and the NAS
footprint-file copy are the only outstanding pieces from this entry.

## 2026-12-18 — branch five-site-hydrology

### Revise and implement Phase 3 — sink-fill ground-source selection

Revised Phase 3 of `dev/workplan.md` (fill-height predictor plumbing)
away from its original RED-only/`build_ground_raster()`-only design,
prompted by two findings:

- `build_ground_raster()` dispatches on whichever `ground_reference.
  method` is already recorded in `lidar/runs.yml` for a site --
  there's no way for a caller to pick a different method per call, so
  it can't serve a "choose the ground source for sink-fill
  independently of the veg-height decision" requirement.
- The lidar scratch drive (`E:`) is unmounted this session (confirmed
  via `Get-PSDrive` -- only `C:`, `D:`, `U:` present), but that only
  blocks the lidar-*derived* ground rasters (CSF / `usgs_plus_floor`,
  materialized under `E:/uas_scratch/lidar/...`). The USGS mosaic
  (`usgs_root`) and the orthophoto DEMs (`photo_dem`, under
  `legacy_data_root`) both live on `U:`, which is mounted -- confirmed
  by listing an actual `rr` photo-DEM file on disk. So those two
  sources are usable and testable right now, contrary to the initial
  assumption that "scratch unavailable" blocked all non-USGS options.

Full revised plan (with user sign-off on the two open decisions --
NAS-based output location, and running USGS across all six sites
rather than RED only) is in `dev/workplan.md`'s Phase 3.

**Added `R/resolve_ground_source.R`**: `resolve_ground_source(site,
method, date = NULL, photo_dem_source = NULL, target_epsg = 6491L)`,
a read-only lookup returning a single-band `terra::SpatRaster`
reprojected to `target_epsg`, dispatching on `method`:
`"usgs"` (`merge_usgs_tiles()`), `"photo_dem"` (`lidar/paths.yml`'s
`photo_dem` overrides, via a new `photo_dem_source` argument),
`"csf"` (reads -- doesn't build -- the flight's already-built CSF
raster via `get_run_config()`), `"usgs_plus_floor"` (reads the
already-built `corrected_ground_raster`). The latter two error with a
message pointing at the tuning driver to run first, rather than
attempting to build anything.

All four methods resolve against `lidar/paths.yml`, while the
intended caller (the new driver below) has `inundation_metrics/
paths.yml` active -- discovered that naively combining both scheme
files via `path_scheme(c(...))` hard-errors, because the two files
declare conflicting enumerated `site` values (`lidar/paths.yml` has
`nor`/`bar`/`esx` but not `ess`; `inundation_metrics/paths.yml` has
`ess` but not `nor`/`bar`/`esx`) and pathtools doesn't union
same-named parameter declarations across files. Solved by having
`resolve_ground_source()` wrap its whole body in
`pathtools::with_path_scheme("lidar/paths.yml", {...})`, which
temporarily activates that scheme and restores whatever was active
before on exit (confirmed with a manual before/inner/after probe) --
no shared-config edits needed, and the function works regardless of
which scheme its caller has active.

**Added path templates to `inundation_metrics/paths.yml`** (not
`lidar/paths.yml` -- hydrology output, per that file's existing
organizational split): `sink_fill_dir` (`{sites_data_root}/{site}/
hydrology/sink_fill`, on `U:`, independent of the scratch drive),
`filled_ground_raster`, `fill_height_raster` -- both keyed by a new
free-form `ground_source` parameter (e.g. `"usgs"`,
`"photo_dem_spring_hesai"`) so different methods/variants for the
same site don't collide.

**Added `inundation_metrics/03_sink_fill.R`**: loops the six
hydrology sites for one hardcoded `ground_source_method` (`"usgs"`
for now), calling `resolve_ground_source()` then `fill_sinks()`,
`tryCatch`-skipping any site whose footprint/tile lookup fails
(matching `01_calculate_metrics_and_combine.R`'s skip-not-fail
pattern) -- `oth`/`ess` are expected to skip (no `site_footprint` on
disk).

**Verification**: `lintr::lint()` clean on both new `.R` files.
Smoke-tested `resolve_ground_source("rr", method = "usgs")` directly
(resolves, reprojects to EPSG:6491, correct extent/resolution) and
the full pipeline through `fill_sinks()`, which wrote
`U:/projects/uas_veg/sites/rr/hydrology/sink_fill/filled_usgs.tif`
and `.../fill_height_usgs.tif`. No automated test added for
`resolve_ground_source()`, matching the existing precedent for its
sibling functions (`merge_usgs_tiles()`, `build_ground_raster()`,
`fill_sinks()`, none of which have a `tests/testthat/` entry) -- all
depend on external NAS data or GDAL. Full suite still passes once
`tidyverse` and `pracma` are attached (`library(tidyverse);
library(pracma); testthat::test_dir("tests/testthat")` --
139 passing, 0 failing); without those two attached, pre-existing
unrelated failures surface (`bind_rows`/`read_csv`/`rename`/
`findpeaks` not found) -- not something this session's changes caused
or fixed.

Also smoke-tested the `"photo_dem"` branch
(`resolve_ground_source("rr", method = "photo_dem", photo_dem_source
= "spring_hesai")`): resolves and returns a raster already in
EPSG:6491 (no reprojection triggered), confirming that source is
reachable without the scratch drive too, as expected. Noted but not
addressed: the raw DEM is very high-resolution (~2.3 cm, 50803 x
54949 px) and its value range (-48.7 m to 63.5 m) is well outside any
plausible marsh elevation, i.e. it carries the usual
photogrammetry-DEM no-data/outlier spikes uncorrected -- fine for
confirming `resolve_ground_source()` resolves the right file, but
`fill_sinks()` on this source as-is would need those outliers masked
first; not attempted this session.

Flagged (parked in `dev/backlog.md`, not implemented): before running
`"csf"`/`"photo_dem"` through sink-fill for real, both should be
resampled to a coarser resolution first -- the USGS source in actual
use is already coarse (~0.5 m/px) so this doesn't block current work.

Also discovered and parked in `dev/backlog.md`: `lidar/paths.yml`'s
enumerated `site` parameter doesn't include `"ess"` at all (it has
`rr, oth, wel, nor, peg, bar, esx, wes`), so any `resolve_ground_source()`
call for `site = "ess"` fails pathtools' enum validation before ever
reaching a file-existence check. Not a regression from this session's
work -- `ess` has no `site_footprint` on disk either, so the net
effect (skip) is the same either way -- but worth fixing in
`lidar/paths.yml` directly if/when `ess` gets lidar data, since right
now the error message is misleadingly about an invalid parameter value
rather than missing data.

**Ran `inundation_metrics/03_sink_fill.R`** (method `"usgs"`) across
all six hydrology sites: `rr` skipped (outputs already existed from
the earlier smoke test), `oth` and `ess` skipped as expected (no
`site_footprint` on disk -- `ess` additionally hits the enum issue
above), `wes`/`wel`/`peg` all succeeded, writing
`U:/projects/uas_veg/sites/<site>/hydrology/sink_fill/filled_usgs.tif`
and `.../fill_height_usgs.tif`. Confirmed on disk (file sizes: `wes`
~93 MB/58 MB, `wel` ~59 MB/18 MB, `peg` ~57 MB/21 MB for
filled/fill-height respectively). Nothing committed yet.

### Run PEG 2023_08_03's recalibration and inundation metrics; implement Phase 8

Ran the actual end-to-end verification that Phase 7's wiring works
against real data, then implemented Phase 8 (per-deployment hydrology
report + metrics CSV) on top of it.

**Recalibration run**: confirmed PEG `2023_08_03`'s NAS
`recalibration_parameters.yml` already had `recalibration_complete:
yes` (user's own manual sign-off, done outside this session) but no
`peg_2023_08_03_recalibrated.csv` existed yet. Ran
`recalibrate("peg", "2023_08_03")` directly -- wrote
`peg_2023_08_03_recalibrated.csv` (17 of 40 loggers corrected) and
confirmed `Original Elevation`/`Elevation` look right (unchanged
loggers keep the same value in both columns; corrected ones differ by
the per-logger `mean_wse_diff`). Then re-ran
`logger_recalibration/01_quantify_recalibration.R` (the full batch
driver) to pick up the other 7 deployments too -- this seeded a
default-all-`FALSE` `recalibration_parameters.yml` for each of them
(none existed before), without touching PEG's already-`true` flags.
Updated the new "Logger recalibration status by deployment" table in
`dev/workplan.md` to record this. No repo-tracked files changed by
either run -- all writes landed on the NAS.

**Phase 8 design note**: decision 1's original recommendation was to
render the per-deployment report immediately after
`calculate_inundation_metrics()`, inside `01`'s first per-deployment
loop -- mirroring `recalibrate()`. In practice that would render from
a *stale* `sites_combined.Rds` (the Rmd reads that file itself rather
than taking `data` as an argument, and the first loop runs before the
combine/write-back happens). Fixed by rendering in a second pass,
after `data <- do.call(rbind, result)` and `write_rds()` -- looping
over `unique(data[c("Site", "deployment_date")])` so each render reads
the just-refreshed file. The new metrics-CSV write stayed in the
first loop (no staleness concern there -- it writes `im` directly, not
something read back off disk).

**Implementation**:
- `inundation_metrics/02_hydrology_regression_and_plots.Rmd` gained a
  `params: {site: NULL, date_deployed: NULL}` YAML block; the setup
  chunk sets `single_deployment <- !is.null(params$site) &&
  !is.null(params$date_deployed)` and filters `data` to that
  site/`deployment_date` when both are supplied; the fit-models chunk
  skips the `Model_Coefficients.csv` write (guarded on
  `!single_deployment`) since that file is a cross-deployment
  artifact, but still shows the `kable()` table inline either way.
- New `R/write_deployment_metrics.R` (`write_deployment_metrics(im,
  output_file)`): creates the parent dir if needed and writes `im` as
  a CSV. One function, one file, roxygen-documented, per convention --
  gives the write a stable, testable, reusable name rather than
  inlining `dir.create()`/`write_csv()` directly in the driver script.
  New `tests/testthat/test-write_deployment_metrics.R` covers it
  (writes to a nested nonexistent dir, round-trips the content).
- `inundation_metrics/01_calculate_metrics_and_combine.R`: after
  tagging `im$Site`/`im$deployment_date` in the first loop, resolves
  `analysis_dir` via `pathtools::get_path()` and calls
  `write_deployment_metrics(im, file.path(analysis_dir,
  "inundation_metrics.csv"))`. After the combine/`write_rds()`, a new
  second loop renders `02_hydrology_regression_and_plots.Rmd` with
  `params = list(site =, date_deployed =)` to
  `analysis_dir/hydrology_report.html`, for every deployment that
  made it into `data` -- unconditional, independent of
  `recalibration_complete`/`no_recalibration`.
- Updated `README.md`'s `inundation_metrics/` section to describe both
  new behaviors.
- Full suite (139 tests, up from 138) passes. Linted all 4 touched
  files; fixed the 2-space-indent/line-length hits in the lines this
  change actually added to the Rmd (its pre-existing body has
  unrelated 2-space-indent lint debt throughout, left alone per
  CLAUDE.md's drive-by-cleanup rule) and in the new test file.

**End-to-end verification**: re-ran `01_calculate_metrics_and_combine.R`
for real. All 7 not-yet-signed-off deployments skipped with the
expected "hasn't been marked complete" message (same as before Phase
8 -- this is Phase 7's gating, unchanged); PEG `2023_08_03` succeeded.
Confirmed `inundation_metrics.csv` was written to its `analysis/` dir
with the full per-logger metrics table (`Proportion_Time_Inundated`,
`Elevation`, etc., tagged `Site`/`deployment_date`), `hydrology_report
.html` rendered cleanly with the single-site coefficient table, and
`Model_Coefficients.csv` was untouched (confirms the single-deployment
guard). `sites_combined.Rds` is now correctly scoped to just PEG
`2023_08_03` (40 rows) -- down from all 8 deployments previously,
which was stale relative to Phase 7's gating (generated before that
gating actually took effect in a real run). User renamed the old
`inundation_metrics/02_hydrology_regression_and_plots.html` to
`...-pre-recalibation.html` to diff against once the cross-deployment
report is re-rendered after every deployment is signed off.

### Collapse dev/workplan.md's resolved phases to short pointers

Trimmed `dev/workplan.md` from 695 to 164 lines. Collapsed Phases 0,
1, 2, 2b, 5, 6, and 7 (all done/implemented) down to one-line-each
pointers into `dev/worklog.md`, which already carries the full
design/implementation record for each -- nothing substantive was
lost, since every phase's detail was already duplicated there via
worklog entries made at the time. Also collapsed the two resolved
"Unresolved issues" (WES `Exclude`-column discards, ESS's
trailing-NA Phase 2 crash) to single-line pointers, leaving the
still-open OTH logger-count-mismatch issue in full. Left Phase 3
(fill-height predictor plumbing) and Phase 4 (extend the regression
with fill height) untouched since neither is started. Moved Phase
7's "parked" downstream-reporting idea into the Deferred section as
its own bullet, alongside the pre-existing per-deployment sign-off
bullet. Updated the stale "Logger recalibration: quantify only for
now" decision bullet, since Phase 7 has since wired recalibration
into the regression.

### Remove the stale repo-committed inundation_metrics/Data/<SITE>/ raw copies

Removed the `OTH`/`RED`/`WEL`/`WES` folders under
`inundation_metrics/Data/` (15 files, ~190K total) via `git rm -r`.
Confirmed via grep that nothing in `R/` or the driver scripts reads
from these paths anymore -- the only hit was an unrelated comment in
`R/read_logger.R` referencing an old example path -- consistent with
the NAS migration (`inundation_metrics/paths.yml`) having fully
replaced them. Dropped the now-done "removing them is a deferred
cleanup" paragraph from `README.md`'s `inundation_metrics/` section,
and replaced the stale deferred-cleanup bullet in `dev/workplan.md`
with one reflecting Phase 7's actual current status (wiring is done;
what's left is each deployment's manual `recalibration_complete`/
`no_recalibration` sign-off).

### Implement Phase 7: wire logger recalibration into the inundation_metrics regression

Implemented the full Phase 7 design. New
`R/read_recalibration_parameters.R` manages
`recalibration_parameters.yml` (auto-creates with all-false defaults
if missing, backfills any missing flags into an existing file, leaves
a complete file untouched). New `R/write_recalibrated_deployments.R`
copies a raw deployment file verbatim, adds an `Original Elevation`
column, and overwrites `Elevation` with `original_elevation -
mean_wse_diff` for every `use == TRUE` logger. `resolve_deployment_file()`
gained an opt-in `apply_recalibration = FALSE` parameter: default
behavior is unchanged (raw file only), but `apply_recalibration =
TRUE` reads `recalibration_parameters.yml` and returns the
recalibrated file when `recalibration_complete: true`, falls back to
the raw file when `no_recalibration: true`, and errors otherwise (or
if `recalibration_complete` is true but the recalibrated file doesn't
exist). `recalibrate()` now reads/creates
`recalibration_parameters.yml` up front, throws a hard error if
`recalibration_complete: true` but `do_not_recalibrate.csv` is
missing and `no_manual_exclusion` isn't true, and otherwise writes
`<site>_<date_deployed>_recalibrated.csv` only when
`recalibration_complete: true` and `no_recalibration: false`. Added
two new `pathtools` templates (`recalibrated_deployment_file`,
`recalibration_parameters_file`) to `inundation_metrics/paths.yml`,
and updated `01_calculate_metrics_and_combine.R`'s
`resolve_deployment_file()` call to pass `apply_recalibration =
TRUE`. Added new tests (`test-read_recalibration_parameters.R`,
`test-write_recalibrated_deployments.R`) plus new cases in
`test-recalibrate.R` and `test-resolve_deployment_file.R` covering
the gated write, the consistency-check error, and
`resolve_deployment_file()`'s three-way branch; updated the two
pre-existing `recalibrate()` tests to override the new
`recalibration_parameters_file` parameter. Full suite (54 tests)
passes, all touched files lint clean. Verified end to end against
real PEG `2023_08_03` data: first confirmed the default-flags call
leaves `recalibration_complete` false and
`resolve_deployment_file(apply_recalibration = TRUE)` errors clearly;
then temporarily flipped `recalibration_complete` to true
(`do_not_recalibrate.csv` already exists for this deployment) to
confirm `recalibrate()` writes a correct
`peg_2023_08_03_recalibrated.csv` (17 of 40 loggers corrected, exact
match against `mean_wse_diff`) and that
`resolve_deployment_file(apply_recalibration = TRUE)` then resolves
to it -- then restored `recalibration_parameters.yml` to all-false
and deleted the verification `recalibrated.csv`, leaving the real NAS
deployment in its original (not-yet-signed-off) state. Updated
`README.md`'s `logger_recalibration/` section to describe the new
files/flags, and closed out `dev/workplan.md`'s Phase 7 with a note
that `01_calculate_metrics_and_combine.R` will now hard-error for
every deployment until at least one is signed off
(`recalibration_complete: true` or `no_recalibration: true`), since
none are yet.

### Resolve Phase 7's remaining open questions

Went through the three "still open" items from Phase 7's design.
(1) `inundation_metrics/`-side resolution: rather than a new, separate
function, `resolve_deployment_file()` itself gains an opt-in
`apply_recalibration = FALSE` parameter. `recalibrate()` and both
`.Rmd` reports keep calling it with the default, unchanged, so they
keep reading the raw `deployments.csv` (avoiding the
compounding-correction risk a shared default would create);
`01_calculate_metrics_and_combine.R` is the only caller that passes
`apply_recalibration = TRUE`, triggering the
`recalibration_complete`/`no_recalibration` flag check. (2) Confirmed
by reading `R/read_water_logger_deployments.R` that no code change is
needed for it to tolerate the new `Original Elevation` column --
it already keeps only a fixed, required column set via `select(...,
all_of(final_cols))`, silently dropping anything extra. (3) Test
coverage shape confirmed as previously sketched, now covering the
`apply_recalibration` branch instead of a separate function. Also
explicitly parked (not part of this plan) deciding how recalibration
should be tracked/surfaced further downstream in the regression --
the user wants reports to eventually indicate it happened, with a bit
more detail, but no mechanism chosen yet. Updated `dev/workplan.md`
accordingly. Still not implemented -- planning only, but all open
design questions are now resolved.

### Make the manual-exclusion consistency check an error, not a warning

Changed Phase 7's consistency check inside `recalibrate()`: the
inconsistent state of `recalibration_complete: true`,
`no_manual_exclusion: false`, and a missing `do_not_recalibrate.csv`
now throws a hard error instead of issuing a `warning()`. Claiming
review is complete while showing no sign the manual
geographic-pattern check happened shouldn't be allowed to pass
silently. Updated `dev/workplan.md`'s flag-usage description and the
test-coverage bullet to match. Still not implemented -- planning
only.

### Make recalibration_parameters.yml handling forward-compatible with new flags

Expanded Phase 7's handling of a preexisting `recalibration_parameters.yml`
to cover future flag additions: if the file doesn't exist,
`recalibrate()` creates it with all current flags at their defaults;
if it exists but is missing one or more of the current flags, it adds
just the missing ones at their default values and writes the file
back, leaving existing flags untouched; if it already has all current
flags, it's left alone entirely. Updated `dev/workplan.md`'s
"Who writes the recalibrated file" section and the test-coverage
bullet to describe all three cases. Still not implemented -- planning
only.

### Gate Phase 7's recalibrated-file write by flag instead of writing unconditionally

Revised the previous day's decision ("recalibrate() writes
`<site>_<date_deployed>_recalibrated.csv` unconditionally on every
call") after the user thought about it overnight. `recalibrate()` now
only writes the recalibrated file when `recalibration_complete: true`
*and* `no_recalibration: false` -- otherwise it skips the write
entirely, so the file is never present in a not-yet-trustworthy
state. The three flags (`no_manual_exclusion`, `no_recalibration`,
`recalibration_complete`) and the auto-create-`recalibration_parameters.yml`
-if-missing behavior are unchanged; only the write condition moved
from "always" to "only when signed off and not waived." Updated
`dev/workplan.md`'s "Who writes the recalibrated file" section and
the related test-coverage bullet to match. Still not implemented --
planning only.

## 2026-12-17 — branch five-site-hydrology

### Finalize Phase 7's design: calibrated_elevations.csv and parameters.par

Resolved the remaining open question in Phase 7's design (wiring
logger recalibration into the `inundation_metrics` regression).
Decided `recalibrate()` itself writes
`<site>_<date_deployed>_recalibrated.csv` unconditionally on every
call (rejecting the earlier separate "finalize step" idea), keeping
the recalibrated file always in sync with the report.
`recalibration_parameters.yml` (renamed from the working name
`parameters.yml`, still unprefixed) is auto-created by
`recalibrate()` with all three flags `false`, but only if it doesn't
already exist, so a human's edits are never clobbered. Added a third
flag, `recalibration_complete` (default `false`), which is the actual
gate `inundation_metrics/` checks before trusting the recalibrated
file -- not file existence, since the file now always exists once
`recalibrate()` has run. `no_manual_exclusion`'s role shifted: it no
longer gates a write, but instead feeds a new consistency check
inside `recalibrate()` that issues a `warning()` if
`recalibration_complete` is `TRUE` but `do_not_recalibrate.csv` is
missing and `no_manual_exclusion` isn't `TRUE` -- flagging a
seemingly-incomplete manual review rather than blocking the run.
`no_recalibration` remains the explicit "skip recalibration entirely"
opt-out, distinct from `recalibration_complete: false`
("recalibration exists but isn't signed off"). Reaffirmed that
`inundation_metrics/`'s resolution logic must be a new, separate
function rather than extending `resolve_deployment_file()`, since
`recalibrate()` must always read the raw `deployments.csv` as its own
input to avoid compounding corrections across reruns. Rewrote
`dev/workplan.md`'s Phase 7 "Decided with the user" section,
flag-gating description, and open-questions list to match. Still not
implemented -- planning only; next step requires explicit go-ahead
before writing code.

### Corrected Phase 7's file naming/shape after a mix-up

The previous Phase 7 write-up had the two new files' naming backwards
and the elevations file's shape wrong, from a mistyped answer earlier
in the conversation. Corrected per the user: the flags file is
`parameters.yml` (not `.par`), no site/date prefix. The elevations
file is `<site>_<date_deployed>_recalibrated.csv` -- same prefix
convention as `deployments.csv` (not unprefixed as previously
written), and instead of a narrow 3-column file, it carries every
column the real deployments file has (confirmed the live header for
PEG `2023_08_03`: `Map ID,Northings,Eastings,Elevation,Serial,Type,
Water,Date Deployed,Time Deployed,Date Pulled,Time Pulled,Notes,
Calibrated,Exclude`) plus a new `Original Elevation` column (Title
Case with a space, matching the existing multi-word column
convention); `Elevation` itself holds the calibrated value. This
makes the new file a structural drop-in replacement for
`deployments.csv` rather than a separate file to join elevation out
of -- `inundation_metrics/`'s deployment-file resolution step would
pick between the two files rather than reading elevation separately
and overlaying it. Rewrote `dev/workplan.md`'s Phase 7 "Decided with
the user" section accordingly; the two flags' gating logic
(`no_manual_exclusion` for the finalize step, `no_recalibration` for
`inundation_metrics/`'s read path) is unchanged from before, just
renamed from `parameters.par`. No code changes yet.

### Fleshed out dev/workplan.md Phase 7's design with the user's calibrated-elevations-file proposal

Discussed and settled the design for wiring logger recalibration into
the inundation_metrics regression: two new per-deployment files, both
unprefixed and living in the deployment folder (not `analysis_dir`)
-- `calibrated_elevations.csv` (`serial`/`original_elevation`/
`elevation`, read by `inundation_metrics/` going forward instead of
`recalibration_summary.csv` directly) and `parameters.par` (optional
YAML, two flags: `no_manual_exclusion` and `no_recalibration`, both
defaulting to `false`). Clarified via back-and-forth that the two
flags gate two separate consumption points rather than the existing
`recalibrate()` quantify/report step (which stays ungated so the
report remains usable for doing the manual review in the first
place): a new finalize step requires `do_not_recalibrate.csv` before
writing `calibrated_elevations.csv` unless `no_manual_exclusion` is
`true`, and `inundation_metrics/`'s read path requires
`calibrated_elevations.csv` before proceeding unless `no_recalibration`
is `true` -- both erroring defensively rather than silently falling
back, since `parameters.par`'s absence (the common case, since only
PEG has completed manual review) means both flags default `false`.
Rewrote `dev/workplan.md`'s Phase 7 section with this full design,
replacing the earlier open-ended "where to wire it in" options. Left
open: exact function names/locations, `calibrated_elevations.csv`'s
final filename (currently a placeholder), and test coverage shape.
No code changes yet -- still at the planning stage, pending final
sign-off before implementing.

### Added dev/workplan.md Phase 7: a sketch for wiring recalibration into the inundation_metrics regression

Per the user's request, added a new "Phase 7" section to
`dev/workplan.md` outlining how recalibration could be incorporated
into the inundation-metrics regression: the arithmetic
(`corrected_elevation <- elevation - mean_wse_diff`, derived from
`calculate_water_surface_elevation()`'s `water_surface_elevation =
elevation + depth`), two options for where to wire it in (inside
`read_water_logger_deployments()` vs. a new dedicated function called
from `01_calculate_metrics_and_combine.R`), and three open questions
needing the user's input before implementing. Explicitly flagged that
only PEG has completed the manual geographic-pattern review (the
third adjustment criterion) as of 2026-12-17 -- every other
site/deployment's `use == candidate` reflects no review having
happened, not a review that cleared them. Also trimmed the related
"Deferred" bullet, which still described the now-renamed
`candidate_adjustment` column, to point at the new Phase 7 section
instead of re-describing already-done work inline. No code changes --
this is a sketch for discussion/sign-off, consistent with "plan
before implementing."

Confirmed there was nothing else to commit from rendering all 8
deployments' reports earlier (`recalibration_report.html` lives on
the NAS only, not tracked by git, per the existing Phase 1 decision)
-- the only repo change from that step was the already-committed
`recalibration_report.Rmd` paragraph move (commit `40f232a`).

### Moved the candidate/blocked/use symbology description above the map plot

`recalibration_report.Rmd` described the map's black-dot/red-dot/
red-ring markers only near the final table, well after the map
itself. Added a plain-language paragraph describing the three
markers directly above the "interactive map" chunk (right after the
existing mean-difference/SD-circle-size explanation), and trimmed the
near-duplicate explanation down by the table to a one-line pointer
back up to that section, rather than repeating the same explanation
twice in one report. Re-rendered `recalibrate("peg", "2023_08_03")`
to confirm it knits cleanly with the new paragraph present.

### Wired in do_not_recalibrate.csv, renamed recalibrate column to candidate/blocked/use, renamed rerun_recalibration() to recalibrate()

Implemented the do-not-recalibrate mechanism decided earlier today:
`read_do_not_recalibrate()` (new, `R/`) reads a deployment's optional
`<site>_<date_deployed>_do_not_recalibrate.csv` (serial + reason
columns), returning zero rows if the file doesn't exist. A new
`do_not_recalibrate_file` pathtools template was added to
`inundation_metrics/paths.yml`.

`assess_water_logger_errors()`'s `recalibrate` column (added earlier
today) was renamed to `candidate`. `prep_spatial_data()` gained a
`blocked_serials` parameter: it now also computes `blocked` (serial
in the do-not-recalibrate list) and `use <- candidate & !blocked` --
the single column the `inundation_metrics/` regression pipeline is
meant to consume later. `recalibrate()` (see rename below) resolves
`do_not_recalibrate_file` via pathtools (overridable, like its other
paths) and passes the blocked serials through.

`map_logger_error()` now draws three small (2px) status markers
instead of one: a black dot for `use`, a solid red dot for a blocked
candidate (override in effect), and a hollow red ring for a blocked
logger that wasn't a candidate anyway -- matching the labeling
discussed with the user (candidate/blocked/use over a single 4-level
label, to avoid collapsing TRUE-Blocked and FALSE-Blocked into one
value). `recalibration_report.Rmd`'s final table drops `use` (derivable,
meant for the other pipeline) and blanks `FALSE` for `candidate`/
`blocked` for visual contrast with `TRUE`; its column-description
bullets and the top-level `README.md`'s "Method" section were updated
to match.

Per the user's request to avoid duplicating the per-deployment
pipeline logic between the two driver scripts,
`01_quantify_recalibration.R` was refactored to just discover which
sites/deployments exist on the NAS and call `recalibrate()` once per
deployment (with `render_report = FALSE`) -- removing roughly 50
lines of logic that used to be duplicated between it and the
`recalibrate()`/`rerun_recalibration()` function. `rerun_recalibration()`
was then renamed to `recalibrate()` (file and test file renamed via
`git mv`) per the user's request, now that it's the one real
per-deployment pipeline rather than a wrapper around duplicated code.

Test coverage: renamed `recalibrate`/`candidate_adjustment` references
in `test-assess_water_logger_errors.R`; `test-spatial_plotting.R`
gained a new case for `blocked`/`use` via `blocked_serials`; new
`test-read_do_not_recalibrate.R` covers the missing-file and
existing-file cases; `test-recalibrate.R` gained a case verifying a
`do_not_recalibrate_file` override blocks the right serial and a
`blocked`/`use` assertion on the existing orchestration test (no file
-> nothing blocked). Full suite passes, `lintr::lint()` clean on all
new/changed lines (pre-existing style debt elsewhere in touched files
left alone, per convention).

Verified against real data: PEG `2023_08_03` already has a real
`do_not_recalibrate.csv` on the NAS (11 serials, with reasons like
"high in watershed. clustered with similar differences. Seems real.")
-- re-running `recalibrate("peg", "2023_08_03")` correctly produced
11 `blocked` (6 of them also `candidate`, i.e. red dot; 5 not, i.e.
red ring), 23 `candidate`, 17 `use`, confirmed in both the written
CSV and the rendered report's leaflet markers (1 black marker layer,
2 red layers -- one solid, one hollow -- via direct inspection of the
HTML's embedded JSON). Also ran the full `01_quantify_recalibration.R`
batch across all sites/deployments with the refactored driver -- all
8 deployments wrote successfully (one transient failure on PEG
`2025_10_28` from a Windows file lock, Excel had
`recalibration_summary.csv` open; resolved by closing it and
rerunning just that one deployment via `recalibrate()`).

### Decided the do-not-recalibrate mechanism's file layout (no code changes)

Discussed how to flag loggers that shouldn't get a recalibration
elevation correction even if `candidate_adjustment` flags them —
two options considered: a `do_not_recalibrate` column on the
deployments file, or a separate table. The user prefers the separate
table, since the deployments file represents field data and this is
an analysis-side judgment made later.

Decided: a new per-deployment file,
`<site>_<date_deployed>_do_not_recalibrate.csv`, living in each
deployment folder alongside `<site>_<date_deployed>_deployments.csv`
(mirroring its naming convention), with columns for logger serial
and a reason. This will eventually be wired into the
`inundation_metrics/` regression pipeline (not
`logger_recalibration/`, which only flags candidates and doesn't
apply any correction) — explicitly deferred, no code changes made
this session. Recorded in `dev/workplan.md`'s "Deferred" section.

### Rewrote README.md's Structure section, removed logger_recalibration/README.md

Audited `README.md` against the actual code and found it stale: the
`inundation_metrics/` subsection claimed `ess` was "pending
migration" (it's fully migrated — `selected_sites` in
`01_calculate_metrics_and_combine.R` includes it), claimed required
data "is included in the git repository" (both `01` driver scripts
now resolve everything via `pathtools`/`paths.yml` against the NAS;
the committed `inundation_metrics/Data/<SITE>/` folders are unused
legacy remnants, noted as a deferred cleanup), and named the wrong
output filename (`four_sites.Rds` instead of the actual
`sites_combined.Rds`). The `logger_recalibration/` subsection
predated this session's work entirely — it didn't mention
`02_render_recalibration_reports.R`, `rerun_recalibration()`,
`add_exclude_column()`, `logger_detail_report.Rmd`/
`render_logger_detail.R`, or the `min_tide_fraction`/
`candidate_adjustment` logic, and still called the scripts "separate
exploratory scripts by another collaborator."

Rewrote both subsections to be terse and accurate:
`inundation_metrics/` now describes the NAS/`pathtools`-based layout
and lists the correct output filename and site list;
`logger_recalibration/` now folds in the uniform-high-tide-
water-surface rationale (previously only in
`logger_recalibration/README.md`) plus the `candidate_adjustment`
concept, and lists all the current scripts/functions.

Removed `logger_recalibration/README.md` (`git rm`) per explicit
instruction not to duplicate the same material across two README
files — its rationale content was merged into the top-level README
instead. Confirmed via `grep` that nothing else in the repo links to
it (only a plain-text mention in a past `dev/worklog.md` entry, not a
real link).

### Made min_tide_fraction = 0.9 the default, added candidate_adjustment flag, sorted the report table by SD

Follow-up to the 0.7/0.8/0.9 comparison sweep below: the user picked
`0.9`, finalized the elevation-adjustment criteria thresholds first
discussed at the very start of this `min_tide_fraction`/adjustment-
criteria work (n and ratio), and asked for the report's per-logger
table sorted by SD descending.

- **`R/assess_water_logger_errors.R`**: `min_tide_fraction`'s default
  changed from `0` to `0.9`. Added `min_n_for_adjustment = 10` and
  `min_ratio_for_adjustment = 1.5` parameters and a new
  `candidate_adjustment` logical column (`!is.na(ratio) & n >=
  min_n_for_adjustment & ratio >= min_ratio_for_adjustment`) to the
  per-logger `summary` table -- the quantitative half of the 3-part
  adjustment criteria discussed earlier (n, ratio, and a geographic-
  pattern check left to manual review, e.g. via `map_logger_error()`,
  not encoded here). Read `n`/`ratio` thresholds as inclusive
  (`>=`) -- please flag if either was meant to be a strict `>`.
  Also added `candidate_adjustment = FALSE` to the "dropped due to
  depth" fallback rows so `rbind()` still has matching columns.
  Updated roxygen `@param`/`@return`.
- **`R/spatial_plotting.R`**: `prep_spatial_data()`'s `summarise()`
  whitelist (`mean_wse_diff`/`sd_wse_diff`/`ratio`/`n`) now also
  carries `candidate_adjustment = first(candidate_adjustment)`
  through -- it's an explicit column whitelist, so the new column
  would otherwise have been silently dropped before reaching
  `recalibration_summary.csv`.
- **`R/rerun_recalibration.R`**: `min_tide_fraction` default changed
  to `0.9` to match; reverted the prior commit's report-filename
  change back to the fixed `"recalibration_report.html"`, since a
  single settled default no longer needs per-value filenames.
- **`logger_recalibration/01_quantify_recalibration.R`**: top-level
  `min_tide_fraction` variable changed from `0` to `0.9`.
- **`logger_recalibration/recalibration_report.Rmd`**: added
  `spatial <- arrange(spatial, desc(sd_wse_diff))` right after reading
  `recalibration_summary.csv`, so both table chunks that display
  `spatial` (the abbreviated preview near the top and the full table
  near the bottom) inherit the same SD-descending order with one
  change. `candidate_adjustment` shows up automatically in the full
  table (not added to the abbreviated preview's explicit column
  whitelist, which also excludes `ratio`).
- **Tests**: `test-assess_water_logger_errors.R` -- the two existing
  `min_tide_fraction` cases now pass `min_tide_fraction = 0`
  explicitly (previously relied on the old default); added a case
  confirming the *new* default (0.9) also drops the fixture's lower
  tide; added a new `test_that()` for `candidate_adjustment` covering
  both the n and ratio thresholds independently (using overridden
  thresholds against the existing small fixture, rather than building
  a new one just to reach real n/ratio values >= the real defaults).
  `test-spatial_plotting.R`'s fixture gained a `candidate_adjustment`
  column (required now that `prep_spatial_data()` selects it) with an
  assertion it survives the join. `test-rerun_recalibration.R` now
  passes `min_tide_fraction = 0` explicitly, decoupling that
  orchestration test from the new default.
- Verified: full suite passes (`library(tidyverse)`, `library(pracma)`,
  `library(VulnToolkit)`, `library(sf)` attached); `lintr::lint()`
  clean on every changed line. Re-ran `rerun_recalibration("wel",
  "2022_10_19")` for real: 15 of 38 loggers flagged
  `candidate_adjustment = TRUE`, table in the rendered HTML confirmed
  sorted by SD descending and showing the new column.
- Cleanup: deleted the 4 `recalibration_report_mtf*.html` sweep files
  from `.../peg/water_logger/2025_10_28/analysis/` (no longer useful
  now that `0.9` is the settled default and the filename-embedding
  change was reverted), then re-ran `rerun_recalibration("peg",
  "2025_10_28")` with the new default so that deployment's canonical
  `recalibration_summary.csv`/`recalibration_consensus.csv`/
  `recalibration_report.html` reflect `min_tide_fraction = 0.9`
  (19 consensus rows) instead of the `0` they were left at by the
  earlier sweep's restore pass.

### Embedded min_tide_fraction in rerun_recalibration()'s report filename; ran a 3-value sweep for PEG 2025_10_28

So comparing different `min_tide_fraction` values for the same
deployment doesn't overwrite the previous run's report.

- **`R/rerun_recalibration.R`**: the rendered report's `output_file`
  is now `sprintf("recalibration_report_mtf%s.html",
  min_tide_fraction)` instead of the fixed
  `"recalibration_report.html"`. The two CSVs (`recalibration_summary
  .csv`/`recalibration_consensus.csv`) keep their fixed names, since
  `recalibration_report.Rmd` itself reads them under those exact
  names -- so each `rerun_recalibration()` call still overwrites
  them with whatever `min_tide_fraction` it was just called with.
  Updated roxygen `@return` to document this.
- Ran `rerun_recalibration("peg", "2025_10_28", min_tide_fraction =
  x)` for `x` in `0.7, 0.8, 0.9`, then once more at the default (`0`)
  to restore the canonical (unfiltered) CSVs/consensus for this
  deployment. Consensus row counts: 235 (unfiltered) -> 97 (0.7) -> 31
  (0.8) -> 19 (0.9), confirming the filter tightens as expected.
  Reports landed at `.../peg/water_logger/2025_10_28/analysis/
  recalibration_report_mtf{0.7,0.8,0.9}.html`; the restore pass left
  `recalibration_summary.csv`/`recalibration_consensus.csv` back at
  their unfiltered values (same as before this sweep) plus a
  `recalibration_report_mtf0.html` that duplicates the existing
  `recalibration_report.html` (the latter untouched, from the
  regular batch driver).
- Verified: `lintr::lint()` clean on `R/rerun_recalibration.R`; full
  `test-rerun_recalibration.R` still passes (uses `render_report =
  FALSE`, so unaffected by the filename change, but confirms nothing
  else broke).

### Added min_tide_fraction to filter out low (neap-like) consensus high tides

From looking at PEG `2025_10_28`'s per-logger drill-down reports: the
user noticed logger/consensus discrepancies look smaller on higher
high tides and bigger on lower ones. Added a pre-filter, independent
of (and prior to) the separate elevation-adjustment-criteria
discussion (n > 8, ratio threshold, geographic pattern), to drop
lower-elevation common high tides from the per-logger error stats
entirely. See `dev/workplan.md`, Phase 6, for the full design
discussion (peak basis, per-instant vs. per-cluster filtering, and
naming were each discussed and decided with the user before
implementing).

- **`R/assess_water_logger_errors.R`**: new `min_tide_fraction = 0`
  parameter (default keeps every common high tide, i.e. unchanged
  behavior). When `> 0`, computes `peak_wse = max(mean_wse)` over all
  retained common-high-tide rows (including the +/-2 padding points,
  not just official tide instants) right after the per-`date_time`
  consensus is computed, then drops any row below
  `min_tide_fraction * peak_wse` -- each row (official or padding)
  evaluated independently, not as a cluster -- before building both
  the persisted `consensus` table and the per-logger summary stats,
  so both reflect the same filtered set. Updated roxygen `@param`.
- **`logger_recalibration/01_quantify_recalibration.R`**: added a
  top-level `min_tide_fraction <- 0` variable (next to `min_depth`),
  passed through to `assess_water_logger_errors()`; tags both output
  CSVs with the value used (alongside the existing `site`/
  `deployment_date` tagging) for traceability.
- **`R/rerun_recalibration.R`**: added the same `min_tide_fraction = 0`
  parameter, passed through and tagged the same way.
- **`logger_recalibration/recalibration_report.Rmd`**: the final
  table's `select(-site, -deployment_date)` now also drops
  `-min_tide_fraction`, since the new tagging column would otherwise
  show up repeated on every displayed row (same reasoning as the
  existing `site`/`deployment_date` exclusion). No other changes --
  the report only reads already-computed/written CSVs, so nothing
  else in it depends on how they were filtered upstream.
  `logger_detail_report.Rmd` needed no change: its one table of
  `consensus` columns already whitelists which ones to display.
- **`tests/testthat/test-assess_water_logger_errors.R`**: new test
  case extends the existing 2-logger fixture with a third, lower
  common high tide; asserts `min_tide_fraction = 0` (default) keeps
  all 3 tides unchanged, while `0.95` drops the lower one from both
  `consensus` and the per-logger `n`/stats.
- **`tests/testthat/test-rerun_recalibration.R`**: added assertions
  that `min_tide_fraction` is tagged (as `0`, the default used) onto
  both the returned `spatial` and `consensus`.
- Verified: full suite passes (`library(tidyverse)`, `library(pracma)`,
  `library(VulnToolkit)`, `library(sf)` attached); `lintr::lint()`
  clean on all changed `.R`/test files and on the touched line of
  `recalibration_report.Rmd`. Spot-checked against real data (PEG
  `2025_10_28`, writing to a temp `analysis_dir` rather than
  overwriting the real output): `min_tide_fraction = 0` gave the same
  235 consensus rows as before (unaffected); `0.8` dropped it to 31.

### Filtered logger_detail_report.Rmd's detail table/plot by depth

`logger_detail_report.Rmd`'s per-tide difference-from-consensus table
and plot weren't filtering out high tides where the logger's own
recorded depth was too low to trust -- i.e. where it may have been
above water rather than actually submerged -- unlike the main
`recalibration_report.Rmd`/`assess_water_logger_errors()`, which
already exclude those via `min_depth`. A near-dry reading there could
show up as a spurious outlier in the drill-down view.

- **`logger_recalibration/logger_detail_report.Rmd`**: turned
  `min_depth` into a report param (default `0.1`, matching the main
  report's fixed `min_depth`) in place of a hardcoded local variable
  of the same value, and added `filter(depth > min_depth)` to the
  `detail` tibble after the `consensus` join, so filtered tides drop
  out of both the difference table and plot.
- **`logger_recalibration/render_logger_detail.R`**: updated the
  ad hoc example target from `wel`/`2022_10_19`/`20358395` to
  `peg`/`2023_08_03`/`21666923` (the logger being investigated now).
- Verified: re-rendered the report for `peg`/`2023_08_03`/`21666923`
  with the new filter -- knits cleanly. (No new/changed lint hits on
  the lines this touched; the file has pre-existing style debt
  elsewhere, left untouched per convention.)

### Added rerun_recalibration() as a reusable single-deployment rerun

Turned the throwaway script used to rerun PEG 2023_08_03 (below) into
a proper `R/` function, `rerun_recalibration(site, date_deployed,
...)`, since a single-deployment rerun (e.g. after excluding an
outlier logger) is expected to come up again.

- **`R/rerun_recalibration.R`** (new): runs the same per-deployment
  steps as `01_quantify_recalibration.R` (read deployments, find
  common high tides, assess errors/consensus, write
  `recalibration_summary.csv`/`recalibration_consensus.csv`) and, by
  default, `02_render_recalibration_reports.R` (render
  `recalibration_report.Rmd`) for one `site`/`date_deployed`. Unlike
  the batch drivers, errors are not caught/skipped -- they propagate,
  since the caller already cares about this one deployment. Takes
  optional overrides for `type_synonyms`/`calibrated_dir`/
  `analysis_dir`/`deployment_file` (normally resolved via
  `pathtools`/`resolve_deployment_file()`) so the data-processing half
  can be tested without a real NAS path or `pathtools` scheme; note
  that `recalibration_report.Rmd` itself re-resolves those paths from
  `site`/`date_deployed`, so the overrides don't reach it -- rendering
  only works for a real, on-disk deployment (`render_report = FALSE`
  skips it).
- **`tests/testthat/test-rerun_recalibration.R`** (new): builds a
  3-logger fixture with a real, detectable synthetic semidiurnal tide
  signal (period chosen as a multiple of the 10-minute sample grid so
  both peaks land on-grid rather than between two equal samples,
  which `pracma::findpeaks()` won't treat as a peak) -- needed because
  `find_common_high_tides()` requires a tide to be detected by >= 3
  loggers, unlike `test-assess_water_logger_errors.R`'s 2-logger
  fixture, which feeds `common_high_tides` in directly and bypasses
  that. Checks the wrapper ran the real pipeline end to end: one
  summary row per logger, 10 consensus rows (2 official tides x 5
  padding points each) with 2 flagged `is_official`, correct
  `site`/`deployment_date` tags, and that the written CSVs match the
  returned data. Exact per-logger statistics aren't re-verified here
  (already covered by `test-assess_water_logger_errors.R`).
- Note: this is the first test to exercise `find_common_high_tides()`
  (via its call to `find_high_tides()`'s bare `findpeaks()`), so
  running the suite now also requires `library(pracma)` attached
  beforehand -- same pre-existing quirk as the `library(tidyverse)`
  requirement (helper-source.R only sources `R/`, it doesn't attach
  packages; this matches how every driver script already works, just
  not previously hit by a test).
- Verified: full suite passes with `library(tidyverse)`,
  `library(pracma)`, `library(VulnToolkit)`, and `library(sf)`
  attached; `lintr::lint()` clean on both new files; re-ran
  `rerun_recalibration("peg", "2023_08_03")` for real (against the
  live NAS data) and got identical output to the throwaway script's
  earlier run (39 of 40 loggers processed, same single expected error
  for the excluded serial, report rendered).

### Reran PEG 2023_08_03 recalibration after excluding an outlier logger

User hand-edited `peg_2023_08_03_deployments.csv` on the NAS to mark
serial `20389386` as excluded (an extreme outlier). Reran the
recalibration data step and report for just that one deployment
(via a throwaway script replicating `01_quantify_recalibration.R`'s
and `02_render_recalibration_reports.R`'s per-deployment logic for
`site = "peg"`, `date_deployed = "2023_08_03"`, deleted after use --
no changes to the numbered driver scripts).

- Confirmed `read_water_logger_deployments()` dropped the excluded
  serial (message: "1 logger(s) excluded via deployment file's
  `Exclude` column: SN 20389386"; 39 of 40 loggers remain).
- Regenerated `recalibration_summary.csv` and
  `recalibration_consensus.csv` in
  `.../peg/water_logger/2023_08_03/analysis/` from the 39 remaining
  loggers (the one pre-existing processing error, for serial
  `20389386` itself being "missing from the deployments table", is
  expected now that it's excluded).
- Re-rendered `recalibration_report.html` in the same directory.

### Documented and tested add_exclude_column()

Added roxygen documentation and a test file for
`R/add_exclude_column.R` (the function itself had already been
written, untracked, before this session). It adds a blank `Exclude`
column to an existing water logger deployment `.csv` file by editing
the raw text lines (append `,Exclude` to the header, `,` to every
other line) rather than round-tripping through a data frame, so
existing formatting is untouched; it verifies the edit round-trips
cleanly before swapping the file in, keeping the pre-edit file as a
`*_original.csv` backup. This is the write-side companion to
`read_water_logger_deployments()`'s existing `Exclude`-column support.

- **`R/add_exclude_column.R`**: added full roxygen docs
  (`@param`/`@details`/`@return`/`@examples`); fixed whitespace/style
  (trailing whitespace, missing spaces around parens, line length)
  to pass `lintr::lint()` cleanly; corrected a stale comment that
  described the verification step as checking a data-frame
  round-trip when it's actually a plain-text comparison; minor
  readability tweaks (added spaces after `message()`'s `:`, explicit
  `invisible(NULL)` returns). No logic changes.
- **`tests/testthat/test-add_exclude_column.R`** (new): covers the
  success path (header/rows gain the new column, original content is
  preserved in the backup file, the new column reads back as blank
  rather than literal text), the already-has-`Exclude` no-op path,
  and three error paths (nonexistent file, non-`.csv` extension, a
  stale backup already present).
- Verified: full suite passes (added 10 new assertions across 5
  `test_that()` blocks, no failures), `lintr::lint()` clean on both
  files.

## 2026-12-16 — branch five-site-hydrology

### Implemented the per-logger drill-down report

Implemented `dev/logger_report.md`'s plan (see that file for the
full design discussion/rationale) for investigating anomalies the
recalibration report flags in a specific logger. Summary of what
landed, by file:

- **`R/assess_water_logger_errors.R`**: now returns
  `list(summary = ..., consensus = ...)` instead of a bare data
  frame. `consensus` is the per-common-high-tide across-logger
  `mean_wse`/`sd_wse` that was already being computed internally
  (via `group_by(date_time)`) and then discarded once collapsed to
  the per-serial summary -- persisting it lets a per-logger report
  compare one logger against the consensus without re-reading every
  other logger's file. Updated the roxygen `@return` accordingly.
- **`tests/testthat/test-assess_water_logger_errors.R`**: updated for
  the new `list` return shape (`result$summary`, `result$consensus`);
  added an assertion on `consensus`'s 2 rows/values for the existing
  2-high-tide fixture.
- **`logger_recalibration/01_quantify_recalibration.R`**: unpacks the
  new return shape, tags `consensus` with `site`/`deployment_date`
  (matching `spatial`), adds an `is_official` logical column
  (`consensus$date_time %in% tides$official_common_high_tides_clean`
  -- `tides` already computes this via `find_common_high_tides()`,
  it just wasn't used downstream before), and writes it to a new
  `recalibration_consensus.csv` alongside `recalibration_summary.csv`.
- **`R/plot_logger_dygraph.R`** (new): builds a zoomable
  `dygraphs::dygraph()` of one logger's full, unwindowed depth
  record, with `dyRangeSelector()` for drag-to-zoom, a `dyLimit()`
  line at `min_depth`, and one `dyEvent()` per *official* high tide
  (not the +/-2 padding points around each, which would clutter the
  overlay). Added `dygraphs`/`xts` to `DESCRIPTION`'s `Imports:` and
  `import(dygraphs)`/`importFrom(xts, xts)` to `NAMESPACE`, matching
  how `leaflet` (the other htmlwidget-using plot function) is
  declared there.
- **`logger_recalibration/logger_detail_report.Rmd`** (new):
  parameterized by `site`/`date_deployed`/`serial`. Reads
  `recalibration_summary.csv` and the new `recalibration_consensus.csv`
  (erroring with a message pointing at `01` if either is missing,
  same pattern as `recalibration_report.Rmd`), finds the one
  calibrated file matching `serial`, and shows: a header with the
  logger's type/elevation/deployed-pulled window/summary stats, the
  `dygraphs` full-record plot, a ggplot of this logger's
  difference-from-consensus at each common high tide (computed on
  the fly via `calculate_water_surface_elevation(file, consensus$date_time, deployments)`
  joined to `consensus` -- no need to rerun
  `find_common_high_tides()`, since `consensus$date_time` already
  *is* the common-high-tide set), and a detail table.
- **`logger_recalibration/render_logger_detail.R`** (new): ad hoc
  (unnumbered, not part of the `01`/`02` batch sequence) driver with
  `site`/`date_deployed`/`serial` as variables to edit, rendering to
  `{analysis_dir}/logger_detail_<serial>.html`.

Verified: `lintr::lint()` clean (no new hits) on all changed/new `.R`
files; full suite passes (49/49, `tidyverse` attached). Re-ran
`01_quantify_recalibration.R` for all 6 sites/8 deployments -- same
pre-existing error counts as before (nothing new), confirmed
`recalibration_consensus.csv` appears in every `analysis_dir` (e.g.
`wel/2022_10_19`: 316 rows, 63 `TRUE`/252 `FALSE` on `is_official`).
Rendered `logger_detail_report.Rmd` for a real logger
(`wel`/`2022_10_19`, serial `20358395`) via `render_logger_detail.R`
-- knitted clean, produced a 1.4 MB HTML with the `dygraphs` widget
embedded (confirmed via grep) and header stats matching the summary
CSV (mean diff -0.0445, SD 0.027, type Creek, elevation 0.864).

### Added a Type column, reversed the Ratio formula, and fixed the "all loggers" plot's x-axis range

Three changes requested by the user to the recalibration report's
final table and its "All Logger Depths" plot:

1. **Type column**: `prep_spatial_data()` (`R/spatial_plotting.R`)
   now carries `deployments$type` through into its output (alongside
   `lon`/`lat`/`easting`/`northing`), so it lands in
   `recalibration_summary.csv` via `01_quantify_recalibration.R` and
   shows up automatically in the report's final table -- no Rmd
   change needed since that table displays the whole `spatial` object.
2. **Ratio formula reversed**: `assess_water_logger_errors()`
   (`R/assess_water_logger_errors.R`) computed
   `ratio = abs(sd_wse_diff / mean_wse_diff)`; changed to
   `abs(mean_wse_diff / sd_wse_diff)` per the user's request, to
   express the magnitude of the mean difference in SD units (a large
   ratio now means a strong, low-noise systematic offset; the old
   formula had this backwards -- a perfectly consistent offset with
   zero spread gave a ratio of exactly 0).
3. **x-axis range fix**: `plot_all_loggers_with_high_tides()`
   (`R/spatial_plotting.R`) builds `high_tides_df` for the red
   `geom_vline()` marks from the *entire* deployment's
   `common_high_tides`, not the `start`/`end`-windowed subset `data`
   is filtered to -- ggplot's panel x-range is the union of all
   layers' data, so the vlines stretched the x axis out to the full
   deployment even though only a 2-day window of logger depths was
   plotted. Filtered `high_tides_df` to the same `start`/`end` window.
   Also fixed an adjacent pre-existing copy-paste bug in the same
   function: the `end`-side filter on `data` checked
   `!is.null(start)` instead of `!is.null(end)` (harmless today since
   both are always passed together, but wrong).

Added `tests/testthat/test-assess_water_logger_errors.R` (new file)
covering the ratio formula with a 2-logger, 2-high-tide fixture (10
total readings per logger, padding past `process_logger()`'s 10-
observation minimum) -- asserts the new value and that it's not the
old formula's reciprocal. Updated `test-spatial_plotting.R`'s
`prep_spatial_data()` fixture to include a `type` column and assert
it's carried through. `lintr::lint()` clean (no new hits) on both
changed `.R` files and the new test file; full suite passes (46/46).

Re-ran `01_quantify_recalibration.R` for all 6 sites/8 deployments to
regenerate every `recalibration_summary.csv` with the new `type`
column and `ratio` formula -- same per-deployment logger
counts/errors as before (all pre-existing and already documented in
this file's "Unresolved issues", e.g. OTH's count mismatch, PEG
`2025_10_28`'s missing-date rows -- nothing new). Spot-checked
`wel/2022_10_19`'s CSV: `type` populated (e.g. "Creek"), `ratio`
matches `abs(mean_wse_diff/sd_wse_diff)`. Re-ran
`02_render_recalibration_reports.R` -- all 8 deployments rendered
`recalibration_report.html` cleanly.

### Committed the simplified report + rendered it for all 6 sites, found and fixed two more bugs

Committed the recalibration-report simplification (see sub-heading
below) plus the already-untracked `02_render_recalibration_reports.R`
driver (`9e67bcc`), then ran the driver to render every migrated
site/deployment.

First run failed: `Error: Invalid value for \`site\`: "bar"` on the
second site. Root cause: `rmarkdown::render()` defaults to
`envir = parent.frame()`, so each knit evaluated
`recalibration_report.Rmd` directly in the driver script's own global
environment (a top-level `for` loop doesn't create a new scope in R).
The Rmd's own setup chunk does `sites <- read_tsv(...) |>
select(site, site_name)` -- the *full* unfiltered 9-row
`sites.txt` table -- which clobbered the driver's filtered/reordered
6-row `sites` object after rendering `rr`. The next iteration's
`sites$site[2]` then read row 2 of the clobbered, unfiltered table
("bar"/Barnstable) instead of the intended second selected site
("oth"). Fixed by giving `render()` its own
`envir = new.env(parent = globalenv())` in
`logger_recalibration/02_render_recalibration_reports.R` (`c99b039`).

That fix then surfaced a second, previously-latent bug: all 8
deployments failed at the "high tides all loggers" chunk with
`object 'date_time' not found`. Root cause:
`plot_all_loggers_with_high_tides()` (`R/spatial_plotting.R`)
referenced `deployments` as a free global variable inside an inner
`lapply()`/`tryCatch()` instead of taking it as a parameter -- it only
ever worked by relying on the same `render()` env leak just fixed to
put a `deployments` object somewhere the function's `source()`-defined
closure (which lives in `.GlobalEnv`, since `source()` defaults to
`local = FALSE`) could see it. Once the env leak was fixed, that
lookup failed inside the inner `tryCatch`, silently dropping every
logger file and leaving an empty data frame. Fixed by adding
`deployments` as an explicit parameter to
`plot_all_loggers_with_high_tides()` and passing it from the Rmd's
call site (`d8d4333`).

Verified: `lintr::lint()` clean (no new hits) on both changed `.R`
files; full test suite still passes (40/40, run with `tidyverse`
attached); re-ran the driver end to end -- all 6 sites × 8 deployments
(rr, oth, wes × 2, wel, peg × 2, ess) rendered
`recalibration_report.html` cleanly to each deployment's
`analysis_dir` on the NAS, no errors, confirmed each file exists on
disk.

### Simplified recalibration_report.Rmd to read 01's output instead of recomputing it

`01_quantify_recalibration.R` already builds the final `spatial`
summary table (`assess_water_logger_errors()` + `prep_spatial_data()`)
and writes it to each deployment's `{analysis_dir}/
recalibration_summary.csv`. `recalibration_report.Rmd`'s "process
data" chunk independently recomputed the exact same table instead of
reading that file. The Rmd still needs `deployments`,
`common_high_tides`, and `selected_files` for its plots
(`map_logger_error()`, `plot_high_tides()`,
`plot_all_loggers_with_high_tides()`), so `read_water_logger_deployments()`
and `find_common_high_tides()` stay in the Rmd -- only the
`assess_water_logger_errors()`/`prep_spatial_data()` call building
`spatial` was replaced.

Changes: `logger_recalibration/recalibration_report.Rmd`'s "process
data" chunk now resolves `analysis_dir` via `pathtools::get_path()`
and reads `recalibration_summary.csv` with `readr::read_csv()`
(forcing `serial` to character to avoid readr guessing it numeric),
`stop()`-ing with a message pointing at `01_quantify_recalibration.R`
if the file doesn't exist yet. The final `knitr::kable(spatial)`
chunk now drops the `site`/`deployment_date` columns the CSV carries
(redundant within a single-site/deployment report) before display.
Decided with the user: error out rather than falling back to
recomputing if the CSV is missing, to actually eliminate the
duplicated logic path rather than keeping it as a fallback.

Also fixed a bug in `R/spatial_plotting.R`'s `map_logger_error()`
(line 49) surfaced by this change: `if(!all(c("lat", "lon") %in%
names(d)))` checked a global `d` instead of its own `selected_data`
argument. It "worked" only by accident, because the Rmd always left a
global `d` lying around from the now-removed
`assess_water_logger_errors()` call; once that's gone this would
error with `object 'd' not found`. Fixed to check `names(selected_data)`
and assign `d` in both branches.

Verified: `lintr::lint("R/spatial_plotting.R")` shows no new hits from
the change (pre-existing style debt elsewhere in the file left alone,
per the "don't lint untouched code" rule). Full test suite passes (40/40)
when run with `tidyverse` attached -- noted that `testthat::test_dir()`
run via a bare `Rscript -e` without first attaching `tidyverse` fails
7 tests with "could not find function" errors; this is a pre-existing
environment quirk (confirmed via `git stash`), not something this
change caused, and doesn't reproduce when tidyverse is loaded first
(as it is via `library(tidyverse)` in any normal driver/session).
Rendered `recalibration_report.Rmd` end-to-end for `wel`/`2022_10_19`
(already migrated, working end to end) via a direct
`rmarkdown::render()` call -- knitted clean with no errors, confirming
the CSV read-back and the `map_logger_error()` fix both work; test
output file deleted afterward.

### Diagnosed and trimmed an ESS-wide barometric-compensation artifact

Followed up on the earlier ESS trailing-NA-storage-limit fix: user
noticed (and I independently confirmed) a second, unrelated problem
in the same deployment -- a sudden, persistent ~0.05-0.06 m downward
depth shift. Checked all 40 loggers (via `read_logger()`'s unfiltered
output, not just a handful): every single one shows the identical
shift at the identical timestamp, **2023-07-28 17:20:00** in the
calibrated files' own stated time zone (`GMT-04:00`/EDT per each
file's header) -- I initially misreported this as 13:20 EDT by
double-applying a timezone conversion that wasn't needed (R's
`lubridate::parse_date_time()` stores the file's clock digits as-is
under a `tz = "UTC"` label without actually shifting them, so the
printed "17:20:00" already *is* the file's own local reading;
corrected once I verified it with a direct check).

Investigated the likely cause with the user: recovered the shared
barometric-compensation reference logger's serial (21078983 --
embedded in every calibrated file's header as `LGR S/N: 21078983` in
the `Abs Pres Barom.` column; not recorded anywhere in the deployment
sheet) and found it's a reused general-inventory logger (also
deployed as a position logger at RR 2022, OTH 2021, WES 2021 and
2025_10_21, PEG 2025_10_28, and ESS itself in 2021), not a dedicated
station -- no raw/calibrated file for it exists inside the ESS
2023_07_07 folder at all. Tested the user's "retrieved and moved to
~200ft elevation (UMass)" theory directly: the embedded
`Abs Pres Barom.` column stays flat (~101.1-102.1 kPa) across
2023-07-24 through 2023-07-31 with no sustained shift, which doesn't
support a literal relocation of that logger -- it's each position
logger's own `Abs Pres` column that steps down simultaneously,
pointing more toward a processing/export-side artifact than a
hardware event, though the exact mechanism was never fully
confirmed. Documented the full finding (reference serial, onset,
observed effect, open questions) directly in
`U:/projects/uas_veg/sites/ess/water_logger/2023_07_07/readme.txt`
(a NAS file, not under version control).

User chose to handle this via the deployment sheet rather than new
code: edited `ess_2023_07_07_deployments.csv` to set every logger's
`Date Pulled`/`Time Pulled` to `7/28/2023 15:00:00` (a conservative
~2h20m margin before the 17:20:00 onset; logger SN 21078987, whose
real pulled time was already earlier than the cutoff, was left
alone), preserving the original values in two new columns,
`Original Date Pulled`/`Original Time Pulled`. This reuses
`process_logger()`'s existing deployment-window filter with no code
changes needed. Re-ran both drivers to confirm: Phase 1
(`01_quantify_recalibration.R`) unchanged (31 loggers quantified, 8
excluded); Phase 2 (`01_calculate_metrics_and_combine.R`) processes
cleanly with no errors and, notably, no trailing-NA-trim messages
this time (the new cutoff falls well before the storage-limit onset
found earlier, so that code path no longer triggers for this
deployment). `sites_combined.Rds` unchanged at 32 ESS rows / 308
total -- same counts as before, now backed by data trimmed of the
suspect post-7/28 readings instead of the full-but-questionable
record.

### Split `read_water_logger_data()` into `read_logger()` + `process_logger()`

User wants to QC the raw calibrated logger files directly without
fighting HOBOware's awkward export headers, but without any of the
pipeline's filtering/cleanup hiding what's actually in the file.
Refactored the single function into two:

- `R/read_logger.R` (new): pure read of one calibrated file (csv or
  xlsx). Standardizes column names (lowercase, blanks to `_`, strips
  commas/periods) and renames whichever depth-measurement column is
  present (`sensor_depth`, `sensor_depth_brackish`, `water_level`) to
  canonical `depth` -- per the user, full column standardization
  including the depth rename belongs here. Keeps the header
  serial-number cross-check and the xlsx corrupted-date-cell
  recovery (fixes a parser miss, not a edit to real sensor values).
  Drops nothing: no deployment-window filter, no trailing-NA trim --
  every row/cell from the file comes through as-is. No `deployments`
  parameter needed.
- `R/process_logger.R` (renamed from `R/read_water_logger_data.R`,
  via `git mv` to preserve history): thin orchestrator now -- calls
  `read_logger()`, looks up the logger's deployment window, filters
  to it, and trims the trailing-NA-depth tail (today's earlier fix).
  Signature/behavior unchanged from the old `read_water_logger_data()`.

Updated all 5 call sites to the new name: `calculate_inundation_metrics.R`,
`calculate_water_surface_elevation.R`, `find_high_tides.R`,
`spatial_plotting.R` (×2), plus a comment reference in
`find_common_high_tides.R`. Updated the one stale README.md mention.
While touching `spatial_plotting.R`'s `plot_high_tides()` line, also
wrapped it under 80 characters (the exact line edited, so in scope);
left that file's substantial pre-existing lint debt (an unrelated
`tryCatch` hanging-indent issue, ~250 hits file-wide) untouched --
out of scope for a single-line rename.

Test changes: `git mv tests/testthat/test-read_water_logger_data.R`
→ `test-process_logger.R`, updated its 4 cases to call
`process_logger()`. Extracted the shared `make_logger_csv()` csv-
builder helper (used by multiple test files now) into
`tests/testthat/helper-make_logger_csv.R`, adding an optional
`header_serial` param for the new mismatch test. New
`tests/testthat/test-read_logger.R`: confirms column
standardization/depth-renaming, confirms rows/NA are *not* dropped
or trimmed (contrasting with `process_logger()`), and confirms the
header/filename serial-mismatch error.

Full suite passes (`devtools::load_all()` + `testthat::test_dir()`),
`lintr::lint()` clean on both new/renamed files and on the single
changed line in each of the other 4 touched files (no new lint
introduced by the rename). Re-ran both drivers end to end: identical
results to before the refactor (ESS still 31 quantified loggers;
`sites_combined.Rds` still 308 total rows) -- confirms the split is
behavior-preserving.

### Fixed ESS's Phase 2 blocker: trailing-NA depth trim in `read_water_logger_data()`

Followed up on the ESS depth-gap finding from earlier today (see
"ESS migration landed..." below). User independently computed a
per-logger summary (`pct_na`, `last_obs`, `missing_tail`) and it
matched my scratch analysis exactly, serial-for-serial and
timestamp-for-timestamp. Cross-validated conclusion: 24 of 32
non-excluded ESS loggers hit a shared storage/capacity limit around
**2023-07-31 15:50–16:40** (a 50-minute spread, not independent
failures) — `depth` goes `NA` at that point and never recovers for
the rest of the file. The 4 loggers with zero NA were all pulled
7/28–7/31, before the limit would have mattered. The deployment
sheet's "Date Pulled" (into August/September for most) reflects
physical retrieval, not when recording actually stopped.

User asked to implement the fix. Decided to trim the trailing NA run
in `R/read_water_logger_data.R` (the shared chokepoint both the
Phase 1 recalibration and Phase 2 inundation-metrics pipelines
already call) rather than patch `na.rm = TRUE` into
`calculate_inundation_metrics()`'s quantile/duration calls — trimming
reflects what the logger actually captured, while `na.rm` would
conflate "logger died" with "briefly missing readings during a live
deployment." After the existing deployment-window filter, the
function now finds the last non-`NA` depth row and drops everything
after it, `message()`-ing the serial, rows dropped, and the
last-valid timestamp (same pattern as the Baro/`Exclude` messages in
`read_water_logger_deployments()`). Errors clearly
("has no valid depth readings in its deployment window") if a logger
has zero valid readings, rather than silently returning an empty
table. Added `@details`/updated `@return` roxygen.

Added two tests to `tests/testthat/test-read_water_logger_data.R`:
a trailing-NA-trim case (15 valid + 5 trailing NA → 15 rows, with
`expect_message()`) and an all-NA case (expects the new error). Full
suite passes (`devtools::load_all()` + `testthat::test_dir()`),
`lintr::lint()` clean on both the function file and its test file.

Re-ran both drivers: `logger_recalibration/01_quantify_recalibration.R`
unaffected (ESS still 31 loggers quantified — it already worked
before this fix, since Phase 1 doesn't hit the same `quantile()`
code path). `inundation_metrics/01_calculate_metrics_and_combine.R`
now processes ESS with zero errors: 32 rows (40 loggers − 8
excluded). Combined `sites_combined.Rds` total is now 308 rows
(was 276 — oth 41, peg 77, rr 39, wel 41, wes 78, ess 32). Unresolved
issue 3 in `dev/workplan.md` is now closed.

Cleaned up scratch analysis scripts (`dev/scratch/`) used along the
way — nothing committed from them.

### ESS migration landed; wired in, found a new Phase 2 blocker

User finished migrating ESS to the `YYYY_MM_DD` layout
(`water_logger/2023_07_07/`) and populated its `ess_2023_07_07_
deployments.csv` with the same `Exclude` column convention as WES
(8 rows flagged, all with contamination notes — `Mud`, `Spider`,
`Spider nest in logger`, `Mud in logger`).

ESS wasn't actually wired into the pipeline yet despite the
Phase 2 checklist's claim that it "would pick up automatically":
`inundation_metrics/paths.yml`'s `site` parameter enum
(`parameters: site: [...]`) didn't list `ess`, and `selected_sites`
in both `inundation_metrics/01_calculate_metrics_and_combine.R` and
`logger_recalibration/01_quantify_recalibration.R` was hardcoded to
the other 5 sites. Added `ess` to all three.

While verifying, found one bad deployment row: Map ID 10 / SN
21440241 had `Northings = "Mud"` (a note that had clearly landed in
the wrong column) instead of a coordinate, which crashed Phase 1 and
Phase 2 for the *entire* ESS deployment (not just that row) —
`readr` coerced the mixed-type column to NA for that cell, and
`sf`/`quantile()`-adjacent code downstream doesn't tolerate missing
coordinates. Verified the hypothesis in a scratch copy (not the real
file) before reporting it: setting that row's `Exclude` to `TRUE`
made the NA disappear from the processed table. User fixed the real
file themselves: restored the correct northing, added `"Mud? Was
stored as the Northing"` to `Notes`, and set `Exclude = TRUE` for
that row too (my recommendation, given 3 other rows in the same file
already use bare `"Mud"` notes + `Exclude = TRUE` for the same
contamination issue — this one's note likely got typed into the
wrong cell rather than being a one-off clerical slip).

With that fixed, Phase 1 (`01_quantify_recalibration.R`) now runs
clean for ESS: 31 loggers quantified, 8 excluded via `Exclude`.

Phase 2 (`calculate_inundation_metrics()`) still fails for ESS, with
a different and unrelated problem: `quantile(data$depth[data$wet],
probs = c(.75))` errors with "missing values and NaN's not allowed
if 'na.rm' is FALSE". Investigated and found nearly every
non-excluded ESS logger has a block of blank `Sensor Depth` readings
*mid*-deployment (not just before/after it, which the existing
deployment-window filter already handles correctly) — e.g. SN
20388822 (deployed 7/7–9/1/2023) reads fine through 7/31 16:46 then
goes blank for an extended stretch while still inside the window.
NA fraction of in-window readings ranges ~4%–60% across the 28
loggers checked. Spot-checked OTH/WEL/RED calibrated files for
comparison: zero such gaps. This looks like an ESS-specific
equipment/recording issue, not a bug in the new `Exclude` handling
or in `read_water_logger_deployments()`.

Asked the user whether to make `calculate_inundation_metrics()`
tolerate this (`na.rm = TRUE` in the quantile/duration calls) or
hold off; they want to investigate the gaps (field notes/logger
logs) before deciding, since the gaps could mean something more is
wrong (e.g. a wrong pulled date, a logger that should be excluded)
rather than being safe to just average over. No code change made for
this — tracked as unresolved issue 3 in `dev/workplan.md`. ESS is
not yet in `inundation_metrics/Data/sites_combined.Rds` (still 276
rows, same 5 sites as before) pending that decision.

Cleaned up all scratch files/directories (`dev/scratch/`) used for
the investigation — nothing committed from them.

### Added optional `Exclude` column support to deployment files

Addressed unresolved issue 2 in `dev/workplan.md`: WES's
`2025_10_21` deployment sheet has 4 rows whose `Notes` column reads
`"discard - ... do not use"` (Map ID 002/SN 21384665, 014b/SN
21440247, 016/SN 21410928, 035/SN 21410933), with no way to act on
that at read time.

`R/read_water_logger_deployments.R` now checks for an optional
`exclude` column (after the existing header lowercasing) right after
the Baro-exclusion block. Coercion is flexible: logical `TRUE`/`FALSE`
and numeric `1`/`0` go through `as.logical()`; character values are
matched case-insensitively against `"1"`/`"true"`; blank/`NA` is
treated as not-excluded. Matches get a `message()` reporting the count
and serials dropped, mirroring the existing Baro-drop message. Since
`exclude` was never added to `required_deployment_cols`, it's already
excluded from the final `select(final_cols)` — no extra cleanup
needed to keep it out of the returned table. Added a `@details` block
documenting the convention.

Added two test cases to
`tests/testthat/test-read_water_logger_deployments.R`: one mixing
character `"TRUE"`/`"FALSE"`/`NA`, one mixing numeric `1`/`0`/`NA`;
both confirm the right rows drop and that `exclude` doesn't leak into
the output columns. `lintr::lint()` clean.

Decided with the user: header name `Exclude`, `TRUE`/`1` excludes,
blank/`FALSE`/`0` includes. Per explicit instruction, the actual
`wes_2025_10_21_deployments.csv` NAS file was not edited by me — the
user populated the `Exclude` column by hand (`TRUE` on the 4 rows
above, blank elsewhere).

Re-ran `inundation_metrics/01_calculate_metrics_and_combine.R` to
verify: console output showed `4 logger(s) excluded via deployment
file's \`Exclude\` column: SN 21384665, 21440247, 21410928,
21410933`, and the 4 serials correctly fell out of the per-logger
calibrated-file processing loop too (reported as "missing from the
deployments table", since they're no longer in the filtered
deployment set). `inundation_metrics/Data/sites_combined.Rds`'s WES
`2025_10_21` deployment dropped from 40 to 36 rows; combined total
across all sites/deployments is now 276 rows (was 280 as of the
Phase 2b verification). Unresolved issue 2 is now closed.

### Fixed pandoc discovery for Rscript/rmarkdown outside RStudio

While verifying Phase 2b's knit, kept having to set `RSTUDIO_PANDOC`
by hand each time `rmarkdown::render()` ran via a bare `Rscript.exe`
call — RStudio sets that env var for its own R sessions, but a
standalone `Rscript` invocation (used throughout this session to run
drivers/knit/test/lint outside RStudio) doesn't inherit it, and
pandoc isn't installed system-wide or on `PATH`.

User added R's `bin/` to the system `PATH` and asked whether to add
RStudio's too. Checked: RStudio has no top-level `bin/` (only
`locales/` and `resources/`) — pandoc is nested four levels down at
`resources/app/bin/quarto/bin/tools/pandoc.exe`, a path tied to
whatever quarto version RStudio happens to bundle, so pinning it into
the system `PATH` would be both overkill and fragile (an RStudio
update could relocate it).

Added a project-scoped `.Renviron` (new, already covered by
`.gitignore`'s existing `.Renviron` line, so nothing further to
exclude) setting `RSTUDIO_PANDOC` to that path. R reads `.Renviron`
from the working directory at startup, so any `Rscript` invocation
from the project root now has pandoc available with no manual
env-var step — verified `rmarkdown::pandoc_available()` returns
`TRUE` with no env var set in the calling shell, and re-knit
`02_hydrology_regression_and_plots.Rmd` to confirm.

Also re-knit `02_hydrology_regression_and_plots.Rmd` to its
conventional in-place output location
(`inundation_metrics/02_hydrology_regression_and_plots.html`, covered
by the existing `/inundation_metrics/*.html` gitignore rule) instead
of the temp directory used for Phase 2b's verification pass — the
temp-dir copy no longer exists (cleaned up when that R process
exited).

### Phase 2b: canonical logger-type tables, fixed the fit-models crash

Follow-up to the Phase 2 entry below: fully knitting
`02_hydrology_regression_and_plots.Rmd` (rather than just checking its
data-loading chunk) surfaced a crash in the `fit models` chunk —
`lm.fit(): 0 (non-NA) cases` — caused by inconsistent raw `Type`
values across sites (PEG's platform loggers were `"plat"` lowercase
while every other site used `"Plat"`, so any model restricted to
`Type == "Plat"` got zero PEG rows). Full raw-value survey across the
5 migrated sites: `Plat`, `plat`, `Platform`, `Edge`, `Edge/Shrub`,
`Ditch`, `Creek`, `chan`, `Pond`, `baro`.

Decided with the user: `chan` is a synonym of `Creek`; `baro`
(barometric/atmospheric-pressure reference logger, not a marsh
position) gets its own canonical type *and* is excluded from
analysis; unmapped raw values must error loudly, never silently
pass through as `NA` or get dropped without explanation.

Added two reference tables, following the `sites.txt` tsv convention:
- `inundation_metrics/Data/types.txt` — canonical `type`, `label`,
  `description`. Rows: `Plat`, `Edge`, `Ditch`, `Creek`, `Pond`,
  `Baro` (documented as excluded from analysis). Not yet exhaustive
  for ESS, whose raw values are unknown until its migration lands.
- `inundation_metrics/Data/type_synonyms.txt` — `type` (canonical),
  `synonym` (exact raw string, case preserved). Every canonical value
  also self-maps (e.g. `Plat`/`Plat`) so lookup never needs a
  fallback branch.

Added `R/canonicalize_logger_type.R` (new, one-function-per-file):
takes a raw `type` vector + the `type_synonyms` table, returns
canonical values, `stop()`s naming the offending raw value(s) if
anything doesn't match a synonym. New test file,
`tests/testthat/test-canonicalize_logger_type.R`.

Wired it into `read_water_logger_deployments()` (the shared chokepoint
both the inundation-metrics and logger-recalibration pipelines already
call) — added a required `type_synonyms` parameter, canonicalizes
`type` right after the existing column cleanup, then drops rows whose
canonical type is `Baro` with a `message()` naming the excluded
serial(s). Threaded the new parameter through all remaining call
sites: `calculate_inundation_metrics()` (gained a `type_synonyms`
param), `01_calculate_metrics_and_combine.R`,
`logger_recalibration/01_quantify_recalibration.R`, and
`logger_recalibration/recalibration_report.Rmd` — each reads
`type_synonyms.txt` once, same pattern as how `sites.txt` is read
directly in driver scripts rather than resolved via `pathtools`.
Left `logger_recalibration/old/recalibrate_sites.R` untouched (already
out of scope per the "Deferred" section below — retired, intentionally
redundant with the canonical Rmd).

Updated `tests/testthat/test-read_water_logger_deployments.R` for the
new required parameter, plus two new cases (`Baro` exclusion, error on
an unmapped type). Full suite: 26/26 passing (`devtools::test()` —
plain `testthat::test_dir()` doesn't attach `Imports` like `dplyr`/
`readr`, which the existing tests already depend on, so use
`devtools::test()` going forward). `lintr::lint()` clean on every
changed/new `.R` file (not the `.Rmd`, per this project's lint
convention).

Re-ran `01_calculate_metrics_and_combine.R` and re-knit the Rmd end to
end: 280 rows (two `Baro` loggers excluded, one each at WES
`2025_10_21` and PEG `2025_10_28` — each also logs a redundant "missing
from the deployments table" skip from `calculate_inundation_metrics()`'s
existing per-file loop, since it no longer finds that serial in the
canonicalized/filtered deployments table; harmless, just a slightly
confusing double log line). `Model_Coefficients.csv` regenerated: 45
rows (5 sites × 3 responses × 3 type combos), including PEG for the
first time without a crash.

Needed `Rscript.exe`
(`C:/Program Files/R/R-4.5.2/bin/Rscript.exe`, not on the bash `PATH`)
and pandoc to knit outside RStudio — pandoc isn't installed
system-wide, so set `RSTUDIO_PANDOC` to RStudio's bundled copy
(`C:/Program Files/RStudio/resources/app/bin/quarto/bin/tools`) before
calling `rmarkdown::render()`.

### Phase 2: renamed combined output, re-ran driver for all 5 migrated sites

Picked up `dev/workplan.md`'s Phase 2 checklist. The site-loop
extension (RED alongside OTH/WES/WEL/PEG) turned out to already be
in place from the earlier lowercase site-code standardization
(`cfbcde8`) — `selected_sites` in
`01_calculate_metrics_and_combine.R` already lists `rr`; ESS stays
out implicitly (still skipped at runtime since `water_logger/` is
empty on the NAS for it, not hardcoded out of the loop), so it'll
start flowing through on its own once that migration lands.

Renamed the output from `four_sites.Rds` to `sites_combined.Rds` (the
count-free name the workplan had already flagged as the default) in
both `01_calculate_metrics_and_combine.R` and
`02_hydrology_regression_and_plots.Rmd`, and dropped the now-stale
`TODO(Phase 2)` comment in the driver.

Needed `Rscript.exe` (`C:/Program Files/R/R-4.5.2/bin/Rscript.exe` —
not on the bash `PATH`) to actually run the driver outside RStudio;
it was also missing the `mblm` package (installed to the user
library, `C:/Users/plunkett/AppData/Local/R/win-library/4.5`).
Re-ran `01_calculate_metrics_and_combine.R` end to end: processed all
7 deployments across the 5 migrated sites (rr, oth × 1, wes × 2, wel,
peg × 2) cleanly, with the same previously-diagnosed per-deployment
logger drops as before (RED: 2 dropped — one missing from the
deployments table, one with a duplicate deployment-file row; PEG
`2025_10_28`: 3 dropped for blank deployed/pulled times). Resulting
`sites_combined.Rds` has 281 rows: rr 39, oth 41, wes 42 + 40, wel 41,
peg 40 + 38.

Verified the Rmd's data-loading chunk (`data <- read_rds(...)` +
join to `sites.txt` for `site_name`) resolves cleanly against the
renamed file via a throwaway script — all 5 sites join with no
unmatched `site_name` rows — rather than knitting the whole Rmd,
since the later plotting chunks are unrelated to this rename.
`lintr::lint()` clean on the changed driver file (the Rmd isn't
linted under this project's convention). Did not commit yet.

### Moved pipeline/structure overview from CLAUDE.md to README.md

At the user's request, migrated CLAUDE.md's "High-level architecture"
section (the per-pipeline breakdown of `inundation_metrics/`,
`logger_recalibration/`, and `lidar/` — which scripts exist, what
they do, key shared functions) into README.md as a new "## Structure"
section, replacing README's old four-line bullet list. CLAUDE.md's
"High-level architecture" section is now a short pointer to README's
"Structure" section instead of duplicating the content, plus the one
lidar tuning/production-split sentence kept inline since it's more of
an operating note than structural description.

While moving it, added the brief `logger_recalibration/` framing the
user asked for: it's related to `inundation_metrics/`, but optional —
an upstream precursor meant to fine-tune each logger's assumed
elevation (by finding common high tides across a site's loggers and
assuming a uniform water surface across them at those moments) rather
than a required step in the inundation-metrics pipeline itself. This
is new framing, not present in CLAUDE.md's prior text, which only
described logger_recalibration mechanically (shared helpers, canonical
Rmd vs. batch driver) without saying how it relates to
inundation_metrics or that it's optional.

Also reordered README's pipeline sections so `logger_recalibration/`
follows directly after `inundation_metrics/` (its order in the
original four-line list put it last, after `lidar/`) — reads more
naturally now that it's framed as a precursor.

Docs-only change; no code touched, so no test/lint pass needed.

### Two more stale "not a package" claims found in CLAUDE.md, fixed

Follow-up to the entry below — the user spotted that the "Repository
nature" fix hadn't caught every stale reference to the repo not being
a package. Two more:

- "Testing" section opened with "A `tests/testthat/` directory exists
  even though this isn't a package" — dropped the clause; it reads
  fine as a plain statement now that `DESCRIPTION`/`NAMESPACE` exist.
- The roxygen-docs style bullet justified itself with "even though
  the repo isn't a package — preserve this so the eventual package
  migration is cheap," and separately said `Roxygen: list(markdown =
  TRUE)` would be enabled in `DESCRIPTION` "when the package migration
  happens." Both were stale: `DESCRIPTION` already has `Roxygen:
  list(markdown = TRUE)` set. Reworded to reflect the in-transition
  state — `NAMESPACE` is still hand-edited rather than
  `roxygenise()`-generated, so the roxygen comments are written as if
  `roxygenise()` will someday regenerate it from them.

Did not touch `NAMESPACE`'s own header comment, which has similar
"why this repo isn't a formal package, see CLAUDE.md" phrasing — not
asked for this round, and it still points at an accurate target
(`CLAUDE.md` does explain the in-transition state now).

### Standardized site codes on lowercase everywhere; fixed stale CLAUDE.md claims

Side plan tracked in `dev/site.md` (separate from the active
`dev/workplan.md` plan, since it's a cross-cutting rename rather than
part of the six-site hydrology rollout). Retired the dual-casing site
code convention documented in `CLAUDE.md`'s "Data conventions"
section (`rr`/lowercase for lidar vs. `RED`/uppercase for hydrology,
with an irregular mapping) in favor of the lowercase code everywhere.
Decisions behind each change are recorded in `dev/site.md`; this
entry is the implementation record.

- Removed the `display_site <- toupper(site); if (display_site ==
  "RR") display_site <- "RED"` pattern from
  `inundation_metrics/01_calculate_metrics_and_combine.R` and
  `logger_recalibration/01_quantify_recalibration.R` — both now use
  the lowercase `site` code directly for messages and for the
  `Site`/`site` column written into their output (`four_sites.Rds`'s
  `Site` column, each deployment's NAS `recalibration_summary.csv`'s
  `site` column). Mirrored the same removal in
  `inundation_metrics/02_hydrology_regression_and_plots.Rmd`'s
  `sites$Site <- toupper(...)` override.
- `logger_recalibration/recalibration_report.Rmd`'s equivalent
  `display_site` turned out to be dead code — assigned but never
  referenced anywhere else in the file, not even in the report text
  (`site_name` is what the title actually uses). Deleted it rather
  than converting it.
- `git rm`'d three in-repo tracked outputs that carried the old
  uppercase `Site` values: `inundation_metrics/Data/four_sites.Rds`,
  `inundation_metrics/Data/Model_Coefficients.csv`, and
  `inundation_metrics/Data/four_site_hydrology.csv`. The last one was
  an orphaned artifact found during the audit — not read or written
  by any current script — so it was stale independent of this rename.
  Per the user's call: these are reproducible pipeline outputs, so
  delete rather than regenerate-in-place; don't bother re-running
  `01_calculate_metrics_and_combine.R`/
  `02_hydrology_regression_and_plots.Rmd` just for this.
- Reran `logger_recalibration/01_quantify_recalibration.R` for real
  (via `Rscript` at `C:/Program Files/R/R-4.5.2/bin/`) against live
  NAS data to regenerate each deployment's `recalibration_summary.csv`
  with the lowercase `site` column. All 7 deployments processed
  (`oth/2022_07_07`, `peg/2023_08_03`, `peg/2025_10_28`,
  `rr/2022_09_15`, `wel/2022_10_19`, `wes/2022_08_15`,
  `wes/2025_10_21`); same 6 pre-existing per-logger errors as the last
  recorded run (missing deployed/pulled time, or calibrated file not
  processed — all on `peg/2025_10_28`), nothing new. Spot-checked
  `rr/2022_09_15` and `peg/2025_10_28`'s output files on the NAS to
  confirm the `site` column now reads lowercase.
- Moved `logger_recalibration/recalibrate_sites.R` to
  `logger_recalibration/old/recalibrate_sites.R` via `git mv`, rather
  than deleting it — matches the repo's existing convention for
  superseded drafts (`readme.Rmd` and an earlier `recalibate_sites.R`
  already lived there). Content untouched, so its pre-existing lint
  issues (trailing whitespace, 3-space indentation inside what should
  be 0-indent top level, long lines) were left alone per `CLAUDE.md`'s
  "don't lint files this commit didn't touch" rule — this was a
  relocation, not an edit.
- Left `inundation_metrics/Data/{RED,OTH,WES,WEL}/` (the repo-
  committed per-site directories predating the NAS migration)
  untouched — they're already on `dev/workplan.md`'s deferred-removal
  list, so renaming them now would be churn for directories already
  headed for deletion.
- Updated `inundation_metrics/paths.yml`'s parameter-declarations
  comment to drop the stale RED/rr mapping reference.
- Updated `CLAUDE.md`:
  - "Data conventions": states the single lowercase convention,
    drops the RED/rr mapping language.
  - "Repository nature": fixed a stale claim that there's no
    `DESCRIPTION`/`NAMESPACE` and the repo isn't a package — both
    files exist now per `README.md`'s "In transition to becoming
    that package" section.
  - Inundation-metrics pipeline description: was still "four sites
    (RED, OTH, WES, WEL)"; now names the five currently-migrated
    lowercase codes with `ess` noted as pending.
  - `logger_recalibration/` section: updated now that
    `recalibrate_sites.R` has moved to `old/` and is no longer
    "intentionally redundant" alongside the canonical Rmd; clarified
    that `01_quantify_recalibration.R` batch-runs the same
    quantification across sites rather than driving the Rmd itself.
- Verified no regressions: `testthat::test_dir("tests/testthat")`
  (with `tidyverse` attached) — 21 passing, no change, since no test
  referenced the uppercase codes. `lintr::lint()` on both changed
  `.R` files (`01_calculate_metrics_and_combine.R`,
  `01_quantify_recalibration.R`) — no hits on either.
- Out of scope / unresolved: the lidar scratch drive
  (`E:/uas_scratch/...`) isn't accessible from this session. No
  uppercase site-code usage was found in the lidar pipeline during
  the audit (it already used lowercase codes per the old convention),
  so nothing specific is flagged as broken there, but this couldn't
  be independently verified.

## 2026-12-15 — branch five-site-hydrology

### `uncalibrated` renamed to `raw` on the NAS; second WES deployment migrated mid-session

Two updates from the user after the Phase 1 rework below landed:

- The raw-logger-file folder has been renamed from `uncalibrated` to
  `raw` **universally**, across every already-migrated deployment
  (confirmed on OTH, WEL, RED as well as WES) -- not a WES-specific
  change. Updated `inundation_metrics/paths.yml`'s
  `uncalibrated_dir` template to `raw_dir`
  (`{@deployment_dir}/raw`), and the data-layout convention
  description in `dev/workplan.md`. No R code needed changing --
  nothing in `R/` or the workflow scripts called
  `get_path("uncalibrated_dir", ...)` yet, so this was docs/config
  only.
- A second WES deployment, `2022_08_15`, landed on the NAS
  (`calibrated/` + `raw/` + `wes_2022_08_15_deployments.csv`,
  matching the canonical layout) while the Phase 1 driver run below
  was already in flight. Re-ran `01_quantify_recalibration.R`
  afterward: it was auto-discovered and processed clean (42 loggers),
  landing its `recalibration_summary.csv` at
  `wes/water_logger/2022_08_15/analysis/`. WES now has both
  deployments (`2022_08_15`, `2025_10_21`) running clean through
  Phase 1.

### Phase 1 output rework: per-deployment NAS files; RED and WES run through recalibration

Implemented the output-location rework tracked as a Phase 1 follow-up
(see the "recalibration output-location decision" entry below). Asked
the user how the cross-site "for review" view should work once
there's no single combined file to read, since that was flagged as an
undecided point in `dev/workplan.md`; they picked console-only --
`01_quantify_recalibration.R` keeps printing the per-site/deployment
rollup as it runs, nothing aggregated gets written to disk.

Changes:

- Added `analysis_dir` to `inundation_metrics/paths.yml`
  (`{@deployment_dir}/analysis`, a sibling of `calibrated_dir`/
  `uncalibrated_dir`).
- `01_quantify_recalibration.R` now writes each site/deployment's
  per-logger `spatial` table to its own `recalibration_summary.csv`
  under that deployment's `analysis_dir` on the NAS (via
  `dir.create(..., recursive = TRUE)` + `pathtools::get_path()`),
  immediately after computing it in the loop, instead of rbinding
  everything into one in-memory table and writing a single combined
  CSV. The in-memory combine (`do.call(rbind, result)`) is kept only
  to drive the console rollup print, not written to disk.
- Removed the now-superseded `logger_recalibration/Data/
  recalibration_summary.csv` (`git rm`) and its directory, which is
  now empty and untracked.

Ran `lintr::lint()` on both changed files -- no hits. Ran the full
test suite (`testthat::test_dir()` with `library(tidyverse)` attached
first, matching `devtools::test()`'s behavior -- running it without
tidyverse attached fails 3 unrelated tests that depend on `dplyr`/
`readr` functions being on the search path, a pre-existing environment
quirk, not something this change touched): 21 passing, no change.

Ran the reworked driver for real against live NAS data, all 6 sites:
confirmed each deployment's `recalibration_summary.csv` landed at the
expected NAS path (`oth/2022_07_07`, `wel/2022_10_19`,
`peg/2023_08_03`, `peg/2025_10_28`, `rr/2022_09_15`,
`wes/2025_10_21`). This run also happened to complete two more Phase 1
checklist items:

- **RED (`rr`) `2022_09_15`** ran clean for the first time -- 33
  loggers processed (6 of 41 deployment rows errored, all the usual
  missing-deployed/pulled-time or calibrated-file-not-processed
  skips, same class already documented for other sites).
- **WES `2025_10_21`** also ran clean -- 40 loggers processed. Its
  deployment folder has been renamed from `2025` to `2025_10_21` by
  the user since this morning's check (see below), so
  `list_deployment_dates()` now discovers it automatically.
  `dev/workplan.md`'s unresolved-issue #2 (WES folder naming) is
  resolved as a result.

Console rollup from this run:

| site | deployment_date | n_loggers | mean_abs_diff | mean_sd |
|------|------------------|-----------|---------------|---------|
| OTH  | 2022_07_07       | 22        | 0.0324        | 0.0293  |
| PEG  | 2023_08_03       | 40        | 0.0461        | 0.0244  |
| PEG  | 2025_10_28       | 37        | 0.0538        | 0.0252  |
| RED  | 2022_09_15       | 33        | 0.0229        | 0.00978 |
| WEL  | 2022_10_19       | 38        | 0.0267        | 0.0226  |
| WES  | 2025_10_21       | 40        | 0.0354        | 0.0110  |

ESS is still blocked (`water_logger/` empty on the NAS), so Phase 1's
remaining checklist item is just ESS once its migration starts.

### Site list updated (ESS added, OTH deprioritized); RED/WES migration re-checked; recalibration output-location decision

User moved ESS into the standard site set and is deprioritizing OTH
going forward (kept running for now since it's already migrated) --
`dev/workplan.md`'s goal/title updated from "5 sites" to "6 sites"
(RED, OTH, WES, WEL, PEG, ESS).

Re-checked the NAS for RED and WES, since the user said both should
be migrated now (earlier today's check had found neither):

- **RED (`rr`)** — genuinely migrated: `water_logger/2022_09_15/` has
  `calibrated/`, `uncalibrated/`, and `rr_2022_09_15_deployments.csv`,
  matching the canonical layout exactly. Not yet run through either
  pipeline end-to-end.
- **WES** — a deployment's worth of data exists at
  `water_logger/2025/` (with its own `calibrated/`, `uncalibrated/`,
  and `wes_2025_10_21_deployments.csv` inside), but the *folder* is
  named `2025`, not `2025_10_21` — `list_deployment_dates()` only
  matches `YYYY_MM_DD` folder names, so this won't be auto-discovered
  until the user renames that one folder. Same class of mid-migration
  fix as OTH/WEL had earlier today.
- **ESS** — `water_logger/` exists but is completely empty.

Discussed where Phase 1's recalibration output should live, since it
was writing one combined `logger_recalibration/Data/
recalibration_summary.csv` into the repo. Landed on: per-deployment,
on the NAS, near the source data --
`{water_logger_root}/{date_deployed}/analysis/`, a sibling of
`calibrated/`/`uncalibrated/` — not combined across deployments, not
committed to the repo. Needs a new `analysis_dir` pathtools template
and a rework of `01_quantify_recalibration.R`; tracked as a follow-up
task in `dev/workplan.md`'s Phase 1, not yet implemented.

Separately confirmed the inundation-metrics pipeline (Phase 0/2) is
*not* affected by this — it keeps stacking a site's deployments into
one combined table per site, as originally decided; the "independent
deployments" discussion was specifically about recalibration's output
location.

### Phase 1 — logger recalibration generalized and run (OTH, WEL, PEG)

Generalized `logger_recalibration/recalibration_report.Rmd` (the
canonical/latest script per `logger_recalibration/README.md`) to take
`site` (lowercase pathtools code, e.g. `"wel"`) and `date_deployed` as
params, resolving `calibrated_dir`/`deployment_file` via
`inundation_metrics/paths.yml` and `resolve_deployment_file()` --
same pattern Phase 0 applied to `01_calculate_metrics_and_combine.R`
-- instead of the old hardcoded `inundation_metrics/Data/<SITE>/`
paths and hand-typed `deployment_file_name` vector. Also removed its
unused `library(mblm)` call (package isn't installed anywhere on this
machine and nothing in `R/` calls it; same removal made in the new
driver script below). Left `recalibrate_sites.R` untouched -- out of
scope, intentionally redundant with the Rmd per the README.

Added `logger_recalibration/01_quantify_recalibration.R`: a driver
mirroring `01_calculate_metrics_and_combine.R`'s loop/skip pattern,
looping over all 5 sites x every deployment date
`list_deployment_dates()` finds on the NAS, calling
`find_common_high_tides()` / `assess_water_logger_errors()` /
`prep_spatial_data()` directly (the same 3-call chain the Rmd uses --
kept as a separate literal call chain rather than factored into a new
shared function, consistent with this topic's existing
"intentionally redundant" scripts). A site/deployment with no data or
a processing error is skipped via `message()`, not fatal.

Ran it for real: RED and WES are still skipped (no NAS water-logger
data yet, unchanged from Phase 0's status). OTH, WEL, and both of
PEG's deployments (`2023_08_03`, `2025_10_28`) all ran clean. Also
verified the generalized Rmd itself for all three sites, end to end
(via `knitr::purl()` + directly executing the extracted code, since
this shell has no pandoc to actually knit HTML -- rendering itself is
unverified here; the person should confirm `rmarkdown::render()` works
in RStudio, which normally bundles pandoc).

Found and fixed, while verifying against real PEG data (none of these
were anticipated in the original plan -- all pre-existing bugs,
surfaced only because PEG is csv-based and has some data-entry gaps):

- `find_common_high_tides()`'s file-selection step and
  `assess_water_logger_errors()`'s module-level
  `logger_data_file_pattern` both only matched `<serial>_cal.xlsx`
  filenames. This broke entirely for PEG's `.csv` exports, and even
  after accepting `.csv`, PEG's `2023_08_03` deployment specifically
  names its files `<serial>_calSalt.csv` rather than
  `<serial>_cal.csv`. Fixed both to match on the leading 8-digit
  serial number only (`substring(basename(files), 1, 8)` /
  `^[[:digit:]]+.*\\.(xlsx|csv)$`), the same convention
  `read_water_logger_data()` already uses, instead of assuming a fixed
  suffix.
- `recalibration_report.Rmd`'s "high tides all loggers" chunk computed
  `start <- min(deployments$date_time_deployed)` with no `na.rm`.
  PEG's `2025_10_28` deployment has 3 loggers with a blank deployed
  time (the same data-entry gap Phase 0 already found and skips
  elsewhere in the inundation-metrics pipeline), which made `min()`
  return `NA` and silently emptied that whole plot's data (a
  downstream `ggplot2::facet_wrap()` error is what actually surfaced
  it). Added `na.rm = TRUE`.

Ran `lintr::lint()` on the three changed/new R files per `CLAUDE.md`;
fixed the one hit that landed on a line I'd actually written (an
indentation mismatch in `find_common_high_tides.R`'s new file-matching
code) and left the large amount of pre-existing style debt elsewhere
in those two legacy files alone, per the same judgment call Phase 0
already made for `spatial_plotting.R`. Ran the full
`devtools::test()` suite (21 passing, no change from before).

Produced the combined summary for review, written to
`logger_recalibration/Data/recalibration_summary.csv` (138 logger
rows: OTH 22, WEL 38, PEG `2023_08_03` 40, PEG `2025_10_28` 37).
Aggregated per site/deployment -- mean absolute WSE difference and
mean SD across loggers:

| site | deployment_date | n_loggers | mean_abs_diff | mean_sd |
|------|------------------|-----------|---------------|---------|
| OTH  | 2022_07_07       | 22        | 0.0324        | 0.0293  |
| WEL  | 2022_10_19       | 38        | 0.0267        | 0.0226  |
| PEG  | 2023_08_03       | 40        | 0.0461        | 0.0244  |
| PEG  | 2025_10_28       | 37        | 0.0538        | 0.0252  |

No elevation adjustment applied -- quantify only, per the 2026-12-14
decision recorded in `dev/workplan.md`.

### Data migration status check (OTH, WEL filename fixes verified end to end)

Checked which sites/deployments the Phase 0 pipeline can fully ingest
from the canonical NAS layout as of today, after the user's manual
filename fixes on the NAS. Ran the real production driver
(`inundation_metrics/01_calculate_metrics_and_combine.R`) end to end
for all 5 sites.

Clean (no skipped loggers, no skipped deployments):

- **OTH**, deployment `2022_07_07` — 41/41 loggers. User renamed the
  deployment file to `oth_2022_07_07_deployments.csv` (was missing the
  `oth_` prefix) and re-saved logger `21384635`'s calibrated file as a
  clean single-sheet `21384635_cal.xlsx` (the original
  `21384635_cal.csv.xlsx` had a stray second sheet and a header that
  didn't match its own embedded serial number). Both fixes confirmed
  directly against the pipeline before and after.
- **WEL**, deployment `2022_10_19` — 41/41 loggers. User renamed the
  deployment file to `wel_2022_10_19_deployments.csv` (was
  `2022_10_19_deployments.csv`, missing the `wel_` prefix).
- **PEG**, deployment `2023_08_03` — 40/40 loggers (already verified
  in the Phase 0 session).

Clean but with pre-existing, non-path data gaps (not a migration
issue):

- **PEG**, deployment `2025_10_28` — 38/41 loggers; 3 loggers
  (`21078982`, `21410928`, `21440242`) skipped for a genuinely blank
  "Time Deployed"/"Time Pulled" cell in the deployment sheet (already
  diagnosed and handled gracefully in Phase 0).

Not yet migrated to the canonical layout (site-level skip, pipeline
doesn't crash):

- **RED** — no `water_logger` data on the NAS yet.
- **WES** — no `water_logger` data on the NAS yet.
- **WEL**, 2025 deployment — data exists on the NAS
  (`sites/wel/water_logger/2025/Array/...`, `WEL_05Nov2025_*.csv`,
  etc.) but not under a `YYYY_MM_DD` deployment folder or the
  `<site>_<date>_deployments.*` naming convention yet, so
  `list_deployment_dates("wel")` doesn't discover it as a deployment
  at all. Needs the same migration treatment as the others before the
  pipeline will see it.

Re-ran the full driver once more at the end to produce a fresh
`inundation_metrics/Data/four_sites.Rds` (160 rows: OTH 41, WEL 41,
PEG 78 across its two deployments) and committed it, since it now
reflects genuinely migrated data rather than being a stale
leftover — earlier in the session, verification runs against
not-yet-complete migrations were deliberately reverted with `git
restore` instead.

### Canonical northing/easting naming: singular, per user preference

User asked whether singular (`Northing`/`Easting`) or plural
(`Northings`/`Eastings`) should be canonical, after the earlier
Phase 0 session added a singular→plural rename in
`read_water_logger_deployments()`. Checked the real input files
first: plural is actually the more common form in the raw data (all
4 legacy sites' array sheets, plus PEG's `2023_08_03` sheet, use
`Northings`/`Eastings`; only PEG's `2025_10_28` sheet uses singular —
likely just an inconsistency in that one spreadsheet, not a
deliberate new convention). Reported this, and the user said they
prefer singular regardless.

Flipped `read_water_logger_deployments()`'s normalization direction
(plural input → singular canonical, `easting`/`northing`, instead of
the other way around) and `required_deployment_cols` to match.
Propagated to `calculate_inundation_metrics()`'s `deployments2` join
(`Easting = easting, Northing = northing`) and
`R/spatial_plotting.R`'s `prep_spatial_data()` (filter/`st_as_sf`/
`latlon$easting`/`latlon$northing`), since both read
`read_water_logger_deployments()`'s output directly. Added
`tests/testthat/test-spatial_plotting.R` covering
`prep_spatial_data()` (it had no test before).

`R/spatial_plotting.R` has substantial pre-existing lint debt in its
other functions (`map_logger_error`, `plot_logger_error`,
`plot_high_tides`, `plot_all_loggers_with_high_tides`) — none of
which this change touched, none of which have tests, and all of
which are "another collaborator's" exploratory code per `CLAUDE.md`.
Fixed lint only within `prep_spatial_data()` (the one function
edited) rather than risk a mechanical reformat of untested plotting
code; left the rest alone. Also noticed in passing (not fixed, out
of scope): `plot_logger_error()` references `Eastings`/`Northings`
(capitalized, plural) columns that don't exist in its input `d`
regardless of this naming decision — a pre-existing, unrelated bug.

Verified end-to-end against both real PEG deployments again (the
`2023_08_03` sheet exercising the plural-input path, `2025_10_28`
exercising the singular-input path) — both resolve to `easting`/
`northing` correctly, same row counts as before (40 and 38). Full
suite: 21/21 passing (2 new from `test-spatial_plotting.R`).

### Phase 0: hydrology path infrastructure, plus bugs found verifying it against real PEG data

Added `inundation_metrics/paths.yml`, a `pathtools` scheme separate
from `lidar/paths.yml` (decided with the user: topics stay
organizationally distinct even though `sites_data_root` is
duplicated between them). Templates: `water_logger_root`,
`deployment_dir`, `calibrated_dir`, `uncalibrated_dir`, and
`deployment_file_csv`/`deployment_file_xlsx`. `date_deployed` is not
enumerated as a scheme parameter — a site can have multiple
deployment dates on record (PEG has both `2023_08_03` and
`2025_10_28`), so the set is discovered on disk, not declared.

Added two new one-function-per-file helpers: `R/list_deployment_dates.R`
(lists `YYYY_MM_DD`-named subdirectories under a site's
`water_logger_root`) and `R/resolve_deployment_file.R` (tries the csv
template then the xlsx template, since `pathtools` has no
alternate-extension mechanism). Both have tests using a throwaway
`pathtools::path_scheme()` built from a temp yaml file + temp
directories, not the real `inundation_metrics/paths.yml`.

Rewrote `inundation_metrics/01_calculate_metrics_and_combine.R`'s
site loop: resolves `site` lowercase (lidar-style, matching
`sites_data_root`'s on-disk layout) separately from `display_site`
uppercase (the historical hydrology output code, e.g. `rr` → `RED`);
loops over all 5 sites and every deployment date `list_deployment_dates()`
finds for each; wraps per-deployment resolution + processing in
`tryCatch`, so a site with no NAS data yet, or one bad/mid-migration
deployment folder, is skipped with a `message()` instead of crashing
the whole run. Output column `deployment_date` added. Left the output
filename as `four_sites.Rds` for now — renaming it is Phase 2's job
(tracked in `dev/workplan.md`), and this driver's old
`inundation_metrics/Data/<SITE>/` repo-copy reads are now fully gone
rather than just "unreferenced."

While verifying this against PEG's real NAS data (the only site whose
migration has landed), found and fixed several things the original
plan hadn't anticipated:

- **`read_water_logger_data()` only supported `.xlsx`** via
  `readxl::read_excel()` with a fixed `cell_limits()`/`col_types`
  read. PEG's calibrated files are all `.csv`, exported by the same
  HOBOware calibration workflow with the identical header layout
  (title row, then a header row with each column's serial embedded
  as `LGR S/N: <serial>`, data from row 3) — just a different export
  format. Added a csv branch (`utils::read.csv()` + explicit
  `lubridate::parse_date_time()` on the date column) alongside the
  existing xlsx branch, and widened `calculate_inundation_metrics()`'s
  file glob from `"cal.xlsx"` to `"\\.(xlsx|csv)$"`.
- **New depth-column alias**: PEG's depth column is sometimes labeled
  `"Water Level, meters"` instead of `"Sensor Depth"`. Confirmed by
  checking value ranges across several PEG loggers (all cluster near
  0 m regardless of each logger's platform elevation, which spans
  0.17–1.9 m in the deployment file — an absolute elevation would
  have tracked that) that it's the same depth-above-sensor quantity
  under HOBOware's other barometric-compensation label, not a true
  elevation. Added `"water_level"` to `alternative_depth_names`.
- **`read_water_logger_deployments()` required `northings`/`eastings`**
  (plural); PEG's `2025_10_28` deployment file uses singular
  `Northing`/`Easting`. Added the same singular→plural rename already
  used for `Serial #` → `Serial`.
- **Fixed a real pre-existing bug in `calculate_inundation_metrics()`'s
  per-logger skip handling**: a typo (`skkipped` instead of `skipped`)
  meant the skip list was never actually populated, and
  `serial_number` was read from `data$serial[1]` — i.e. referenced
  *after* the skip check, so on a read failure it held the *previous*
  iteration's value. A logger that failed to read wasn't skipped at
  all; it silently reused the previous iteration's stale `data`,
  producing a duplicate/wrong row in the output instead of a clean
  drop. Caught this by running the real PEG `2025_10_28` deployment,
  where 3 loggers fail to read (see below) — serial `21071955`
  appeared twice in the result before the fix. Fixed by computing
  `serial_number` from the filename up front and `next`-ing out of
  the loop body on error.
- Added a clear `stop()` in `read_water_logger_data()` for a logger
  whose deployment row has a missing deployed/pulled date or time
  (blank `"Time Deployed"`/`"Time Pulled"` cell — true in 3 of PEG's
  `2025_10_28` loggers, a data-entry gap, not a code bug) instead of
  letting execution fall through to a cryptic
  "missing value where TRUE/FALSE needed" deep in the
  `fld.dur()`/`is_deployed` comparison logic.
- Ran `lintr::lint()` on every changed/new R file (per `CLAUDE.md`'s
  pre-commit policy) and fixed every hit, including many pre-existing
  style violations in `calculate_inundation_metrics.R` and
  `read_water_logger_deployments.R` that predated this session's
  edits (single-quoted strings, `=` assignment, missing spaces,
  trailing whitespace, 2-space indent instead of the project's
  3-space). Re-verified against real PEG data after each reformat to
  confirm no functional regressions.

End-to-end result: both PEG deployments process cleanly (40 + 38 = 78
rows after the 3-logger drop), OTH's mid-migration `2022_07_07`
folder is skipped with a clear message (its deployment file isn't
renamed to convention yet), and RED/WES/WEL are skipped as "no NAS
data yet." `devtools::test()` passes 19/19 after adding tests for
`list_deployment_dates()`, `resolve_deployment_file()`, and the new
csv/`water_level`/missing-time-error behavior of
`read_water_logger_data()`.

Also updated the data-layout convention: deployment file basename is
`<site>_<date_deployed>_deployments` (dropped `_info`, per PEG's
already-migrated filenames) — `dev/workplan.md` has the full decision
history.

### Informal package scaffolding (DESCRIPTION, NAMESPACE, .Rbuildignore)

Added `DESCRIPTION`, a hand-written `NAMESPACE`, and `.Rbuildignore`
so `devtools::load_all()` and `devtools::test()` work against `R/`,
without changing how the workflow scripts run (they stay outside the
package via `.Rbuildignore`: `inundation_metrics/`, `lidar/`,
`logger_recalibration/`, `rmd/`, `dev/`). Package name `saltmarsh` and
`License: Unlimited` are both placeholders, trivial to change later.

`NAMESPACE` wasn't generated by `roxygen2::roxygenise()` — most
functions don't carry `@importFrom` tags. Instead: sourced every
function in `R/` into a fresh environment, ran
`codetools::findGlobals()` on each, dropped names that turned out to
be other `R/` functions (internal cross-calls, not external symbols),
and checked what was left against each candidate package's
`getNamespaceExports()`. That surfaced that several files call
`dplyr`/`ggplot2`/`leaflet`/`tidyr`/`tibble`/`lidR`/`VulnToolkit`
functions unqualified — they only worked before because driver
scripts happened to `library()` the right packages in the right
order first. Used `importFrom(stats, coef, median, na.omit,
quantile, sd, setNames)` rather than a blanket `import(stats)`
specifically to avoid `stats::filter` shadowing `dplyr::filter`,
which is what every bare `filter(` call in this codebase actually
means.

Picked up two missing dependencies along the way: `VulnToolkit` and
`pathtools` weren't installed under this machine's R 4.5.2 at all
(checked all three configured library paths). Installed `pathtools`
via `remotes::install_github()` into the shared
`U:/system/R_library/4.5`; `whitebox` and `VulnToolkit` got installed
there too (via the user's own install script, run during this
session).

Added a note to `README.md` explaining the in-transition state
(`.Rbuildignore`'d workflow dirs vs. `R/`+`tests/` as package
contents, `NAMESPACE` hand-maintained not roxygen-generated).

### xlsx deployment-file support + testthat suite

`read_water_logger_deployments()` (`R/read_water_logger_deployments.R`)
now accepts `.xlsx` as well as `.csv`. Discovered via a real xlsx
file already in the repo
(`inundation_metrics/Data/WEL/19Oct2022_WEL_ArrayDataSheet.xlsx`)
that `readxl` returns Excel date *and* time-of-day cells as `POSIXct`
— time-of-day cells come back anchored to the Excel epoch
(`1899-12-31`) — rather than the varying text formats (`"9/15/2022"`,
`"21Jul2022"`, `"4:00:00 PM"`) the existing csv-parsing branches
handled. Added handling for both: date columns get converted straight
to `Date` via `as.Date()`; time columns get reduced to an `"HH:MM:SS"`
string so they still combine correctly with the date half.

Also fixed a latent bug hit while testing in isolation: two
unqualified `is.Date()` calls in the same function only worked in
production because another loaded package (likely `VulnToolkit`,
via a `Depends` rather than `Imports` relationship) happened to
attach `lubridate` as a side effect. Now `lubridate::is.Date()`
throughout.

Added `tests/testthat/` (didn't exist before): `helper-source.R`
sources `R/` before tests run — via `here::here("R")`, not a plain
relative path, since testthat runs helpers with the working
directory set to `tests/testthat/` rather than the project root (hit
this the hard way: first attempt silently sourced zero files and the
function wasn't found). `test-read_water_logger_deployments.R` covers
both the csv and xlsx paths, using a copy of the real WEL file above
as a fixture (`tests/testthat/fixtures/deployment_sample.xlsx`).
`CLAUDE.md` got a new "Testing" section documenting how to run the
suite and the policy going forward: add/update tests as code changes,
no wholesale backfill for untouched functions.

### 5-site hydrology workplan drafted; data-layout convention decided

Drafted `dev/workplan.md` for the overarching goal: run hydrology
analysis (logger recalibration + inundation metrics + elevation
regressions, the last extended to include DEM fill height as a second
predictor) across OTH, PEG, WEL, RED, WES. Key findings/decisions
from investigating the current state (see `dev/workplan.md` for full
detail, this is the durable summary):

- PEG has no water-logger data anywhere yet — not in the repo, not on
  the NAS (`U:/projects/uas_veg/sites/peg/water_logger/` exists but
  is empty, as it is for all five sites).
- Only RED (`rr`) has a finished, validated lidar ground raster
  (`lidar/runs.yml`); WEL/WES/PEG have no `runs.yml` entry at all, and
  OTH has no raw point cloud (photogrammetry DEM only). Fill height
  as a regression predictor is therefore scoped to RED only for this
  round; extending it to the other four sites means doing their lidar
  CSF-tuning/ground-reference rollout first (separate, deferred work).
- Logger recalibration will be quantified (per-logger offset/SD
  report) across all 5 sites but not wired into the inundation-metrics
  regression yet — whether/how to apply any correction is a later
  decision.
- Decided a new data-layout convention for the stalled NAS migration,
  superseding the old doc's date-*range*-named folders: folders are
  now named by deployment date alone (`<site>/water_logger/
  <date_deployed>/`, `YYYY_MM_DD`); raw/calibrated logger files keep
  whatever name and format the logger software delivered (no forced
  renaming); the one exactly-named file per deployment is
  `<site>_<date_deployed>_deployment_info.csv` **or** `.xlsx`. The
  user is moving files into this layout manually and independently of
  this repo/plan.

Created branch `five-site-hydrology` for this work (feature branches
are atypical for this repo per `CLAUDE.md`, but used here at the
user's explicit request).

Not yet started: `inundation_metrics/paths.yml` (the `pathtools`
scheme to resolve logger data against the new NAS layout) and
everything downstream of it in `dev/workplan.md`.

## 2026-12-10 — branch main

### Moved USGS LiDAR tile cache off Brad's scratch dir; relocated
per-site mosaics alongside it

The USGS LiDAR tile cache moved from `U:/scratch/bcompton/LiDAR` to
`U:/projects/uas_veg/USGS_LiDAR` (same internal layout — `be_*.tif`
tiles, `be_19TDG412612/` subfolder, `usgs_lidar_index/` shapefile —
confirmed by listing both before editing). Took the opportunity to
also move the per-site USGS mosaic `.vrt`s out of scratch so they
travel with the tile cache instead of living in `E:/uas_scratch`.

- `lidar/paths.yml`: `usgs_root` and `usgs_tile_index` repointed to
  the new `U:/projects/uas_veg/USGS_LiDAR` location.
- `lidar/paths.yml`: `usgs_mosaic_vrt` template changed from
  `{@scratch_root}/{site}/usgs_mosaic.vrt` to
  `{@usgs_root}/site_mosaics/{site}_usgs_mosaics.vrt` — flat
  directory (no per-site subfolder) since the mosaic filename itself
  now carries the site code, to avoid a collision with the flat
  `be_*.tif` listing it sits next to.
- `lidar/readme.md`: updated the two illustrative `X:\scratch\bcompton\LiDAR\...`
  paths (tile location, ArcGIS project) to the new `U:\projects\uas_veg\USGS_LiDAR\...`
  location.
- Created `U:/projects/uas_veg/USGS_LiDAR/site_mosaics/readme.md`
  (outside the repo, alongside the tile cache) explaining the
  directory's purpose, noting `.vrt`s break if moved/renamed without
  regeneration, and recording creation date/author.
- Regenerated mosaics via `merge_usgs_tiles(site, overwrite = TRUE)`
  for the three sites that already had one (`esx`, `rr`, `wel`,
  found by locating `usgs_mosaic*.vrt` under the old scratch tree) —
  all source tiles were already cached, so this just rebuilt the
  `.vrt` pointers at the new path. Deleted the stale
  `usgs_mosaic.vrt`/`.yaml` pairs from
  `E:/uas_scratch/lidar/<site>/` afterward.

### Added site_footprint and USGS mosaics for peg and wes

Extended the lidar pipeline to two more sites, `peg` (Peggotty Beach,
Scituate) and `wes` (Westport).

- `lidar/paths.yml`: added `wes` to the `site` parameter enum (`peg`
  was already present from the hydrology side).
- `lidar/paths.yml`: added `site_footprint` overrides for `peg` and
  `wes`, pointing at `PEG_footprint.gpkg` / `WES_footprint.gpkg`
  under each site's standard `site_footprint/` folder — these are
  geopackages with upper-case filenames, not the `{site}_footprint.shp`
  most sites follow.
- Before running, checked the USGS tile index's `AREA_NAME` /
  `DEM_URL` columns: 5 distinct LiDAR collections exist
  (`2021_CENTRAL_EASTERN_MA` as `.zip`, `2018_Nantucket` as bare
  `.tif`, `2015 Massachusetts (QL1)`/`(QL2)` and `2013-2014 Sandy` as
  `.bz2`), but `download_usgs_tile()` only handles the `.zip` format.
  Sampled tile-index coverage at both sites' approximate coordinates
  to confirm `2021_CENTRAL_EASTERN_MA` before running — both sites
  landed in it, and the actual tile downloads during the run
  confirmed no other collection was pulled in.
- Ran `merge_usgs_tiles("peg", overwrite = TRUE)` and
  `merge_usgs_tiles("wes", overwrite = TRUE)`, downloading 2 new
  tiles for `peg` and 4 for `wes` into `U:/projects/uas_veg/USGS_LiDAR`,
  producing `site_mosaics/peg_usgs_mosaics.vrt` and
  `site_mosaics/wes_usgs_mosaics.vrt`.

## 2026-11-10 — branch main

### Ran esx ground-source comparison report and 02_veg_heights.R;
fixed several bugs this surfaced

While running the lidar reports and workflows for `esx`, hand-edited
several files across the repo to make the comparison report and the
production veg-heights driver actually work for this site, and fixed
a few bugs the run surfaced.

- `R/get_flight_dates.R` (new): added `get_flight_info(site, config =
  NULL)`, returning a `site`/`date`/`season` data frame from
  `runs.yml`'s `config$flights` — used by both
  `lidar/production/02_veg_heights.R` (to find the one summer flight
  automatically instead of a hardcoded date) and
  `lidar/tuning/02_ground_reference_selection.R` (to iterate flights).
- `lidar/production/02_veg_heights.R`: replaced the hardcoded
  `site <- "rr"` / `summer_date <- "2022_08_10"` pair with
  `site <- "esx"` plus `get_flight_info(site)`, erroring clearly if
  `runs.yml` has zero or more than one summer flight for the site
  rather than silently picking the wrong one.
- `lidar/tuning/02_ground_reference_selection.R`: set `site <- "esx"`
  and changed the lidar-sources loop to iterate flight dates via
  `get_flight_info(site, config)$date`. This script originally called
  a nonexistent `get_flight_dates(site, config)` — caught before
  committing (would have errored at runtime); fixed to call
  `get_flight_info()` instead, which is the function actually defined.
- `lidar/runs.yml`: `esx`'s `ground_reference.reference_flight`
  changed from `"2026_08_05"` to `null`, since `esx`'s
  `ground_reference.method` is `"usgs"` (unmodified USGS-as-ground —
  see 2026-10-29 below) and has no reference flight to name.
- `lidar/paths.yml`: added 8 `photo_dem` overrides for `esx`, one per
  flight/sensor combination (`2026_07_20`/`2026_08_07`/`2026_08_14`/
  `2026_08_21`, each `low`/`mid`/`high` x `micap`/`panchro` as
  applicable) pointing at `{sites_data_root}/esx/dem/...`.
- `R/report_ground_sources.R`: `ecp_path` default now resolves via
  `get_path("ecp_path", site = site)` instead of a siteless call, so
  it picks up `esx`'s `ecp_path` override
  (`.../esx/field/results/plots.gpkg`) instead of the shared
  spreadsheet default.
- `rmd/ground_source_comparison.Rmd`: added an `esx` branch to the
  "default sources for standalone knitting" block (`lidar_summer` CSF
  DTM, the 8 photo DEMs, USGS mosaic), params `site`/`ecp_types`
  defaults changed to `"esx"`/`"EVP"`, working-directory setup moved
  from a `setup`-chunk `setwd()` call to a dedicated first chunk using
  `knitr::opts_knit$set(root.dir = here::here())` (applies to every
  subsequent chunk, not just the one call site), and added a
  `stop()` guard for an empty resolved ECP set after type-filtering
  (previously would have failed later with a more confusing error).
  The `esx` sources block triggers a `[indentation_linter]`
  false-positive tied to the preceding block's structure; wrapped in
  `# nolint start/end: indentation_linter.` rather than restructuring
  otherwise-straightforward code to dodge it.
- `R/sample_dtm.R`: deduplicated the `sf`-vs-data-frame branches'
  `terra::extract(..., method = "bilinear")` call into one shared call
  after the if/else, since both branches only differed in how
  `coords` was computed.

All seven touched R/Rmd files plus the new `R/get_flight_dates.R`
pass `lintr::lint()` clean. Both touched YAML files validated via
`yaml::read_yaml()`.

## 2026-10-29

### Made `02_ground_reference_selection.R` data-driven from `runs.yml`

Collapsed `lidar/tuning/02_ground_reference_selection.R`'s three
hand-written per-site blocks (`rr`, `oth`, `wel`) into one generic
block driven entirely by a single `site <- "..."` variable, matching
every other driver in `lidar/tuning/`/`lidar/production/`. `rr`'s
block previously hardcoded its spring/summer flight dates
(`"2022_05_14"`, `"2022_08_10"`) and season labels directly in the
script even though `lidar/runs.yml` already records a site's
flights/seasons — this duplication meant every new site (immediate
case: `esx`, summer-only, no spring flight) needed a whole new
hand-copied block instead of the script just reading what `runs.yml`
says.

- Lidar sources now come from looping over `config$flights` (via
  `get_run_config()`); a flight only contributes a `lidar_<season>`
  source once its `best_csf` is recorded, so a site with flight dates
  entered but tuning not yet done just skips with a `message()`
  rather than erroring.
- Photo-DEM sources (irregular per site, unrelated to `runs.yml`:
  `rr` has 3, `oth` 2, `wel` 1, `esx` 0) are now discovered by reading
  `lidar/paths.yml`'s `photo_dem` overrides directly and filtering to
  the current site, rather than listed as literal lines per site.
- USGS source resolution (`merge_usgs_tiles(site)`) is wrapped in
  `tryCatch()` and omitted (with a `message()`) rather than erroring
  the whole script when it fails — needed for `oth`, which has no
  `site_footprint` shapefile on disk yet (was already called out as
  intentional in yesterday's entry below; now a generic `tryCatch`
  instead of `oth` having its own hardcoded two-tile block).
- `get_run_config(site)` itself is wrapped in a local `tryCatch()`
  too, since `oth`/`wel` have no `lidar/runs.yml` entry at all yet —
  falls back to an empty flights/no-ground_reference config so the
  script still runs the photo+USGS-only comparison those two sites
  had before.
- Floor-bias diagnostics loop over whichever seasons actually produced
  a lidar source (from the step above) instead of a hardcoded
  `spring`/`summer` pair.
- Fixed an evident typo in `lidar/runs.yml`: `esx`'s
  `ground_reference.floor_bias_source_flight` was `"2022_08_05"` but
  `esx`'s only recorded flight is `"2026_08_05"`.

Verified by resolving all four sites' `sources` vectors end-to-end
(without rendering the report): `rr` reproduces the same 6 paths
(2 lidar + 3 photo + 1 USGS) the old hardcoded block built; `oth`/`wel`
fall back to photo+USGS-only exactly as before (`oth`'s USGS omitted,
footprint still missing); `esx` resolves to a 2-source vector
(`lidar_summer`, `usgs`) with no spring assumption anywhere.
`lintr::lint()` clean.

### Added `ground_reference.method == "usgs"` (unmodified USGS as
ground) and renamed `floor_bias_source_flight` to `reference_flight`

`esx`'s ground-source comparison report showed only a ~3cm UAS-vs-USGS
bias with no one-sided "floor" shape in the residual plot, unlike `rr`
and other sites. `estimate_floor_bias()`'s model assumes a one-sided
residual distribution (an instrument/PPK offset separable from a
vegetation-dependent CSF ground-finding error that only pushes
residuals positive) — a weak, symmetric-looking signal doesn't fit
that model, and more plausibly reflects USGS's own lidar picking up
some vegetation than a UAS instrument offset worth correcting for.
Decision: treat USGS as ground for `esx`, unmodified.

- `lidar/runs.yml`: `esx`'s `ground_reference` changed to
  `method: usgs`; schema-comment block at the top rewritten to
  describe all three `ground_reference.method` values (`csf`, `usgs`,
  `usgs_plus_floor`) as siblings.
- Renamed `ground_reference.floor_bias_source_flight` to the
  method-neutral `reference_flight` everywhere (`runs.yml` for both
  `rr` and `esx`, `R/build_ground_raster.R`,
  `lidar/tuning/02_ground_reference_selection.R`,
  `lidar/ARCHITECTURE.md`) — one field now names which flight a ground
  reference is filed/computed under for every method, with
  `usgs_plus_floor` additionally treating it as the floor-bias ECP
  source flight.
- `R/build_ground_raster.R`: new `"usgs"` branch, parallel to
  `"usgs_plus_floor"` but reusing
  `build_floor_corrected_ground(..., floor_bias = 0)` instead of
  estimating a floor bias — i.e. reproject USGS to `target_epsg`,
  add nothing. Unlike `usgs_plus_floor`'s output, this raster is
  flight-agnostic, so it's filed at the site level via a new
  `usgs_ground_raster` path template, not nested under
  `ground_raster_dir` (which is keyed by `site`+`date`+`target_epsg`
  and would otherwise duplicate an identical raster under every
  flight directory a site has). `write_output_metadata()`'s
  `source_cloud` is omitted for this branch, matching
  `merge_usgs_tiles()`'s own call — this output has no single-flight
  lineage.
- `R/build_floor_corrected_ground.R`: roxygen doc for `floor_bias`
  notes that `0` is the "use USGS as-is" case.
- `lidar/paths.yml`: added `usgs_ground_raster` and
  `usgs_ground_raster_ecp_cache` templates at
  `{@scratch_root}/{site}/usgs_epsg{target_epsg}...`, alongside
  `usgs_mosaic_vrt`'s existing site-level, flight-agnostic placement.
- `lidar/tuning/02_ground_reference_selection.R`: decision-check tail
  simplified to call `build_ground_raster()` for any of the three
  recognized methods, rather than special-casing only
  `usgs_plus_floor` (the existing `"csf"` method already works fine
  through `build_ground_raster()`, it just hadn't been wired into
  this tail before — no site had picked it as a final decision yet).
- `lidar/ARCHITECTURE.md`: reworked the "Floor-bias-corrected ground
  reference" section into "Ground reference selection — three sibling
  methods", describing `csf`/`usgs`/`usgs_plus_floor` side by side;
  fixed the mermaid diagram's stale `usgs_plus_floor_summer.tif`
  output label (the real template never had a `_summer` suffix).

Note the existing `"csf"` method (a site's own tuned lidar DTM,
unmodified) already covers the hypothetical future case of using one
of our own lidar DTMs as-is — no new code needed for that, just this
documentation making the parallel to `"usgs"` explicit.

`build_ground_raster("esx", "2026_08_05")` itself (materializing the
actual `usgs_epsg6491.tif` and its metadata sidecar) is left to be run
by hand — not exercised here.

### Swept remaining `ground_reference.usgs_tile` references

Follow-up to 2026-10-28's drop of `ground_reference.usgs_tile`
(below) — checked every other flagged call site for staleness:

- `lidar/ARCHITECTURE.md`: updated the ground-reference "human step"
  description to drop `usgs_tile` from the fields hand-edited into
  `runs.yml`, noting tiles are now looked up from the site footprint.
- `lidar/tuning/02_ground_reference_selection.R`: `rr`'s comparison
  `sources` vector hardcoded a single tile (`19TDG412612`) for its
  `usgs` entry — replaced with `merge_usgs_tiles(site)`. This was a
  real bug, not just stale-reference cleanup: `rr`'s footprint
  actually spans two tiles (confirmed via `merge_usgs_tiles("rr")` on
  2026-10-28), so this comparison had silently been missing tile
  `19TDG412614` the whole time. `oth`'s and `wel`'s blocks (which list
  tiles separately rather than merged, and in `oth`'s case have no
  `site_footprint` shapefile on disk yet) were left as-is — listing
  tiles individually there looks intentional for per-tile visual
  comparison, not something `merge_usgs_tiles()` should replace.
- Left unchanged, confirmed not applicable: `rmd/ground_source_comparison.Rmd`'s
  `oth`-only standalone-knit fallback (`oth` has no footprint file to
  resolve against), and the `R/build_floor_corrected_ground.R` /
  `R/report_ground_sources.R` roxygen `@examples`, which just
  illustrate a single raw tile path as one valid input and aren't
  tied to the removed config field.
- `lintr::lint()` clean on the changed driver script. Re-resolved
  `rr`'s full `sources` vector end-to-end to confirm the `usgs` entry
  still comes back as a valid path (the existing `.vrt`,
  skip-if-exists).

## 2026-10-28

Setup LIDAR parameter files to run new Essex site `esx`.
Add support for geopackage input of elevation control points.
Made minor changes to support the lack of vegetation height data.
Renamed `massgis` to `usgs` in reference to the downloaded DEM. 
It was downloaded from MassGIS but produced by USGS.  This change 
wasn't made in the worklog and worklog hostor but was made everywhere 
else including in the other dev/*.md files.

### Added `merge_usgs_tiles()` — multi-tile USGS mosaic

Implements the mosaic step `build_ground_raster()`'s
`"usgs_plus_floor"` branch has stopped on for multi-tile sites
(`R/build_ground_raster.R:87-91`) — see `dev/rollout_workplan.md` for
the original decision to use a `.vrt` over `terra::merge()`.

- Added `R/merge_usgs_tiles.R`: `merge_usgs_tiles(site, overwrite =
  FALSE)`. Resolves `usgs_tile_index` and `site_footprint` via
  `pathtools::get_path()`, finds every tile intersecting the site's
  footprint (`sf::st_intersects()`), downloads any that aren't local
  yet (`download_usgs_tile()`), and mosaics them into
  `usgs_mosaic_vrt` via `sf::gdal_utils(util = "buildvrt", ...)`.
  Skip-if-exists; writes a `write_output_metadata()` sidecar recording
  the matched tile IDs (`params$tiles`) and the two source paths
  (`inputs`).
- Added `R/download_usgs_tile.R`: `download_usgs_tile(tile, overwrite
  = FALSE)`. Looks up a tile's `DEM_URL` in `usgs_tile_index`,
  downloads+unzips it to `get_path("usgs_tile", tile = ...)` if not
  already present. Only handles `.zip`-packaged tiles (every tile
  `esx`/`wel` need, and everything downloaded by hand so far,
  confirmed to share the `2021_CENTRAL_EASTERN_MA` era/format) — errors
  clearly on any other `DEM_URL` extension (`.img.bz2` for 2015/Sandy,
  bare `.tif` for 2018_Nantucket) rather than guessing at unverified
  formats.
- `R/write_output_metadata.R`: `source_cloud` is now optional
  (`= NULL` default) and omitted from the sidecar YAML entirely when
  `NULL`, rather than written as `null` — needed since a tile mosaic
  has no single raw-point-cloud lineage. All 5 pre-existing call sites
  already passed it by name, so no call-site changes were needed;
  confirmed via a forced rewrite of `rr`'s existing
  `usgs_plus_floor.yaml` sidecar that `source_cloud` is still written
  correctly when a real path is passed.
- `lidar/paths.yml`:
  - Fixed `site_footprint`'s `esx` override, which pointed at a bare
    `.prj` file `sf::st_read()` can't open ("Cannot open ...prj;
    source could be corrupt") — it should have pointed at the sibling
    `.shp`.
  - Converted `site_footprint` from fully-enumerated (one `esx`
    override only) to a template (`{site}_footprint.shp`) with
    overrides for `rr`/`nor`, whose footprint shapefiles predate that
    naming convention (`RR_100ac_Mask_27Mar23.shp`,
    `NR_200ac_Mask_24Mar23.shp`). `wel`/`bar`/`esx` all already follow
    the `{site}_footprint.shp` convention on disk — this was needed to
    get `merge_usgs_tiles("wel")` resolving at all; without it the
    smoke test failed with "no rule matches {site: wel}" since `wel`
    had no override and there was no general template.
  - Added `usgs_mosaic_vrt` (`{@scratch_root}/{site}/usgs_mosaic.vrt`,
    site-level leaf, no `date`/`target_epsg` dependency).
- Verified: `lintr::lint()` clean on all three changed/new files.
  `merge_usgs_tiles("esx")` matched all 6 tiles, downloaded all 6 for
  real (none were in `usgs_root` yet), mosaic opened fine via
  `terra::rast()`, sidecar had no `source_cloud` key, second call
  printed the skip-if-exists message with no rebuild.
  `merge_usgs_tiles("wel")` matched its known 2 tiles
  (`19TDG415636`/`19TDG417636`), both already present locally (no
  download needed), mosaic opened fine.

### Wired `merge_usgs_tiles()` into `build_ground_raster()`, dropped `ground_reference$usgs_tile`

`R/build_ground_raster.R`'s `"usgs_plus_floor"` branch now
unconditionally resolves its USGS input via `merge_usgs_tiles(site)`
instead of looking up `ground_reference$usgs_tile`. First pass wired
this in as a single-tile-vs-multi-tile branch on that field, but on
review the field itself is no longer conceptually necessary:
`merge_usgs_tiles()` already determines which tiles a site needs from
its footprint (`sf::st_intersects()` against `usgs_tile_index`) and is
skip-if-exists, so there's nothing left for a human to record. Removed
`ground_reference.usgs_tile` from `lidar/runs.yml`'s `rr` and `esx`
blocks and its schema comment; `build_ground_raster()` no longer reads
or branches on it. The `write_output_metadata()` `inputs` key for this
branch is renamed `usgs_tile` -> `usgs_mosaic`, since there's no
config field of that name to echo anymore.

Smoke-tested both sites through `merge_usgs_tiles()` directly (the
same call `build_ground_raster()` now makes): `rr`'s footprint turned
out to span two tiles (`19TDG412612`, already local, and
`19TDG412614`, downloaded on the fly) — confirming the lookup finds
tiles a hand-written single-tile config would have missed. `esx`
resolved to its existing 6-tile mosaic, skip-if-exists, no rebuild.
`wel` still has no `lidar/runs.yml` entry (tuning not done — tracked
in `dev/rollout_workplan.md`), so `build_ground_raster()` itself
couldn't be run end-to-end for it, same as the first pass.
`lintr::lint()` clean on the changed file.

## 2026-09-16 — branch fill-sinks

### Added `fill_sinks()`

Added `R/fill_sinks.R`: sink-fills an input raster (a DTM, though the
function is generic) via `whitebox::wbt_fill_depressions()` and
writes a second fill-height raster (`filled - original`, clamped to
`>= 0`). This is a hydrology-side building block — per instruction it
lands in `R/` only, with no driver, no `pathtools` path-scheme entry,
and no wiring into any workflow yet. Full design/decision log is in
`dev/workplan.md` as of this session; this entry is the summary.

Decided on `whitebox` (WhiteboxTools) over a pure-R alternative
(`topmodel::fill.sinks`) after checking in — whitebox is fast on large
rasters, is the field standard, and its
`wbt_breach_depressions_least_cost()` is the natural fit for the
anticipated road/culvert-breaching work (see the new `dev/backlog.md`
entry below). That breaching step is *not* implemented — `fill_sinks()`
makes no assumption about whether its input has already had roads
burned through.

`input` accepts either a `terra::SpatRaster` or a path to one
(mirrors `sample_dtm()`/`visualize_dtm()`); WhiteboxTools needs a file
on disk, so an in-memory raster is written to a temp GeoTIFF first.
`overwrite = FALSE` skips recomputation if both outputs already
exist, matching `build_ground_raster()`/`build_floor_corrected_ground()`.

One correctness fix during smoke-testing:
`whitebox::wbt_fill_depressions()` does not return a numeric exit
code — with `verbose_mode = FALSE` it returns a one-line character
summary (or `"... [did not run]"` on failure), and with
`verbose_mode = TRUE` it returns WhiteboxTools' entire raw progress
log instead. An initial `identical(exit, 0L)` check was always false
and surfaced the whole progress dump as a spurious error even on
success. Fixed by hardcoding `verbose_mode = FALSE` and checking
`file.exists(output)` as the success signal instead (same pattern
`reproject_las_pdal()` uses for its PDAL subprocess call), with the
returned summary text included in the `stop()` message for debugging
if the file really is missing.

Smoke-tested manually (no `tests/` directory in this repo) against a
real ground raster
(`E:/uas_scratch/lidar/rr/2022_05_14/ground_rasters_epsg6491/csf_th0.06_res0.1_rgd2_0.25m.tif`):
confirmed both outputs are written, fill height is always `>= 0`
(~4.46M of 8.94M cells raised, max fill 3.91 m), in-memory
`SpatRaster` input works via the temp-file path, and `overwrite`/
skip-if-exists behave as intended. Linted clean
(`lintr::lint("R/fill_sinks.R")`).

Also this session: installed the `whitebox` R package (2.4.3, CRAN)
and the WhiteboxTools binary (v2.4.0, via
`whitebox::install_whitebox()`) on this machine — logged in the new
`dev/whitebox_install.md`, including the download source URL and
install date, per instruction not to modify system `PATH` but to
report what could be added. Added a matching `whitebox` note to the
top-level `README.md`'s Dependencies section (small, targeted edit —
`inundation_metrics` docs were deliberately left untouched since
another developer is actively working there). Parked the anticipated
road/culvert flow-line-burning preprocessing step in `dev/backlog.md`
rather than building it now.

Branch note: this work started on a `fill-sinks` branch created off
`main` after the `lidar` branch was merged and pulled.

## 2026-09-15 — branch lidar

### Split lidar drivers into tuning vs. production

Implemented `dev/driver_refactor_plan.md` (moved into `dev/workplan.md`
per the personal `dev/` convention, then implemented against it in the
same session — see that file's "Migration checklist" for the itemized
list, now all checked off except the worklog entry itself). Full
rationale, decision log, and per-stage design lives in
`dev/workplan.md`; this entry is the change summary.

**Problem.** The old numbered drivers (`02.R`, `03_evaluate_dtm.R`,
`06_compare_ground_sources.R`, `07_floor_corrected_ground.R`,
`08_veg_height_validation.R`, `05_veg_heights.R`) conflated two very
different jobs in one sequence: human-in-the-loop tuning (grid-search
CSF parameters, compare ground sources, decide on a ground reference)
and repeatable production (turn an already-tuned site/flight into
final rasters). That made CSF parameters and ground-reference
decisions get hand-copied as literals into multiple driver scripts
with no single source of truth, and made it unclear which scripts
were required gates vs. one-off diagnostics.

**New layout.**

- `lidar/paths.yml` (was `lidar/data/paths.yml`) — moved via `git mv`;
  header comment and local-overlay example paths updated; added a
  `run_config` entry pointing at the new `runs.yml`.
- `lidar/runs.yml` — new, hand-edited (not templated) config file: the
  single source of truth per site for `target_epsg`,
  `workers`/`chunk_size`/`chunk_buffer` (used only by
  `prepare_flight()` — every rasterization step still keeps its own
  driver-local values, since they have different memory footprints),
  each flight's `best_csf`, and the site's `ground_reference`
  decision. Pre-populated with `rr`'s current values.
- `R/get_run_config.R` — reads `runs.yml` fresh from disk every call
  (deliberately not using `pathtools`'s global-scheme-state pattern);
  looks up a site and, optionally, a flight; stops with an actionable
  message if either isn't recorded yet.
- `R/prepare_flight.R` — extracted from `lidar/02.R` /
  `lidar/05_veg_heights.R`'s duplicated conditional-reprojection +
  `clean_and_tile()` logic. Calls `future::plan(multisession, ...)`
  itself.
- `R/build_floor_corrected_ground.R` — extracted from
  `lidar/07_floor_corrected_ground.R`; just the raster build
  (reproject MassGIS, add floor bias), now with skip-if-exists
  behavior the original script never had (it always rebuilt
  unconditionally).
- `R/build_ground_raster.R` — new. Given a site/flight already
  recorded in `runs.yml`, produces its ground raster with no grid
  search or human judgment: dispatches on `ground_reference.method`
  (`"csf"` → `rasterize_ground()` with the recorded `best_csf`;
  `"massgis_plus_floor"` → re-reads the tuning step's *cached* ECP
  residual CSV, re-runs only `estimate_floor_bias()` — cheap — and
  calls `build_floor_corrected_ground()`). Multi-tile MassGIS mosaicking
  is explicitly out of scope; stops with a pointer to
  `dev/rollout_workplan.md` if `massgis_tile` isn't a single value.
- `lidar/tuning/01_csf_tuning.R` — replaces `02.R` +
  `03_evaluate_dtm.R`: `prepare_flight()`, the CSF grid loop, then ECP
  sampling + `report_dtms()`. Ends with a reminder to hand-edit the
  winning `best_csf` into `runs.yml`.
- `lidar/tuning/02_ground_reference_selection.R` — replaces
  `06_compare_ground_sources.R` + `07_floor_corrected_ground.R`. Pulls
  `best_csf` from `get_run_config()` instead of hardcoding it (this is
  what kills the drift risk the old scripts had), renders the ground-
  source comparison report, computes and plots floor-bias diagnostics
  for every candidate source flight, then — if `rr`'s `runs.yml`
  already records `ground_reference.method == "massgis_plus_floor"` —
  calls `build_ground_raster()` to (re)build the hybrid raster;
  otherwise reminds to record the decision. `oth` and `wel` sections
  carried over unchanged (photo-DEM + MassGIS only; not yet
  represented in `runs.yml`, tracked under the site rollout).
- `lidar/tuning/veg_height_check.R` — replaces
  `08_veg_height_validation.R`, demoted from a required gate to an
  optional, on-demand diagnostic per the plan's locked-in decision.
  Also stopped hardcoding the spring flight's CSF literals, pulling
  `best_csf` from `get_run_config()` instead.
- `lidar/production/01_ground_raster.R` — new, thin wrapper around
  `build_ground_raster()`.
- `lidar/production/02_veg_heights.R` — replaces `05_veg_heights.R`;
  no longer hard-stops if a `corrected_ground_raster` doesn't already
  exist — gets it from `build_ground_raster()` instead, building it on
  demand.
- `lidar/00_explore_data.R` (was `01_explore_data.R`) — renamed only,
  no content change; it's scratch exploration, not part of the
  numbered production sequence.
- `rmd/ground_source_comparison.Rmd`, `rmd/dtm_evaluation_report.Rmd`
  — each independently called `set_path_scheme("lidar/data/paths.yml")`
  (they render in their own process, not inheriting the calling
  driver's scheme); missing this would have broken `report_dtms()`/
  `report_ground_sources()` under the new drivers. Updated to
  `lidar/paths.yml`.
- Deleted the six superseded originals listed under "Problem" above.
- Updated `lidar/ARCHITECTURE.md` ("Where things live" and every
  affected "Pipeline stages" entry, plus the mermaid diagram) and the
  root `CLAUDE.md` lidar section (including the `lidar/data/`
  paragraph, since `paths.yml`/`runs.yml` no longer live there) to
  match the new layout.

**Testing.** No formal test suite exists for this pipeline. Smoke-
tested against `rr`'s already-materialized outputs (fully re-run and
verified as of the 2026-09-14 entries below), via ad hoc `Rscript`
calls rather than a full interactive driver run: `get_run_config()`'s
site/flight lookups and both error paths; `build_ground_raster()`'s
`massgis_plus_floor` branch, which correctly identified the existing
`massgis_plus_floor_summer.tif` and skipped rebuilding it;
`prepare_flight()`, which correctly skipped both reprojection and
`clean_and_tile()` against `rr`'s existing reprojected LAS and cleaned
tiles. Did not do a full interactive run of any driver script through
RStudio, and did not exercise the `"csf"` branch of
`build_ground_raster()` or the two `rmd/` report templates end to end.

`lintr::lint()` run on every new/changed `R/` and driver file; fixed
line-length, hanging-indent, and one commented-code hit (reworded a
driver comment from pseudo-code to prose) before this entry.

### Updated ARCHITECTURE.md and driver header comments to the final path scheme

Closed out the dangling `dev/backlog.md` item carried over from
`workplan.md` Part E (see the "Part E complete" entry below, and
2026-09-12/14 for the naming-convention rework itself). Documentation
only, except for one incidental change bundled into the same commit:
`lidar/05_veg_heights.R`'s `workers` parameter was dropped from 25 to
15, unrelated to the path-scheme wording fix.

`lidar/ARCHITECTURE.md`, six spots: the "Where things live" bullet's
list of scratch-tree subdirectories, and the per-step "Output" lines
for Step 0 (reprojection), Step 1 (clean & tile), Step 2 (CSF
ground-rasterization tuning), the floor-bias-corrected ground
reference, and the vegetation-height-distribution deliverable — all
still said `zzzcleaned_epsg<N>/`, `zzzraster_epsg<N>/`, `zzzheights/`
(the pre-Part-B names, dropped 2026-09-12) and, in three spots, a
stale `<base_output>/` prefix left over from before the `pathtools`
migration (2026-09-14). Replaced with the current `paths.yml` names:
`cleaned_epsg<N>/`, `ground_rasters_epsg<N>/`, `veg_heights/`.

`lidar/02.R` header comment, four spots (both the prose description of
steps 2/3 and the "Outputs" list at the bottom): same
`zzzcleaned_epsg<target_epsg>` → `cleaned_epsg<target_epsg>` and
`zzzraster_epsg<target_epsg>` → `ground_rasters_epsg<target_epsg>`
swap, plus dropped the two remaining `<base_output>/` prefixes.

`lidar/05_veg_heights.R` header comment, two spots: the
"summer cloud need not be re-cleaned" note now says
`cleaned_epsg<target_epsg>/` instead of the old bare `zzzcleaned/`,
and the "Outputs (under ...)" line now says `veg_heights/` instead of
`zzzheights/`.

`CLAUDE.md` line 39 (project root, "Data conventions" section) had
the identical stale `zzzcleaned_epsg<N>`/`zzzraster_epsg<N>` wording —
not named in the original backlog item, initially left out of scope
per the user's call when asked, then folded in on a follow-up request
in the same session: `cleaned_epsg<N>/` / `ground_rasters_epsg<N>/`.

Deliberately left untouched: `dev/worklog.md`/`dev/worklog-archive.md`
(dated records of what was true at the time — retroactively editing
old `zzz*` mentions there would misrepresent history), and
`dev/phase1_smoketest.md`/`dev/scan_angle_bias.md` for the same
reason.

Verified: `grep -rn "zzz\b" lidar/ CLAUDE.md` now returns nothing.
`lintr::lint()` on both changed `.R` files (comment-only changes): no
lints. Removed the now-closed item from `dev/backlog.md`. Not
committed, per instructions not to commit unless asked.

### Part E complete: clean `rr` re-run against the reworked path scheme

Full pipeline re-run end-to-end for `rr`
(`lidar/02.R` → `03_evaluate_dtm.R` → `06_compare_ground_sources.R` →
`07_floor_corrected_ground.R` → `08_veg_height_validation.R` →
`05_veg_heights.R`) against the Part B/C path-scheme rework. Manually
run and verified by the user: every output, including the new Part D
metadata sidecars, landed where expected and looked sane.

Compared the fresh reports (`../lidar_reports/rr_2022_05_14/`,
`rr_2022_08_10/`, `rr_ground_comparison/`) against the pre-re-run
archive kept for this purpose (`../lidar_reports/archive/`, see Part A,
worklog 2026-09-11/12) — looked good, so the archive copies were
deleted (7.5 MB, outside git).

This closes out the "scratch-tree cleanup, path-scheme rework, output
metadata, then a clean `rr` re-run" work item tracked in
`workplan.md` (Parts A–E, worklog 2026-09-11 through today). One piece
carried forward rather than closed: updating `lidar/ARCHITECTURE.md`
and the driver header comments to reflect the final path scheme is
still pending — moved to `dev/backlog.md` rather than left dangling in
a cleared `workplan.md`.

### Added a memory pre-flight check to `lidar/02.R`

Triggered by a real OOM during a Part E clean re-run of `rr`: another
user's Metashape process was contending for memory on the shared
machine, and `rasterize_ground()`'s `catalog_map()` failed on two
chunks (`std::bad_alloc`, "cannot allocate vector of size 238.5 Mb")
without halting the CSF tuning loop, leaving a corrupted DTM
(`csf_th0.005_res0.05_rgd2_0.25m.tif`) plus its metadata sidecar. The
user killed stray processes, deleted the garbage output, and finished
that run manually with `workers` dropped from 20 to 10 (`lidar/02.R`
now reflects `workers = 10`) while this check was being built.

New `R/` helpers (roxygen-documented, no `pathtools` coupling):

* `R/worker_memory_reference.R` — `worker_memory_reference` data
  frame, one calibration row per process (`chunk_size`,
  `chunk_buffer`, `density`, observed peak `memory_mb`). Currently one
  row: `rasterize_ground` at `chunk_size = 200`, `chunk_buffer = 20`,
  `density = 243.65` (rr spring cleaned catalog), peak `11498` MB —
  the largest of several observed values, all below 12,000 MB, from
  the user's manual run. Add a row per process as other scripts adopt
  this check.
* `R/estimate_worker_memory_mb.R` — `estimate_worker_memory_mb(process,
  chunk_size, chunk_buffer, density, ref_* = NA)`. Assumes memory
  scales linearly with buffered tile area (`(chunk_size + 2 *
  chunk_buffer)^2`) times point density, scaling from the reference
  row looked up by `process` (any `ref_*` arg can be overridden
  explicitly, e.g. for testing).
* `R/get_available_memory_mb.R` — free system memory in MB via
  PowerShell's `Get-CimInstance Win32_OperatingSystem` (`wmic` is
  deprecated/unreliable on this Windows Server version).
* `R/check_worker_memory.R` — `check_worker_memory(workers,
  expected_worker_memory_mb, safety_margin = 0.25)`. Hard-stops via
  `stop()` if available memory is below `workers *
  expected_worker_memory_mb * 1.25`; the error also reports the
  maximum `workers` count the current available memory could support
  at that margin, rather than just failing.

Wired into `lidar/02.R` right after `clean_and_tile()` returns (now
captured as `cleaned_ctg` instead of discarded) and before the CSF
tuning loop starts — this is the earliest point where the real
point density is known from the actual cleaned tiles, without a
second catalog read. Verified: `estimate_worker_memory_mb(
"rasterize_ground", chunk_size = 200, chunk_buffer = 20, density =
243.65)` reproduces `11498`; `get_available_memory_mb()` matches
`Get-CimInstance Win32_OperatingSystem` run directly; a deliberately
absurd `check_worker_memory(workers = 999, ...)` call stops with a
correct max-workers figure; `workers = 10` (current `02.R` default)
passes cleanly against current free memory. `lintr::lint()` run on
all 4 new files plus `lidar/02.R` — one indentation hit in
`estimate_worker_memory_mb.R`, fixed.

Not touched: `lidar/05_veg_heights.R` and
`lidar/08_veg_height_validation.R` also use `future::multisession` and
could adopt the same check later; out of scope for this change.

### Moved the memory pre-flight check into `rasterize_ground()`, made it cross-platform

Discussed moving the check above from `lidar/02.R` into
`rasterize_ground()` itself — cleaner (the function already has, or
can cheaply get, everything the check needs), protects every future
call site automatically, and re-checks on each CSF-grid iteration
instead of once up front. Decided to do it, and to make
`get_available_memory_mb()` cross-platform at the same time since this
pipeline may eventually run on a Linux/SLURM cluster in addition to
Windows.

* `R/rasterize_ground.R` — new `check_memory = TRUE` parameter (after
  `chunk_buffer`). When `TRUE`, computes `lidR::density(ctg)` right
  after the catalog is read and chunk options are set, estimates
  expected per-worker memory via `estimate_worker_memory_mb(process =
  "rasterize_ground", ...)`, and calls `check_worker_memory()` against
  `future::nbrOfWorkers()` — not a `workers` argument, since the
  function can introspect the caller's active `plan()` directly
  (avoids drift between a driver script's `workers` variable and the
  plan actually in effect). `@details` note added: the check assumes
  `future::plan()` is already configured by the caller, same
  assumption `catalog_map()` itself makes.
* `R/get_available_memory_mb.R` — split into `get_available_memory_mb()`
  (dispatches on `.Platform$OS.type`), `get_available_memory_mb_win()`
  (unchanged PowerShell/CIM logic), `get_available_memory_mb_nix()`
  (reads `/proc/meminfo`'s `MemAvailable` — the reclaimable-cache-aware
  figure, not the more pessimistic `MemFree`), and
  `get_slurm_memory_ceiling_mb()` (returns `NA` unless `SLURM_JOB_ID`
  is set, otherwise `SLURM_MEM_PER_NODE` or `SLURM_MEM_PER_CPU *
  SLURM_CPUS_PER_TASK`, used to cap the Linux figure to the job's
  actual allocation on a shared node). Windows/Linux helper names
  shortened to `_win`/`_nix` (not `_windows`/`_linux`) to fit lintr's
  30-character name limit. Kept all four functions in one file despite
  the one-function-per-file convention — they're tightly coupled
  single-purpose helpers behind one public entry point and are
  meaningless individually; only the public function gets a full
  roxygen block. Direct cgroup usage/limit accounting (the most
  precise number under SLURM, but cgroup path/version-dependent) is
  deliberately out of scope — no real cluster to verify it against.
* `lidar/02.R` — reverted the `clean_and_tile()` call to not capture
  its return value, and removed the now-redundant driver-level
  memory-check block between it and the CSF loop (each
  `rasterize_ground()` call now does this itself, only for grid rows
  that actually run).

Verified: `estimate_worker_memory_mb()`/`check_worker_memory()` sanity
checks re-run unchanged (still reproduce `11498` and a correct
max-workers stop message); `get_available_memory_mb()` still dispatches
to the Windows branch here and returns a plausible value; the Linux
`/proc/meminfo` grep/gsub logic verified against a fabricated
`MemAvailable:` line; `get_slurm_memory_ceiling_mb()` verified against
`Sys.setenv()`-simulated `SLURM_JOB_ID`/`SLURM_MEM_PER_NODE` and the
`SLURM_MEM_PER_CPU`/`SLURM_CPUS_PER_TASK` fallback, plus the
no-`SLURM_JOB_ID` `NA` case; `formals(rasterize_ground)` confirms
`check_memory = TRUE` is in place. No real Linux/SLURM machine
available to test the dispatch live. `lintr::lint()` run on all three
touched files — one `object_length_linter` hit (`_windows`/`_linux`
names), fixed by shortening as noted above. No full pipeline re-run
done as part of this change.

## 2026-09-14 — branch lidar

### Implemented Part D: metadata sidecar for final output rasters

Added `R/write_output_metadata.R` (new, roxygen-documented): takes
already-resolved `output` path(s), `created_by`, `source_cloud`, `crs`,
`inputs`, and `params = list()`, and writes a YAML sidecar next to
`output[1]` (same dir, same stem, `.yaml` extension). Skip-if-exists
like `reproject_las()`/`clean_and_tile()`/`sample_dtm()`, so it's safe
to call unconditionally after a producing step even when the driver
script itself skipped recomputing the raster. Fields, in order:
`created_at`, `created_by` (the producing function's name, or the
driver script's path when the output is built inline with no dedicated
function), `output`, `crs`, `source_cloud`, `inputs`, `params`. Stays
generic — no `pathtools`/lidar-scheme knowledge, per the refinement
noted in `dev/workplan.md`. `yaml` confirmed already installed
(indirect dependency via `pathtools`) — no new package.

Wired into the 4 driver-script call sites named in the workplan, each
call placed after the raster's own skip-if-exists block so a missing
sidecar gets backfilled even against a pre-existing raster:

- `lidar/02.R` — one sidecar per CSF grid combo in the tuning loop
  (all combos, not just winners). Added `raw_cloud_path`, captured
  before `paths$input` gets reassigned to the reprojected path, so
  `source_cloud` always traces back to the true original raw cloud
  regardless of whether reprojection ran.
- `lidar/07_floor_corrected_ground.R` — `inputs` records both
  `lidar_spring_ecp_cache` and `lidar_summer_ecp_cache` even though
  only `floor_summer` feeds the output formula (confirmed with Ethan);
  `created_by` is the script's own path since this output has no
  dedicated producing function.
- `lidar/08_veg_height_validation.R` — after `rasterize_canopy_top()`.
  `params` records `top_percentile`/`raster_res` explicitly even
  though the call uses both as defaults, since `canopy_top_raster`'s
  path template embeds no parameters — this sidecar is the only place
  they're ever recorded.
- `lidar/05_veg_heights.R` — one shared sidecar for
  `veg_heights_raster` + `veg_return_count_raster` (`output` takes
  both paths, sidecar filename derived from the first). `params`
  likewise records the default `bin_breaks` explicitly for the same
  reason as `top_percentile` above.

Verified: `R/write_output_metadata.R` and all 4 edited driver scripts
parse cleanly; manually ran `write_output_metadata()` against dummy
data to confirm the skip-if-exists behavior and YAML shape, and against
the real `rr` summer paths (resolved via `pathtools`, written to a temp
file rather than the real — currently raster-less — `veg_heights/`
directory) to preview the exact sidecar `05_veg_heights.R` will produce
once Part E's re-run happens. `lintr::lint()` clean on all 5 touched
files (one hanging-indent hit in `lidar/05_veg_heights.R` fixed).

### Implemented Part C: migrated every ad hoc path onto pathtools

Fixed a typo in `lidar/readme.md` ("vegitation" -> "vegetation",
introduced in an unrelated stray edit) while here.

Per `dev/workplan.md`'s Part C table. Added 11 new leaves to
`lidar/data/paths.yml` (`reprojected_las`, `ground_raster_ecp_cache`,
`corrected_ground_raster_ecp_cache`, `canopy_top_raster_ecp_cache`,
`ground_comparison_report_html`, `ground_source_comparison_csv`,
`ground_comparison_ecp_cache`, `floor_bias_plot`,
`veg_height_validation_csv`, `dtm_eval_report_html`,
`dtm_eval_summary_csv`) plus three new parameters (`orig_stem`,
`source_name`, `season: [spring, summer]`).

Updated every call site to resolve these via `get_path()` instead of
`file.path()`/`paste0()`: `lidar/02.R` (reprojected-cloud path, and the
per-CSF-grid ECP-cache loop — now passes `output_csv` explicitly
instead of relying on `sample_dtm()`'s default `.tif`->`_ecp.csv`
derivation), `R/report_dtms.R` and `R/report_ground_sources.R`
(`output_file` defaults), `rmd/dtm_evaluation_report.Rmd` and
`rmd/ground_source_comparison.Rmd` (summary CSVs, per-source ECP
caches), `lidar/07_floor_corrected_ground.R` (floor-bias PNGs, the
`lidar_spring`/`lidar_summer` ECP cache reads — also dropped its now-
unused `output_dir` variable), `lidar/08_veg_height_validation.R`
(`corrected_ground_raster`/`canopy_top_raster` ECP caches,
`veg_height_validation.csv`).

Deliberately left `rmd/dtm_evaluation_report.Rmd`'s generic per-DTM
loop relying on `sample_dtm()`'s default derivation (see
`dev/workplan.md` Part C note) — it iterates over whatever `.tif`s
exist in a directory without individual CSF params in hand, and the
default derivation already produces the identical filename.

Verified with a side-by-side script: every migrated leaf reproduces
the *exact* path the old ad hoc code computed (11/11 `identical()`
checks passed) — confirms this is a pure refactor, no behavior change.
`lintr` on all 5 changed `.R` files (fixed two hanging-indent lints
along the way): no lints. Checked for leftover stale cache files
(`_ecp.csv` sidecars under `ground_rasters_epsg6491/`, and any
non-archived `rr_*` report directories) before starting Part D —
found none; everything relevant was already cleared or archived in
the 2026-09-12 disposition pass. Working-tree changes only — not
committed.

### Fixed sites_data_root (uas -> uas_veg rename) and cleared nor's legacy scratch data

User fixed `lidar/data/paths.yml`'s `sites_data_root` root directly:
`X:/projects/uas/sites` -> `X:/projects/uas_veg/sites` (one line,
fixes every path built from it) — the `X:/projects/uas` directory had
been renamed to `X:/projects/uas_veg`, which is why `nor`'s
`raw_lidar` override didn't resolve when checked 2026-09-12 (see that
entry below). Verified afterward: `raw_lidar` now resolves to an
existing file for `nor`/`2024_10_06`, `nor`/`2024_05_24`,
`wel`/`2024_06_01`, `peg`/`2024_04_19`, and `peg`/`2024_09_23` — every
override that used `{@sites_data_root}`.

User also manually deleted `nor`'s entire legacy scratch tree
(`E:/uas_scratch/lidar/nor`, ~7.4 GB — confirmed 2026-09-12 to be
uniformly in the wrong CRS, EPSG:32619 instead of the project's
EPSG:6491 standard) after Claude Code's auto-mode classifier blocked
a `rm -rf` on the whole site directory as "Irreversible Local
Destruction." Confirmed afterward: `nor/` is now an empty leftover
directory (0 bytes), safe to leave or remove.

## 2026-09-12 — branch lidar

### Implemented Part B's zzz-drop rename (paths.yml + rr's directories)

Applied the already-decided `dev/workplan.md` Part B naming change:
dropped the `zzz` prefix from the three affected `lidar/data/paths.yml`
templates —

- `cleaned_tiles`: `zzzcleaned_epsg{target_epsg}` → `cleaned_epsg{target_epsg}`
- `ground_raster_dir`: `zzzraster_epsg{target_epsg}` → `ground_rasters_epsg{target_epsg}`
- `veg_heights_dir`: `zzzheights` → `veg_heights`

(`target_epsg` itself stays, per Part B's decision.) This is a global
scheme change — before touching it, checked whether any *other* site
had real data under the old names that would go unreachable: `nor`
has 30 cleaned tiles + 4 CSF DTMs under `2024_10_06/zzzcleaned`,
`zzzraster` (no `_epsg` suffix at all) and a separate
`2024_10_06__cs400/` experiment directory, but all of that was
*already* unreachable under the pre-rename scheme too (it predates
the `target_epsg`-suffix convention entirely) — so this rename didn't
newly orphan anything. `oth`/`wel`/`peg`/`bar` have no scratch
directories yet. `nor`'s legacy clutter is separately noted in
`dev/workplan.md` Part A as out of scope for now.

Renamed `rr`'s on-disk directories to match, both dates:
`zzzcleaned_epsg6491` → `cleaned_epsg6491` (real content — the kept
cleaned tiles, 20 `.las` files per date) and `zzzraster_epsg6491` →
`ground_rasters_epsg6491` (empty, after yesterday's cleanup);
`2022_08_10/zzzheights` → `2022_08_10/veg_heights` (also empty).
Verified with `pathtools::get_path()` directly afterward:
`cleaned_tiles` for `rr`/`2022_08_10` resolves to the renamed
directory and still finds all 20 tiles — the upcoming clean re-run
will correctly skip `clean_and_tile()` rather than regenerate from
the raw cloud.

### Cleaned up rr's scratch tree (Part A of the path-rework plan)

Per `dev/workplan.md`'s "scratch-tree cleanup, path-scheme rework,
output metadata" plan (drafted 2026-09-11, disposition decided
2026-09-12). Deleted, in order:

1. All 8 CSF-tuning-grid DTMs + their `_ecp.csv` caches, both dates
   (`zzzraster_epsg6491/csf_th*.tif`/`*_ecp.csv`) — ~86 MB. Only 2 of
   the 8 fed anything downstream; cheap to regenerate from the kept
   cleaned tiles.
2. The 4 outputs the upcoming clean re-run will regenerate anyway
   (`massgis_plus_floor_summer.tif`, `canopy_top_summer.tif`,
   `veg_dist_0.5m.tif`, `return_counts_0.5m.tif`) — ~53 MB. Deleted
   outright rather than relying on `overwrite = TRUE`, for a genuinely
   clean slate.
3. Legacy pre-EPSG-6491-migration dead weight: non-`_epsg`-suffixed
   `zzzcleaned/`/`zzzraster/` dirs (both dates), `_epsg26919_navd88.las`
   reprojected copies (both dates), and an orphaned
   `reproject_las_lastools.R` intermediate
   (`*_lastools_xy_49806f281607.las`) — **~27 GB**, the bulk of the
   total. All fully superseded by the `_epsg6491` tree.
4. Legacy `_epsg26919` report directories under `../lidar_reports/`
   (`rr_2022_05_14_epsg26919/`, `rr_2022_08_10_epsg26919/`,
   `rr_ground_comparison_epsg26919/`) — ~8.6 MB.

`rr`'s `E:/uas_scratch/lidar/rr` tree: **47 GB → 21 GB**. The kept
`zzzcleaned_epsg6491/` tiles (both dates) were untouched throughout.

Also **archived** (moved, not deleted) the current reports —
`../lidar_reports/rr_2022_05_14/`, `rr_2022_08_10/`,
`rr_ground_comparison/` — into a new `../lidar_reports/archive/`
subdirectory (same names), so they survive the upcoming clean re-run
for a side-by-side comparison. Once the re-run produces fresh reports
at the original paths, the user is to be prompted to compare against
`archive/` and, if it looks good, delete the archived copies (tracked
in `dev/workplan.md` Part E).

All actions were plain `rm`/`mv` against `E:/uas_scratch/lidar` and
`../lidar_reports` (outside the repo) — nothing under version control
changed.

### Ran lidar/05_veg_heights.R for rr to test the return-count raster

Real end-to-end test (not the synthetic dry run from the earlier
implementation entry below) of the return-count-raster change,
against `rr`'s existing cleaned tiles (104.82M points, 20 files) and
corrected ground raster — both already present, so Step 1
(`clean_and_tile()`) skipped and the run went straight to
`rasterize_veg_heights()`. 20 catalog chunks, ~3.3 minutes wall time
(16:46:40–16:50:00), exit code 0.

Output checked with `terra`: `veg_dist_0.5m.tif` — 31 bands, names
`hn05_005 ... h300_Inf` as expected; `return_counts_0.5m.tif` —
single `n_returns` band, `datatype = "INT4S"`, same grid as the
fraction raster, values 1-8374 returns/cell, no negatives/NAs where
populated. Spot-checked one cell: fractions summed to 1 exactly at
`n_returns = 2`, i.e. both of that cell's returns landed inside the
bin range (expected — nothing below the -5 cm floor or NA-DTM-derived
noise there).

Only warnings were the pre-existing, benign `pathtools`
`when_value_unchecked` ones (unconstrained `date` parameter, same ~20
seen since the pathtools migration) and three `normalize_height()`
"points do not belong in the raster" nearest-neighbor warnings —
unrelated to this change, inherent to DTM normalization.

This overwrote the existing scratch `veg_dist_0.5m.tif` (regenerated
with the new bin scheme + naming) and created `return_counts_0.5m.tif`
for the first time. Scratch-tree output only, nothing under version
control changed by this run.

### Added a per-cell return-count raster to rasterize_veg_heights()

Per the plan in `dev/workplan.md`. `rasterize_veg_heights()` now
writes a second, single-band GeoTIFF (`count_output`, a new required
parameter) recording `n_returns`: how many returns landed in each
cell — the same `length(Z)` value the height-bin fractions are
already divided by. Deliberately a separate file, not an extra band
on the 31-band fraction raster.

**`R/rasterize_veg_heights.R`.** The `pixel_metrics()` formula (built
via `bquote()`) now evaluates
`c(bin_fractions(Z, ...), list(n_returns = length(Z)))` instead of
just `bin_fractions(...)` — added at this call site rather than
inside `bin_fractions()` itself, keeping that function focused on
fractions only. After `catalog_map()` assembles the merged `result`
raster (31 fraction bands + `n_returns`), it's split by band name via
`terra::subset()`: the fraction bands go to `output` as before, and
the `n_returns` band goes to `count_output`, written with
`datatype = "INT4S"` (counts are always non-negative whole numbers,
so an explicit integer type is smaller and unambiguous vs. the
default float). Function now returns `c(output, count_output)`
invisibly instead of just `output`. Updated roxygen docs/`@examples`
to match.

**`lidar/data/paths.yml`.** Added `veg_return_count_raster` template
(`{@veg_heights_dir}/return_counts_{raster_res}m.tif`), alongside the
existing `veg_heights_raster`.

**`lidar/05_veg_heights.R`.** Resolves `veg_return_count_raster` and
passes it as `count_output`; updated the header-comment outputs list
(also fixed a stale "30-band" reference left over from the earlier
height-bin-adjustment task — should have said 31-band since that
change).

**`lidar/ARCHITECTURE.md`.** Updated the vegetation-height-distribution
section (30-band → 31-band, added the count-raster output) and the
Mermaid data-flow diagram (`W` node for the new count raster, added to
the `data` node-class list).

Verified the formula deparse/reparse round-trip, per-pixel metric
evaluation, band splitting by name, and the `INT4S` write against a
synthetic multi-layer `terra::rast()` standing in for the merged
catalog result (matches `bin_names` + `n_returns` naming). `lintr` on
all three changed R files: no lints. Working-tree changes only — not
committed, per instructions not to commit unless asked.

### Adjusted height-strata bins (floor + open-ended top bin)

Changed the default height bins used by `rasterize_veg_heights()` /
`bin_fractions()` to classify the fraction of returns by height
strata, per the plan in `dev/workplan.md` (site-rollout work is
sidelined in `dev/rollout_workplan.md` while this and one other
cleanup task are done first).

**`R/rasterize_veg_heights.R`.** Default `bin_breaks` changed from
`c(seq(0, 1, by = 0.05), seq(1.2, 3.0, by = 0.20))` (30 bins, 0–3 m)
to `c(-0.05, seq(0.05, 1, by = 0.05), seq(1.2, 3.0, by = 0.20), Inf)`
(31 bins, -5 cm–3 m plus an open-ended top bin). The lowered floor
(-5 cm) catches near-zero returns that are slightly negative (ground
jitter/noise close to zero) while still excluding larger negative
values as errors; the new top bin (`3.0` to `Inf`) counts returns
above the old ceiling instead of silently dropping them from every
band's numerator. Band-name generation (`sprintf("h%03d_%03d", ...)`)
couldn't handle a negative edge or `Inf` directly — `sprintf("%03d",
Inf)` errors, and a literal `-` prefix would make the bin name an
invalid, unquoted R name — so replaced it with a per-edge
`format_edge()` helper (`vapply`'d over `low_cm`/`high_cm`) that emits
`n05` for a -5 cm edge and `Inf` for the open-ended edge. Removed an
unused `ceiling_ht <- bin_breaks[n_bins + 1L]` line found dead in the
same block (only `bin_fractions()`'s own copy is actually used).
Updated the function's roxygen docs (`@param bin_breaks`, `@details`)
to match.

**`R/bin_fractions.R`.** Generalized the floor filter from the
hardcoded `z >= 0` to `z >= bin_breaks[1]`, so it respects whatever
floor the caller's `bin_breaks` sets rather than assuming zero.

**Naming convention** (decided with the user, 2026-09-11): edges use
`n` for a negative sign (e.g. `hn05_005`) rather than a literal `-`,
since a `-` would make the resulting list/column name invalid without
backtick-quoting; `n05` is also the same 3-character width as `005`,
so bin names stay visually aligned. Confirmed the first-3/last-3
resolved names: `hn05_005`, `h005_010`, `h010_015`, ...,
`h260_280`, `h280_300`, `h300_Inf`.

Verified interactively (`.bincode()` behavior with `-Inf`/`Inf`-ish
breaks, `format_edge()` outputs, `make.names()` on the full
`bin_names` vector, and `bin_fractions()` against a small sample `z`
vector spanning below-floor/first-bin/last-bin/above-ceiling values)
before linting. `lintr::lint()` on both changed files: no lints.
Working-tree changes only — not committed, per instructions not to
commit unless asked.

### Implemented dev/path_lookup_plan.md (v2, pathtools-based)

Implemented the revised plan (see the "Revised path_lookup_plan.md"
entry below, same day) end to end. Working-tree changes only — not
committed, per instructions not to commit unless asked.

**Config file.** Created `lidar/data/paths.yml`, a `pathtools` path
scheme, replacing `lidar/data/paths.csv` (git rm'd) and
`R/update_path.R` (deleted — zero remaining callers). Beyond the plan's
sketch, added a composition chain (`site_date_root` ->
`{cleaned_tiles, reprojected_dir, ground_raster_dir, veg_heights_dir}`
-> leaves, mirroring `pathtools`'s own `out_root`/`out_dir`/
`scenario_dir` example) and two entries the plan's inventory hadn't
enumerated: `corrected_ground_raster` (`massgis_plus_floor_summer.tif`)
and `canopy_top_raster` (`canopy_top_summer.tif`), both produced by
`lidar/07_floor_corrected_ground.R` and consumed by `05_veg_heights.R`
/ `08_veg_height_validation.R`. Declared `parameters.site: [rr, oth,
wel, nor, peg, bar]` (enumerable now, silences those particular
warnings); `date`/`tile`/`source`/CSF params stay unconstrained per the
plan's open question 2. Dates are now encoded underscored
(`"2022_08_10"`) throughout, including in `raw_lidar`'s `when:`
clauses — this drops the old ISO-hyphenated-to-underscored conversion
step that used to live in `lidar/02.R` and `05_veg_heights.R`, since
every other template already used the underscored form. Validated the
scheme directly against the installed `pathtools` package
(`path_scheme()`, `get_path()`, `explain_path()`, `ensure_parent()`)
before touching any call site; it builds with ~20 benign
`when_value_unchecked` warnings (unconstrained parameters used in
`when:` clauses can't be checked for a raw-vs-formatted mismatch) —
expected, matches the plan's deferral of full parameter enumeration.

**Call-site migration.** Updated every call site the plan's research
docs inventoried: `lidar/02.R`, `03_evaluate_dtm.R`,
`05_veg_heights.R`, `06_compare_ground_sources.R`,
`07_floor_corrected_ground.R`, `08_veg_height_validation.R`;
`R/report_dtms.R` (renamed its `base_output` parameter to `dtm_dir` to
match what it actually is — the `zzzraster_epsg<N>/` directory,
already fully resolved rather than reconstructed inside the Rmd) and
`R/report_ground_sources.R`; `R/reproject_las.R`'s `vgrid` default. Also
found and fixed two roxygen-example-only hardcoded paths not in the
original inventory: `R/estimate_floor_bias.R` and
`R/rasterize_canopy_top.R`. All of `R/las_needs_reprojection.R`,
`R/load_ecp.R`, `R/rasterize_ground.R`, `R/rasterize_veg_heights.R`,
`R/sample_dtm.R`, `R/reproject_las_pdal.R`, `R/reproject_las_lastools.R`
had their `@examples` updated to demonstrate `pathtools::get_path()`
instead of literal strings. Each driver script now does
`library(pathtools); set_path_scheme("lidar/data/paths.yml")` right
after its existing `R/`-sourcing line.

**Rmd templates.** `rmd/dtm_evaluation_report.Rmd` and
`rmd/ground_source_comparison.Rmd`: `ecp_path`/`dtm_dir` (renamed from
`base_output`)/`eval_dir`/`output_dir` params now default to `NULL` in
the YAML header and resolve via `get_path()` with a `%||%` fallback in
the setup chunk (base R's null-coalescing operator, available since R
4.4.0 — this repo runs 4.5.2, and nothing else uses it yet, so no style
inconsistency introduced). `ground_source_comparison.Rmd`'s
standalone-knit fallback `sources` list (the `oth` site) now calls
`get_path("photo_dem", ...)` / `get_path("massgis_tile", ...)` instead
of duplicating literal paths.

**Reports move.** Per the user's explicit choice (this session's
pipeline wasn't re-run — needs `E:` scratch data), copied
`lidar/output/`'s 72 files (54 previously tracked + 18 untracked, some
under stale `_epsg26919`-suffixed directories from before the EPSG:6491
migration) as-is, preserving names, to a new sibling
`../lidar_reports/` directory. Then `git rm -r --cached lidar/output/`
and deleted the now-empty tree from the repo. Nothing was lost; the
stale `_epsg26919` content moved over unchanged rather than being
cleaned up (out of scope for this migration).

**Documentation.** `CLAUDE.md` (project) and `lidar/ARCHITECTURE.md`
rewritten to describe `paths.yml`/`get_path()` instead of
`paths.csv`/`update_path()`; both now note `pathtools`
(<https://github.com/ethanplunkett/pathtools>) as the repo's first
non-CRAN dependency (`remotes::install_github("ethanplunkett/pathtools")`).
`lidar/readme.md`'s ECP filename discrepancy (flagged as open question
1 in the v1 plan) is resolved: every live code path agreed on
`..._One_Sheet.xlsx`, so `readme.md`'s `..._Meta_Datapoints.xlsx` was
corrected to match.

**Cleanup.** Deleted the dead `if (FALSE) {...}` scratch block at the
top of `R/clean_and_tile.R` (per the plan) and, since that file was now
touched, fixed its pre-existing lint issues (trailing whitespace,
indentation, an explicit `return()`, a couple of >80-char lines) —
these predated this session, not introduced by it.

**Verification.** All 19 changed `.R` files are lint-clean
(`lintr::lint()` against the project's `.lintr`) and parse
(`parse()`); both changed `.Rmd` files parse after `knitr::purl()`.
`grep` for `E:/uas_scratch`, `X:/legacy`, `X:/projects/uas/sites`,
`X:/scratch/bcompton`, `lidar/output`, `update_path(` across `lidar/`,
`R/`, `rmd/` returns nothing outside `paths.yml` and a small number of
descriptive (non-executable) header-comment mentions of the `E:`
scratch-tree layout, which also existed pre-migration.

**Not done in this session:** no pipeline stage was actually re-run
(would need `E:` scratch data + `lidR`, `pdal`, etc.); reports will
regenerate fresh under `../lidar_reports/` the next time each driver
script runs. Nothing was committed.

### Revised path_lookup_plan.md to build on the `pathtools` package

Revised `dev/path_lookup_plan.md` to v2, replacing the bespoke
`lookup_paths()` function and custom `roots:`/`templates:`/`registry:`
YAML schema (proposed in v1, 2026-09-02) with the `pathtools` R
package (<https://github.com/ethanplunkett/pathtools>), a side project
now installed locally (version 0.1.0, commit `aa740f4`) that solves
exactly this class of problem: parametric path management from YAML,
with named roots, `{@ref}`-style composition, per-parameter-combination
`overrides:`, and `audit_paths()`/`ensure_parent()` helpers. No code
changes yet — this was a planning-only session; implementation is
still pending in a future session against the revised plan.

Key design decisions locked in with the user before rewriting:
- Config file stays at `lidar/data/paths.yml` (replacing `paths.csv` in
  place), using `pathtools`'s native `paths:`/`parameters:` schema
  rather than a custom one.
- No machine-local overlay file added now — but every root
  (`scratch_root`, `legacy_data_root`, `sites_data_root`,
  `massgis_root`, `reports_root`) is its own top-level entry
  specifically so that adding `lidar/data/paths-local.yml` later (if
  `X:`/`E:` ever differ across machines) is a two-line change, not a
  redesign.
- Superseded `paths.csv` rows (the old `preferred = 0` rows, e.g. an
  earlier `ppk_cloud_1.las` alongside the current
  `ppk_07Nov2022_cloud_1.las` for the same site/date) are kept as YAML
  comments immediately under the entry that replaced them, rather than
  dropped outright or made into resolvable entries.
- `R/update_path.R` (the `[name]`-placeholder substitutor, one real
  call site at `lidar/02.R:235`) is slated for deletion once the
  migration leaves it with zero callers — `pathtools`'s glue-based
  `{name}`/`{@ref}` templating fully supersedes it.
- The `lidar/readme.md` vs. code ECP-filename discrepancy flagged in
  the v1 research notes is resolved: every live, executed code path
  agrees on `..._One_Sheet.xlsx`, so that's what goes into the new
  config; `readme.md`'s `..._Meta_Datapoints.xlsx` was the stale one.

Also newly documented: `pathtools` is the first non-CRAN dependency
this repo has taken on (installed via
`remotes::install_github("ethanplunkett/pathtools")`); the revised plan
flags this needs a mention in the repo's setup docs once implemented.

The reports-move goal (`lidar/output/` → `../lidar_reports/`, outside
git) carries over from v1 unchanged — it's orthogonal to the
`pathtools` adoption.


---

## 2026-09-02 — branch lidar

### Built three global Claude Code skills for recurring workflow patterns

Discussed which recurring process patterns in this repo (and other R
projects like BirdFlowR) were worth turning into installed skills.
Landed on three that recur consistently enough to automate globally,
at `~/.claude/skills/` (available in every project, not just this
one):

- `lint-changed` — computes the changed-file set (unstaged + staged +
  committed-but-not-yet-merged) and lints only those, dispatching to
  whatever linter a project already has configured (`lintr` for `.R`
  via that project's own `.lintr`; `eslint`/`ruff`/`flake8` if
  configured elsewhere), then fixes hits. Directly codifies the
  "lint before commit" rule in this project's `CLAUDE.md`.
- `new-r-function` — scaffolds `R/<name>.R` with a roxygen doc
  skeleton for the one-function-per-file convention. Detects indent
  width from the target project's `.lintr` (`indentation_linter`) or
  `.Rproj` (`NumSpacesForTab`) rather than hardcoding a width — this
  repo's own config sets 3 spaces, which won't match every project.
  Pipe operator is always `|>` (never `%>%`) by explicit request, not
  auto-detected.
- `worklog-entry` — automates the mechanics of this very convention:
  matching today's date/branch against the top heading, inserting
  new sub-headings above existing ones for the same day, and
  flagging (without acting on its own) when `dev/worklog-archive.md`
  rotation is due.

No global skills existed before this (`~/.claude/skills/` was empty).
Format modeled on an installed plugin skill
(`discord/skills/access/SKILL.md`) for the YAML-frontmatter +
Markdown-body structure. Smoke-tested the underlying logic manually
(git diff computation, `.lintr`/`.Rproj` indent detection, heading-
match against this file) rather than invoking the skills themselves,
since newly created global skills aren't picked up by the Skill tool
mid-session — they'll be available starting next session. Also added
a reference memory (`global_skills.md`) pointing at these so future
sessions in this project know they exist.

## 2026-08-28 — branch lidar

### Wrote up a plan for the scan-angle-correlation boresight test

Follow-up to the lever-arm-clearing finding below. Drafted a plan
(via plan mode) for testing whether the UAS vertical bias correlates
with lidar scan angle — the check that would confirm or weaken the
boresight-calibration hypothesis (see 2026-08-27 entries below).
Saved as `dev/scan_angle_bias.md` rather than the usual
`dev/work_plan.md` at the user's request, since it's a self-contained
sub-plan for one open item rather than the whole pipeline's active
plan; pointed to from `lidar/readme.md`. **Not yet implemented or
approved** — no `R/`/`lidar/` code has been written for this yet.

## 2026-08-27 — branch lidar

### Lever arm cleared: refined value replicates to <1 cm across 6 independent 2022 flights

Follow-up to the finding below. User asked a clarifying question: since
it's the same physical unit on the same UAS, shouldn't offsets be
consistent flight to flight anyway — isn't the real question whether
they're *consistently wrong*, not just consistent? Right, and it split
the two offset types apart usefully:

- The **boresight** (linear/angular) is a static config value copied
  verbatim into every mission's `ppk.pcmp` — it's never re-derived, so
  finding it identical across flights confirms nothing about
  correctness, only that nothing's been tampered with per-flight.
- The **GNSS-INS lever arm**, by contrast, *is* independently re-solved
  per flight by Inertial Explorer's misclosure minimization (see
  above). That gives a real cross-check: if the true physical antenna
  offset is fixed, independent per-flight solves should agree.

Pulled the final refined lever arm from the latest PPK Report in each
of the 6 processed 2022 flights (RR May/Aug, WEL May/Aug, OTH May/Aug):
Z-component values were 387.5, 385.7, 393.9, 388.9, 392.2, 385.2 mm —
mean 388.9 mm, std ~3.2 mm, full range only 8.7 mm across all six,
each converging from the same generic ~335 mm starting guess to
sub-mm final misclosure (0.6-1.0 mm) independently. X/Y components
also cluster, somewhat less tightly (X: 96-117 mm, Y: 47-77 mm).

**Conclusion: the GNSS-INS lever arm is cleared as a source of the
+10-16 cm vertical bias.** Six independent flights across three sites
and two seasons agree to well under 1 cm — an error here would have
to be a real ~38.9 cm mismeasurement that's *itself* wrong at the
sub-cm level, which the observed consistency makes implausible.
Narrows the live candidates to: the boresight calibration (structurally
can't get this kind of cross-check — copied forward, never
re-derived) and the base-station coordinates (same issue — used as
inputs, not re-derived). Both still need either an independent
verification method (scan-angle/range correlation for boresight; an
external coordinate check for the base stations) rather than a
flight-to-flight consistency check, since consistency alone can't
distinguish "right" from "wrong but constant" for either one.

### Traced the UAS vertical bias into the raw PPK/INS processing artifacts; found a likely common factor

User asked what data we'd need to keep diagnosing the +10-16 cm UAS
vertical bias (`lidar/readme.md`, "Systematic vertical bias..."), then
pointed to a specific read-only source folder to dig into it:
`X:\legacy\gdrive\saltmarsh_UAS\UAS Data Collection\Red River\2022\
LiDAR\10Aug2022_Low\RESEPI-5FFC59-2022-08-10-20-26-50`. Treated that
folder (and siblings for other sites/dates, read-only) as the raw
flight archive and inspected the actual PPK/INS project files rather
than relying on the generic tutorial notes doc.

**Lever arm — ruled out for this flight.** The generic tutorial value
`(0.052, 0.063, 0.3355 m)` is *not* what got applied. Inertial
Explorer's `PPK Report *.html` shows it auto-refining the GNSS-antenna
lever arm via IMU/GNSS misclosure minimization, converging from that
generic starting value (18.1 mm misclosure) to a final
`(0.0992, 0.0473, 0.3875 m)` (0.7 mm misclosure) — stored in
`ins/*-gnss.proj`'s `GPS_INS_OFFSETS`. This is a per-flight automatic
refinement, not a fixed/guessed number, so a bad lever-arm entry is not
the explanation, at least for flights where this refinement converges
this cleanly.

**Geoid — confirmed RESEPI's own step is a no-op here.** The
`ppk.pcmp`/`ppk.pcpp` project files (the "Cloud Generator" step that
consumes `SBET.OUT`+`lidar.scan` to build the `.las`) have no
geoid/vdatum settings at all — output stays pure WGS 84 ellipsoidal
height, matching `CRS.md`. Geoid conversion happens in a separate,
later step (`reproject_las()`), already shown negligible (<1 cm,
GEOID12B vs. 18) in the 2026-08-27 CRS.md work above.

**Base station coordinates — probably not a single bad station.**
Checked which CORS station each 2022 site used, via the RINEX
`MARKER NAME`/`APPROX POSITION XYZ` header fields in each mission's
`data/*.22o` file: Red River uses **MACM**, Wellfleet uses **MATU**,
Old Town Hill uses **MASA** — three different stations, each with an
identical, repeated coordinate across separate flight sessions at the
same site (not per-session autonomous-fix noise). Confirmed Inertial
Explorer's `MB_MASTER_POS` in `gnss.proj` for the RR/Aug flight
matches the RINEX header's `APPROX POSITION XYZ` (converted to
lat/lon/h) to sub-mm — i.e., it's using the station's own header
coordinate directly, not an independent per-flight PPP solve.
Cross-checked against the already-computed bias numbers in
`lidar/output/{rr,oth,wel}_ground_comparison/ground_source_comparison.csv`:
the positive bias shows up at comparable magnitude (~0.05-0.24 m) at
all three sites despite three unrelated base stations — a single
mis-surveyed CORS coordinate would need to coincidentally match in
sign and rough magnitude across three independent stations, which is
unlikely. Still unverified independently (no NGS/MACORS datasheet
lookup or independent PPP re-solve done — `WebSearch` isn't available
in this session/model and guessing at NGS/CORS URLs didn't pan out),
so not fully ruled out, just downgraded.

**Most likely common factor found: a single physical sensor unit's
fixed boresight calibration, reused unchanged across all 2022
flights.** Every 2022 RESEPI mission at all three sites (RR, WEL, OTH,
spring and summer) was flown with the same physical unit, serial
`5FFC59` (folder names all `RESEPI-5FFC59-...`), and every mission's
`log.txt` records the *identical* boresight offsets: linear
`(0, 0.060, 0) m`, angular `(yaw 0.02°, pitch -0.06°, roll -0.58°)` —
a static per-unit calibration carried unchanged into every flight's
`ppk.pcmp`, not something re-derived per mission (unlike the GNSS
lever arm above, which *is* refined per flight). This is the one
parameter set common to every biased 2022 dataset regardless of
site/base-station, so it's currently the leading candidate — though
not yet confirmed mechanistically: a roll misalignment of this size
would nominally be expected to produce a scan-angle/range-dependent Z
error rather than a uniform constant offset, so the sign/magnitude
math hasn't been worked through, and it's only "the one thing that's
the same everywhere," not something independently verified against a
calibration spec. Couldn't compare against the 2024 unit (`A84717`,
used at South River/Peggotty/2024 Wellfleet) — those source folders
under `X:\legacy\gdrive\...` haven't been through the Cloud Generator
step yet (no `ins/`, `clouds/`, or `log.txt`), so no calibration
values are available there yet for a same-vs-different-unit
comparison.

**Open next steps, not yet acted on:**
- Get an independent/authoritative height for at least one CORS base
  station (MACM, MATU, or MASA) — NGS/MACORS datasheet if the user has
  access, or an independent PPP re-solve of the RINEX (would need the
  user's sign-off before uploading any RINEX to an external PPP
  service like OPUS/CSRS-PPP).
- Check whether the observed bias correlates with scan angle / range
  from nadir in the raw point cloud (would implicate the boresight
  roll/pitch) vs. staying flat regardless of geometry (would point
  elsewhere) — doable with data already on hand, no new external
  inputs needed.
- Get a factory/field calibration record for unit `5FFC59`'s boresight
  to compare against the `(0, 0.06, 0)`/`(0.02, -0.06, -0.58°)` values
  baked into every 2022 flight.
- Revisit the 2024-unit comparison once those flights are actually
  processed through Cloud Generator.

### Found the NAD83(2011) frame shift isn't actually being applied anywhere yet

Follow-up to the frame-shift hypothesis check below. User asked to add
the ITRF2014→NAD83(2011) vertical-shift number to `CRS.md`'s
frame-shift section. While pinning down the exact number, checked
whether the horizontal shift `CRS.md` already claimed ("EPSG:6348 /
EPSG:6491: PROJ picks a realization-specific transformation pipeline
and actually applies that ~0.5-1 m shift") is actually true for the
project's real data, since the vertical number needed the same source
CRS to be meaningful.

It isn't. `projinfo -s EPSG:32619 -t EPSG:6348 -o PROJ` (EPSG:32619 is
what the RESEPI LAS headers actually declare) returns just the inverse
UTM projection followed by the new one with the ellipsoid swapped
WGS84→GRS80 — no Helmert step, and PROJ marks the operation's own
accuracy as "2 m" (its ballpark-transformation signal). This is
identical, mechanistically, to the already-documented EPSG:26919
no-op case — PROJ treats generic "WGS 84" (the datum ensemble
EPSG:32619/4979 carry) as coincident with NAD83(2011) regardless of
which NAD83(2011) target EPSG is requested. Confirmed with an actual
coordinate: EPSG:32619→EPSG:6491 and EPSG:32619→(EPSG:6491's
proj4string, i.e. what `reproject_las_pdal()` builds as `out_srs`)
land on identical projected X/Y to the last digit.

The real shift only appears when the *source* is tagged with a
specific realization (`projinfo -s EPSG:7912 -t EPSG:6319`, ITRF2014→
NAD83(2011), returns the genuine published 14-parameter time-dependent
Helmert transform). So `reproject_las_pdal()`'s docstring claim of
eliminating the frame-realization offset is not currently true for
any LAS file tagged EPSG:32619 — which is all of them. Every lidar
output reprojected so far to EPSG:6348/6491 has the same
frame-uncorrected coordinates as if it had been left at legacy
EPSG:26919.

Updated `CRS.md`'s "frame-shift issue" section to correct this
(previously-wrong) claim, add the vertical-shift numbers (≈+1.23 m at
the 2022 survey epoch, ≈+1.24 m at NAD83(2011)'s 2010.0 reference
epoch — dominated by the static Helmert, not epoch drift), and flag
the gap as a new open question and a caveat on the practical
checklist. Not fixed in code yet — needs the source CRS re-derived as
a specific realization before reprojection, not just picking a target
EPSG. Left as a flagged, unresolved item rather than starting the fix
without sign-off.

### Checked and ruled out a frame-shift hypothesis for the UAS vertical bias

User asked whether the +10–16 cm UAS elevation bias (see
`lidar/readme.md`, "Systematic vertical bias in UAS-derived elevation
data") could come from shifting latitude/longitude from WGS 84 to
NAD 83 without also shifting the ellipsoidal height, then applying
NAVD 88 geoid subtraction to that unshifted height.

Tested numerically rather than just reasoning about it. Found
`Rscript`, Python, and an OSGeo4W PROJ install (`cs2cs`, `projinfo`,
`cct`, PROJ 9.8.1) already on the machine; installed `pyproj` (pip)
for a reliable epoch-aware transform after a hand-assembled PROJ
pipeline via `cct` gave an implausible ~8 m result (later traced to a
transcription slip, not a real effect — `pyproj`'s
`Transformer.from_crs("EPSG:7912", "EPSG:6319")` gave clean, plausible
numbers that cross-checked against `CRS.md`'s existing ~0.5–1 m
horizontal estimate).

Result: the vertical component of the ITRF2014 → NAD83(2011) frame
shift at Red River is ≈ +1.23 m (survey epoch 2022.6, and ≈ +1.24 m
at NAD83(2011)'s 2010.0 reference epoch — so it's the static
translation/rotation, not epoch drift, that dominates). That's ~10x
the observed bias and the wrong sign (would read ~1.2 m too low, not
~10 cm too high), so this mechanism is ruled out as the explanation.
Also reconfirmed, via `projinfo`, that PROJ treats generic "WGS 84"
(EPSG:4979) → NAD83(2011) as `+proj=noop` — zero shift at all, not
just "near-identity" as `CRS.md` currently phrases it.

Wrote up the ruled-out hypothesis (with numbers) as item 4 under
`lidar/readme.md`'s "Likely causes" list, alongside the existing
lever-arm-error and outdated-geoid-model hypotheses.

## 2026-08-24 — branch lidar

### Documentation reorganization: new `lidar/ARCHITECTURE.md`, trimmed `dev/work_plan.md`

`dev/work_plan.md` had grown to 788 lines mixing the active plan with
full phase-by-phase history and design rationale that already
duplicated `worklog.md`/`worklog-archive.md`. Split the durable
"how the pipeline works" content into a new `lidar/ARCHITECTURE.md`
(conceptual workflow + implementation, one subsection per pipeline
stage naming the driver script and `R/` functions involved, plus a
mermaid data-flow diagram from raw LAS through to the final 30-band
veg-height-distribution raster), scoped to the lidar pipeline only
per user direction — the hydrology and logger-recalibration
pipelines are out of scope for this doc.

Rewrote `dev/work_plan.md` down to just the still-open items: the
Phase 1.6 vertical-bias diagnostics (CORS station height, lever-arm
check — both untouched), the Phase 1.7 canopy-top ~15 cm
underestimate investigation, Phase 2's two open decision points
(fraction denominator, output resolution), and the Phase 3 site
rollout table. Confirmed every completed phase's narrative already
had worklog coverage before cutting it, so nothing was lost. Also
resolved four stale unchecked Phase 1.6a checkboxes (re-run Steps
0–2 / Phase 1 / ground comparison under the corrected CRS, wire the
result into vegetation heights) — Phase 1.7 and Phase 2 already did
this work; the checkboxes just hadn't been ticked.

Other small follow-ons: `lidar/readme.md`'s stale 4-step "Approach"
section (didn't reflect the current 8-driver pipeline) now points to
`ARCHITECTURE.md` instead; root `README.md` and `CLAUDE.md` each got
a one-line pointer to `lidar/ARCHITECTURE.md`. Deleted two untracked
stray files found while exploring: `Saltmarsh_CRS.md` (an old,
superseded draft of `CRS.md`, different content on the same topic)
and `Rplots.pdf` (an accidental R plotting artifact at the repo
root).

### Phase 1.7: floor-bias-corrected ground reference for veg heights

Resolved the Phase 1.5 decision point (which ground source to use for
vegetation heights) by refining the Phase 1.6 bias finding rather than
picking one of the two extremes discussed (raw MassGIS vs. the legacy
spring-lidar-DTM-relative approach). See `dev/work_plan.md` Phase 1.7
for the full write-up; summary here.

**Bias decomposition.** The UAS ground bias (Phase 1.6) isn't one
fixed number — spring mean bias +0.158 m vs. summer +0.215 m at `rr`.
Hypothesis: a roughly-constant instrument/PPK-level offset plus a
vegetation-density-dependent CSF ground-finding error (worse in
summer). New `estimate_floor_bias()` (`R/estimate_floor_bias.R`)
isolates the former by excluding below-floor outliers (MAD threshold)
then taking a low percentile of the remaining DTM-vs-ECP residuals.
Run against the cached `lidar_spring_ecp.csv`/`lidar_summer_ecp.csv`
via new `lidar/07_floor_corrected_ground.R`: floor bias = 0.103 m
(spring), 0.114 m (summer) — only 1.1 cm apart, strongly supporting
the constant-instrument-offset hypothesis, with the CSF error
accounting for nearly all the remaining spring→summer bias gap
(0.055 m spring, 0.101 m summer).

**Decision**: ground = MassGIS + 0.114 m (the summer floor bias),
written to
`lidar/output/rr_ground_comparison/massgis_plus_floor_summer.tif`.
Wired into `lidar/05_veg_heights.R` as the new default `ground_raster`
(replacing the hardcoded `spring_dtm` variable); legacy path kept as a
commented alternative.

**Empirical validation** (new `lidar/08_veg_height_validation.R` +
`R/rasterize_canopy_top.R`, a new top-of-canopy DSM function
analogous to `R/rasterize_ground.R`): compared predicted vegetation
height against the ECP dataset's field-measured `veg_height_m`
(independent of the fitting data — all 169 `rr` summer EVP points have
it). Option 3 (MassGIS + floor) beat the legacy spring-DTM approach on
every metric (mean bias −0.263 m vs. −0.305 m; RMSE 0.363 m vs.
0.397 m; 49.4% vs. 34.8% of points within 20 cm), by almost exactly
the margin the bias decomposition predicts.

**New finding, not yet addressed**: both options underestimate true
vegetation height by ~15 cm *before* the ground-reference difference —
common to both, so not a ground-reference artifact. Likely cause: the
canopy-top DSM (and the production `veg_dist_*.tif` raster) reads the
same last-return-only cleaned tiles from `clean_and_tile()` used
throughout this pipeline, and a last return can sit well below the
top of a multi-return pulse through dense marsh vegetation. This is a
bigger error source than the ground-bias issue just fixed. Logged as
an open item in Phase 1.7's checklist — needs its own investigation
before absolute (not just relative) vegetation heights from
`lidar/05_veg_heights.R` should be trusted.

**Files**: new `R/estimate_floor_bias.R`, `R/plot_floor_bias.R`,
`R/rasterize_canopy_top.R`, `lidar/07_floor_corrected_ground.R`,
`lidar/08_veg_height_validation.R`; edited `lidar/05_veg_heights.R`
(ground-reference wiring). All new `R/` files pass `lintr::lint()`
clean. Both new driver scripts were actually run for `rr` (not just
written) — see numbers above and
`lidar/output/rr_ground_comparison/veg_height_validation.csv`.

### Checked and refuted the last-return canopy-top hypothesis

Before investigating the ~15 cm canopy-top underestimate found above
any further, checked the premise directly: sampled a 40×40 m box from
the raw `rr` summer point cloud (~328k pulses,
`.../ppk_07Nov2022_cloud_1.las`), paired first/last returns by
`gpstime`. Result: every pulse has `NumberOfReturns == 2`, and
`Z_last - Z_first == 0` exactly for all of them — first and last
returns are byte-identical. So `clean_and_tile()`'s last-return
filtering isn't discarding any height information, and isn't the
explanation. Corrected the Phase 1.7 write-up in `dev/work_plan.md`
accordingly; the ~15 cm underestimate's actual cause is still open.

### Moved large derived rasters out of `lidar/output/`

`massgis_plus_floor_summer.tif` (~18 MB) and `canopy_top_summer.tif`
(~10 MB) were initially written to `lidar/output/rr_ground_comparison/`
alongside the small CSV/HTML comparison artifacts, but that directory
isn't gitignored and these are large derived rasters like the CSF
DTMs, not comparison-report artifacts. Moved both to
`E:/uas_scratch/lidar/rr/2022_08_10/zzzraster_epsg6491/`, next to the
other `rr` summer rasters, and updated the three scripts that
reference them (`lidar/07_floor_corrected_ground.R`,
`lidar/08_veg_height_validation.R`, `lidar/05_veg_heights.R`)
accordingly. The small `*_ecp.csv` caches stay in
`lidar/output/rr_ground_comparison/` as before.

### Phase 3 site scoping + Phase 2 reconciliation; found and fixed a CRS bug in the veg-height scripts

Asked to start Phase 3, researched site data first: only `wel` has
paired 2022 spring/summer clouds + ECPs (153 EVPs) ready to extend the
`rr` workflow to; `oth` has ECPs (145) but no raw point cloud at all
(photogrammetry-only); `nor` and `peg` have paired 2024 clouds but zero
ECPs each (matches `nor`'s existing documented blocker; `peg`'s wasn't
previously noted). Documented in `dev/work_plan.md` Phase 3. `wel`'s
clouds are larger than `rr`'s and would take a longer, memory-bound run
per `lidar/02.R`'s own notes — user asked to hold off on actually
running it for now.

User then clarified they meant **Phase 2** (vegetation strata), not
Phase 3. Checked its real status: `R/rasterize_veg_heights.R` /
`lidar/05_veg_heights.R` already implement almost exactly what Phase 2
planned (same bin scheme, same 0.5 m default resolution) under
different names than originally planned
(`R/rasterize_strata.R`/`lidar/04_vegetation_strata.R`) — but two things
were genuinely open: the fraction denominator doesn't match the
original "sums to 100%" design (uses all returns, not just in-range
ones — flagged as an open decision, not changed yet), and the script
had never actually produced output for `rr` (an empty, stale
`veg_dist_0.5m_chunks/` directory from 2026-05-21 was the only trace).
Reconciled in `dev/work_plan.md` Phase 2.

**Found a real bug while preparing to run it.** `lidar/05_veg_heights.R`
and `lidar/08_veg_height_validation.R` both read summer cleaned tiles
from `E:/uas_scratch/lidar/rr/2022_08_10/zzzcleaned/` — confirmed via
`readLASheader()` + `sf::st_crs()` to be **EPSG:26919** (legacy
NAD83/UTM19N), a stale directory from 2026-05-15. Every ground raster
used in Phase 1.7 (CSF DTMs, `massgis_plus_floor_summer.tif`) was built
from the current, correctly-named `zzzcleaned_epsg6491/` (EPSG:6491,
built 2026-08-21 by the same `lidar/02.R` run). Per `CRS.md` these two
CRSs carry a real ~0.5-1 m horizontal frame shift, not just a label
difference — so the canopy-top raster built earlier this session for
`lidar/08_veg_height_validation.R` was sampling a differently-positioned
point cloud than the ground rasters it was compared against.

Fixed both scripts by adding a `target_epsg` variable (matching
`lidar/02.R`'s own convention) and building the clean-tile path from it
instead of a bare `"zzzcleaned"` literal. Deleted the stale
`canopy_top_summer.tif` and its cached `_ecp.csv`, re-ran
`lidar/08_veg_height_validation.R`: numbers shifted slightly (opt2 mean
bias −0.305→−0.311 m, opt3 −0.263→−0.270 m; RMSE improved slightly in
both, as expected from removing spatial-mismatch noise) but the
Phase 1.7 conclusion is unchanged — option 3 still wins by essentially
the same margin. Updated `dev/work_plan.md` Phase 1.7 with corrected
numbers and this fix. Both files pass `lintr::lint()` clean after the
edit.

### Phase 2 completed: fixed a closure bug, a second CRS bug, and OOM crashes to get real veg-height output for rr

Continuing from the Phase 2 reconciliation above, tried to actually
run `lidar/05_veg_heights.R` and hit three separate, unrelated bugs
before it produced real output. Full details in `dev/work_plan.md`
Phase 2 (and Phase 1.7 for the second CRS bug, since it originated
there); summary here.

1. `R/rasterize_veg_heights.R`'s per-cell metric function (`fracs_fn`)
   was defined inside `compute_heights()`, which `catalog_map()`
   dispatches per chunk — every chunk failed with `could not find
   function "fracs_fn"`, reproduced even with `plan(sequential)`, so
   this was never a multisession-only bug and is almost certainly why
   Phase 2 never worked before. Fixed by promoting it to a top-level
   function (`R/bin_fractions.R`) with `bin_breaks`/`bin_names` baked
   into the `pixel_metrics()` formula via `bquote()`.
2. Promoting it to top-level fixed sequential execution but not
   `multisession` — `future`'s automatic global-detection doesn't see
   a symbol referenced only inside a formula. Tried embedding the
   function object itself as a literal via `bquote()`; that broke
   differently, since `pixel_metrics()` deparses the formula to text
   and reconstructs it inside a `data.table` call, and a deparsed
   multi-line function literal doesn't survive that round-trip
   (`unexpected 'if'`). Settled on: keep `bin_fractions` as a plain
   symbol, and have `compute_heights()` `source("R/bin_fractions.R")`
   itself (guarded by an `exists()` check) so each worker is
   self-sufficient.
3. Once chunks started actually running, they crashed with
   `std::bad_alloc`. Root cause: `massgis_plus_floor_summer.tif` was
   in EPSG:6348 (MassGIS's native CRS) while the point cloud is
   EPSG:6491 — `lidR::normalize_height()` does a raw coordinate lookup
   with no reprojection (unlike `sample_dtm()`), so every point missed
   the raster and fell into an unbounded-radius `knnidw` fallback.
   Fixed in `lidar/07_floor_corrected_ground.R` (see Phase 1.7 in
   `dev/work_plan.md`); re-ran `lidar/08_veg_height_validation.R`
   afterward and confirmed the Phase 1.7 numbers were unaffected
   (`sample_dtm()`'s CRS-aware sampling had already handled this
   correctly — only `normalize_height()`'s raw lookup was broken).
4. Also dropped `chunk_size` from 200 to 100 m in
   `lidar/05_veg_heights.R` — some `rr` summer tiles run 6-12 million
   last-return points per 200×200 m tile, and smaller chunks leave
   more memory headroom generally.

Also found and killed ~25 orphaned `Rscript.exe` processes still
running since 2026-08-21 (leftover `future::multisession` workers from
an interrupted earlier run, per user confirmation) — not the root
cause of the OOM crashes (that was the CRS bug above) but were
consuming memory alongside everything else while debugging.

After all four fixes, ran `lidar/05_veg_heights.R` for `rr` with its
real config (`workers = 25`, multisession): completed cleanly.
`E:/uas_scratch/lidar/rr/2022_08_10/zzzheights/veg_dist_0.5m.tif` now
exists — 30 bands, 1463×1571 px, EPSG:6491, values in [0,1]. Deleted
the stale pre-2026-05-21 `veg_dist_0.5m_chunks/` directory and my own
test artifacts. New file `R/bin_fractions.R`; edited
`R/rasterize_veg_heights.R`, `lidar/05_veg_heights.R`,
`lidar/07_floor_corrected_ground.R`. All pass `lintr::lint()` clean.

Left open (in `dev/work_plan.md` Phase 2): whether to fix the
fraction-denominator behavior (all returns vs. in-range returns only)
to match the original "sums to 100%" design — asked, not yet answered.

### Fraction-denominator question: no firm answer, not changing for now

Asked the user directly. Answer: not sure which denominator is
*correct*, but doesn't dislike the current ("all returns") behavior
either. Leaving `R/bin_fractions.R` as-is; updated the Phase 2 decision
point in `dev/work_plan.md` to record this as a leaning, not a final
call — revisit if a concrete reason to change surfaces (e.g. a
downstream model that assumes bands sum to 1).

## 2026-08-20 — branch lidar

### Prep for the Phase 1.6a re-run: fix stale zzzraster paths, archive old output

Before re-running `lidar/02.R` under the new EPSG:6491 standard,
audited whether the downstream evaluation/comparison drivers would
read the right output. They wouldn't have, in two places:

- `rmd/dtm_evaluation_report.Rmd:40` hardcoded
  `file.path(params$base_output, "zzzraster")` — the old,
  un-namespaced directory name. Would have silently found the old
  26919 DTMs (still on disk) instead of the new 6491 ones, rather than
  erroring. Added a `target_epsg` param (default `6491`) threaded
  through `R/report_dtms.R` -> the Rmd, used to build
  `zzzraster_epsg<target_epsg>/` and passed to `load_ecp()`/
  `evaluate_dtm()`'s CRS args explicitly. `lidar/03_evaluate_dtm.R`
  now sets `target_epsg <- 6491L` explicitly too, matching
  `lidar/02.R`'s style.
- `lidar/06_compare_ground_sources.R:29,33` hardcoded `"zzzraster"`
  for the `lidar_spring`/`lidar_summer` source paths. Same fix: added
  a local `target_epsg <- 6491L` and built the path via
  `paste0("zzzraster_epsg", target_epsg)`.

`R/report_ground_sources.R`/`rmd/ground_source_comparison.Rmd` needed
no fix — `load_ecp()` there already has no `target_crs` override, so
it just picks up the new `6491` default; `sample_dtm()` reprojects the
ECPs to match each source raster's own CRS regardless, so comparing
DTMs and orthos in different CRSs continues to work correctly.

**Archived pre-existing rr output that would otherwise be overwritten**
(these three directories are not, and won't be, EPSG-namespaced —
namespacing every report driver's output felt like more churn than
warranted for CSV/PNG/HTML artifacts that are cheap to regenerate;
archiving the one prior run was simpler):

```
git mv lidar/output/rr_2022_05_14        lidar/output/rr_2022_05_14_epsg26919
git mv lidar/output/rr_2022_08_10        lidar/output/rr_2022_08_10_epsg26919
git mv lidar/output/rr_ground_comparison lidar/output/rr_ground_comparison_epsg26919
```

New runs of `lidar/03_evaluate_dtm.R` / `lidar/06_compare_ground_sources.R`
will write to the now-freed plain names
(`lidar/output/rr_2022_05_14/`, etc.), keeping the 26919-era results
available for comparison rather than lost.

Not fixed / intentionally left alone: `lidar/05_veg_heights.R:46`
still points at the old `zzzraster/csf_th0.01...` DTM — out of scope,
since that file is paused pending the Phase 1.5 ground-reference
decision (see below in this plan), not part of this re-run.

All touched R/lidar/Rmd files lint clean.

### Phase 1 bookkeeping: check off completed items, record CSF choice

Noticed (prompted by the user) that every checkbox under Phase 1 in
`dev/work_plan.md` was still unchecked, even though the work is done —
`R/load_ecp.R`, `R/sample_dtm.R`, the `evaluate_dtm()` assembly/
reporting split, the `lidar/02.R` wiring, and `lidar/03_evaluate_dtm.R`
all exist and match the plan's spec. Checked them off.

**"Inspection and selection" backfilled here since it never got its
own entry.** The 4-parameter CSF grid (`csf_th0.005/0.01/0.06/0.12`)
is the only one actually rasterized for `rr` — the 18-run expanded
grid added to `lidar/02.R` on 2026-05-20 was never run to completion
for this site (`E:/uas_scratch/lidar/rr/*/zzzraster/` has exactly 4
`csf_*.tif` files per date, matching the original grid, not 18).
Ranked by overall RMSE from the actual eval CSVs:

- **Spring (2022-05-14):** `csf_th0.01_res0.1_rgd2_0.25m` wins,
  RMSE 0.174 m (next-best 0.179 m).
- **Summer (2022-08-10):** `csf_th0.12_res0.2_rgd2_0.25m` wins,
  RMSE 0.245 m (next-best 0.250 m).

Both match what `lidar/06_compare_ground_sources.R`'s `best_csf_*`
comments already say — this just gives that choice a proper record.

**Gap, not silently resolved — and a correction to how I first framed
it.** The plan calls for ranking by the cleanest-signal class first
(secondary check via all-class RMSE). I initially wrote this up as
"bare-class RMSE" and went looking for "which ECPs measured bare
ground" — the user corrected that: **no ECP measures bare ground as
distinct from vegetated ground.** Every ECP is a ground-surface
elevation measurement, full stop; the CSF's whole job is to find that
same ground surface in the lidar returns even where vegetation sits
above it. What varies by ECP class is the vegetation cover overhead,
which determines how directly comparable the CSF's ground
classification is to the ECP at that point — cleanest where there's
least vegetation to see through, most confounded (systematically
positive residuals) under tall Spartina/Phragmites/Iva, per the
plan's own "Saltmarsh-specific notes for the report."
`evaluate_dtm()` groups by ECP `subclass`, and for `type == "EVP"`
(the point type actually used — see 2026-05-21 below) `subclass` is a
bare numeric code (1-12) with no cover-type mapping anywhere in this
codebase or its data files. Cross-checked `type`/`subclass` in the ECP
xlsx itself (via `load_ecp()`) and confirmed there's no legend to
resolve "which code(s) are open/unvegetated" without an outside source
(Josh Ward's thesis, or the original classification-points spreadsheet
in `X:/legacy/gdrive/2022_23_field_data/Classification Points/`). Went
with all-class RMSE only; flagging this as an open gap in
`dev/work_plan.md` rather than fabricating a cover-type ranking.

### ECP source-CRS question resolved via Josh Ward's thesis

The blocking open question from yesterday — whether `R/load_ecp.R`'s
hardcoded `source_crs <- 26919L` for the ECPs is actually correct, or
whether the ECPs are secretly NAD83(2011) mislabeled as legacy NAD83 —
is resolved. The user checked Josh Ward's thesis (who collected the
GCPs/ECPs): states they were measured in NAD83/UTM19N, NAVD88 — legacy
NAD83, matching the hardcoded value exactly. No code change needed;
`R/load_ecp.R` was already correct, and `sample_dtm()`'s CRS-aware
reprojection has been doing the right thing all along.

Updated `CRS.md` (moved this from "blocking open question" to
resolved, updated the "Historical / legacy usage" section to cite the
thesis as a confirmed fact rather than an assumption), `R/load_ecp.R`'s
roxygen doc (cites the thesis), and `dev/work_plan.md`'s Phase 1.6a
checklist. The geoid model used to compute the ECPs' NAVD88 heights
(GEOID12B vs. GEOID18) isn't stated in the thesis and remains a
separate, lower-priority open question.

**Only remaining blocker on flipping `target_epsg` defaults:** the
UTM19N (EPSG:6348) vs. Massachusetts Mainland State Plane (EPSG:6491)
pick, still open in `CRS.md`.

### Provisionally picked Mass State Plane; flipped target_epsg defaults

User's call: proceed with **EPSG:6491 (NAD83(2011) / Massachusetts
Mainland State Plane)** as the projected-CRS standard, provisionally.
Updated `CRS.md` (resolved the "two options" comparison into a
decision, with the UTM19N writeup kept for reference) and
`dev/work_plan.md`'s Phase 1.6a to match.

With both open questions resolved (ECP-CRS this morning, projected-CRS
pick just now), flipped every hardcoded `26919` default to `6491`:

- `R/reproject_las.R` (`target_epsg`), `R/las_needs_reprojection.R`
  (`target_epsg`), `R/load_ecp.R` (`target_crs` — `source_crs` stays
  `26919L`, confirmed correct for the ECPs), `R/evaluate_dtm.R` (`crs`,
  used only to label points for `residual_map`), `R/plot_residual_map.R`
  (`crs`, same). `R/reproject_las_pdal.R` has no default of its own
  (required arg) — updated its example to `6491` instead.
- `lidar/02.R`: added an explicit `target_epsg <- 6491L` to the
  run-level parameters block rather than relying on scattered function
  defaults; threaded it through `las_needs_reprojection()`,
  `reproject_las()`, and `load_ecp(..., target_crs = target_epsg)`.
  **Also namespaced `zzzcleaned/` and `zzzraster/` by
  `_epsg<target_epsg>`** (and the reprojected LAS filename suffix,
  which already varied by target) — without this,
  `clean_and_tile()`'s skip-if-exists check (purely
  "does the output dir have any `.las` files", independent of what
  produced them — see `R/clean_and_tile.R`) would have silently reused
  the existing `26919`-CRS cleaned tiles on the next run instead of
  re-cleaning under the new target, defeating the whole point of the
  switch.
- `R/reproject_las_lastools.R`'s example (`target_epsg = 26919`) was
  **not** changed — that path exists specifically to reproduce
  historical LAStools output, so it should keep pointing at the
  historical CRS. `R/spatial_plotting.R`'s hardcoded `crs = 26919` was
  also left alone — unrelated hydrology/logger-recalibration code, out
  of scope.

All seven touched R/lidar files lint clean. Not run end-to-end this
session — `dev/work_plan.md`'s remaining Phase 1.6a items (re-run
Step 0/1 for `rr`, re-run Phase 1 CSF tuning + evaluation, re-run
`06_compare_ground_sources.R`, then finally wire the ground reference
into `05_veg_heights.R`) are still open, to be triggered when ready.

## 2026-08-19 — branch lidar

### Phase 1.5 decision point revisited; CRS/geoid standard investigation

Picked back up the Phase 1.5 loose end: `lidar/06_compare_ground_sources.R`
had already been run for `rr`, `oth`, and `wel` (results on disk under
`lidar/output/*_ground_comparison/`), but the plan's final step — record
the chosen ground reference and update `lidar/05_veg_heights.R` — was
never done. Results are unambiguous and consistent across all three
sites: MassGIS beats every UAS-derived source by a wide margin, with
near-zero bias (rr: RMSE 0.044 m / bias +0.003 m vs. best lidar's
0.174 m / +0.165 m; oth and wel show the same pattern).

**Found a real correctness gap before wiring MassGIS in.** `rr`'s point
cloud is reprojected to EPSG:26919 (legacy NAD83, no realization) by
`lidar/02.R`; the MassGIS raster is EPSG:6348 (NAD83(2011)/UTM19N) —
confirmed via `terra::crs()`. `lidar/readme.md`'s own CRS section
already documents this as a real ~0.5–1 m horizontal frame shift for
this region. Read `lidR:::normalize_height.LAS` (used by
`rasterize_veg_heights()`) and confirmed it samples a raster at the
LAS's raw X/Y via `raster_value_from_xy()` with **no CRS check or
reprojection** — plugging MassGIS in as-is would have silently
mis-sampled by up to ~1 m.

Rather than patch around this with a one-off raster reprojection, the
user asked to establish an actual CRS/datum/geoid standard for the
project and a migration path, since more sites are coming. Spent this
session researching that instead of touching code. New file
**`CRS.md`** (project root) documents the findings and decisions in
full; summary of what's new:

- **GEOID18 is the current NGS standard geoid model for CONUS** (since
  ~2019, before our 2022 flights and MassGIS's 2023-processed lidar).
  This project's pipeline (`R/reproject_las_pdal.R`) still defaults to
  GEOID12B (`g2012bu0.gtx`).
- **NAPGD2022/GEOID2022 (the next-gen NSRS replacement) is NOT yet
  officially released** — confirmed by fetching NGS's own site today;
  NAD83/NAVD88 remain official, FGCS approval vote targeted
  early-to-mid 2026, several-month transition to follow. Too early to
  target; current standard is NAD83(2011) + NAVD88/GEOID18.
- **The Phase 1.6 "wrong GEOID12B tile" hypothesis is very likely
  wrong.** The original field notes claimed a choice between
  `g2012bu0.gtx` (CONUS) and `g2012bu4.gtx` ("around MA coast"). Checked
  PROJ's actual grid catalog (`cdn.proj.org`): GEOID12B's real regional
  files are `g2012ba0`/`g2012bg0`/`g2012bh0`/`g2012bp0`/`g2012bs0` (AK,
  Guam, HI, PR/VI, American Samoa) plus a single unified `g2012bu0` for
  all of CONUS. **There is no `g2012bu4`.** So the observed +10–16 cm
  UAS bias isn't a tile mixup — `g2012bu0.gtx` (what we already use) was
  always the correct, only CONUS tile. GEOID12B → GEOID18 differences in
  this region are typically a few cm, not 10+, so switching geoid models
  is correct practice but won't by itself close that bias gap. The
  lever-arm-misconfiguration hypothesis (Phase 1.6 item 2) is now the
  leading candidate.
- **GEOID18's CONUS grid is available as a ready GeoTIFF** from PROJ's
  own CDN — `https://cdn.proj.org/us_noaa_g2018u0.tif` (verified
  reachable, 16.7 MB) — no need to deal with NGS's native `.bin`/`.asc`
  distribution. PROJ accepts GeoTIFF grids the same way as `.gtx` via
  `+geoidgrids=`.
- Confirmed EPSG codes via the local PROJ database
  (`C:/OSGeo4W/share/proj/proj.db`) rather than guessing: NAD83(2011)
  geographic = 6318 (2D) / 6319 (3D); NAD83(2011) UTM19N = 6348;
  NAD83(2011) Massachusetts Mainland (State Plane) = 6491 (meters) /
  6492 (ftUS); legacy equivalents 4269 / 26919 / 26986 / 2249.
- User's call on the go-forward projected standard: **Massachusetts
  Mainland State Plane, NAD83(2011), EPSG:6491** (not UTM19N), for
  consistency with most MassGIS/state data products — though the
  specific MassGIS lidar bare-earth tiles used in the Phase 1.5
  comparison are themselves in UTM19N/EPSG:6348, so that convention
  isn't perfectly uniform even within MassGIS's own catalog.

**New, higher-priority finding while writing this up:** `R/load_ecp.R`
hardcodes `source_crs <- 26919L`, documented as "the CRS the ECP
coordinates were collected in" — asserted, not derived from any
metadata (`JoshSurveyPoints_AllSites_README.txt` has no datum info).
`R/evaluate_dtm.R` and `R/plot_residual_map.R` inherit the same
26919-as-project-standard assumption. If the ECPs were actually
collected in NAD83(2011) (very plausible for modern RTK/GNSS survey
gear) and mislabeled as legacy 26919, then `sample_dtm()`'s
CRS-aware reprojection (`sf::st_transform(ecp, crs = raster_crs)`,
added back on 2026-05-xx) would apply a real ~0.5–1 m transform to
coordinates that don't need one — a **new**, currently-undetected
error, not a fix. Flagged as the top-priority open item in `CRS.md`;
**not flipping any horizontal `target_epsg` default in this codebase
until it's resolved.** The vertical geoid fix (GEOID12B → GEOID18) has
no such dependency and is being adopted regardless.

Also note: `WebSearch` returned a hard API error all session ("tool
type not supported for this model"); research relied on `WebFetch`
against known URLs (several NGS/mass.gov pages blocked or 404'd) plus
direct `curl` from Bash, which worked fine for reaching
`cdn.proj.org` and most of `geodesy.noaa.gov`.

Next: acquire the GEOID18 grid and update `reproject_las()`'s default
`vgrid` (safe, vertical-only change); leave horizontal `target_epsg`
defaults untouched pending the ECP-CRS question; `dev/work_plan.md`'s
Phase 1.5/1.6 sections rewritten to match (see that file — not
duplicating the full plan text here).

Followed through on the safe part: downloaded
`us_noaa_g2018u0.tif` (GEOID18 CONUS grid) to
`X:/legacy/gdrive/UMassAir User Resources/LASTools/Geoid Transformation
GTX Files/geoid18/` (with a `README.txt` noting source/date, per the
existing `geoid12b/` convention), smoke-tested it with a real PDAL
`filters.reprojection` pipeline (`+geoidgrids=us_noaa_g2018u0.tif`,
exit 0 — GeoTIFF grids work identically to `.gtx`), and updated
`R/reproject_las.R` / `R/reproject_las_pdal.R`'s default `vgrid` and
docs accordingly. `target_epsg` defaults left untouched as planned.
Both files lint clean.

### Correction: the GEOID12B tile-mixup theory was debunked for the
### wrong reason — and the wrong theory, twice over

The user reported two things that overturned part of the above in one
message: (1) MassGIS confirmed their bare-earth lidar uses GEOID18; and
(2) `g2012bu4.gtx` **does** exist locally, at
`.../Geoid Transformation GTX Files/geoid12b/g2012bu4.gtx` — directly
contradicting this session's earlier claim that it didn't.

**MassGIS/GEOID18:** resolves one of `CRS.md`'s open questions outright
— updated there. Matches our adopted vertical standard exactly.

**`g2012bu4.gtx`:** listing the `geoid12b/` directory shows why the
earlier PROJ-CDN-based check missed it — `g2012bu0.gtx` (34 MB) is the
**combined CONUS grid**, and `g2012bu1.gtx`–`g2012bu8.gtx` (~4.9 MB
each) are its **eight regional sub-tiles**, the same packaging pattern
GEOID18 uses. PROJ's public CDN only mirrors the combined `u0` grid for
GEOID12B, not the individual sub-tiles, so the earlier "no g2012bu4
exists" conclusion was simply wrong — checking one catalog and treating
its absence as proof of nonexistence, when a local copy was sitting in
the repo's own resource tree the whole time. `g2012bu4` covers
40–58°N, 281–300°E (79–60°W) — genuinely "around the MA coast," exactly
as the original field notes described. The field notes were right;
last session's correction of them was wrong.

**But re-running the actual diagnostic (now possible, since both files
are local) reaches the same practical conclusion as before, on solid
footing this time.** Loaded `g2012bu0.gtx` and `g2012bu4.gtx` with
`terra::rast()` and sampled the undulation value at Red River
(41.668°N, 289.957°E) and across a 1°×1° grid around it:
**identical to the last digit everywhere tested (max |diff| = 0.0 m).**
`u0` is literally `u1`–`u8` merged into one file, not an independently
re-derived surface, so picking one tile over the other cannot produce
a different result at any given point. Also sampled GEOID18 at the
same point: −28.097 m vs. GEOID12B's −28.104 m, a 0.7 cm difference.
Net effect on the Phase 1.6 diagnosis: **unchanged** — tile choice
still isn't the explanation for the +10–16 cm bias, and GEOID18 still
won't close that gap on its own — but now demonstrated empirically
against the actual local grids rather than inferred from an incomplete
external catalog. Updated `CRS.md`, `dev/work_plan.md` (Phase 1.6
candidate-causes list), and `lidar/readme.md` to reflect the corrected
reasoning.

**Process note for next time:** should have listed the local
`geoid12b/` directory before concluding a named file "doesn't exist" —
checking a remote catalog is not the same as checking what's actually
on disk, especially in a resource tree this project already owns.

## 2026-08-19 — branch main

### Sync CLAUDE.md and .gitignore with the hydrology reorg

Pulled commits `75531b7`..`6f37698` (2026-07-10, done on another machine)
that renamed `hydrology/` to `inundation_metrics/`, cleaned up
`logger_recalibration/` (`recalibrate_sites2.R` → `recalibrate_sites.R`
as the canonical script, old drafts moved to `logger_recalibration/old/`),
and committed the inundation-metrics data that used to be gitignored.
None of this had been reflected in `CLAUDE.md` or `dev/worklog.md`.

`CLAUDE.md`: replaced all `hydrology/` path references with
`inundation_metrics/`; updated the `logger_recalibration/` section to
describe `recalibrate_sites.R` + `recalibration_report.Rmd` as the
current redundant pair (per the new `logger_recalibration/README.md`)
instead of "confirm with the user which is current"; updated the data
conventions bullet — inundation-metrics data is now committed, only
`Calibrated Data/*cal.xlsx` stays gitignored.

`.gitignore`: `/hydrology/*.html` → `/inundation_metrics/*.html` (was
stale, matched nothing after the rename).

`dev/work_plan.md` is unaffected — the reorg only touched
hydrology/logger_recalibration, not lidar, so Phase 1.5/1.6 status
there still holds.

## 2026-05-22 — branch main

### Document UAS vertical bias and diagnostic plan

All UAS-derived datasets (spring/summer lidar and photogrammetry) show
+10–16 cm positive bias against ECPs; MassGIS aerial lidar shows no
bias, confirming ECPs and CRS assumptions are correct.
Bias almost certainly originates in PPK vertical positioning (same base
station/pipeline shared across all UAS flights).
Two candidate causes: wrong GEOID12B tile (`g2012bu0.gtx` vs
`g2012bu4.gtx`) or lever arm misconfiguration.
Vegetation height work is unaffected — bias cancels when normalizing
summer against spring DTM.

`lidar/readme.md`: added "Systematic vertical bias in UAS-derived
elevation data" section with findings, PPK workflow summary, candidate
causes, and implications.
`dev/work_plan.md`: added Phase 1.6 with concrete diagnostic steps.

## 2026-05-21 — branch main

### Switch evaluation to spring date; default ecp_types to EVP

Spring cloud (rr/2022-05-14) finished processing; pivoting evaluation
to that date.

`lidar/03_evaluate_dtm.R`: date set to `"2022_05_14"`.

`R/report_dtms.R`: default `ecp_types` changed from `"Training"` to
`"EVP"` to match the point type used in active evaluation runs.

`rmd/dtm_evaluation_report.Rmd`: default params updated to spring date
and `base_output`; added a filter of `all_elevations` to `ecp_types`
after sampling (previously the cross-DTM plot could include non-EVP
points even when `ecp_types = "EVP"`); full metrics table now sorted
with "overall" row first.

`lidar/05_veg_heights.R`: `spring_dtm` placeholder updated to
`csf_th0.01_res0.1_rgd2_0.25m.tif`.

## 2026-05-20 — branch main

### Keep chunk-dir approach in rasterize_ground / rasterize_veg_heights

Empirically confirmed that output TIFs were not appearing on disk until
the last few minutes of a multi-hour run, ruling out output-buffering
as the sole explanation.

Most likely cause: with `opt_output_files = ""` and
`plan(multisession)`, `catalog_map()` returns a lazy or deferred
`terra::SpatRaster` — terra's C++ raster objects are not natively
serializable across process boundaries, so the main process receives a
reference whose underlying GDAL writes are not forced until memory
pressure or GC, which happens to coincide with the end of the run.

The chunk-dir approach (setting `opt_output_files` to a real path)
sidesteps this: workers write chunk TIFs to shared disk directly, file
paths are trivially serializable, and `catalog_map()` returns a
file-backed SpatRaster with no deferred I/O. Keeping this in place to
observe behavior on the next full run.

### Enable progressr for real-time catalog_map() progress

With `plan(multisession)`, worker stdout/stderr is buffered in separate
R processes and only surfaces when futures resolve — so all
`catalog_map()` progress appeared at the end of each run rather than
as chunks completed.
Fix: add `library(progressr)`, `progressr::handlers(global = TRUE)`,
and `progressr::handlers("cli")` to both `lidar/02.R` and
`lidar/05_veg_heights.R`.
lidR integrates with progressr natively in `catalog_map()`, so no
changes to `rasterize_ground.R` or `rasterize_veg_heights.R` were
needed.

### Expand CSF grid search in lidar/02.R

Replaced the initial 4-run grid with an 18-run expanded search.
Previous best had the largest cloth_resolution (0.20) and
class_threshold (0.12), suggesting the cloth needed to be coarser
and more permissive.

Discussion: threshold of 0.50 (original expansion) rejected — in
short saltmarsh (20–50 cm canopy) a half-meter threshold would
classify vegetation returns as ground.
Settled on threshold ∈ {0.08, 0.12, 0.20}: 0.08 probes whether
the current best is already too permissive, 0.12 is the known-best
reference, 0.20 is the upper bound kept ecologically defensible.

New grid: `expand.grid(csf_res = c(0.20, 0.30, 0.50),
csf_threshold = c(0.08, 0.12, 0.20), csf_rigidness = c(2, 3),
raster_res = 0.25)` — 18 parameter sets.
Existing DTMs (res=0.20, th=0.12, rgd=2) will be skipped on re-run
via the skip-if-exists check in `rasterize_ground()`.

Also: `date_filter` set to `"2022-05-14"` (spring cloud) for the
current run.

### Add lidar/06_compare_ground_sources.R

New driver that evaluates all available ground elevation datasets for
a site against ECPs in a single pass, using the existing `sample_dtm()`
/ `evaluate_dtm()` stack.

Sources compared for rr: two lidar DTMs (spring + summer, best CSF
set each), two spring photogrammetry DEMs (HesaiRGB and Mica sensors),
one summer photogrammetry DEM (Mavic), and the MassGIS 2021 aerial
lidar bare-earth tile.

Params block sets `best_csf_spring` and `best_csf_summer` stems
(placeholders for now; update after spring lidar eval is complete).
Cache CSVs written to `lidar/output/rr_ground_comparison/` so nothing
is written next to source files on the X drive.
Missing source files warn and are skipped rather than halting the run.
Outputs `ground_source_comparison.csv` and prints an overall RMSE
ranking table.

Also added Phase 1.5 section to `dev/work_plan.md` describing the
comparison goal, data sources, and implementation approach.

## 2026-05-19 — branch main

### Two-date vegetation height distribution — initial implementation

Phase 1 evaluation showed all CSF parameter sets fail to find clean
ground in the late-summer salt marsh cloud.
Pivot to two-date approach: use spring (pre-vegetation) cloud as the
ground reference DTM, characterise summer cloud returns above that floor.

**`lidar/02.R`** — added `date_filter` param.
Added `date_filter <- NULL` to the params block (5 lines below `site`).
When non-NULL, filters the preferred paths to the specified date string
before selecting the cloud row.
Set `date_filter <- "2022-05-14"` to process the rr spring cloud.

**`R/rasterize_veg_heights.R`** — new function.
`rasterize_veg_heights(input, dtm, output, bin_breaks, raster_res, ...)`.
Uses `catalog_map()`: for each chunk, normalises heights against the
spring DTM via `normalize_height()`, then calls `pixel_metrics()` with
a per-cell histogram function.
Bin breaks default: 5 cm steps 0–1 m + 20 cm steps 1–3 m = 30 bands.
Cell value = fraction of total returns (including below-ground) in the bin.
Band names encode edges in cm: `h000_005`, `h100_120`, etc.
Writes multi-band GeoTIFF; returns output path invisibly.

**`lidar/05_veg_heights.R`** — new workflow driver.
Params block: `site`, `spring_date`, `summer_date`, `spring_dtm`,
`raster_res`.
Mirrors `02.R` structure: sources R/, loads paths.csv, validates inputs.
Step 1: `clean_and_tile()` on summer cloud (skip-if-exists).
Step 2: `rasterize_veg_heights()` → writes to
`E:/uas_scratch/lidar/<site>/<summer_date>/zzzheights/veg_dist_<res>m.tif`.
`spring_dtm` placeholder points to `csf_th0.06_res0.10_rgd2_0.25m.tif`;
update after running spring DTM evaluation.

User workflow:
1. `02.R` with `date_filter <- "2022-05-14"` → spring DTMs
2. `03_evaluate_dtm.R` with spring date → pick best DTM
3. `05_veg_heights.R` with chosen `spring_dtm` path → height raster

### Merge evaluation pipeline into Rmd report; add cross-DTM plot

Refactored the three-file evaluation stack so the Rmd is the single
source of computation and plots, instead of a passive viewer of
pre-saved PNGs.

**`rmd/dtm_evaluation_report.Rmd`** — complete rewrite.

- Setup chunk now runs the full pipeline:
  source R/ helpers, `load_ecp()`, `sample_dtm()` per DTM
  (skip-if-exists cache hit in normal use),
  `evaluate_dtm()` per DTM, write `dtm_eval_summary.csv`.
  Pre-saving PNGs is gone; plots render inline from the
  `evaluate_dtm()` return values.
- New params: `ecp_path`, `base_output`, `tolerances`,
  `ecp_types`.
  `ecp_types` filters the loaded ECPs before sampling
  (case-insensitive `%in%`).
  Default `["EVP"]` — set in the Rmd YAML; `report_dtms()`
  default is `"Training"`.
- New **Cross-DTM comparison** section: faceted predicted
  vs. observed for all DTMs on a common scale, coloured by
  `veg_height_cm` on a log10 scale.
  Zeros floored to `vhc_floor = 0.01` cm so log scale is
  defined; NAs rendered as grey50.
  Falls back to an uncoloured version if `veg_height_cm`
  column is absent.
- Per-DTM plots section: tabbed by DTM stem, 5 plots each,
  rendered from `results[[stem]]$plots` named list.

**`R/report_dtms.R`** — updated signature.

- Added `ecp_path`, `base_output`, `tolerances`, `ecp_types`
  params with project-standard defaults.
- All four passed through to `rmarkdown::render()` params.
- Dropped pre-flight CSV check (Rmd now creates the CSV).

**`lidar/03_evaluate_dtm.R`** — simplified to param block
  + `report_dtms()` call.
  All computation and PNG-writing removed; those responsibilities
  now live in the Rmd.

Pending: lint `R/report_dtms.R` and `lidar/03_evaluate_dtm.R`
then commit (blocked on Rscript not being on PATH in this shell).

## 2026-05-15 — branch main

### `lidar/02.R` cleanup — header, params block, bug fixes, renames

Two commits' worth of housekeeping on `lidar/02.R` while the
end-to-end pipeline run was in flight,
plus a `CLAUDE.md` policy tweak.

**Linting policy** (`f1cd5a1 Defer linting to commit time`).
Updated the Linting subsection of `CLAUDE.md` to make explicit
what the existing wording implied:
defer `lintr::lint()` to the pre-commit step instead of running
it after every edit.
Mid-development iterations skip lintr;
the final pre-commit pass lints any files with changed R code,
fixes hits, and only then commits.

**Refactor + bug fixes** (`a70a415 Refactor lidar/02.R …`).

- Added a file-level header documenting the four-step pipeline
  (conditional reprojection, clean + tile, CSF tuning loop,
  partial DTM evaluation),
  inputs, outputs, and cross-references to `lidar/readme.md`
  (geodetic discussion) and `dev/work_plan.md` (Phase 1 scope).
- Consolidated run-level parameters at the top:
  `workers`, `chunk_size`, `chunk_buffer`, `site`,
  and `csf_grid`
  (renamed from the less clear `csf_par`).
  All four downstream references to the old name updated.
- Wired `workers` through `plan(multisession, ...)`,
  and `chunk_size` + `chunk_buffer` through both
  `clean_and_tile()` and `rasterize_ground()`.
  `rasterize_ground()` had been silently inheriting its own
  defaults rather than honoring the top-of-file values.
- Rewrote the historical memory / workers comment block as
  prose so it's more useful to a reader and no longer
  triggers `lintr::commented_code_linter` false positives.
- Bug fix: `models$dtm <- output_raster` inside the
  rasterization loop was assigning the same path to every row
  on every iteration,
  so after the loop `models$dtm` was just the last iteration's
  path repeated for all rows.
  Fixed to `models$dtm[i] <- output_raster`.
  The duplicate second `models <- data.frame()` loop further
  down had been a workaround for this;
  it's now deleted.
- Bug fix: `if(! site == tolower(site) && nchar(site) <= 3 && nchar(site) >= 2)`
  was mis-parenthesized — `!` bound to the equality check
  only — so only uppercase-AND-short codes triggered the stop.
  Re-parenthesized to
  `if (!(site == tolower(site) && nchar(site) >= 2 && nchar(site) <= 3))`
  and the error-message typo
  ("2 or 2 character") corrected.
- Dead code: `paths$old_base_output` set but never referenced.
  Removed.
- Dedup: the inline reprojection paragraph that duplicated
  Step 1 in the new file header was trimmed to a one-line
  pointer.
- Style sweep on lines this commit was already touching:
  trailing whitespace stripped,
  long lines broken to ≤80 chars,
  banner separator widths corrected,
  `if(` and `for(` → `if (` / `for (`,
  `paths$ecp` double spacing around `<-` fixed,
  trailing blank lines at EOF removed.
  File now lints clean.

**Identifier renames** (`cf0afad Rename for clarity …`).

- `models` → `csf_results`
  (the variable is the results table indexed by CSF parameter
  row,
  not fitted statistical models).
- `output_raster` → `output_path` in the tuning loop
  (it's a file path, not a raster object).
- `a <- lapply(list.files("R/"), source)` →
  `invisible(lapply(...))`
  (drop the throwaway `a` binding;
  `invisible()` suppresses the return value directly).

No behavior change in the rename commit.

### Phase 0.5 wrap-up — PDAL works, LAStools blocked by licensing

First end-to-end testing of the reprojection helpers after the
2026-05-13 restructure into a PDAL-default dispatcher.
Standalone test of `reproject_las()` against the
rr 2022-08-10 source
(`X:/legacy/.../ppk_07Nov2022_cloud_1.las`).

**PDAL path: works end-to-end after four fixes.**

1. **`system2(env = ...)` is dropped on Windows.**
   Our first PDAL run errored with
   `(PDAL Error) Command 'proj_data=x:/legacy/gdrive/umassair' not recognized` —
   base R's `system2` does not honor `env` on Windows;
   the `PROJ_DATA=<dir>` string was passed as a positional
   argument and PDAL tried to interpret it as a subcommand
   name.
   Fixed in `R/reproject_las_pdal.R` by replacing the `env`
   arg with `Sys.setenv()` + `on.exit()` restore.
   The transient PROJ_DATA mutation in R's own env does not
   interfere with `sf` / `terra` / `lidR` because those
   packages cache their PROJ data dir at load.
2. **PROJ_DATA needed both OSGeo4W's data dir AND the gtx
   dir.**
   Second run failed with
   `proj_create_from_database: Cannot find proj.db`.
   Pointing PROJ_DATA at only the geoid grid directory hid
   `proj.db` (PROJ's main CRS database).
   Fixed by setting PROJ_DATA to a `;`-separated path:
   `C:/OSGeo4W/share/proj` (where `proj.db` lives in the
   OSGeo4W install) plus `dirname(vgrid)`.
   Added a new `proj_data_dir` arg to
   `reproject_las_pdal()`
   (default `"C:/OSGeo4W/share/proj"`)
   with a `dir.exists()` + `file.exists(.../proj.db)`
   guard.
3. **OSGeo4W binaries blocked by Mark-of-the-Web (MOTW).**
   Pre-test pain: `gdal.exe` and other OSGeo4W binaries
   threw "For your protection your administrator is not
   allowing access" on launch.
   Initially looked like AppLocker
   (the effective policy via
   `Get-AppLockerPolicy -Effective -Xml` was almost empty
   except for a Copilot deny rule),
   but turned out to be MOTW.
   `Get-ChildItem C:\OSGeo4W -Recurse | Unblock-File` from
   an elevated PowerShell cleared most;
   a few stragglers needed per-binary right-click → Unblock.
   Standalone `pdal --version` works from a plain PowerShell
   (no OSGeo4W shell needed),
   so no env-wrapper batch file is required.
4. **`las_needs_reprojection()` did not understand LAS 1.4
   WKT-encoded CRSes.**
   After the PDAL run succeeded,
   re-running the check on its own output reported
   `needs reprojection = TRUE` —
   because the function only parsed the GeoTIFF GeoKey
   directory (`header@VLR$GeoKeyDirectoryTag$tags`),
   which is empty in PDAL output.
   PDAL writes LAS 1.4 with the global-encoding `WKT` bit set
   and the CRS in a VLR named `WKT OGC CS`
   (record ID 2112).
   Fixed in `R/las_needs_reprojection.R` by trying the GeoKey
   directory first
   (covers RESEPI / LAStools sources)
   then falling through to a WKT scan that looks for the
   target `AUTHORITY["EPSG","NNN"]` codes in the WKT VLR.
   Safe because top-level CRS EPSG codes
   (26919 horizontal, 5703 vertical)
   don't collide with nested datum/ellipsoid/unit authorities.

PDAL test now produces
`E:/uas_scratch/lidar/rr/2022_08_10/reprojected/ppk_07Nov2022_cloud_1_epsg26919_navd88.las`.

**LAStools path: Step 1 fixed, Step 2 blocked by licensing.**

- **Step 1 fix.** Original `las2las64 -target_epsg <n> -force`
  recipe was aborting with
  `SERIOUS WARNING: horizontal datum of source and target incompatible`
  even with `-force`.
  Replaced with **`las2las64 -proj_epsg <source> <target>`**,
  which delegates the transformation to PROJ and avoids the
  LAStools-native datum incompatibility branch entirely
  (the las2las README marks `-proj_epsg` as "Recommended").
  Added an optional `source_epsg` arg to
  `reproject_las_lastools()`;
  if omitted, the source EPSG is read from the LAS header
  via `lidR::epsg()`.
  Re-running with `-proj_epsg 32619 26919` produces a clean
  intermediate LAS.
- **Step 2 blocker.** `lasvdatum64` is one of LAStools'
  **commercial-only** tools and exits with
  `ERROR:license failure` on a free LAStools install.
  Without a paid license the LAStools two-step workflow
  cannot complete end-to-end on this machine.
  The historical UMassAir workflow must have used a
  licensed install.

**Documentation updates:**

- `R/reproject_las_lastools.R` — roxygen now opens with a
  bold "Requires a paid LAStools license" callout pointing
  to `reproject_las_pdal()` as the working alternative.
  Step 1 description updated to reflect the `-proj_epsg`
  switch.
  Vertical caveat softened from
  "~1–2 m in 3D" to
  "a few cm to ~1 m vertical residual" since the horizontal
  frame shift is now applied properly via PROJ.
- `R/reproject_las.R` (dispatcher) — same license callout
  on the `"lastools"` method bullet.
- `R/reproject_las_pdal.R` — new `proj_data_dir` parameter
  documented;
  PROJ_DATA-isolation paragraph rewritten to reflect the
  Sys.setenv approach
  (since `system2(env=...)` is unreliable on Windows).
- `lidar/readme.md` — LAStools install location
  (`C:\tools\LAStools\bin\`) and a license-requirement
  callout added.
  Small wording fixes (double space, PDAL acronym
  expansion).
- `CLAUDE.md` — committed earlier today
  (`f1cd5a1 Defer linting to commit time`):
  defer `lintr::lint()` to the pre-commit step rather than
  after every edit.

**Conclusion:**
PDAL is the working method.
The LAStools method is left in place,
documented as license-gated and currently inert on this
machine.
End-to-end `lidar/02.R` run with the new PDAL path is the
next concrete step.

## 2026-05-13 — branch main

### Phase 0.5 — conditional LAS reprojection via LAStools

Per `dev/work_plan.md` Phase 0.5.
Discovered while preparing to re-run the CSF tuning grid that the
rr 2022-08-10 source LAS is tagged horizontally as EPSG:32619
(WGS 84 / UTM 19N) and vertically as EPSG:5030 (WGS 84
ellipsoidal heights) —
which would have introduced a ~28 m systematic offset against the
NAVD88 ECPs and made CSF tuning meaningless.

**Tooling notes captured for the project memory:**

- LAStools' `las2las` *cannot* consume a `.gtx` geoid grid.
  Its `-vertical_navd88` flag only stamps a metadata key;
  it does not transform Z.
  Confirmed by scanning `C:\tools\LAStools\bin\las2las_README.md`
  for `geoid|gtx|navd|vertical|elevation_offset` —
  the vertical flags are all metadata-only.
- `lasvdatum` (also part of LAStools, at
  `C:\tools\LAStools\bin\lasvdatum64.exe`) does the actual gtx
  grid-based vertical transformation.
  Its README's first example matches our exact use case:
  `lasvdatum64 -i in.laz -epsg 26917 -vgrid g2012bu0.gtx -o out.laz`,
  "convert from (UTM17 + NAD83 ellipsoidal)
  to (UTM17 + NAVD88 Geoid12B)."
- The GEOID12B `.gtx` files live at
  `X:\legacy\gdrive\UMassAir User Resources\LASTools\Geoid Transformation GTX Files\geoid12b\`.
  `g2012bu0.gtx` is the CONUS tile (24–58° N, 230–300° E) and
  covers all four saltmarsh sites.

**New code:**

- `R/reproject_las.R` — wrapper that chains the two LAStools
  binaries via `system2()`:
  `las2las64 -target_epsg <n>` for horizontal,
  then `lasvdatum64 -epsg <n> -vgrid <gtx>` for vertical
  (forward direction:
  ellipsoidal → NAVD88).
  Skip-if-exists when `overwrite = FALSE`,
  matching the `clean_and_tile()` pattern.
  Roxygen docs note the WGS84 ↔ NAD83 ellipsoid offset
  (~1–2 m in eastern CONUS) that this two-step workflow
  implicitly accepts.
- `R/las_needs_reprojection.R` — header check.
  Reads horizontal EPSG via `lidR::epsg()` and parses
  `header@VLR$GeoKeyDirectoryTag$tags` for GeoTIFF key 4096
  (`VerticalCSTypeGeoKey`).
  Returns `TRUE` if either axis differs from the target
  (`26919` + `5703` by default),
  or if the vertical key is absent.

**Workflow integration:**

- `lidar/02.R` — inserted a conditional block between the `RUN`
  banner and `clean_and_tile()` that calls
  `las_needs_reprojection(paths$input)` and,
  if needed,
  reprojects to
  `<base_output>/reprojected/<basename>_epsg26919_navd88.las`
  and reassigns `paths$input` to that file.
  No manual toggle —
  source clouds already in the target CRS pass through unchanged.
- `paths.csv` deliberately left as the stable source-of-truth;
  reprojected files are workflow cache only,
  on the local RAID.

**Linting:** both new files pass `lintr::lint()` clean under the
project `.lintr`.

**Environment note:**
`Rscript` was not on PATH;
user is adding `C:\Program Files\R\R-4.5.2\bin\x64` to the system
PATH manually for all users.
For this session I called `Rscript.exe` by full path
to run lintr.

### Phase 0.5 fix — `shQuote()` path args for LAStools on Windows

First end-to-end run of `lidar/02.R` against the rr 2022-08-10
source failed at Step 1 of `reproject_las()` with LAStools
reporting `no input specified`.
Root cause:
base R's `system2()` on Windows does **not** quote args
containing spaces.
The project paths contain spaces in several places
(`UAS Data Collection`, `Red River`,
and the gtx grid's `UMassAir User Resources`),
so LAStools saw the input path truncated at the first space
and the rest of the path as stray positional args.

Fix in `R/reproject_las.R`:
wrap `input`, `intermediate`, `vgrid`, and `output` in
`shQuote()` inside the two `system2(args = …)` vectors.
Added a code comment explaining why `shQuote()` is needed so
future readers don't try to "clean it up."
Re-lint clean.

### Phase 0.5 fix — add `-force` to las2las for WGS84→NAD83

Second run got past the arg-quoting issue but `las2las`
emitted "SERIOUS WARNING: horizontal datum of source and
target incompatible" and aborted before writing the
intermediate file.
LAStools flags any reprojection between datums it considers
different
(here WGS 84 / UTM 19N → NAD 83 / UTM 19N)
and requires `-force` to proceed.
This is exactly the WGS84 ↔ NAD83 frame caveat already
documented in the function's roxygen
(~1–2 m offset in eastern CONUS,
accepted by the historical UMassAir workflow).

Fix in `R/reproject_las.R`:
added `-force` to the `las2las` `args` vector,
with a code comment cross-referencing the roxygen caveat
so the choice is auditable.
`lasvdatum` was not affected
(it operates on the already-relabeled file
and does not raise the same warning).
Re-lint clean.

### Phase 0.5 redesign — PDAL as default, LAStools as alternative

Discussion of the WGS 84 ↔ NAD 83 frame error revealed that the
~1–2 m offset is real but only matters for absolute NAVD 88
deliverables;
for CSF parameter tuning the offset model in `evaluate_dtm()`
absorbs it.
User chose hybrid option (c):
make PDAL the default
(no frame error;
proper PROJ-pipeline transformation in one pass)
and retain the LAStools path explicitly for reproducing
historical output.
PDAL install route is OSGeo4W
(user has had bad past experiences with multiple PROJ
installations conflicting on the same system,
and OSGeo4W provides a coordinated stack).
Subprocess isolation
(R never loads PDAL's PROJ;
PDAL never loads R's PROJ)
mitigates the conflict risk regardless.

**Restructure into dispatcher + two helpers:**

- `R/reproject_las.R` — public dispatcher.
  Signature
  `reproject_las(input, output, target_epsg = 26919, vgrid, overwrite = FALSE, method = c("pdal", "lastools"), ...)`.
  Skip-if-exists short-circuit lives here so it applies
  uniformly across methods;
  method-specific args
  (`pdal`, `las2las`, `lasvdatum`, `intermediate`,
  `keep_intermediate`)
  pass through `...` to the chosen helper.
- `R/reproject_las_pdal.R` — new.
  Writes a small PDAL pipeline JSON
  (readers.las → filters.reprojection → writers.las)
  to a tempfile,
  then calls `pdal pipeline <json>` via `system2()` with
  `PROJ_DATA = dirname(vgrid)` set on the subprocess only
  (no system-wide env var changes,
  so R's PROJ stays unaffected).
  Target PROJ string is built as
  `sf::st_crs(target_epsg)$proj4string` plus
  `+geoidgrids=<basename(vgrid)> +vunits=m`.
  Output gets `a_srs = "EPSG:<target_epsg>+5703"`
  (compound CRS for NAD83/UTM 19N + NAVD88 height).
  Default `pdal` path is `"C:/OSGeo4W/bin/pdal.exe"`.
  Requires `sf` (already a transitive dep via lidR)
  and `jsonlite`
  (CRAN, may need install).
- `R/reproject_las_lastools.R` — moved from the previous
  `R/reproject_las.R`,
  function renamed
  `reproject_las()` → `reproject_las_lastools()`.
  Logic unchanged
  (`shQuote()` on path args,
  `-force` on `las2las`),
  but the WGS84↔NAD83 frame caveat in the roxygen now
  explicitly states that `reproject_las_pdal()` does not
  carry this error
  and is the recommended path for new output.

`lidar/02.R` needed no change —
its call to `reproject_las()` now picks up the new PDAL
default automatically.

User will install PDAL via OSGeo4W tomorrow and test then.
Code shipped today is untested against a real PDAL
install;
PDAL pipeline JSON syntax,
`out_srs` PROJ string construction,
and `a_srs` compound-EPSG behavior may need iteration.
All three files lint clean under the project `.lintr`.

### Phase 0 cleanup — extract lidar helpers into R/, fix bugs

Per `dev/work_plan.md` Phase 0.
Worked through the four tracked tasks (#1–#4).

**Extracted from `lidar/02.R` into one-function-per-file R/ modules:**

- `R/update_path.R` — bracketed-placeholder substitution.
  Dropped the inline `stopifnot()` self-test;
  the example covers it.
- `R/clean_column_names.R` — lowercase + space-to-underscore.
- `R/clean_dates.R` — handles Excel serial dates and DMonY strings.
- `R/visualize_dtm.R` — leaflet map of ECPs.
  Cleaned up styling but kept the existing behavior
  (which only renders the ECPs, not the DTM —
  the name is aspirational).
- `R/evaluate_dtm.R` — finished out: returns `list(points, summary, offset, plots)`.
  Fixed the `&& nlyr == 1` bug
  (should have been `|| nlyr != 1`,
  matching `visualize_dtm()`'s validation).
  Stats are reported overall and broken out by ECP `type`,
  with `adj_*` columns showing residuals after subtracting the global offset.
- `R/summarize_residuals.R` — helper called by `evaluate_dtm()`.
- `R/plot_pred_vs_obs.R`, `R/plot_residual_hist.R`, `R/plot_residual_map.R` —
  the three plot helpers, one per file per the new convention.

**Bug fixes in existing files:**

- `R/clean_and_tile.R:48` — `ouput_dir` typo corrected.
- `R/rasterize_ground.R:44` — `alogrithm` typo corrected.
  lidR was silently falling back to its default (`tin()`);
  the intended `knnidw(k=10, p=2, rmax=0.5)` is now actually applied.
  **Existing DTMs on disk were produced with `tin()` and will need re-rasterization before Phase 1 evaluation.**
- `R/rasterize_ground.R:46` — removed
  `terra::crop(raster, terra::ext(chunk), snap = "out")`,
  which referenced an undefined `chunk` and discarded its result.
  Dead code.
- `lidar/02.R` — removed the inline definitions of the five extracted helpers;
  callers now use the `R/` versions sourced at script start.

**Linting setup (per the new convention):**

- Added top-level `.lintr` with two project deviations from lintr defaults:
  `indentation_linter(indent = 3L)` to match the project's 3-space indent,
  and `object_usage_linter = NULL` to suppress the false-positive avalanche from NSE column references in dplyr/ggplot2 and from cross-file function calls (lintr lints one file at a time and doesn't know the rest of `R/` will be sourced together).
- All nine new R files lint clean under this config.
- Pre-existing lint hits in `clean_and_tile.R`, `rasterize_ground.R`, and `lidar/02.R` on lines this commit didn't touch are left for a future dedicated cleanup commit.

### Adopt BirdFlowR-inspired conventions + start NEWS.md

After reviewing BirdFlowR's `.github/CONTRIBUTING.md`, folded four of
its conventions into the `CLAUDE.md` Style section:

- **Lint new code** with `lintr::lint("R/path/to/file.R")` before
  committing; do not lint otherwise-unchanged files.
- **One function per file** in `R/`, filename matches function name.
  Extract reusable helpers out of workflow scripts into their own
  files.
- **Markdown syntax in roxygen comments** — backticks, `[text](url)`,
  etc. — so when the eventual package migration enables
  `Roxygen: list(markdown = TRUE)` the existing comments render
  correctly with no rewrites.
- **Semantic line breaks** in markdown (`CLAUDE.md`, `NEWS.md`,
  `dev/*.md`, READMEs) — one line per sentence or clause. Apply on
  new and edited content; reflow existing prose opportunistically,
  not retroactively.

Also restructured the Style section into subsections ("Coding style",
"File organization", "Linting", "Markdown", "NEWS.md", "Branching")
and rewrote the existing prose with semantic line breaks.

Branching policy: work on `main` for now; revisit if collaboration
grows. No issue-first requirement for proposed changes.

Created top-level `NEWS.md` as the user-facing changelog. Format
matches BirdFlowR (setext `===` date headings, asterisk bullets with
4-space hanging indent, backticks around function names), but uses
`YYYY-MM-DD` headings instead of version numbers since this repo
isn't versioned. First entry covers today's project-setup work and
the recent `lidar/02.R` restructuring commits.

Relationship to `dev/worklog.md`: NEWS is terser (highlights only);
worklog stays as the file-by-file dev record.

### Adopt tidyverse style guide (with project deviations)

Expanded the `## Style` section in `CLAUDE.md` to point at the
[tidyverse style guide](https://style.tidyverse.org/) as the project's
baseline. Documented three project-specific deviations that win when
they conflict with tidyverse:

- 3-space indent (per `salt-marsh-work.Rproj` and existing `R/` files,
  not the tidyverse default of 2).
- Base R `|>` pipe, not magrittr `%>%`.
- Roxygen-style function docs preserved even though the repo isn't a
  package, to keep the eventual package migration cheap.

Also enumerated the most load-bearing tidyverse rules inline (naming,
assignment, strings, spacing, line length, comments, function
structure, `TRUE`/`FALSE` over `T`/`F`, etc.) so they're visible
without leaving CLAUDE.md. No existing files were reformatted — new
code will adopt the style, and old code gets reformatted when
otherwise edited.

### Draft lidar work plan

Wrote `dev/work_plan.md` covering the two lidar goals: (1) DTM
estimation validated against ECPs and (2) a multi-band
percent-of-returns vegetation-strata raster. Phase 0 = small
cleanups + helper extraction from `lidar/02.R` into `R/`; Phase 1 =
finish `evaluate_dtm()` and add `lidar/03_evaluate_dtm.R`; Phase 2 =
add `R/rasterize_strata.R` and `lidar/04_vegetation_strata.R`;
Phase 3 = roll out to other sites with ECP coverage.

Locked-in decisions: stay on `rr` (no ECPs for `nor`); keep the 4
hand-picked CSF combos for first round; skip logger floor points; no
date matching; strata output is percent of returns; no field veg
validation (downstream model is pseudo-validation); DTM stats reported
overall + by ECP `type`.

### Add CLAUDE.md

Wrote `CLAUDE.md` at the repo root documenting the repository's nature
(exploratory R, not a package), the two pipelines (hydrology and lidar)
and their key driver scripts and shared functions, data conventions
(including the site-code casing discrepancy: `RED` ↔ `rr`), and the
expected ad-hoc workflow (source `R/*.R`, run numbered scripts from
project root). Used `init` skill instructions; no other code touched.

### Set up dev/ convention

Opted this repo into the `dev/` worklog convention per the user's
global instructions. Created:

- `dev/work_plan.md` — placeholder header, no active plan.
- `dev/worklog.md` — this file.

No `.Rbuildignore` / `MANIFEST.in` / equivalent exclusion was needed —
this repo is not a package and has no published-artifact build step,
so `dev/` is simply tracked in git alongside the rest of the source.
