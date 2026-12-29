---
output:
  word_document: default
  html_document: default
---
# Hydrology Modeling for EPA Final Report

Approach

* Data cleanup and elevation adjustment  
* Calculating metrics  
* Regression against elevation and ponding  
* Regression against predicted vegetation classes

## Adjusting elevation based on high tide water surface

We assessed and corrected for errors in deployed water logger
elevations by comparing each logger’s predicted water surface
elevation (WSE) at the highest, high tides to a consensus WSE
across all loggers. The assumption is that the WSE would be uniform
across each site at the highest tides, and therefore that consistent
discrepancies are caused by an error in the recorded logger elevation
or a miscalibration of the loggers, that can be corrected by adjusting
the logger elevations.

We first used a subset of the five lowest elevation loggers, those
that are consistently under water, to identify common high tides.
For each logger, high tides were identified as local maxima in its
depth record at least two hours apart, keeping up to the two highest
such peaks per calendar day (matching the semidiurnal tide cycle),
and if at least three of those same five loggers agreed on the time of the
local maximum we considered it a high tide. Candidate high tides less
than eight hours apart were treated as duplicate detections of the same
tide and dropped, and gaps notably longer than the typical 12-hour,
25-minute tidal cycle were flagged for review. For each high tide we
used the high tide reading as well as two readings before and after for
a total of five different times over a 40 minute period.
We then filtered all of these observations across many high tides
to just the subset that reached at least 90% of the elevation of the
highest observed tide. This eliminated lower high tides where
empirically there seemed to be less consistency among the loggers.

Across this set of highest high tides we then calculated a consensus
elevation across all loggers at each date-time. For each logger we
calculated the mean difference from the consensus (across times)
and the standard deviation in the difference. Finally, we considered
for recalibration only those loggers with at least 10 retained common
high tides, and where the absolute mean difference was at least 1.5
times the standard deviation. These were loggers that were consistent
in their bias across multiple observations.

Finally we mapped both the mean difference and the standard deviation
and looked for areas where real differences in high tide height
might explain the observed pattern. These were areas where multiple
nearby loggers predicted a lower water surface elevation and it
felt subjectively possible that the area could be lower due to being
high in the tideshed or behind a tidal restriction. These loggers
were excluded from the elevation calibration to avoid erasing real
differences. For the loggers that met the 10-high-tide / 1.5 absolute
mean difference / standard deviation thresholds and were not excluded
due to plausible real biases we adjusted the elevation by the mean
difference to correct for the apparent bias.

During this process we also rejected entirely some loggers either
because of field notes that indicated issues e.g. “port clogged with
mud” or because analysis of the logger’s data raised issues that
suggested the logger wasn’t functioning properly (e.g. substantial
negative depths after calibrating the data to the barometric pressure
logger).

## Calculating Metrics

We calculated six metrics for the retained loggers across the five
sites. Three were calculated with the VulnToolkit R package and three
with base R's `quantile()` function. A logger reading of 0.02 m or
more was treated as inundated, and negative depths (sensor noise) were
truncated to 0 before any metric was calculated. They are as follows:

| Metric | Description | Units | Calculated with |
|:-------|:-------------|:------|:-----------------|
| `Proportion_Time_Inundated` | Proportion of time the logger was inundated | unitless (0-1) | `VulnToolkit::fld.dur()` |
| `Median_Time_Inundated` | Median duration of individual inundation events | hours | `VulnToolkit::dur.events()` |
| `Median_Inundation_Level` | Median height of the water surface above sea level, among inundated times | m above sea level | `VulnToolkit::fld.depth()` |
| `Percentile_80_Depth` | 80th percentile of logger depth, across all times (wet or dry) | m, relative to the logger | base R `quantile()` |
| `Percentile_95_Depth` | 95th percentile of logger depth, across all times (wet or dry) | m, relative to the logger | base R `quantile()` |
| `Wet_75_Percentile_Depth` | 75th percentile of logger depth, among inundated times only | m, relative to the logger | base R `quantile()` |

*Table. The six inundation metrics calculated for every retained
logger. `Percentile_80_Depth` and `Median_Inundation_Level` were later
dropped before regression analysis (see "Comparison with Vegetation
Classification" below); the remaining four are used throughout the rest
of this report.*

## Regression Against Elevation and Ponding

For each of the five sites, we fit a separate linear regression of
each of four inundation metrics (proportion of time inundated, median
duration of inundation events, 75th percentile wet depth, and 95th
percentile depth) against ground elevation. At each site we also fit
a second candidate model adding
sink-fill depth as a second predictor, to test whether it explained
inundation patterns beyond elevation alone. Sink-fill depth is the
depth required to fill any depressions in the landscape; we included
it as an index of ponding potential which might cause depressed areas
in the platform to retain water after the tide had receded.

### Why sink-fill depth was dropped

Across all 20 site-by-metric fits, the sink-fill coefficient was never a statistically significant
predictor (p-values ranged from 0.12 to 0.92). In the two cases where
adding it nominally improved the Akaike Information Criterion (AIC),
the improvement was either marginal or an artifact: Peggotty Beach's 95th
percentile depth model's AIC improved by only 0.55; and Essex Bay's 75th percentile wet depth model had rows with missing
sink-fill measurements that were dropped from the two-predictor
fit, making the AIC comparison inappropriate.

On this basis we adopted the elevation-only model as the final model
for every site and metric, including the raster predictions
described below. The full set of models we fit, including the
sink-fill candidates, is reported in the appendix for completeness.

### Final models

| Site Name | Site | Response | Adj. R2 | R2 | Elevation p |
|:----------|:-----|:---------|:--------|:---|:------------|
| Essex Bay | ess | Median_Time_Inundated | 0.86 | 0.86 | < 0.001 |
| Essex Bay | ess | Percentile_95_Depth | 0.81 | 0.82 | < 0.001 |
| Essex Bay | ess | Proportion_Time_Inundated | 0.93 | 0.93 | < 0.001 |
| Essex Bay | ess | Wet_75_Percentile_Depth | 0.93 | 0.93 | < 0.001 |
| Peggotty Beach, Scituate | peg | Median_Time_Inundated | 0.12 | 0.14 | 0.002 |
| Peggotty Beach, Scituate | peg | Percentile_95_Depth | 0.59 | 0.60 | < 0.001 |
| Peggotty Beach, Scituate | peg | Proportion_Time_Inundated | 0.07 | 0.09 | 0.015 |
| Peggotty Beach, Scituate | peg | Wet_75_Percentile_Depth | 0.19 | 0.20 | < 0.001 |
| Red River | rr | Median_Time_Inundated | 0.79 | 0.80 | < 0.001 |
| Red River | rr | Percentile_95_Depth | 0.84 | 0.84 | < 0.001 |
| Red River | rr | Proportion_Time_Inundated | 0.79 | 0.80 | < 0.001 |
| Red River | rr | Wet_75_Percentile_Depth | 0.93 | 0.93 | < 0.001 |
| Wellfleet Bay | wel | Median_Time_Inundated | 0.67 | 0.68 | < 0.001 |
| Wellfleet Bay | wel | Percentile_95_Depth | 0.77 | 0.78 | < 0.001 |
| Wellfleet Bay | wel | Proportion_Time_Inundated | 0.84 | 0.84 | < 0.001 |
| Wellfleet Bay | wel | Wet_75_Percentile_Depth | 0.91 | 0.91 | < 0.001 |
| Westport | wes | Median_Time_Inundated | -0.01 | 0.00 | 0.621 |
| Westport | wes | Percentile_95_Depth | 0.73 | 0.74 | < 0.001 |
| Westport | wes | Proportion_Time_Inundated | 0.22 | 0.24 | < 0.001 |
| Westport | wes | Wet_75_Percentile_Depth | 0.51 | 0.52 | < 0.001 |

*Table 1. Final, elevation only models, for each site and metric.*

Elevation was a highly significant predictor of all four metrics at
Essex Bay, Red River, and Wellfleet Bay (adjusted R<sup>2</sup> from
0.67 to 0.93), and of 95th percentile depth at Peggotty Beach and
Westport (adjusted R<sup>2</sup> of 0.59 and 0.73, respectively).
Elevation explained relatively little variation in proportion of time
inundated and median duration of inundation at Peggotty Beach
(adjusted R<sup>2</sup> of 0.07 and 0.12) and was not a significant
predictor of median duration of inundation at Westport at all (p =
0.62).

Peggotty Beach's weak elevation relationships are largely explained
by a cluster of loggers positioned high in the tideshed. During
elevation recalibration (see "Adjusting elevation..." above), 11
loggers at Peggotty Beach's first deployment, and two more in a later
deployment, showed a consistent elevation bias judged to be a real
feature of their position rather than a logger error, and so were
excluded from recalibration. Refitting the elevation-only models
without this cluster substantially improves two of the three weak
metrics (proportion of time inundated: adjusted R<sup>2</sup> 0.07 to
0.49; median duration of inundation: 0.12 to 0.26). The published
models above retain all loggers, since this was a diagnostic check
rather than a model-selection decision.

At Westport, elevation explained no significant variation in median
duration of inundation (p = 0.62), the only such case among all 20
site/metric fits. Westport's loggers span the narrowest
elevation range of any site (0.44 m vs. 0.48-1.06 m elsewhere), and
event duration is inherently more sensitive to local drainage than
elevation alone; the two together likely push an already-marginal
relationship below significance.

### Predicting metrics across each site

For every site and metric, we used the elevation-only model
to predict that metric across the entire site footprint from a
bare-earth elevation raster, producing a continuous map of predicted
inundation for each metric. Because these predictions extrapolate
beyond the range of elevations sampled by loggers, we also produced a
binary raster marking, cell by cell, whether the prediction was an
extrapolation.

This flag does not guarantee that the extrapolated prediction is
accurate or even reasonable. For example, at Red River the
proportion-of-time-inundated predictions include values outside the
valid \[0, 1\] range, including
in some cells that were not flagged as extrapolated (about 31% of the
site's cells were flagged, but out-of-range predictions were not
limited to that 31%). Predicted values outside a metric's valid range
should be interpreted with this caveat in mind rather than taken at
face value.

![Predicted 95th percentile depth across all five sites, with a locus map](predicted-maps-Percentile_95_Depth.png)

**Figure.** Predicted 95th percentile depth (m, relative to each
site's logger datum) across all five site footprints, from the
elevation-only model; the sixth panel shows where the five sites
are located. Color is shared across all five site panels, so
magnitudes are directly comparable site to site; a few extreme
cells are squished to the scale's endpoints rather than stretching
it. Negative predicted depths \-\- a minority of cells at every site,
and not of much interest on their own \-\- are shown as a flat beige
rather than graded blue, so the full blue gradient is devoted to the
zero-to-max range where most of the variation actually is. The
stippled overlay marks cells flagged as extrapolated \-- elevations
outside the range sampled by that site's loggers \-- which tend to
follow tidal creek channels and other landscape features not well
represented in the logger network, and overlap substantially with
the negative-depth areas. Maps for the other three metrics, and
standalone single-site versions of all four metrics, are in Appendix
A2.

### Comparison with Vegetation Classification

We compared the four retained metrics against the three vegetation
classes predicted by U-Net modeling: Low marsh, Intermediate marsh,
and High marsh. Before conducting regression analysis, we dropped
two metrics. We dropped the 80th percentile depth metric because many
loggers were not submerged at least 80% of the time and thus were
assigned a zero, leveling out real differences among the loggers'
inundation patterns and making this metric not very informative. We
also dropped the median inundation level metric because it was
correlated with the 75th percentile wet depth metric (R = 0.96); of
the two, we dropped the one based on absolute elevation, which we
felt was less relevant to vegetation than inundation measured
relative to the surface \- what vegetation experiences.

With the remaining four metrics we used linear regression across all
five sites to predict each metric value from the vegetation class,
while including site as a fixed effect to account for differences among
sites. We used a false-discovery-rate (Benjamini-Hochberg) adjustment
to account for multiple tests, and for each metric where there was a
significant relationship we tested for significant differences among
vegetation classes using Tukey-adjusted pairwise comparisons.

For three metrics: proportion of time inundated, 75th percentile wet
depth, and 95th percentile depth, we found significant differences.
For two of these, all three vegetation classes differed
significantly, while for one, proportion of time inundated, the only
significant difference was between the low and high marsh classes.

In each of the three significant metrics, low marsh loggers
showed the most inundation and high marsh loggers the least, with
intermediate marsh in between. The gradient was complete (all three
pairwise contrasts significant) for both depth metrics: low marsh
ran roughly 0.05 to 0.15 m deeper than intermediate or high marsh,
and intermediate marsh roughly 0.05 to 0.06 m deeper than high
marsh. For proportion of time inundated the same direction held, but
only the low-versus-high contrast cleared significance after adjustment
(low marsh loggers were inundated about seven percentage points more
of the time than high marsh loggers); the low-versus-intermediate
and intermediate-versus-high gaps were smaller and not statistically
distinguishable from zero. Median duration of inundation events showed
no relationship with vegetation class at all.

| Metric | N | Df | Res. Df | F | p | p (FDR) |
|:-------|--:|---:|--------:|--:|--:|--------:|
| Proportion of Time Inundated | 207 | 2 | 200 | 3.78 | 0.025 | 0.033 |
| Median Duration of Inundation Events (hours) | 205 | 2 | 198 | 0.02 | 0.976 | 0.976 |
| 75th Percentile Wet Depth (m) | 205 | 2 | 198 | 21.86 | < 0.001 | < 0.001 |
| 95th Percentile Depth (m) | 207 | 2 | 200 | 29.69 | < 0.001 | < 0.001 |

*Table 2. `lm(metric ~ veg_class + Site)`: nested F-test for
veg_class, adjusted for Site; p (FDR) is Benjamini-Hochberg-adjusted
across the four metrics.*

![Four inundation metrics by vegetation class, pooled across sites](regression-figure.png)

**Figure.** Four inundation metrics by vegetation class (Low,
Intermediate, High marsh), with loggers pooled across five
salt-marsh sites (loggers sited in open water or water features are
excluded). Each panel is a sina plot for one metric \-\- proportion
of time inundated, median duration of individual inundation events,
75th-percentile depth during wet periods, and 95th-percentile depth
(including dry periods) \-\- with a black crossbar marking each class's
median. Brackets mark vegetation-class pairs with a statistically
significant difference (`*` p < 0.05, `**` p < 0.01, `***` p < 0.001,
Tukey-adjusted), drawn only for metrics whose overall vegetation-class
effect was significant after a false-discovery-rate correction across
the four metrics; median duration of inundation events showed no
significant effect and has no brackets. Significance is assessed from
`lm(metric ~ veg_class + site)`, which treats site as a fixed effect
to account for systematic among-site differences \-\- because of this
adjustment, a pairwise difference can be significant even when the
pooled medians shown here look similar, if the two classes happen to
be unevenly distributed across sites with different baseline values (as
for 75th-percentile wet depth's intermediate-vs-high-marsh comparison).

![75th percentile wet depth by vegetation class, colored by site](supplementary-site-colored.png)

**Supplementary figure.** The same 75th-percentile wet-depth data
as above, with points colored and shaped by site instead of pooled,
and each site's own median shown as a colored bar (matching that
site's point color) instead of one pooled black bar, to show why the
intermediate-vs-high-marsh difference above is significant despite
similar pooled medians. `wes` (pink), which supplies most of the
`Intermediate marsh` points, sits at a middling depth for this metric
at every class; `peg` (orange), which supplies most of the `High marsh`
points, runs comparatively deep at every class. Within any single site,
`Intermediate marsh` reads deeper than `High marsh` (most clearly in
`ess`, `peg`, and `rr`) \-\- but pooling classes that draw unevenly
from sites with different baseline depths cancels out most of that
gap in the raw medians.

## Discussion

### Synthesis across the two regressions

Elevation is the dominant explanatory variable in both analyses.
The per-site elevation-only models explain most of the variation in
depth and inundation metrics at four of five sites (adjusted
R<sup>2</sup> 0.67 to 0.93 at Essex Bay, Red River, and Wellfleet
Bay; 0.59 and 0.73 for 95th percentile depth at Peggotty Beach and
Westport), and the vegetation-class regression shows the same
ordering \-\- Low marsh deeper and more inundated than Intermediate
marsh, which is in turn deeper and more inundated than High marsh
\-\- for every metric where vegetation class mattered at all. The
vegetation zonation most likely reflects the same elevation gradient
the per-site regressions quantify directly, rather than an
independent signal.

Median duration of inundation events is the one metric that is weak
or entirely absent in both analyses. It has the weakest elevation
fit of any metric at Peggotty Beach (adjusted R<sup>2</sup> 0.12)
and is the only metric with no significant elevation relationship at
all, at Westport (p = 0.62); it is also the only metric with no
relationship to vegetation class whatsoever (Table 2). Two
independent analyses agreeing that this metric is not driven by
elevation, or by the elevation-correlated vegetation zonation, is
stronger evidence than either result alone that something else \--
local drainage, proximity to a tidal creek, or tidal asymmetry \--
governs how long an individual inundation event lasts.

### Limitations

The raster predictions extrapolate into a meaningful share of each
site's footprint: roughly 24% to 35% of cells per site are flagged
as extrapolated, concentrated along tidal creek channels and other
landscape features the logger network did not sample well. The flag
is a per-predictor marginal check, not a guarantee of reliability \--
at Red River some proportion-of-time-inundated predictions fall
outside the valid \[0, 1\] range even in cells that were not
flagged. Anyone using the rasters quantitatively, rather than just
for visual pattern, should treat both flagged and unflagged cells
with this caveat in mind.

Logger placement was not designed to comprehensively sample each
site's full extent. In most sites and years, loggers were
distributed along several elevation-gradient transects within the
marsh, which left them somewhat spatially clustered rather than
spread evenly across the footprint. At Peggotty Beach, for example,
the predicted-metric maps include areas upslope of two roads that
likely restrict tidal flow to some degree, but no logger was placed
in either area, so predictions there rest entirely on extrapolation
from a logger network that never sampled a tidally-restricted
regime.

Model fit quality varies a great deal by site. Peggotty Beach's and
Westport's weaker fits were each traced to a specific cause \-\- a
cluster of loggers positioned high in the tideshed and excluded from
recalibration at Peggotty Beach, and the narrowest logger elevation
range of any site at Westport \-\- but in neither case was the
retained model changed to address it, since both were diagnostic
findings rather than grounds for a different model specification.
Predictions at these two sites, especially for proportion of time
inundated and median duration of inundation, warrant more caution
than at the other three.

The retained models are elevation-only. Sink-fill depth, included as
an index of ponding potential, was never a significant predictor
(p-values from 0.12 to 0.92 across all 20 fits), so any local
drainage or micro-topographic effect it might have captured is not
represented here. Separately, Peggotty Beach and Westport each
combine two deployment seasons of loggers; a deployment-date
covariate was tested at Westport as a possible source of
unexplained variation and found inconclusive (it improved three of
four metrics but not the one metric that was actually weak), so it
was not pursued further and is not part of any retained model.

The vegetation-class regression depends on a single predicted
(U-Net) classification map per site and pools across sites with site
as a fixed effect, rather than modeling a separate vegetation
relationship per site. As the supplementary figure shows,
vegetation classes are unevenly distributed across sites with
different baseline depths, so a pooled sina plot can look
misleading on its own \-\- the site-adjusted regression result,
not an eyeball read of pooled medians, is what should be trusted for
significance. Loggers are also not distributed evenly among
vegetation classes within a given site, an artifact of the same
transect-based placement noted above, so a site's per-class sample
sizes can be quite unequal even before pooling across sites.

## Appendix

### A1. Full elevation / sink-fill model table

Both candidate models (elevation alone, and elevation plus sink-fill
depth where available) for every site and metric, ordered within
each site/metric by AIC. See "Why sink-fill depth was not retained"
above for why the elevation-only model (bolded by row order where it
is the lower-AIC fit) was adopted everywhere despite AIC occasionally
favoring the two-predictor fit.

| Site Name | Site | Response | Predictors | AIC | Adj. R2 | R2 | Intercept | Elevation | Elevation p | Fill-height | Fill-height p |
|:----------|:-----|:---------|:-----------|:----|:--------|:---|:----------|:----------|:------------|:------------|:--------------|
| Essex Bay | ess | Median_Time_Inundated | Elevation | 2.2 | 0.86 | 0.86 | 7.429 | -4.126 | < 0.001 | | |
| Essex Bay | ess | Median_Time_Inundated | Elevation + fill_height | 5.0 | 0.83 | 0.85 | 8.038 | -4.585 | < 0.001 | -9.127 | 0.156 |
| Essex Bay | ess | Percentile_95_Depth | Elevation | -72.7 | 0.81 | 0.82 | 0.985 | -0.653 | < 0.001 | | |
| Essex Bay | ess | Percentile_95_Depth | Elevation + fill_height | -54.2 | 0.81 | 0.83 | 0.973 | -0.643 | < 0.001 | 1.155 | 0.380 |
| Essex Bay | ess | Proportion_Time_Inundated | Elevation | -148.8 | 0.93 | 0.93 | 0.415 | -0.257 | < 0.001 | | |
| Essex Bay | ess | Proportion_Time_Inundated | Elevation + fill_height | -109.6 | 0.92 | 0.93 | 0.404 | -0.249 | < 0.001 | 0.462 | 0.140 |
| Essex Bay | ess | Wet_75_Percentile_Depth | Elevation + fill_height | -115.5 | 0.99 | 0.99 | 1.190 | -0.756 | < 0.001 | 0.171 | 0.437 |
| Essex Bay | ess | Wet_75_Percentile_Depth | Elevation | -103.1 | 0.93 | 0.93 | 1.072 | -0.660 | < 0.001 | | |
| Peggotty Beach, Scituate | peg | Median_Time_Inundated | Elevation | 129.0 | 0.12 | 0.14 | 3.579 | -1.593 | 0.002 | | |
| Peggotty Beach, Scituate | peg | Median_Time_Inundated | Elevation + fill_height | 129.1 | 0.14 | 0.16 | 3.314 | -1.420 | 0.006 | 15.864 | 0.176 |
| Peggotty Beach, Scituate | peg | Percentile_95_Depth | Elevation + fill_height | -190.9 | 0.60 | 0.61 | 0.686 | -0.447 | < 0.001 | 1.736 | 0.120 |
| Peggotty Beach, Scituate | peg | Percentile_95_Depth | Elevation | -190.4 | 0.59 | 0.60 | 0.715 | -0.466 | < 0.001 | | |
| Peggotty Beach, Scituate | peg | Proportion_Time_Inundated | Elevation | -122.7 | 0.07 | 0.09 | 0.349 | -0.193 | 0.015 | | |
| Peggotty Beach, Scituate | peg | Proportion_Time_Inundated | Elevation + fill_height | -120.9 | 0.06 | 0.09 | 0.337 | -0.185 | 0.024 | 0.711 | 0.701 |
| Peggotty Beach, Scituate | peg | Wet_75_Percentile_Depth | Elevation | -154.9 | 0.19 | 0.20 | 0.580 | -0.248 | < 0.001 | | |
| Peggotty Beach, Scituate | peg | Wet_75_Percentile_Depth | Elevation + fill_height | -153.4 | 0.18 | 0.21 | 0.562 | -0.236 | < 0.001 | 1.052 | 0.471 |
| Red River | rr | Median_Time_Inundated | Elevation | 41.8 | 0.79 | 0.80 | 6.604 | -7.000 | < 0.001 | | |
| Red River | rr | Median_Time_Inundated | Elevation + fill_height | 43.5 | 0.78 | 0.80 | 6.574 | -6.904 | < 0.001 | -17.871 | 0.608 |
| Red River | rr | Percentile_95_Depth | Elevation | -120.5 | 0.84 | 0.84 | 0.451 | -0.642 | < 0.001 | | |
| Red River | rr | Percentile_95_Depth | Elevation + fill_height | -115.2 | 0.83 | 0.85 | 0.453 | -0.642 | < 0.001 | -2.480 | 0.381 |
| Red River | rr | Proportion_Time_Inundated | Elevation | -112.5 | 0.79 | 0.80 | 0.458 | -0.625 | < 0.001 | | |
| Red River | rr | Proportion_Time_Inundated | Elevation + fill_height | -106.9 | 0.78 | 0.80 | 0.456 | -0.615 | < 0.001 | -2.951 | 0.360 |
| Red River | rr | Wet_75_Percentile_Depth | Elevation | -161.1 | 0.93 | 0.93 | 0.399 | -0.486 | < 0.001 | | |
| Red River | rr | Wet_75_Percentile_Depth | Elevation + fill_height | -159.1 | 0.92 | 0.93 | 0.399 | -0.485 | < 0.001 | -0.233 | 0.860 |
| Wellfleet Bay | wel | Median_Time_Inundated | Elevation | 42.0 | 0.67 | 0.68 | 4.859 | -2.379 | < 0.001 | | |
| Wellfleet Bay | wel | Median_Time_Inundated | Elevation + fill_height | 43.8 | 0.64 | 0.67 | 4.897 | -2.406 | < 0.001 | -1.083 | 0.921 |
| Wellfleet Bay | wel | Percentile_95_Depth | Elevation | -78.1 | 0.77 | 0.78 | 0.884 | -0.523 | < 0.001 | | |
| Wellfleet Bay | wel | Percentile_95_Depth | Elevation + fill_height | -77.6 | 0.80 | 0.81 | 0.932 | -0.558 | < 0.001 | -0.682 | 0.694 |
| Wellfleet Bay | wel | Proportion_Time_Inundated | Elevation | -142.8 | 0.84 | 0.84 | 0.434 | -0.246 | < 0.001 | | |
| Wellfleet Bay | wel | Proportion_Time_Inundated | Elevation + fill_height | -139.3 | 0.84 | 0.85 | 0.450 | -0.258 | < 0.001 | -0.356 | 0.601 |
| Wellfleet Bay | wel | Wet_75_Percentile_Depth | Elevation | -120.9 | 0.91 | 0.91 | 0.901 | -0.466 | < 0.001 | | |
| Wellfleet Bay | wel | Wet_75_Percentile_Depth | Elevation + fill_height | -115.9 | 0.90 | 0.91 | 0.915 | -0.477 | < 0.001 | -0.481 | 0.620 |
| Westport | wes | Median_Time_Inundated | Elevation | 877.4 | -0.01 | 0.00 | 89.364 | -145.644 | 0.621 | | |
| Westport | wes | Median_Time_Inundated | Elevation + fill_height | 879.3 | -0.03 | 0.00 | 87.048 | -136.849 | 0.647 | -851.017 | 0.792 |
| Westport | wes | Percentile_95_Depth | Elevation | -246.8 | 0.73 | 0.74 | 0.590 | -0.895 | < 0.001 | | |
| Westport | wes | Percentile_95_Depth | Elevation + fill_height | -246.5 | 0.73 | 0.74 | 0.588 | -0.886 | < 0.001 | -0.913 | 0.211 |
| Westport | wes | Proportion_Time_Inundated | Elevation | -100.0 | 0.22 | 0.24 | 0.609 | -0.891 | < 0.001 | | |
| Westport | wes | Proportion_Time_Inundated | Elevation + fill_height | -98.3 | 0.21 | 0.24 | 0.606 | -0.879 | < 0.001 | -1.094 | 0.618 |
| Westport | wes | Wet_75_Percentile_Depth | Elevation | -283.1 | 0.51 | 0.52 | 0.387 | -0.428 | < 0.001 | | |
| Westport | wes | Wet_75_Percentile_Depth | Elevation + fill_height | -282.5 | 0.52 | 0.53 | 0.385 | -0.421 | < 0.001 | -0.656 | 0.238 |

*Table A1. Full per-model coefficients, AIC, and fit statistics for
both candidate predictor sets, all five sites, all four metrics.*

### A2. Predicted-metric raster maps

The main text's figure shows one metric (95th percentile depth)
across all five sites. The same five-site layout for the other
three retained metrics is below, for the full report's author to
draw on if additional maps are wanted.

![Predicted proportion of time inundated across all five sites](predicted-maps-appendix-Proportion_Time_Inundated.png)

**Appendix figure A2.1.** Predicted proportion of time inundated,
all five sites; stippling follows the same convention as the
main-text figure. This metric's valid range is \[0, 1\], but
extrapolated predictions can fall outside it in both directions (see
"Predicting metrics across each site" above): values below 0 are
shown as the same flat beige as negative depth in the main-text
figure, and values above 1 as a flat, very dark navy \-\- visibly
darker than the top of the normal blue ramp \-\- so both over- and
under-prediction read as distinct flags rather than blending into
the ordinary color scale. Westport's large dark-navy area reflects
its weak elevation fit for this metric (see "Discussion" above).

![Predicted median duration of inundation events across all five sites](predicted-maps-appendix-Median_Time_Inundated.png)

**Appendix figure A2.2.** Predicted median duration of inundation
events (hours), all five sites. Negative predicted durations are not
physically meaningful and are shown as the same flat beige used for
negative depth elsewhere in this appendix. The color scale's upper
end is set from Essex Bay, Peggotty Beach, Red River, and Wellfleet
Bay only; Westport is excluded from that calculation because its
elevation model for this metric is not statistically significant (p
= 0.62, Table 1) and its extrapolated predictions reach implausible
values (up to roughly 150 hours) that would otherwise compress the
other four sites' real variation into a sliver of the scale.
Westport's own panel still renders against this tighter scale, so
most of it reads as the ramp's darkest color \-\- a visual flag that
its predictions here are not reliable, consistent with the
Discussion above.

![Predicted 75th percentile wet depth across all five sites](predicted-maps-appendix-Wet_75_Percentile_Depth.png)

**Appendix figure A2.3.** Predicted 75th percentile wet depth (m),
all five sites. As with the other depth metric, negative predicted
values are not physically meaningful (this metric is only defined
during inundation) and are shown as the same flat beige.

![Predicted 95th percentile depth across all five sites](predicted-maps-appendix-Percentile_95_Depth.png)

**Appendix figure A2.4.** Predicted 95th percentile depth (m), all
five sites \-\- the same metric as the main-text figure, without the
locus-map panel.

Standalone PNGs for all twenty site/metric combinations (including
the five shown in the main-text figure) are under
`inundation_metrics/predicted_maps/`.
