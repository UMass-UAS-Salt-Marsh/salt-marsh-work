# Making a per-site hydrology QGIS project

How we built `rr_hydrology.qgz` by cloning and re-pathing
`peg_hydrology.qgz`, written up so a fresh session can repeat this
for another site without re-deriving the approach. This is a manual,
scripted-edit process -- there's no function or driver script for
it, and it isn't part of the R package.

## Background

Each site's hydrology QGIS project lives at
`{sites_data_root}/{site}/hydrology/{site}_hydrology.qgz` and bundles
the layers useful for reviewing sink-fill output and digitizing
breach lines (see `dev/breach_roads.md`): the footprint, breach
lines, the filled DTM and fill-height rasters, the recalibrated
logger points, and (as optional context, off by default) an
orthophoto.

A `.qgz` file is just a zip archive. It contains the project's `.qgs`
(an XML file) plus any small supporting resources QGIS bundled in
(e.g. a `*_styles.db` SQLite file with a random name -- a style
library, unrelated to any specific layer's rendering, safe to copy
through unchanged).

The cheapest way to build a new site's project is to clone an
existing one and re-point every path inside it, rather than build one
from scratch in QGIS. This doc describes that cloning process, done
for `peg` -> `rr`.

## Tooling note: use Python, not R, for the text/zip work

R (via `Rscript`, this environment's install) was unreliable for this
task -- plain `readLines()` on the ~220 KB `.qgs` file segfaulted, as
did `ls("package:...")` and `tools::Rd_db()` calls made in the same
session for an unrelated check. These aren't core-R features this
doc depends on, so don't spend time debugging them; just do the
text-substitution and zip-building work in Python instead, which
handled all of this without issue.

This environment has no `python`/`python3` on `PATH` in Git Bash, but
a real interpreter is installed -- call it by full path:

```
"/c/Program Files/Python311/python"
```

There's also no `zip` CLI available in Git Bash -- build the `.qgz`
with Python's `zipfile` module instead of a shell `zip` command.

## Step 1: Extract the template project

```
mkdir -p /tmp/qgz_work && cd /tmp/qgz_work
unzip -o "U:/projects/uas_veg/sites/<template_site>/hydrology/<template_site>_hydrology.qgz"
```

This produces `<template_site>_hydrology.qgs` (the XML) and a
`*_styles.db` file. Leave the styles db untouched -- it gets copied
into the new archive as-is.

## Step 2: Find every place the template site is named

```
grep -n -i "<template_site_code>" <template_site>_hydrology.qgs
```

For `peg_hydrology.qgs` this turned up every occurrence across these
categories (expect the same categories for any site, though exact
counts/strings will differ):

1. **Footprint vector layer** -- `<datasource>` plus the matching
   `layer-tree-layer`/`legendlayer`/snapping-settings entries that
   repeat the same id/name token.
2. **Breach-lines layer** -- `./<site>_breaches.gpkg|layername=<site>_breaches`.
   This file does **not** need to exist yet for the project to be
   useful -- see "What NOT to do" below.
3. **Recalibrated logger CSV** -- `../water_logger/<date_deployed>/<site>_<date_deployed>_recalibrated.csv`.
4. **Inundation-metrics GeoPackage** -- appears three times: once in
   `layer-tree-layer`, once in the `<maplayer><datasource>`, and once
   more as an **absolute** path inside `<ProjectGpsSettings>`
   (`destinationLayerSource="U:/projects/.../<site>/water_logger/.../<site>_inundation_metrics.gpkg|..."`,
   plus a `destinationLayerName="..."` attribute on the same element).
   Don't miss the absolute-path copy -- it's easy to fix every
   relative path and still leave this one stale.
5. **Orthophoto layer** (optional context, `checked="Qt::Unchecked"`
   by default) -- a long relative path reaching up out of
   `sites_data_root` into the shared `to_file/UAS Data Collection/`
   tree. See Step 4.
6. **Sink-fill rasters** (`./sink_fill/fill_height_<ground_source>.tif`,
   `./sink_fill/filled_<ground_source>.tif`) -- these paths are
   **already site-generic** (relative, inside each site's own
   `hydrology/` folder) and need **no edit at all**. Don't go looking
   for a site token here; there isn't one.

Also check the project-level `<title>`/`projectname` attributes near
the top of the file -- empty in both the PEG and RR cases, so nothing
to fix, but confirm rather than assume.

## Step 3: Gather the new site's real paths before editing

Don't guess any of these -- look them up:

- **Deployment date(s)**: `ls {sites_data_root}/{site}/water_logger/`.
  A site can have more than one; pick the one whose recalibrated CSV
  and inundation-metrics GeoPackage you actually want in the project
  (normally the one `inundation_metrics/02_calculate_metrics_and_combine.R`
  has already produced output for).
- **Footprint file**: check `lidar/paths.yml`'s `site_footprint`
  overrides for the target site, or just
  `ls {sites_data_root}/{site}/site_footprint/`. **Format varies by
  site** -- some are GeoPackages (`PEG_footprint.gpkg`,
  `WES_footprint.gpkg`), most are shapefiles
  (`RR_100ac_Mask_27Mar23.shp`, etc.). A shapefile datasource has no
  `|layername=` suffix; a GeoPackage one does. Get this wrong and the
  layer won't open.
- **Recalibrated CSV / inundation-metrics GeoPackage**: confirm these
  already exist on disk for the chosen deployment date (they're
  produced by `inundation_metrics/02_calculate_metrics_and_combine.R`)
  -- `ls {sites_data_root}/{site}/water_logger/{date_deployed}/` and
  its `analysis/` subfolder.
- **Sink-fill rasters**: confirm
  `{sites_data_root}/{site}/hydrology/sink_fill/{filled,fill_height}_{ground_source}.tif`
  exist (from `inundation_metrics/01_sink_fill.R`). No path edit
  needed either way, but worth confirming the files are actually
  there.

## Step 4: Pick an orthophoto (low-stakes, don't overthink it)

The ortho layer is off by default and exists purely for visual
context, so this doesn't need to be exactly right.

1. Check `U:\projects\uas_veg\unity\pars\sites.txt` -- its `standard`
   column names a `<date>_<SITE>_<band>_Mica_Ortho.tif`-style file
   per site (ignore that row's own path prefix,
   `Original Raster/UAS Orthomosaic/<SITE>/...` -- that's a different
   mount/layout than the one this project file uses).
2. Find that same filename under
   `U:\projects\uas_veg\to_file\UAS Data Collection\<site's full name>\Orthos and DEMs <year>\<date>\<band>\`
   (full site names and folder structure are visible by listing
   `to_file/UAS Data Collection/`). The date embedded in the
   subfolder name and the date embedded in the filename don't always
   match each other exactly (a pre-existing quirk in how this data
   was filed, not something to fix) -- that's fine, just confirm the
   file exists at the path you construct.
3. If more than one candidate flight plausibly fits, any reasonable
   one is fine -- ask the user only if you want to, not because it
   blocks progress.

## Step 5: Do the substitution in Python

Read the `.qgs` as UTF-8 text, apply an **ordered list of exact
substring replacements**, and write the result back out. Exact
substrings, not a blanket "old site code -> new site code" find/replace
-- a few of these (footprint format, ortho filename) genuinely change
shape, not just spelling, and a naive token swap would produce a
path that looks plausible but doesn't exist.

Suggested order (each step's output can be a substring of a later
step's input, so do the broad one first):

1. Date: `<old_date_deployed>` -> `<new_date_deployed>` (global --
   this also updates it everywhere it's embedded inside other
   filename tokens, e.g. `<oldsite>_<old_date>_recalibrated`).
2. Footprint datasource, as one full-string replace covering the
   format change, e.g.:
   `../site_footprint/PEG_footprint.gpkg|layername=PEG_footprint`
   -> `../site_footprint/RR_100ac_Mask_27Mar23.shp`.
3. Orthophoto datasource, as one full-string replace (both the
   `layer-tree-layer source=` copy and the `<maplayer><datasource>`
   copy, with a single `.replace()` call since Python's `str.replace`
   replaces all occurrences by default).
4. The footprint's remaining id/name/layername token (whatever's left
   after step 2's exact datasource string is gone), e.g.
   `PEG_footprint` -> `RR_100ac_Mask_27Mar23` -- this sweeps up the
   `layer-tree-layer id=`/`name=`, the `<layername>` tag, the
   `legendlayer`/`legendlayerfile` entries, and the snapping-settings
   `id=`, all in one pass, since they all repeat the identical
   substring.
5. The orthophoto's remaining name/id token similarly, e.g.
   `3Aug23_PEG_Mid_Mica_Ortho` -> `26May22_RR_Low_Mica_Ortho`.
6. The recalibrated-CSV token (**after** step 1 has already turned
   the date portion of this string into the new date), e.g.
   `peg_2022_09_15_recalibrated` -> `rr_2022_09_15_recalibrated`.
7. The inundation-metrics token, e.g. `peg_inundation_metrics` ->
   `rr_inundation_metrics` -- this also covers the
   `destinationLayerName=` attribute in `<ProjectGpsSettings>`.
8. The breaches-layer token, e.g. `peg_breaches` -> `rr_breaches`.
9. The absolute-path site segment used only in
   `<ProjectGpsSettings destinationLayerSource=...>`, e.g.
   `sites/peg/` -> `sites/rr/` -- easy to miss since every other
   occurrence in the file is a relative path.

Print the occurrence count for each replacement as you go (a `0`
means that step's "old" string didn't match anything -- stop and
check why before continuing), and afterward search the result for any
remaining case-insensitive occurrence of the old site code. It should
come back empty.

## Step 6: Repackage into a `.qgz`

```python
import zipfile
with zipfile.ZipFile("<new_site>_hydrology.qgz", "w", zipfile.ZIP_DEFLATED) as zf:
    zf.write("<new_site>_hydrology.qgs", "<new_site>_hydrology.qgs")
    zf.write("<styles_db_filename>", "<styles_db_filename>")
```

Keep the styles db's original (random-looking) filename unchanged --
it isn't site-specific and nothing needs it renamed.

## Step 7: Verify before shipping it

1. **Every real datasource path actually resolves on disk** -- check
   each one with a plain file-existence test: footprint, orthophoto,
   recalibrated CSV, inundation-metrics GeoPackage, both sink-fill
   rasters.
2. **The breaches GeoPackage correctly does *not* exist** (unless the
   new site has already been breach-assessed and you're
   intentionally pointing at a real or deliberately-empty file --
   see `dev/breach_roads.md`). **Do not pre-create one** just to make
   the layer "valid" -- an empty, zero-feature breaches GeoPackage is
   a meaningful signal in this pipeline ("reviewed, no breach
   needed" -- see `read_road_breaches()`), and creating one here
   would falsely claim that review happened.
3. **No residual case-insensitive occurrence of the old site code**
   anywhere in the rewritten `.qgs`.
4. **The XML still parses** -- e.g.
   `python -c "import xml.etree.ElementTree as ET; ET.parse('x.qgs')"`.
5. Re-extract the **deployed** copy (not just your working copy) and
   repeat the parse check, as a sanity check that the copy/zip step
   itself didn't corrupt anything.

## Step 8: Clean up

Delete the temporary extraction directory and any scratch Python
scripts once the new `.qgz` is deployed and verified. Nothing from
this process needs to persist outside the repo/NAS.
