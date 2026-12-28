# Plan — road/culvert breaching before sink-fill

Addresses the `dev/backlog.md` entry "Burn flow lines under roads
before sink-filling" (lines 37-47).
`fill_sinks()` (`R/fill_sinks.R`) has no concept of roads/culverts —
a road crossing a ditch reads as a dam and sink-fill produces an
unrealistic upstream pond.
This plan adds a preprocessing step, run before `fill_sinks()`, that
manually lowers the DTM along user-specified breach lines.

Scope decision (revised — see "Revision history" below): breach
paths are digitized as a per-site **GeoPackage of line features**,
not a YAML point-pair list.
Each feature must be a single straight segment (exactly two
vertices, one part) — multiple separate single-segment features in
one file are expected and fine whenever a site has more than one
crossing to breach, but a multi-vertex/multi-part line (an actual
multi-segment polyline) is rejected with an error rather than
silently handled, since `breach_roads()` only knows how to
interpolate a straight line between two endpoints.

## Part 1 — `breach_roads()`: the core raster function

Unchanged from the original plan — still a plain, file-I/O-free
raster function, decoupled from however the segments were sourced.

New file `R/breach_roads.R`, one function per file per convention.

### Signature

```r
breach_roads <- function(dtm,
                         segments,
                         all_touched = TRUE,
                         only_lower = TRUE,
                         sample_method = "bilinear") {
   ...
}
```

- `dtm` — a `terra::SpatRaster` (single-band), matching
  `fill_sinks()`'s and `sample_dtm()`'s existing convention for
  raster arguments.
- `segments` — a data frame (or matrix) with one row per breach,
  columns `x1, y1, x2, y2`, **already in `dtm`'s CRS/map units** —
  this function does no reprojection; that happens upstream, in
  `read_road_breaches()` (Part 2).
- `all_touched` — passed through to `terra::rasterize(...,
  touches = )`, terra's equivalent of GDAL's `ALL_TOUCHED`. Default
  `TRUE` so a line crossing a single-cell-wide road diagonally still
  breaches every cell it crosses, not just the cells on its Bresenham
  render path.
- `only_lower` — if `TRUE` (default), a touched cell's new elevation
  is `min(original, interpolated)`; the function never raises a
  cell.
- `sample_method` — method for `terra::extract()` at the two
  endpoints (`"bilinear"` default, matching `sample_dtm()`'s existing
  convention; `"simple"` also accepted).

### Algorithm

For each row in `segments`:

1. Sample `dtm` at `(x1, y1)` and `(x2, y2)` via
   `terra::extract(dtm, endpoints, method = sample_method)` to get
   `z1`, `z2` — this is the "code determines the z" part; the user
   only supplies the path.
2. Build a 2-vertex `terra::vect(..., type = "lines")` for the
   segment, in `dtm`'s CRS.
3. Rasterize it onto `dtm`'s grid with `terra::rasterize(line, dtm,
   touches = all_touched)` to get the set of touched cells.
4. For each touched cell, project its center onto the segment
   (point-to-segment-parameter projection, `t` clamped to `[0, 1]`)
   and linearly interpolate: `z = z1 + t * (z2 - z1)`.
5. Write the interpolated value back (via `pmin()` against the
   current value when `only_lower = TRUE`).

Segments are processed in order against a single working copy of
`dtm`, so overlapping breaches compose correctly under `only_lower`.

### Return value

A `terra::SpatRaster`, same extent/resolution/CRS as `dtm`, with
breach cells adjusted. No separate diagnostic raster (resolved — see
"Decision points," below: the existing `fill_sinks()` fill-height
output already serves this purpose).

### Example usage

```r
library(terra)

dtm <- rast(pathtools::get_path(
   "filled_ground_raster", site = "rr", ground_source = "usgs"
))

segments <- data.frame(
   x1 = c(123456.7, 123900.2),
   y1 = c(987654.3, 987100.5),
   x2 = c(123460.1, 123905.8),
   y2 = c(987658.9, 987104.1)
)
breached <- breach_roads(dtm, segments)
```

### Testing

`tests/testthat/test-breach_roads.R`:

- Small synthetic raster with a known breach segment; assert touched
  cells match the hand-computed linear interpolation.
- `all_touched = TRUE` vs. `FALSE` on a diagonal segment over a
  single-cell-wide ridge.
- `only_lower = TRUE` — a cell already lower than the interpolated
  line stays unchanged.
- Multiple overlapping segments — result doesn't depend on row
  order.

No NAS/WhiteboxTools dependency, so this one *can* have a real
automated test, not just a manual smoke test.

## Part 2 — GeoPackage-driven breach configuration

### File location

`{sites_data_root}/<site>/hydrology/<site>_breaches.gpkg` — a
sibling of the existing `sink_fill/` subdirectory under each site's
`hydrology/` folder. *(Your message said `.gpk`; GeoPackage's
standard extension is `.gpkg` — using that unless you meant something
else.)*

New templated entry in `inundation_metrics/paths.yml` (per-site, like
`sink_fill_dir`, not a plain path like `lidar/paths.yml`'s
`run_config` — this one varies by `site`):

```yaml
  road_breaches_file:
    template: "{@sites_data_root}/{site}/hydrology/{site}_breaches.gpkg"
    type: file
```

No YAML config file at all for this feature — the breaches file's
*presence* is the only signal. A site with no crossings to breach
simply has no `<site>_breaches.gpkg`.

### Reader — `read_road_breaches()`

New file `R/read_road_breaches.R`.

```r
read_road_breaches <- function(site, raster_crs) {

   path <- pathtools::get_path("road_breaches_file", site = site)

   if (!file.exists(path)) {
      warning(
         "read_road_breaches(): no breaches file for site '", site,
         "' (", path, ") -- proceeding without breaching. Check the ",
         "fill-height raster for implausible pooling behind roads to ",
         "decide whether this site needs breach lines."
      )
      return(NULL)
   }

   lines  <- sf::st_read(path, quiet = TRUE)
   coords <- sf::st_coordinates(lines)  # columns X, Y, L1 (, L2 if multipart)

   # Each feature (L1) must resolve to exactly one part (no L2 > 1)
   # and exactly two vertices -- a single straight segment.
   per_feature <- split(as.data.frame(coords), coords[, "L1"])
   bad <- vapply(per_feature, function(g) nrow(g) != 2L, logical(1))
   if (any(bad)) {
      stop(
         "read_road_breaches(): site '", site, "' has breach line(s) ",
         "with more than two vertices or more than one part ",
         "(feature(s): ", paste(names(per_feature)[bad], collapse = ", "),
         ") -- breach_roads() only supports single straight-segment ",
         "lines. Split multi-segment lines into separate ",
         "single-segment features in ", path, "."
      )
   }

   # Reproject using sf::st_transform(), not terra::project() --
   # matches sample_dtm()'s existing precedent (see its comment on
   # CRS-transfer reliability across terra versions).
   lines_proj <- sf::st_transform(lines, raster_crs)
   coords     <- sf::st_coordinates(lines_proj)

   segments <- do.call(rbind, lapply(
      split(as.data.frame(coords), coords[, "L1"]),
      function(g) data.frame(x1 = g$X[1], y1 = g$Y[1],
                             x2 = g$X[2], y2 = g$Y[2])
   ))
   rownames(segments) <- NULL
   segments
}
```

Returns `NULL` (after warning) when the file is absent, or a
`data.frame(x1, y1, x2, y2)` ready for `breach_roads()`, already
reprojected into `raster_crs`.

### Driver wiring — `inundation_metrics/01_sink_fill.R`

```r
ground <- resolve_ground_source(site, method = ground_source_method)

segments <- read_road_breaches(site, raster_crs = terra::crs(ground))
if (!is.null(segments)) {
   ground <- breach_roads(ground, segments)
}

fill_sinks(
   input              = ground,
   output             = pathtools::get_path(...),
   fill_height_output = pathtools::get_path(...)
)
```

A site with no breaches file runs exactly as it does today (warning
printed, no behavior change) — nothing blocks the existing six-site
loop.

### Testing

`tests/testthat/test-read_road_breaches.R`:

- Write a small temp GeoPackage (`sf::st_write()` to `tempfile(fileext
  = ".gpkg")`) with two single-segment `LINESTRING` features in a
  non-target CRS; assert the returned `segments` data frame has the
  right coordinates, correctly reprojected.
- Missing file → `expect_warning()`, returns `NULL`.
- A three-vertex `LINESTRING` feature → `expect_error()`.
- A `MULTILINESTRING` feature → `expect_error()`.

This test needs `pathtools::set_path_scheme()`/a temp
`sites_data_root` override, or can call `read_road_breaches()`'s
inner logic directly on a path rather than going through
`pathtools::get_path()` — worth deciding once we're writing the test,
not blocking on it now.

## Decision points — resolved this round

1. ~~Missing-site behavior~~ — **warning, not error.** A missing
   breaches file lets the driver proceed unbreached so the resulting
   fill-height raster shows implausible pooling behind undammed
   roads, which is the signal for "this site needs a breach line."
   A site that's been reviewed and genuinely has no crossings to
   breach is marked by creating `<site>_breaches.gpkg` as a valid but
   **empty** (zero-feature) GeoPackage instead of leaving it absent --
   `read_road_breaches()` distinguishes the two: missing file ->
   warning ("not yet assessed"); empty file -> message, not a warning
   ("assessed, no breach needed"). Both return `NULL`. See
   `dev/workplan.md`'s breach-assessment status table for which sites
   are in which state.
2. ~~Diagnostic raster~~ — **not needed.** The existing
   `fill_sinks()` fill-height output already serves as the
   before/after visual check; no separate output from
   `breach_roads()` itself.
3. ~~CRS assumption~~ — **resolved via GeoPackage input.**
   `read_road_breaches()` reads the file's native CRS and reprojects
   to the raster's CRS with `sf::st_transform()` before handing
   segments to `breach_roads()`, which stays CRS-agnostic/unitless.

## Open question

- Confirm `.gpkg` (not `.gpk`) as the file extension.

## Addendum — final footprint clip

Added after initial sign-off, per the user: as a final workflow step,
after breaching and filling are both done, clip the delivered rasters
to the site's footprint polygon so they don't extend past the
surveyed extent.

- New `R/crop_to_footprint.R`: `crop_to_footprint(raster, footprint)`
  -- `terra::crop()` + `terra::mask()`, accepting either in `raster`/
  `SpatVector` or a path to either. Reprojects `footprint` to
  `raster`'s CRS if they differ. No knowledge of sites/paths --
  file-I/O-free like `breach_roads()`.
- Driver wiring (`inundation_metrics/01_sink_fill.R`): after
  `fill_sinks()` writes `filled_ground_raster`/`fill_height_raster`,
  both are cropped/masked against `site_footprint` (resolved from
  `lidar/paths.yml`, via `pathtools::with_path_scheme()`, same
  pattern `resolve_ground_source()` already uses) and **overwritten
  in place** -- confirmed with the user: these paths are the
  canonical final product, not an intermediate, so there's no reason
  to keep an unclipped copy around. Written via a temp file + rename/
  copy rather than straight back to the same path, since terra/GDAL
  shouldn't be trusted to overwrite a file it's still reading from.

## Status

Implemented:

- `R/breach_roads.R`, `R/read_road_breaches.R`, `R/crop_to_footprint.R`.
- `inundation_metrics/paths.yml`: new `road_breaches_file` template.
- `inundation_metrics/01_sink_fill.R`: wired breach → fill → clip into
  the per-site loop.
- Tests: `tests/testthat/test-breach_roads.R`,
  `test-read_road_breaches.R`, `test-crop_to_footprint.R` -- full
  suite green (`devtools::load_all()` + `testthat::test_dir()`).
- Linted with `lintr::lint()` against this project's `.lintr`, no
  hits remaining.

Validated `read_road_breaches()` directly against the user's real
`peg_breaches.gpkg` (2 digitized features) while implementing, which
caught two real-world cases the original design missed:

- Both features were typed `MULTILINESTRING` with a single part each
  -- QGIS/GDAL commonly declares a line layer as "Multi" even when
  every feature in it is a single part. `read_road_breaches()` now
  accepts single-part `MULTILINESTRING` alongside plain `LINESTRING`,
  only rejecting features with more than one part.
- One feature had a duplicated trailing vertex (3 coordinates, the
  last two identical) -- almost certainly a double-click-to-end
  digitizing artifact, not a real second segment.
  `read_road_breaches()` now collapses consecutive duplicate vertices
  before checking segment count, so this is silently handled rather
  than rejected.

Both fixes are covered by new tests in
`tests/testthat/test-read_road_breaches.R`. With these fixes,
`read_road_breaches()` resolves `peg_breaches.gpkg` to two correct
segments.

Run live for `peg` (the full pipeline: `breach_roads()` +
`fill_sinks()` + footprint clip) -- see `dev/worklog.md`, 2026-12-21,
for the before/after numbers. `peg` is also wired into the fill-height
regression (Phase 4); the other five sites aren't yet -- see
`dev/workplan.md`'s breach-assessment status table and Phase 4 for
current scope.

## Revision history

- Original version: segments supplied directly as a point-pair data
  frame (no file format), plus a YAML config
  (`inundation_metrics/road_breaches.yml`) with a per-site
  `use_breaches: yes/no` flag.
- Revised: segments now come from a per-site GeoPackage
  (`<site>_breaches.gpkg`) of single-segment line features instead of
  a point-pair data frame + YAML. `breach_roads()` itself (Part 1) is
  unaffected by this change — only how `segments` gets built upstream
  of it changed.
