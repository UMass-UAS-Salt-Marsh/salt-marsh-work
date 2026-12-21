#' Breach roads/culverts along manually digitized flow lines
#'
#' Lowers `dtm` along one or more straight-line segments so that a
#' road, driveway, or other embankment crossing a ditch doesn't act
#' as a dam during [`fill_sinks()`]. Each segment's start and end
#' elevation is sampled from `dtm` itself -- the caller only
#' digitizes *where* the breach goes, not *how deep*; the depth
#' profile along the breach is computed by linear interpolation
#' between the two sampled endpoints.
#'
#' Segment endpoints should sit just outside the embankment, on the
#' ditch invert on either side, so the straight-line interpolation
#' between them approximates the ditch grade under the road. This
#' function makes no attempt to detect embankments or roads itself --
#' see [`read_road_breaches()`] for the companion function that reads
#' breach lines digitized in a GeoPackage.
#'
#' @param dtm A single-band `terra::SpatRaster`.
#' @param segments A data frame (or matrix) with one row per breach
#'    segment and columns `x1, y1, x2, y2`, already in `dtm`'s CRS/
#'    map units -- see [`read_road_breaches()`] for building this
#'    from a digitized GeoPackage.
#' @param all_touched If `TRUE` (default), every cell touched by a
#'    segment is breached, not just the cells on its rasterized
#'    render path -- passed through to [`terra::cells()`] as
#'    `touches` (terra's equivalent of GDAL's `ALL_TOUCHED`). Keeps a
#'    diagonal segment from leaving gaps in a single-cell-wide
#'    embankment.
#' @param only_lower If `TRUE` (default), a touched cell's new
#'    elevation is `min(original, interpolated)` -- the function
#'    never raises a cell above its original elevation.
#' @param sample_method Method for sampling `dtm` at each segment's
#'    endpoints, passed to [`terra::extract()`]. Default `"bilinear"`,
#'    matching [`sample_dtm()`]'s convention.
#'
#' @return A `terra::SpatRaster`, same extent/resolution/CRS as
#'    `dtm`, with breached cells adjusted.
#'
#' @examples
#' \dontrun{
#' dtm <- terra::rast(pathtools::get_path(
#'    "filled_ground_raster", site = "rr", ground_source = "usgs"
#' ))
#' segments <- data.frame(
#'    x1 = 123456.7, y1 = 987654.3,
#'    x2 = 123460.1, y2 = 987658.9
#' )
#' breached <- breach_roads(dtm, segments)
#' }
breach_roads <- function(dtm,
                         segments,
                         all_touched  = TRUE,
                         only_lower   = TRUE,
                         sample_method = "bilinear") {

   stopifnot(
      inherits(dtm, "SpatRaster"), terra::nlyr(dtm) == 1L,
      is.data.frame(segments) || is.matrix(segments)
   )
   segments <- as.data.frame(segments)
   stopifnot(all(c("x1", "y1", "x2", "y2") %in% names(segments)))

   breached <- dtm
   dtm_crs  <- terra::crs(dtm)

   for (i in seq_len(nrow(segments))) {

      seg <- segments[i, ]
      dx  <- seg$x2 - seg$x1
      dy  <- seg$y2 - seg$y1
      len2 <- dx^2 + dy^2
      if (len2 == 0) {
         stop("breach_roads(): segment ", i, " has identical start ",
              "and end points -- every breach must be a real line.")
      }

      endpoints <- rbind(c(seg$x1, seg$y1), c(seg$x2, seg$y2))
      z <- terra::extract(breached, endpoints, method = sample_method)[[1]]
      if (anyNA(z)) {
         stop("breach_roads(): segment ", i, " has an endpoint outside ",
              "`dtm`'s extent (sampled elevation is NA).")
      }

      line <- terra::vect(endpoints, type = "lines", crs = dtm_crs)
      cell_ids <- terra::cells(breached, line, touches = all_touched)[, "cell"]
      if (length(cell_ids) == 0L) next

      xy <- terra::xyFromCell(breached, cell_ids)
      t  <- ((xy[, 1] - seg$x1) * dx + (xy[, 2] - seg$y1) * dy) / len2
      t  <- pmin(pmax(t, 0), 1)

      interpolated <- z[1] + t * (z[2] - z[1])

      if (only_lower) {
         original     <- breached[cell_ids][[1]]
         interpolated <- pmin(original, interpolated)
      }

      breached[cell_ids] <- interpolated
   }

   breached
}
