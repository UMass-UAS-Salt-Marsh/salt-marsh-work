#' Read a site's manually digitized road/culvert breach lines
#'
#' Reads `path` -- a GeoPackage of single-segment line features
#' marking where a road or driveway crosses a ditch -- validates that
#' every feature is a straight, single-segment line, reprojects to
#' `raster_crs`, and returns a data frame ready for
#' [`breach_roads()`]'s `segments` argument.
#'
#' If `path` doesn't exist, a warning is issued and `NULL` is
#' returned rather than stopping -- this lets a caller proceed
#' through [`fill_sinks()`] unbreached, so the resulting fill-height
#' raster can be inspected for implausible pooling behind an
#' undammed road, which is the signal that a site needs breach lines
#' digitized.
#'
#' A site that's been reviewed and genuinely has no road/culvert
#' crossings to breach is distinguished from one that just hasn't
#' been looked at yet by creating `path` as a valid but **empty**
#' GeoPackage (a line layer with zero features, e.g. via
#' `sf::st_write()` on a zero-row `sf` object, or by digitizing
#' nothing in QGIS and saving). That case is reported with a
#' `message()`, not a `warning()`, and also returns `NULL` -- a
#' missing file means "not yet assessed"; an empty file means
#' "assessed, no breach needed."
#'
#' Multiple *separate* single-segment features in one file are
#' expected and fine whenever a site has more than one crossing to
#' breach -- what's rejected is a single feature that is itself
#' multi-segment (more than two distinct vertices) or multi-part,
#' since [`breach_roads()`] only interpolates a straight line between
#' two endpoints. Both `LINESTRING` and single-part `MULTILINESTRING`
#' features are accepted -- QGIS/GDAL commonly declares a line layer
#' as "Multi" even when every feature drawn in it is a single part --
#' and a duplicated trailing vertex (e.g. from a double-click to end
#' a line while digitizing) is silently collapsed rather than counted
#' as a second segment.
#'
#' @param path Path to a GeoPackage of breach line features.
#' @param raster_crs CRS to reproject the breach lines into -- the
#'    CRS of the `dtm` they'll be applied to (e.g. `terra::crs(dtm)`),
#'    accepted in any form [`sf::st_transform()`] understands.
#'
#' @return A data frame with columns `x1, y1, x2, y2` (one row per
#'    breach segment, reprojected to `raster_crs`), or `NULL` if
#'    `path` doesn't exist (with a warning) or exists but has no
#'    features (with a message instead).
#'
#' @examples
#' \dontrun{
#' dtm <- terra::rast(pathtools::get_path(
#'    "filled_ground_raster", site = "rr", ground_source = "usgs"
#' ))
#' segments <- read_road_breaches(
#'    pathtools::get_path("road_breaches_file", site = "rr"),
#'    raster_crs = terra::crs(dtm)
#' )
#' if (!is.null(segments)) dtm <- breach_roads(dtm, segments)
#' }
read_road_breaches <- function(path, raster_crs) {

   if (!file.exists(path)) {
      warning(
         "read_road_breaches(): no breaches file at ", path,
         " -- proceeding without breaching. Check the fill-height ",
         "raster for implausible pooling behind roads to decide ",
         "whether this site needs breach lines."
      )
      return(NULL)
   }

   lines <- sf::st_read(path, quiet = TRUE)

   if (nrow(lines) == 0L) {
      message(
         "read_road_breaches(): ", path, " exists but has no ",
         "features -- treating this as a reviewed site with no ",
         "breaches needed."
      )
      return(NULL)
   }

   geom_types <- as.character(sf::st_geometry_type(lines))
   bad_type   <- which(!geom_types %in% c("LINESTRING", "MULTILINESTRING"))
   if (length(bad_type) > 0) {
      stop(
         "read_road_breaches(): ", path, " has feature(s) that ",
         "aren't LINESTRING/MULTILINESTRING (row(s) ",
         paste(bad_type, collapse = ", "), ", type(s): ",
         paste(unique(geom_types[bad_type]), collapse = ", "),
         ") -- breach_roads() only supports single straight-segment ",
         "lines."
      )
   }

   # sf::st_transform(), not terra::project() -- matches sample_dtm()'s
   # existing precedent for CRS-transfer reliability across terra
   # versions.
   lines <- sf::st_transform(lines, raster_crs)

   # Reduce every feature to a plain 2-column vertex matrix, whether
   # it's a LINESTRING or a single-part MULTILINESTRING -- rejecting
   # any feature with more than one part.
   geoms     <- sf::st_geometry(lines)
   bad_parts <- integer(0)
   vertices  <- vector("list", length(geoms))
   for (i in seq_along(geoms)) {
      g <- geoms[[i]]
      if (inherits(g, "MULTILINESTRING")) {
         if (length(g) != 1L) {
            bad_parts <- c(bad_parts, i)
            next
         }
         vertices[[i]] <- g[[1]]
      } else {
         vertices[[i]] <- unclass(g)
      }
   }
   if (length(bad_parts) > 0) {
      stop(
         "read_road_breaches(): ", path, " has multi-part line ",
         "feature(s) (row(s) ", paste(bad_parts, collapse = ", "),
         ") -- breach_roads() only supports single straight-segment ",
         "lines. Split multi-part features into separate ",
         "single-segment features."
      )
   }

   # Drop consecutive duplicate vertices -- a common digitizing
   # artifact (e.g. a double-click to end a line in QGIS can record
   # the endpoint twice) -- before checking segment count.
   drop_duplicate_vertices <- function(m) {
      keep <- c(TRUE, rowSums(abs(diff(m))) > 0)
      m[keep, , drop = FALSE]
   }
   vertices <- lapply(vertices, drop_duplicate_vertices)

   bad_vertex_count <- which(vapply(vertices, nrow, integer(1)) != 2L)
   if (length(bad_vertex_count) > 0) {
      stop(
         "read_road_breaches(): ", path, " has line(s) with more ",
         "than two distinct vertices (row(s) ",
         paste(bad_vertex_count, collapse = ", "), ") -- ",
         "breach_roads() only supports single straight-segment lines. ",
         "Split multi-segment lines into separate single-segment ",
         "features."
      )
   }

   segments <- do.call(rbind, lapply(vertices, function(m) {
      data.frame(x1 = m[1, 1], y1 = m[1, 2], x2 = m[2, 1], y2 = m[2, 2])
   }))
   rownames(segments) <- NULL
   segments
}
