#' Sample a vegetation-classification map at point locations and
#' cache the result
#'
#' Nearest-cell samples a categorical vegetation-class raster at each
#' point's easting / northing, returns the input data frame augmented
#' with `veg_class` and `veg_class_code` columns, and caches the
#' result to a CSV (skip-if-exists pattern matching
#' [`sample_dtm()`]).
#'
#' Unlike [`sample_dtm()`], this always uses nearest-cell sampling
#' (`terra::extract()`'s default): bilinear interpolation is only
#' meaningful for a continuous surface, not a categorical class map.
#'
#' @param veg_map Either a categorical `terra::SpatRaster`
#'    (single-band, with `terra::levels()` set) or a path to one --
#'    see [`resolve_veg_class_map()`].
#' @param points A data frame or `sf` object of point locations.
#'    Must contain `easting` and `northing` columns (or, if an `sf`
#'    object, geometry from which coordinates can be extracted; case-
#'    insensitive `Easting`/`Northing` columns are also accepted,
#'    matching `sites_combined.Rds`'s naming). All other columns are
#'    passed through to the output.
#' @param output_csv Path for the cached CSV. Required (no default --
#'    unlike `sample_dtm()`, there's no single raster-derived
#'    location that makes sense for a cross-site combined dataset).
#' @param overwrite If `FALSE` (default) and `output_csv` already
#'    exists, read and return it without sampling (no
#'    `terra::extract()` call). If `TRUE`, re-sample and overwrite.
#'
#' @return A data frame with all input columns plus `veg_class` (an
#'    ordered factor, levels taken from the raster's own category
#'    table in low-to-high order, e.g. `Water < Low marsh <
#'    Intermediate marsh < High marsh`) and `veg_class_code` (integer,
#'    the raster's underlying category code, e.g. `104`). A point
#'    outside the raster's extent, or landing on a `NA` cell, gets
#'    `NA` for both.
#'
#' @examples
#' \dontrun{
#' sampled <- sample_veg_class(
#'    veg_map    = resolve_veg_class_map("rr"),
#'    points     = loggers_sf,
#'    output_csv = "inundation_metrics/Data/veg_class_samples/rr_veg_class.csv"
#' )
#' }
sample_veg_class <- function(veg_map,
                             points,
                             output_csv,
                             overwrite = FALSE) {

   stopifnot(
      is.data.frame(points) || inherits(points, "sf"),
      is.character(output_csv), length(output_csv) == 1L
   )

   # Resolve the raster and its category table before the cache
   # check below -- both the cache-hit and cache-miss paths need
   # `veg_class_levels` to build/restore an ordered factor, and
   # reading a raster's header/categories is cheap (no full
   # terra::extract() call) either way.
   if (is.character(veg_map) && length(veg_map) == 1L &&
          file.exists(veg_map)) {
      veg_map <- terra::rast(veg_map)
   }
   if (!inherits(veg_map, "SpatRaster") || terra::nlyr(veg_map) != 1L) {
      stop("sample_veg_class(): `veg_map` must be a single-band ",
           "SpatRaster or a path to one.")
   }
   if (!terra::is.factor(veg_map)) {
      stop("sample_veg_class(): `veg_map` must be a categorical ",
           "raster (terra::is.factor() is FALSE).")
   }

   # Category table, in the raster's own on-disk (code) order --
   # assumed to already run low-to-high in the zonation gradient
   # (e.g. Water < Low marsh < Intermediate marsh < High marsh).
   cats <- terra::cats(veg_map)[[1]]
   labels <- sub("^\\[[0-9]+\\]\\s*", "", as.character(cats[[2]]))
   veg_class_levels <- labels

   if (file.exists(output_csv) && !overwrite) {
      message("sample_veg_class(): output exists, skipping: ",
              output_csv)
      out <- readr::read_csv(output_csv, show_col_types = FALSE) |>
         as.data.frame()
      out$veg_class <- factor(out$veg_class, levels = veg_class_levels,
                              ordered = TRUE)
      return(out)
   }

   # Extract coordinates. Accept either an sf object (use the
   # geometry) or a data frame with easting / northing (matching
   # sample_dtm()'s contract, but also accepting the capitalized
   # Easting/Northing columns sites_combined.Rds actually uses).
   if (inherits(points, "sf")) {
      out <- sf::st_drop_geometry(points)
      raster_crs <- sf::st_crs(terra::crs(veg_map))
      points_proj <- sf::st_transform(points, crs = raster_crs)
      coords <- sf::st_coordinates(points_proj)[, 1:2, drop = FALSE]

   } else {  # points is a data frame - not an sf object
      easting_col <- intersect(c("easting", "Easting"), colnames(points))
      northing_col <- intersect(c("northing", "Northing"), colnames(points))
      if (length(easting_col) != 1L || length(northing_col) != 1L) {
         stop("sample_veg_class(): `points` must have `easting`/",
              "`Easting` and `northing`/`Northing` columns (or an sf ",
              "geometry).")
      }
      coords <- as.matrix(points[, c(easting_col, northing_col)])
      colnames(coords) <- c("x", "y")
      out <- as.data.frame(points)
   }

   extracted <- terra::extract(veg_map, coords)[, 1]

   n_missing <- sum(is.na(extracted))
   if (n_missing > 0L) {
      message("sample_veg_class(): ", n_missing, " of ",
              length(extracted),
              " points got no vegetation class (veg_class = NA) -- ",
              "either outside the map's extent or on a cell the map ",
              "left unclassified.")
   }

   extracted_label <- sub("^\\[[0-9]+\\]\\s*", "", as.character(extracted))
   out$veg_class <- factor(extracted_label, levels = veg_class_levels,
                           ordered = TRUE)
   out$veg_class_code <- cats[[1]][match(extracted_label, labels)]

   dir.create(dirname(output_csv), recursive = TRUE, showWarnings = FALSE)
   readr::write_csv(out, output_csv)

   out
}
