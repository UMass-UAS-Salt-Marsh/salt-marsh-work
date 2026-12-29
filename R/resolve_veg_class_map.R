#' Resolve a site's vegetation-classification map
#'
#' Finds the single vegetation-classification raster for a site under
#' its `maps/` directory. The file's numeric id segment
#' (`map_<site>_<id>_all.tif`) varies unpredictably by site, so the
#' path is resolved by globbing rather than templated -- mirrors
#' [`resolve_deployment_file()`]'s "glob, then require exactly one
#' match" shape.
#'
#' @param site 2- or 3-character lowercase site code (e.g. `"rr"`).
#' @param maps_dir Directory to search. If `NULL` (default), resolved
#'    via `pathtools::get_path("veg_maps_dir", site = site)`
#'    (`{sites_data_root}/{site}/maps`).
#'
#' @return The path to the single matching
#'    `map_<site>_<id>_all.tif`, as a string.
#'
#' @examples
#' \dontrun{
#' resolve_veg_class_map("rr")
#' }
resolve_veg_class_map <- function(site, maps_dir = NULL) {

   stopifnot(is.character(site), length(site) == 1L)

   if (is.null(maps_dir)) {
      maps_dir <- pathtools::get_path("veg_maps_dir", site = site)
   }

   matches <- Sys.glob(file.path(maps_dir,
                                 sprintf("map_%s_*_all.tif", site)))

   if (length(matches) == 0L) {
      stop("resolve_veg_class_map(): no vegetation map found for '",
           site, "' in ", maps_dir,
           " (expected map_", site, "_<id>_all.tif).")
   }
   if (length(matches) > 1L) {
      stop("resolve_veg_class_map(): multiple vegetation maps found ",
           "for '", site, "' in ", maps_dir, ": ",
           paste(matches, collapse = ", "))
   }

   matches
}
