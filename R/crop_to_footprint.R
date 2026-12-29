#' Clip a raster to a site's footprint polygon
#'
#' Crops and masks `raster` to `footprint` -- the final step in the
#' sink-fill workflow, run after breaching ([`breach_roads()`]) and
#' filling ([`fill_sinks()`]) are both done, so the delivered DTM/
#' fill-height raster doesn't extend past a site's surveyed extent.
#'
#' @param raster A `terra::SpatRaster`, or a path to one.
#' @param footprint A `terra::SpatVector` (polygon), or a path to a
#'    vector file (shapefile/GeoPackage) -- e.g.
#'    `pathtools::get_path("site_footprint", site = site)`.
#'    Reprojected to `raster`'s CRS if its CRS differs.
#'
#' @return A `terra::SpatRaster`, cropped and masked to `footprint`.
#'
#' @examples
#' \dontrun{
#' filled <- terra::rast(pathtools::get_path(
#'    "filled_ground_raster", site = "rr", ground_source = "usgs"
#' ))
#' footprint <- pathtools::with_path_scheme("lidar/paths.yml", {
#'    pathtools::get_path("site_footprint", site = "rr")
#' })
#' clipped <- crop_to_footprint(filled, footprint)
#' }
crop_to_footprint <- function(raster, footprint) {

   if (is.character(raster)) {
      raster <- terra::rast(raster)
   }
   stopifnot(inherits(raster, "SpatRaster"))

   if (is.character(footprint)) {
      footprint <- terra::vect(footprint)
   }
   stopifnot(inherits(footprint, "SpatVector"))

   if (!terra::same.crs(footprint, raster)) {
      footprint <- terra::project(footprint, raster)
   }

   cropped <- terra::crop(raster, footprint)
   terra::mask(cropped, footprint)
}
