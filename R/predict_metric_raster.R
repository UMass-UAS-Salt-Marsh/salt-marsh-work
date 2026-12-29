#' Predict an inundation metric across a site as a raster
#'
#' Builds a predictor raster stack from the single-band rasters named
#' in `predictors`, keeping only the ones `model`'s formula actually
#' uses (via [predictor_raster_stack()]), and runs
#' [terra::predict()] with `model` across every cell. The result is
#' clipped to `footprint` via [crop_to_footprint()], the same final
#' step the sink-fill rasters it depends on already go through.
#'
#' @param model A fitted `lm` object -- its term names (from
#'    [stats::terms()]) select which layer(s) of `predictors` are
#'    used.
#' @param predictors A named list of single-band `terra::SpatRaster`s
#'    (or paths to one), one per predictor term `model` might use,
#'    named to match the term (e.g. `list(Elevation = ...,
#'    fill_height = ...)`). Entries not used by `model` are ignored,
#'    so the same list can be reused across models with different
#'    predictors.
#' @param footprint A `terra::SpatVector` (polygon), or a path to a
#'    vector file -- see [crop_to_footprint()].
#'
#' @return A single-band `terra::SpatRaster` of predicted values,
#'    clipped to `footprint`.
#'
#' @examples
#' \dontrun{
#' elevation <- terra::rast(pathtools::get_path(
#'    "filled_ground_raster", site = "rr", ground_source = "usgs"
#' ))
#' fill_height <- terra::rast(pathtools::get_path(
#'    "fill_height_raster", site = "rr", ground_source = "usgs"
#' ))
#' footprint <- pathtools::with_path_scheme("lidar/paths.yml", {
#'    pathtools::get_path("site_footprint", site = "rr")
#' })
#' predict_metric_raster(model,
#'                       list(Elevation = elevation, fill_height = fill_height),
#'                       footprint)
#' }
predict_metric_raster <- function(model, predictors, footprint) {

   stack <- predictor_raster_stack(model, predictors)
   predicted <- terra::predict(stack, model)
   crop_to_footprint(predicted, footprint)
}
