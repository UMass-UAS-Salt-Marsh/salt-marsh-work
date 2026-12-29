#' Flag raster cells where a model's prediction would extrapolate
#'
#' A linear model predicted across a whole site raster will often be
#' asked to predict for predictor values well outside the range any
#' logger actually sampled -- flags every cell where that happens, so
#' [predict_metric_raster()]'s output can be interpreted alongside
#' which parts of it are (and aren't) supported by the training data.
#' A cell counts as extrapolated if *any* of `model`'s predictor terms
#' falls outside the `[min, max]` range observed in `training_data`.
#'
#' @param model A fitted `lm` object -- its term names (from
#'    [stats::terms()]) select which layer(s) of `predictors` are
#'    checked.
#' @param predictors A named list of single-band `terra::SpatRaster`s
#'    (or paths to one), one per predictor term `model` might use,
#'    named to match the term -- see [predict_metric_raster()].
#' @param training_data A `data.frame` with one column per predictor
#'    term (matching `predictors`' names), normally the exact data
#'    `model` was fit on -- used to compute each term's observed
#'    `[min, max]` range.
#' @param footprint A `terra::SpatVector` (polygon), or a path to a
#'    vector file -- see [crop_to_footprint()].
#'
#' @return A single-band `terra::SpatRaster` of `0`/`1` flags (`1` =
#'    extrapolated), clipped to `footprint` (`NA` outside it).
#'
#' @examples
#' \dontrun{
#' flag_extrapolated_cells(model,
#'                         list(Elevation = elevation_raster,
#'                              fill_height = fill_height_raster),
#'                         training_data, footprint)
#' }
flag_extrapolated_cells <- function(model, predictors, training_data,
                                    footprint) {

   stack <- predictor_raster_stack(model, predictors)

   out_of_range <- lapply(names(stack), function(term) {
      rng <- range(training_data[[term]], na.rm = TRUE)
      (stack[[term]] < rng[1]) | (stack[[term]] > rng[2])
   })

   flagged <- Reduce(`|`, out_of_range) * 1
   crop_to_footprint(flagged, footprint)
}
