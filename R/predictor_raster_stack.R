#' Build a named raster stack of a model's predictor terms
#'
#' Shared helper for [predict_metric_raster()] and
#' [flag_extrapolated_cells()] -- resolves `predictors[term]` (for
#' each term in `model`'s formula) to `terra::SpatRaster`s, stacks
#' them, and names the layers to match so `terra::predict()`/
#' `newdata` lookups line up with the formula's variable names.
#'
#' @param model A fitted `lm` object.
#' @param predictors A named list of single-band `terra::SpatRaster`s
#'    (or paths to one), one per predictor term `model` might use --
#'    see [predict_metric_raster()]. Entries not used by `model` are
#'    ignored.
#'
#' @return A `terra::SpatRaster`, one layer per term in `model`'s
#'    formula, named to match.
#'
#' @examples
#' \dontrun{
#' predictor_raster_stack(model, list(Elevation = elevation_raster,
#'                                   fill_height = fill_height_raster))
#' }
predictor_raster_stack <- function(model, predictors) {

   term_names <- attr(stats::terms(model), "term.labels")
   missing <- setdiff(term_names, names(predictors))
   if (length(missing) > 0) {
      stop("Missing predictor raster(s) for: ",
           paste(missing, collapse = ", "))
   }

   layers <- lapply(predictors[term_names], function(r) {
      if (is.character(r)) {
         r <- terra::rast(r)
      }
      stopifnot(inherits(r, "SpatRaster"))
      r
   })
   stack <- terra::rast(unname(layers))
   names(stack) <- term_names
   stack
}
