#------------------------------------------------------------------------------#
# Metric-prediction rasters -- best model per site/response
#------------------------------------------------------------------------------#
#
# For each site and each of the four metrics retained in
# 03_hydrology_regression_and_plots.Rmd's regression (see
# dev/workplan.md's elevation/sink-fill regression revisit), predicts
# that metric across the whole site from its winning model
# (predict_metric_raster()), and writes a companion raster flagging
# where the prediction extrapolates beyond the elevation/fill_height
# range any logger at that site actually sampled
# (flag_extrapolated_cells()). Both rasters are clipped to the site
# footprint and written under `metric_dir` (inundation_metrics/
# paths.yml): `predicted_{metric}_{ground_source}.tif` and
# `extrapolated_{metric}_{ground_source}.tif`.
#
# Depends on:
#   - 03_hydrology_regression_and_plots.Rmd having been rendered in
#     full-combine mode (no site/date_deployed params), which writes
#     the `Best_Models.Rds` cache under `inundation_metrics/Data/`.
#   - 01_sink_fill.R having produced filled_{ground_source}.tif/
#     fill_height_{ground_source}.tif for each site, for the same
#     `ground_source` set below.
#
# A site whose footprint or sink-fill rasters aren't resolvable is
# skipped with a message rather than failing the whole run, matching
# 01_sink_fill.R's pattern.
#
# Run from the project root in RStudio so relative paths resolve.
#------------------------------------------------------------------------------#

invisible(
   list.files("R/", pattern = "\\.[Rr]$", full.names = TRUE) |> lapply(source)
)

pathtools::set_path_scheme("inundation_metrics/paths.yml")

ground_source <- "usgs"

best_models <- readr::read_rds("inundation_metrics/Data/Best_Models.Rds")

for (i in seq_len(nrow(best_models))) {

   site          <- best_models$site[i]
   response      <- best_models$response[i]
   model         <- best_models$model[[i]]
   training_data <- best_models$training_data[[i]]

   result <- tryCatch({

      elevation <- terra::rast(pathtools::get_path(
         "filled_ground_raster", site = site, ground_source = ground_source
      ))
      fill_height <- terra::rast(pathtools::get_path(
         "fill_height_raster", site = site, ground_source = ground_source
      ))
      predictors <- list(Elevation = elevation, fill_height = fill_height)

      footprint <- pathtools::with_path_scheme("lidar/paths.yml", {
         pathtools::get_path("site_footprint", site = site)
      })

      predicted <- predict_metric_raster(model, predictors, footprint)
      flagged   <- flag_extrapolated_cells(model, predictors, training_data,
                                           footprint)

      predicted_path <- pathtools::get_path(
         "predicted_metric_raster", site = site, metric = response,
         ground_source = ground_source
      )
      flag_path <- pathtools::get_path(
         "extrapolation_flag_raster", site = site, metric = response,
         ground_source = ground_source
      )

      dir.create(dirname(predicted_path), recursive = TRUE,
                 showWarnings = FALSE)
      terra::writeRaster(predicted, predicted_path, overwrite = TRUE)
      terra::writeRaster(flagged, flag_path, overwrite = TRUE)

      TRUE

   }, error = function(e) {
      message("Skipping ", site, "/", response, ": ", conditionMessage(e))
      FALSE
   })

   if (isTRUE(result)) {
      message("Wrote ", site, "/", response, " prediction + ",
              "extrapolation flag.")
   }
}
