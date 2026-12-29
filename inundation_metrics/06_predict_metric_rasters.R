#------------------------------------------------------------------------------#
# Metric-prediction rasters -- best model per site/response
#------------------------------------------------------------------------------#
#
# For each site and each of the four metrics retained in
# 03_hydrology_regression_and_plots.Rmd's regression (see
# dev/workplan.md's elevation/sink-fill regression revisit), predicts
# that metric across the whole site from its retained Elevation-only
# model (predict_metric_raster()) -- fill_height was tested but never
# reached significance, so it's dropped here even though 03's full
# per-model table still shows it -- and writes a companion raster
# flagging where the prediction extrapolates beyond the elevation
# range any logger at that site actually sampled
# (flag_extrapolated_cells()). Both rasters are clipped to the site
# footprint, then run through rasterPrep::makeNiceTif() (LZW
# compression, stats, overviews) so they're ready to view in GIS
# software, and written under `metric_dir` (inundation_metrics/
# paths.yml): `predicted_{metric}_{ground_source}.tif` and
# `extrapolated_{metric}_{ground_source}.tif`.
#
# Depends on:
#   - 03_hydrology_regression_and_plots.Rmd having been rendered in
#     full-combine mode (no site/date_deployed params), which writes
#     the `Best_Models.Rds` cache under `inundation_metrics/Data/`.
#   - resolve_ground_source() being able to resolve the same
#     `ground_source` set below for each site. The Elevation
#     predictor is the raw ground raster, not the sink-fill-filled
#     one -- `filled_{ground_source}.tif` exists only to derive
#     fill_height, which isn't used here (see below).
#
# A site whose footprint or ground raster aren't resolvable is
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

# Writes `raster` through a temp GeoTIFF first, then
# rasterPrep::makeNiceTif() to build the final, GIS-ready copy at
# `path` (LZW compression, stats, internal tiling, overviews) --
# makeNiceTif() reformats an existing file, it doesn't take a
# SpatRaster directly, so terra::writeRaster() has to land somewhere
# first.
write_nice_tif <- function(raster, path) {
   tmp <- tempfile(fileext = ".tif")
   terra::writeRaster(raster, tmp, overwrite = TRUE)
   rasterPrep::makeNiceTif(tmp, path, overwrite = TRUE)
   unlink(tmp)
}

best_models <- readr::read_rds("inundation_metrics/Data/Best_Models.Rds")

for (i in seq_len(nrow(best_models))) {

   site          <- best_models$site[i]
   response      <- best_models$response[i]
   model         <- best_models$model[[i]]
   training_data <- best_models$training_data[[i]]

   result <- tryCatch({

      elevation <- resolve_ground_source(site, method = ground_source)
      predictors <- list(Elevation = elevation)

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
      write_nice_tif(predicted, predicted_path)
      write_nice_tif(flagged, flag_path)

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
