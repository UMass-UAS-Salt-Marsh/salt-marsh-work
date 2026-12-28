test_that("predict_metric_raster() predicts and clips to a footprint", {

   elevation <- terra::rast(nrows = 10, ncols = 10, xmin = 0, xmax = 10,
                            ymin = 0, ymax = 10, crs = "local")
   terra::values(elevation) <- 5

   model <- lm(y ~ Elevation,
              data = data.frame(Elevation = c(1, 2, 3), y = c(2, 4, 6)))

   footprint <- terra::vect(
      "POLYGON ((2 2, 8 2, 8 8, 2 8, 2 2))", crs = "local"
   )

   predicted <- predict_metric_raster(model, list(Elevation = elevation),
                                      footprint)

   expect_s4_class(predicted, "SpatRaster")
   expect_lt(terra::ncell(predicted), terra::ncell(elevation))

   center_cell <- terra::cellFromXY(predicted, matrix(c(5, 5), ncol = 2))
   expect_equal(as.numeric(predicted[center_cell][[1]]), 10)

   corner_xy <- matrix(c(0.5, 0.5), ncol = 2)
   corner_cell <- terra::cellFromXY(predicted, corner_xy)
   if (!is.na(corner_cell)) {
      expect_true(is.na(as.numeric(predicted[corner_cell][[1]])))
   }
})

test_that("predict_metric_raster() ignores unused predictor layers", {

   elevation <- terra::rast(nrows = 4, ncols = 4, xmin = 0, xmax = 4,
                            ymin = 0, ymax = 4, crs = "local")
   terra::values(elevation) <- 2

   fill_height <- elevation
   terra::values(fill_height) <- NA  # would break predict() if used

   model <- lm(y ~ Elevation,
              data = data.frame(Elevation = c(1, 2, 3), y = c(10, 20, 30)))

   footprint <- terra::vect(
      "POLYGON ((0.5 0.5, 3.5 0.5, 3.5 3.5, 0.5 3.5, 0.5 0.5))", crs = "local"
   )

   predicted <- predict_metric_raster(
      model, list(Elevation = elevation, fill_height = fill_height),
      footprint
   )

   expect_false(all(is.na(terra::values(predicted))))
})
