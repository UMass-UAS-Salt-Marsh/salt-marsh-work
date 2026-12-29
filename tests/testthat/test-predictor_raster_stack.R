test_that("predictor_raster_stack() selects and names a model's terms", {

   elevation <- terra::rast(nrows = 3, ncols = 3, xmin = 0, xmax = 3,
                            ymin = 0, ymax = 3, crs = "local")
   terra::values(elevation) <- 1:9
   names(elevation) <- "junk_name"

   fill_height <- elevation * 0 + 2

   model <- lm(y ~ Elevation + fill_height,
              data = data.frame(y = 1:3, Elevation = 1:3, fill_height = 1:3))

   stack <- predictor_raster_stack(model,
                                   list(Elevation = elevation,
                                        fill_height = fill_height,
                                        unused = elevation))

   expect_s4_class(stack, "SpatRaster")
   expect_setequal(names(stack), c("Elevation", "fill_height"))
   expect_equal(terra::values(stack[["Elevation"]])[, 1], 1:9)
})

test_that("predictor_raster_stack() accepts raster paths", {

   r <- terra::rast(nrows = 2, ncols = 2, xmin = 0, xmax = 2, ymin = 0,
                    ymax = 2, crs = "local")
   terra::values(r) <- 1
   r_path <- tempfile(fileext = ".tif")
   terra::writeRaster(r, r_path)

   model <- lm(y ~ Elevation, data = data.frame(y = 1:2, Elevation = 1:2))

   stack <- predictor_raster_stack(model, list(Elevation = r_path))

   expect_equal(names(stack), "Elevation")
})

test_that("predictor_raster_stack() errors on a missing predictor", {

   r <- terra::rast(nrows = 2, ncols = 2, xmin = 0, xmax = 2, ymin = 0,
                    ymax = 2, crs = "local")
   terra::values(r) <- 1

   model <- lm(y ~ Elevation + fill_height,
              data = data.frame(y = 1:2, Elevation = 1:2, fill_height = 1:2))

   expect_error(predictor_raster_stack(model, list(Elevation = r)),
               "fill_height")
})
