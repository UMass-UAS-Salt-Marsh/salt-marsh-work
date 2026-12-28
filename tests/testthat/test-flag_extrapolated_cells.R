test_that("flag_extrapolated_cells() flags cells outside the observed range", {

   elevation <- terra::rast(nrows = 2, ncols = 2, xmin = 0, xmax = 2,
                            ymin = 0, ymax = 2, crs = "local")
   # Cells, row-major: top-left 2 (in range), top-right 10 (above
   # range), bottom-left 2 (in range), bottom-right -5 (below range).
   terra::values(elevation) <- c(2, 10, 2, -5)

   model <- lm(y ~ Elevation,
              data = data.frame(Elevation = c(1, 2, 3), y = c(2, 4, 6)))
   training_data <- data.frame(Elevation = c(1, 2, 3))

   footprint <- terra::vect(
      "POLYGON ((0 0, 2 0, 2 2, 0 2, 0 0))", crs = "local"
   )

   flagged <- flag_extrapolated_cells(model, list(Elevation = elevation),
                                      training_data, footprint)

   expect_equal(as.numeric(terra::values(flagged)[, 1]), c(0, 1, 0, 1))
})

test_that("flag_extrapolated_cells() flags if any predictor is out of range", {

   elevation <- terra::rast(nrows = 1, ncols = 2, xmin = 0, xmax = 2,
                            ymin = 0, ymax = 1, crs = "local")
   terra::values(elevation) <- c(2, 2)  # in range for both cells

   fill_height <- elevation
   terra::values(fill_height) <- c(0.5, 5)  # second cell out of range

   model <- lm(y ~ Elevation + fill_height,
              data = data.frame(Elevation = c(1, 2, 3),
                                fill_height = c(0, 0.5, 1),
                                y = c(1, 2, 3)))
   training_data <- data.frame(Elevation = c(1, 2, 3),
                               fill_height = c(0, 0.5, 1))

   footprint <- terra::vect(
      "POLYGON ((0 0, 2 0, 2 1, 0 1, 0 0))", crs = "local"
   )

   flagged <- flag_extrapolated_cells(
      model, list(Elevation = elevation, fill_height = fill_height),
      training_data, footprint
   )

   expect_equal(as.numeric(terra::values(flagged)[, 1]), c(0, 1))
})

test_that("flag_extrapolated_cells() is NA outside the footprint", {

   elevation <- terra::rast(nrows = 4, ncols = 4, xmin = 0, xmax = 4,
                            ymin = 0, ymax = 4, crs = "local")
   terra::values(elevation) <- 2

   model <- lm(y ~ Elevation,
              data = data.frame(Elevation = c(1, 2, 3), y = c(1, 2, 3)))
   training_data <- data.frame(Elevation = c(1, 2, 3))

   # A triangle, not the full square, so some cells inside the
   # raster's extent (unlike a rectangle matching its own bounding
   # box) still end up masked to NA by the footprint rather than
   # cropped away entirely.
   footprint <- terra::vect(
      "POLYGON ((0 0, 4 0, 4 4, 0 0))", crs = "local"
   )

   flagged <- flag_extrapolated_cells(model, list(Elevation = elevation),
                                      training_data, footprint)

   outside_cell <- terra::cellFromXY(flagged, matrix(c(0.5, 3.5), ncol = 2))
   expect_true(is.na(as.numeric(flagged[outside_cell][[1]])))

   inside_cell <- terra::cellFromXY(flagged, matrix(c(3.5, 0.5), ncol = 2))
   expect_false(is.na(as.numeric(flagged[inside_cell][[1]])))
})
