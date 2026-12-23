make_veg_raster <- function() {
   r <- terra::rast(nrows = 2, ncols = 2, xmin = 0, xmax = 2,
                    ymin = 0, ymax = 2, crs = "EPSG:3857")
   # Row-major fill: top-left, top-right, bottom-left, bottom-right.
   terra::values(r) <- c(101L, 102L, 103L, 104L)
   levels(r) <- data.frame(
      value = c(101, 102, 103, 104),
      label = c("[101] Water", "[102] Low marsh",
                "[103] Intermediate marsh", "[104] High marsh")
   )
   r
}

test_that("sample_veg_class() extracts labels, codes, and ordered levels", {

   r <- make_veg_raster()
   points <- data.frame(id = 1:2,
                        easting  = c(0.5, 1.5),
                        northing = c(1.5, 0.5))

   out_csv <- tempfile(fileext = ".csv")
   on.exit(unlink(out_csv))

   out <- sample_veg_class(r, points, output_csv = out_csv)

   expect_true(is.ordered(out$veg_class))
   expect_identical(levels(out$veg_class),
                    c("Water", "Low marsh", "Intermediate marsh",
                      "High marsh"))
   expect_identical(as.character(out$veg_class),
                    c("Water", "High marsh"))
   expect_equal(out$veg_class_code, c(101, 104))
})

test_that("sample_veg_class() accepts sf points and reprojects to match", {

   r <- make_veg_raster()
   points_sf <- sf::st_as_sf(
      data.frame(id = 1:2, easting = c(0.5, 1.5), northing = c(1.5, 0.5)),
      coords = c("easting", "northing"), crs = "EPSG:3857"
   )
   points_sf <- sf::st_transform(points_sf, crs = "EPSG:4326")

   out_csv <- tempfile(fileext = ".csv")
   on.exit(unlink(out_csv))

   out <- sample_veg_class(r, points_sf, output_csv = out_csv)

   expect_identical(as.character(out$veg_class), c("Water", "High marsh"))
})

test_that("sample_veg_class() caches to CSV and skips re-sampling", {

   r <- make_veg_raster()
   points <- data.frame(id = 1:2,
                        easting  = c(0.5, 1.5),
                        northing = c(1.5, 0.5))

   out_csv <- tempfile(fileext = ".csv")
   on.exit(unlink(out_csv))

   first <- sample_veg_class(r, points, output_csv = out_csv)
   expect_true(file.exists(out_csv))

   expect_message(
      second <- sample_veg_class(r, points, output_csv = out_csv),
      "output exists, skipping"
   )
   expect_identical(as.character(first$veg_class),
                    as.character(second$veg_class))
   expect_true(is.ordered(second$veg_class))

   third <- sample_veg_class(r, points, output_csv = out_csv,
                             overwrite = TRUE)
   expect_identical(as.character(first$veg_class),
                    as.character(third$veg_class))
})

test_that("sample_veg_class() reports NA for points outside the map", {

   r <- make_veg_raster()
   points <- data.frame(id = 1, easting = 100, northing = 100)

   out_csv <- tempfile(fileext = ".csv")
   on.exit(unlink(out_csv))

   expect_message(
      out <- sample_veg_class(r, points, output_csv = out_csv),
      "got no vegetation class"
   )
   expect_true(is.na(out$veg_class))
   expect_true(is.na(out$veg_class_code))
})
