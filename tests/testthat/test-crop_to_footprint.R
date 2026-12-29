test_that("crop_to_footprint() crops and masks a raster to a polygon", {

   r <- terra::rast(nrows = 10, ncols = 10, xmin = 0, xmax = 10, ymin = 0,
                    ymax = 10, crs = "local")
   terra::values(r) <- 1

   footprint <- terra::vect(
      "POLYGON ((2 2, 8 2, 8 8, 2 8, 2 2))", crs = "local"
   )

   clipped <- crop_to_footprint(r, footprint)

   expect_lt(terra::ncell(clipped), terra::ncell(r))

   corner_xy <- matrix(c(0.5, 0.5), ncol = 2)
   corner_cell <- terra::cellFromXY(clipped, corner_xy)
   if (!is.na(corner_cell)) {
      expect_true(is.na(as.numeric(clipped[corner_cell][[1]])))
   }

   center_cell <- terra::cellFromXY(clipped, matrix(c(5, 5), ncol = 2))
   expect_equal(as.numeric(clipped[center_cell][[1]]), 1)
})

test_that("crop_to_footprint() accepts file paths and reprojects as needed", {

   r <- terra::rast(nrows = 4, ncols = 4, xmin = 0, xmax = 4, ymin = 0,
                    ymax = 4, crs = "EPSG:3857")
   terra::values(r) <- 1
   raster_path <- tempfile(fileext = ".tif")
   terra::writeRaster(r, raster_path)

   footprint <- terra::vect("POLYGON ((1 1, 3 1, 3 3, 1 3, 1 1))",
                            crs = "EPSG:3857")
   footprint <- terra::project(footprint, "EPSG:4326")
   footprint_path <- tempfile(fileext = ".gpkg")
   terra::writeVector(footprint, footprint_path)

   clipped <- crop_to_footprint(raster_path, footprint_path)

   expect_s4_class(clipped, "SpatRaster")
   expect_lt(terra::ncell(clipped), terra::ncell(r))
})
