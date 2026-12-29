test_that("write_deployment_metrics() writes CSV and GeoPackage", {
   output_file <- file.path(tempfile(), "analysis", "inundation_metrics.csv")
   on.exit(unlink(dirname(dirname(output_file)), recursive = TRUE))

   im <- tibble::tibble(
      serial_number = c("11111111", "22222222"),
      Proportion_Time_Inundated = c(0.1, 0.2),
      Site = rep("peg", 2),
      deployment_date = rep("2023_08_03", 2),
      Easting = c(392000, 392010),
      Northing = c(4660000, 4660010)
   )

   result <- write_deployment_metrics(im, output_file)

   gpkg_file <- file.path(dirname(output_file), "peg_inundation_metrics.gpkg")
   expect_equal(result, c(output_file, gpkg_file))
   expect_true(file.exists(output_file))
   expect_true(file.exists(gpkg_file))

   written <- readr::read_csv(output_file, show_col_types = FALSE,
                              col_types = readr::cols(
                                 serial_number = readr::col_character()
                              ))
   expect_equal(written$serial_number, im$serial_number)
   expect_equal(written$Proportion_Time_Inundated, im$Proportion_Time_Inundated)
   expect_equal(written$Site, im$Site)
   expect_equal(written$deployment_date, im$deployment_date)

   written_sf <- sf::st_read(gpkg_file, quiet = TRUE)
   expect_equal(nrow(written_sf), 2)
   expect_equal(sf::st_crs(written_sf)$epsg, 26919)
   expect_equal(written_sf$serial_number, im$serial_number)
   coords <- sf::st_coordinates(written_sf)
   expect_equal(coords[, "X"], im$Easting)
   expect_equal(coords[, "Y"], im$Northing)
})

test_that("write_deployment_metrics() drops rows with no coordinates", {
   output_file <- file.path(tempfile(), "analysis", "inundation_metrics.csv")
   on.exit(unlink(dirname(dirname(output_file)), recursive = TRUE))

   im <- tibble::tibble(
      serial_number = c("11111111", "22222222"),
      Proportion_Time_Inundated = c(0.1, 0.2),
      Site = rep("peg", 2),
      deployment_date = rep("2023_08_03", 2),
      Easting = c(392000, NA),
      Northing = c(4660000, NA)
   )

   expect_warning(write_deployment_metrics(im, output_file),
                  "missing Easting/Northing")

   gpkg_file <- file.path(dirname(output_file), "peg_inundation_metrics.gpkg")
   written_sf <- sf::st_read(gpkg_file, quiet = TRUE)
   expect_equal(nrow(written_sf), 1)

   written_csv <- readr::read_csv(output_file, show_col_types = FALSE)
   expect_equal(nrow(written_csv), 2)
})

test_that("write_deployment_metrics() errors on an inconsistent Site column", {
   output_file <- file.path(tempfile(), "analysis", "inundation_metrics.csv")
   on.exit(unlink(dirname(dirname(output_file)), recursive = TRUE))

   im <- tibble::tibble(
      serial_number = c("11111111", "22222222"),
      Site = c("peg", "rr"),
      Easting = c(392000, 392010),
      Northing = c(4660000, 4660010)
   )

   expect_error(write_deployment_metrics(im, output_file),
                "single, consistent site code")
})
