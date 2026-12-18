test_that("write_deployment_metrics() writes im, creating dirs as needed", {
   output_file <- file.path(tempfile(), "analysis", "inundation_metrics.csv")
   on.exit(unlink(dirname(dirname(output_file)), recursive = TRUE))

   im <- tibble::tibble(
      serial_number = c("11111111", "22222222"),
      Proportion_Time_Inundated = c(0.1, 0.2),
      Site = rep("peg", 2),
      deployment_date = rep("2023_08_03", 2)
   )

   result <- write_deployment_metrics(im, output_file)

   expect_equal(result, output_file)
   expect_true(file.exists(output_file))

   written <- readr::read_csv(output_file, show_col_types = FALSE,
                              col_types = readr::cols(
                                 serial_number = readr::col_character()
                              ))
   expect_equal(written$serial_number, im$serial_number)
   expect_equal(written$Proportion_Time_Inundated, im$Proportion_Time_Inundated)
   expect_equal(written$Site, im$Site)
   expect_equal(written$deployment_date, im$deployment_date)
})
