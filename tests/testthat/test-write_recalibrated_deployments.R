test_that("write_recalibrated_deployments() corrects use == TRUE loggers", {
   deployment_file <- tempfile(fileext = ".csv")
   output_file <- tempfile(fileext = ".csv")
   on.exit(unlink(c(deployment_file, output_file)))

   readr::write_csv(
      tibble::tibble(
         `Serial #`      = c(11111111, 22222222, 33333333),
         `Date Deployed` = rep("12/31/2022", 3),
         `Time Deployed` = rep("11:55:00 PM", 3),
         `Date Pulled`   = rep("1/2/2023", 3),
         `Time Pulled`   = rep("1:00:00 AM", 3),
         Northings       = rep(4613715.8, 3),
         Eastings        = rep(413682.3, 3),
         Elevation       = c(9, 10, 11),
         Type            = rep("Plat", 3)
      ),
      deployment_file
   )

   spatial <- tibble::tibble(
      serial = c("11111111", "22222222"),
      mean_wse_diff = c(0.5, -0.2),
      use = c(TRUE, FALSE)
   )

   write_recalibrated_deployments(deployment_file, spatial, output_file)

   result <- readr::read_csv(output_file, show_col_types = FALSE,
                             col_types = readr::cols(
                                `Serial #` = readr::col_character()
                             ))

   expect_equal(result$`Original Elevation`, c(9, 10, 11))
   # 11111111: use -> corrected (9 - 0.5); 22222222: not use -> unchanged;
   # 33333333: absent from spatial entirely -> unchanged.
   expect_equal(result$Elevation[result$`Serial #` == "11111111"], 9 - 0.5)
   expect_equal(result$Elevation[result$`Serial #` == "22222222"], 10)
   expect_equal(result$Elevation[result$`Serial #` == "33333333"], 11)
})
