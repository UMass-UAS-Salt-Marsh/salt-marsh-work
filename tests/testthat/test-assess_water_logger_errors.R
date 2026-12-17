test_that("assess_water_logger_errors() computes ratio as abs(mean)/sd", {
   # process_logger() requires >= 10 observations in the deployment
   # window, so pad with 8 extra timestamps beyond the 2 we designate
   # as the common high tides -- their depths don't matter, since
   # calculate_water_surface_elevation() filters down to only the
   # common-high-tide timestamps before assess_water_logger_errors()
   # ever looks at depth.
   times <- seq(as.POSIXct("2023-01-01 00:00:00", tz = "UTC"),
                by = "10 min", length.out = 10)
   common_high_tides <- times[1:2]

   # Logger A: water surface elevation at the 2 high tides =
   # elevation + depth = c(10, 11). Logger B: c(12, 12).
   path_a <- make_logger_csv("11111111", times, depths = c(1, 2, rep(1, 8)))
   path_b <- make_logger_csv("22222222", times, depths = c(1, 1, rep(1, 8)))
   on.exit(unlink(c(path_a, path_b)))

   deployments <- tibble::tibble(
      serial = c("11111111", "22222222"),
      date_time_deployed = as.POSIXct("2022-12-31 23:55:00", tz = "UTC"),
      date_time_pulled = as.POSIXct("2023-01-01 04:00:00", tz = "UTC"),
      elevation = c(9, 11),
      type = c("Plat", "Plat")
   )

   result <- assess_water_logger_errors(dirname(path_a), deployments,
                                        common_high_tides, min_depth = 0.1,
                                        min_tide_fraction = 0)

   # Per-time-step differences from the mean:
   # t1: wse = (10, 12), mean = 11 -> diff = (-1, 1)
   # t2: wse = (11, 12), mean = 11.5 -> diff = (-0.5, 0.5)
   # logger A: mean_wse_diff = -0.75, sd_wse_diff = sqrt(0.125)
   expected_ratio <- abs(-0.75) / sqrt(0.125)

   summary <- result$summary
   result_a <- summary[summary$serial == "11111111", ]
   expect_equal(result_a$mean_wse_diff, -0.75)
   expect_equal(result_a$sd_wse_diff, sqrt(0.125))
   expect_equal(result_a$ratio, expected_ratio)

   # The old formula (abs(sd / mean)) would have given the reciprocal --
   # confirm we're not accidentally back to it.
   expect_false(isTRUE(all.equal(result_a$ratio, 1 / expected_ratio)))

   # Per-tide consensus: one row per common high tide, across loggers.
   consensus <- result$consensus
   expect_equal(nrow(consensus), 2)
   expect_equal(consensus$mean_wse, c(11, 11.5))
   expect_equal(consensus$sd_wse, c(sd(c(10, 12)), sd(c(11, 12))))
})

test_that("assess_water_logger_errors() filters by min_tide_fraction", {
   times <- seq(as.POSIXct("2023-01-01 00:00:00", tz = "UTC"),
                by = "10 min", length.out = 10)
   common_high_tides <- times[1:3]

   # Elevation 9/11, as above. Water surface elevation (elevation +
   # depth) at the 3 common high tides:
   #   tide 1: (10, 12),   mean = 11
   #   tide 2: (11, 12),   mean = 11.5  (the deployment's peak)
   #   tide 3: (9.15, 11.15), mean = 10.15 (a lower, neap-like tide)
   path_a <- make_logger_csv("11111111",
                             times, depths = c(1, 2, 0.15, rep(1, 7)))
   path_b <- make_logger_csv("22222222",
                             times, depths = c(1, 1, 0.15, rep(1, 7)))
   on.exit(unlink(c(path_a, path_b)))

   deployments <- tibble::tibble(
      serial = c("11111111", "22222222"),
      date_time_deployed = as.POSIXct("2022-12-31 23:55:00", tz = "UTC"),
      date_time_pulled = as.POSIXct("2023-01-01 04:00:00", tz = "UTC"),
      elevation = c(9, 11),
      type = c("Plat", "Plat")
   )

   # min_tide_fraction = 0 keeps every common high tide.
   unfiltered_result <- assess_water_logger_errors(dirname(path_a),
                                                   deployments,
                                                   common_high_tides,
                                                   min_depth = 0.1,
                                                   min_tide_fraction = 0)
   expect_equal(nrow(unfiltered_result$consensus), 3)
   result_a_unfiltered <- unfiltered_result$summary[
      unfiltered_result$summary$serial == "11111111",
   ]
   expect_equal(result_a_unfiltered$n, 3)

   # 10.15 / 11.5 =~ 0.883, so a fraction above that drops tide 3 but
   # keeps tides 1 and 2.
   filtered_result <- assess_water_logger_errors(dirname(path_a),
                                                 deployments,
                                                 common_high_tides,
                                                 min_depth = 0.1,
                                                 min_tide_fraction = 0.95)
   consensus <- filtered_result$consensus
   expect_equal(nrow(consensus), 2)
   expect_equal(consensus$mean_wse, c(11, 11.5))

   result_a_filtered <- filtered_result$summary[
      filtered_result$summary$serial == "11111111",
   ]
   expect_equal(result_a_filtered$n, 2)
   expect_equal(result_a_filtered$mean_wse_diff, -0.75)

   # The new default (0.9) also drops tide 3 (10.15 / 11.5 =~ 0.883).
   default_result <- assess_water_logger_errors(dirname(path_a), deployments,
                                                common_high_tides,
                                                min_depth = 0.1)
   expect_equal(nrow(default_result$consensus), 2)
})

test_that("assess_water_logger_errors() flags candidate_adjustment", {
   # Same fixture/values as the first test above: logger A has
   # mean_wse_diff = -0.75, sd_wse_diff = sqrt(0.125), so
   # ratio = abs(-0.75) / sqrt(0.125) =~ 2.12, n = 2.
   times <- seq(as.POSIXct("2023-01-01 00:00:00", tz = "UTC"),
                by = "10 min", length.out = 10)
   common_high_tides <- times[1:2]

   path_a <- make_logger_csv("11111111", times, depths = c(1, 2, rep(1, 8)))
   path_b <- make_logger_csv("22222222", times, depths = c(1, 1, rep(1, 8)))
   on.exit(unlink(c(path_a, path_b)))

   deployments <- tibble::tibble(
      serial = c("11111111", "22222222"),
      date_time_deployed = as.POSIXct("2022-12-31 23:55:00", tz = "UTC"),
      date_time_pulled = as.POSIXct("2023-01-01 04:00:00", tz = "UTC"),
      elevation = c(9, 11),
      type = c("Plat", "Plat")
   )

   get_flag_a <- function(min_n_for_adjustment, min_ratio_for_adjustment) {
      result <- assess_water_logger_errors(
         dirname(path_a), deployments, common_high_tides,
         min_depth = 0.1, min_tide_fraction = 0,
         min_n_for_adjustment = min_n_for_adjustment,
         min_ratio_for_adjustment = min_ratio_for_adjustment
      )
      result$summary$candidate_adjustment[result$summary$serial ==
                                             "11111111"]
   }

   # n = 2 meets a threshold of 2, and ratio =~ 2.12 meets 1.5 -> TRUE.
   expect_true(get_flag_a(2, 1.5))
   # n = 2 fails a threshold of 3, regardless of ratio.
   expect_false(get_flag_a(3, 1.5))
   # ratio =~ 2.12 fails a threshold of 3, regardless of n.
   expect_false(get_flag_a(2, 3))
   # The real defaults (n >= 10) fail for this 2-tide fixture.
   expect_false(get_flag_a(10, 1.5))
})
