test_that("recalibrate() writes CSVs tagged with site/date", {
   # find_common_high_tides() requires a tide to be detected by >= 3
   # loggers (its default min_count), so (unlike
   # test-assess_water_logger_errors.R, which feeds common_high_tides
   # in directly) this fixture needs 3 loggers with a real,
   # detectable semidiurnal tidal signal rather than a couple of
   # hand-picked timestamps.
   #
   # All 3 loggers share the exact same depth curve (so their high
   # tides land on identical timestamps, well above
   # find_common_high_tides()'s 3-logger/count-in-files threshold) --
   # only their `elevation` differs, which is what drives the
   # per-logger water-surface-elevation differences
   # assess_water_logger_errors() computes.
   # A period of exactly 740 min (not the real-world ~745 min
   # semidiurnal tide) keeps both peaks landing exactly on the
   # 10-minute sample grid -- a non-multiple-of-10 period puts one
   # peak's true maximum between two equal-valued samples, which
   # pracma::findpeaks() (correctly) doesn't treat as a peak.
   period_min <- 740
   peak_offset_min <- 200 # keeps both peaks well clear of the edges
   times <- seq(as.POSIXct("2023-01-01 00:00:00", tz = "UTC"),
                by = "10 min", length.out = 150)
   t_min <- as.numeric(difftime(times, times[1], units = "mins"))
   depths <- 0.3 + 0.25 * cos(2 * pi * (t_min - peak_offset_min) / period_min)

   serials <- c("11111111", "22222222", "33333333")
   paths <- vapply(serials, make_logger_csv, character(1),
                   times = times, depths = depths)
   calibrated_dir <- dirname(paths[1])
   on.exit(unlink(paths))

   deployment_file <- tempfile(fileext = ".csv")
   analysis_dir <- tempfile()
   on.exit(unlink(c(deployment_file, analysis_dir), recursive = TRUE),
           add = TRUE)

   readr::write_csv(
      tibble::tibble(
         `Serial #`      = as.numeric(serials),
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

   type_synonyms <- tibble::tibble(type = "Plat", synonym = "Plat")

   # do_not_recalibrate_file overridden to a nonexistent path, like
   # the other paths above, since "test_site" isn't a real on-disk
   # deployment pathtools could resolve one for -- see
   # read_do_not_recalibrate()'s own dedicated coverage in
   # test-read_do_not_recalibrate.R, and the blocked_file test below
   # for this function wiring one in.
   #
   # min_tide_fraction = 0 explicitly, decoupling this orchestration/
   # tagging test from whatever recalibrate()'s default is -- the
   # filter itself has its own dedicated coverage in
   # test-assess_water_logger_errors.R.
   result <- recalibrate(
      site = "test_site", date_deployed = "2023_01_01",
      min_depth = 0.1, min_tide_fraction = 0, render_report = FALSE,
      type_synonyms = type_synonyms, calibrated_dir = calibrated_dir,
      analysis_dir = analysis_dir, deployment_file = deployment_file,
      do_not_recalibrate_file = tempfile(fileext = ".csv"),
      recalibration_parameters_file = tempfile(fileext = ".yml")
   )

   expect_null(result$report_path)
   expect_null(result$recalibrated_file)

   # One row per logger; exact statistics are covered by
   # test-assess_water_logger_errors.R -- this checks the wrapper
   # ran the real pipeline end to end and tagged the output.
   expect_equal(sort(result$spatial$serial), sort(serials))
   expect_true(all(is.finite(result$spatial$mean_wse_diff)))
   expect_true(all(result$spatial$site == "test_site"))
   expect_true(all(result$spatial$deployment_date == "2023_01_01"))
   expect_true(all(result$spatial$min_tide_fraction == 0))
   expect_true(all(result$consensus$min_tide_fraction == 0))

   # No do_not_recalibrate_file -> nothing blocked, use == candidate.
   expect_true(all(!result$spatial$blocked))
   expect_equal(result$spatial$use, result$spatial$candidate)

   # 2 official high tides, each surviving with its +/-2 padding
   # points (5 each) since all 3 loggers cover the full window.
   expect_equal(nrow(result$consensus), 10)
   expect_equal(sum(result$consensus$is_official), 2)
   expect_true(all(result$consensus$site == "test_site"))

   summary_file <- file.path(analysis_dir, "recalibration_summary.csv")
   consensus_file <- file.path(analysis_dir, "recalibration_consensus.csv")
   expect_true(file.exists(summary_file))
   expect_true(file.exists(consensus_file))

   on_disk <- readr::read_csv(summary_file, show_col_types = FALSE,
                              col_types = readr::cols(
                                 serial = readr::col_character()
                              ))
   expect_equal(sort(on_disk$serial), sort(result$spatial$serial))
})

test_that("recalibrate() blocks loggers listed in do_not_recalibrate_file", {
   period_min <- 740
   peak_offset_min <- 200
   times <- seq(as.POSIXct("2023-01-01 00:00:00", tz = "UTC"),
                by = "10 min", length.out = 150)
   t_min <- as.numeric(difftime(times, times[1], units = "mins"))
   depths <- 0.3 + 0.25 * cos(2 * pi * (t_min - peak_offset_min) / period_min)

   serials <- c("11111111", "22222222", "33333333")
   paths <- vapply(serials, make_logger_csv, character(1),
                   times = times, depths = depths)
   calibrated_dir <- dirname(paths[1])
   on.exit(unlink(paths))

   deployment_file <- tempfile(fileext = ".csv")
   analysis_dir <- tempfile()
   do_not_recalibrate_file <- tempfile(fileext = ".csv")
   on.exit(unlink(c(deployment_file, analysis_dir,
                    do_not_recalibrate_file), recursive = TRUE),
           add = TRUE)

   readr::write_csv(
      tibble::tibble(
         `Serial #`      = as.numeric(serials),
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
   readr::write_csv(
      tibble::tibble(serial = "11111111", reason = "test block"),
      do_not_recalibrate_file
   )

   type_synonyms <- tibble::tibble(type = "Plat", synonym = "Plat")

   result <- recalibrate(
      site = "test_site", date_deployed = "2023_01_01",
      min_depth = 0.1, min_tide_fraction = 0, render_report = FALSE,
      type_synonyms = type_synonyms, calibrated_dir = calibrated_dir,
      analysis_dir = analysis_dir, deployment_file = deployment_file,
      do_not_recalibrate_file = do_not_recalibrate_file,
      recalibration_parameters_file = tempfile(fileext = ".yml")
   )

   expect_true(result$spatial$blocked[result$spatial$serial == "11111111"])
   expect_false(result$spatial$use[result$spatial$serial == "11111111"])
   expect_false(result$spatial$blocked[result$spatial$serial == "22222222"])
   expect_false(result$spatial$blocked[result$spatial$serial == "33333333"])
})

test_that("recalibrate() writes the recalibrated file once signed off", {
   period_min <- 740
   peak_offset_min <- 200
   times <- seq(as.POSIXct("2023-01-01 00:00:00", tz = "UTC"),
                by = "10 min", length.out = 150)
   t_min <- as.numeric(difftime(times, times[1], units = "mins"))
   depths <- 0.3 + 0.25 * cos(2 * pi * (t_min - peak_offset_min) / period_min)

   serials <- c("11111111", "22222222", "33333333")
   paths <- vapply(serials, make_logger_csv, character(1),
                   times = times, depths = depths)
   calibrated_dir <- dirname(paths[1])
   on.exit(unlink(paths))

   deployment_file <- tempfile(fileext = ".csv")
   analysis_dir <- tempfile()
   do_not_recalibrate_file <- tempfile(fileext = ".csv")
   recalibration_parameters_file <- tempfile(fileext = ".yml")
   recalibrated_file <- tempfile(fileext = ".csv")
   on.exit(unlink(c(deployment_file, analysis_dir, do_not_recalibrate_file,
                    recalibration_parameters_file, recalibrated_file),
                  recursive = TRUE), add = TRUE)

   readr::write_csv(
      tibble::tibble(
         `Serial #`      = as.numeric(serials),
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
   readr::write_csv(
      tibble::tibble(serial = character(0), reason = character(0)),
      do_not_recalibrate_file
   )
   yaml::write_yaml(
      list(no_manual_exclusion = FALSE, no_recalibration = FALSE,
           recalibration_complete = TRUE),
      recalibration_parameters_file
   )

   type_synonyms <- tibble::tibble(type = "Plat", synonym = "Plat")

   result <- recalibrate(
      site = "test_site", date_deployed = "2023_01_01",
      min_depth = 0.1, min_tide_fraction = 0, render_report = FALSE,
      type_synonyms = type_synonyms, calibrated_dir = calibrated_dir,
      analysis_dir = analysis_dir, deployment_file = deployment_file,
      do_not_recalibrate_file = do_not_recalibrate_file,
      recalibration_parameters_file = recalibration_parameters_file,
      recalibrated_file = recalibrated_file
   )

   expect_equal(result$recalibrated_file, recalibrated_file)
   expect_true(file.exists(recalibrated_file))

   on_disk <- readr::read_csv(recalibrated_file, show_col_types = FALSE,
                              col_types = readr::cols(
                                 `Serial #` = readr::col_character()
                              ))
   expect_true("Original Elevation" %in% names(on_disk))
   expect_equal(on_disk$`Original Elevation`, c(9, 10, 11))

   # Every logger with use == TRUE should differ from its original
   # elevation by exactly its mean_wse_diff; everything else unchanged.
   use_serials <- result$spatial$serial[result$spatial$use]
   for (serial in on_disk$`Serial #`) {
      row <- on_disk[on_disk$`Serial #` == serial, ]
      if (serial %in% use_serials) {
         diff <- result$spatial$mean_wse_diff[result$spatial$serial == serial]
         expect_equal(row$Elevation, row$`Original Elevation` - diff)
      } else {
         expect_equal(row$Elevation, row$`Original Elevation`)
      }
   }
})

test_that("recalibrate() errors if complete but manual review is unrecorded", {
   period_min <- 740
   peak_offset_min <- 200
   times <- seq(as.POSIXct("2023-01-01 00:00:00", tz = "UTC"),
                by = "10 min", length.out = 150)
   t_min <- as.numeric(difftime(times, times[1], units = "mins"))
   depths <- 0.3 + 0.25 * cos(2 * pi * (t_min - peak_offset_min) / period_min)

   serials <- c("11111111", "22222222", "33333333")
   paths <- vapply(serials, make_logger_csv, character(1),
                   times = times, depths = depths)
   calibrated_dir <- dirname(paths[1])
   on.exit(unlink(paths))

   deployment_file <- tempfile(fileext = ".csv")
   analysis_dir <- tempfile()
   do_not_recalibrate_file <- tempfile(fileext = ".csv") # never created
   recalibration_parameters_file <- tempfile(fileext = ".yml")
   on.exit(unlink(c(deployment_file, analysis_dir,
                    recalibration_parameters_file), recursive = TRUE),
           add = TRUE)

   readr::write_csv(
      tibble::tibble(
         `Serial #`      = as.numeric(serials),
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
   yaml::write_yaml(
      list(no_manual_exclusion = FALSE, no_recalibration = FALSE,
           recalibration_complete = TRUE),
      recalibration_parameters_file
   )

   type_synonyms <- tibble::tibble(type = "Plat", synonym = "Plat")

   expect_error(
      recalibrate(
         site = "test_site", date_deployed = "2023_01_01",
         min_depth = 0.1, min_tide_fraction = 0, render_report = FALSE,
         type_synonyms = type_synonyms, calibrated_dir = calibrated_dir,
         analysis_dir = analysis_dir, deployment_file = deployment_file,
         do_not_recalibrate_file = do_not_recalibrate_file,
         recalibration_parameters_file = recalibration_parameters_file
      ),
      "recalibration_complete is TRUE"
   )
})
