test_that("process_logger() reads a csv water_level file", {
   serial <- "12345678"
   times <- seq(as.POSIXct("2023-01-01 00:00:00", tz = "UTC"),
                by = "10 min", length.out = 20)
   depths <- rep(c(0.1, 0.3), 10)

   path <- make_logger_csv(serial, times, depths)
   on.exit(unlink(path))

   deployments <- tibble::tibble(
      serial = serial,
      date_time_deployed = as.POSIXct("2022-12-31 23:55:00", tz = "UTC"),
      date_time_pulled = as.POSIXct("2023-01-01 04:00:00", tz = "UTC"),
      elevation = 1,
      type = "Plat"
   )

   data <- process_logger(path, deployments)

   expect_true(all(c("date_time", "depth") %in% names(data)))
   expect_equal(nrow(data), 20)
   expect_equal(unique(data$serial), serial)
   expect_true(all(data$depth %in% c(0.1, 0.3)))
})

test_that("process_logger() trims a trailing run of NA depth", {
   serial <- "12345678"
   times <- seq(as.POSIXct("2023-01-01 00:00:00", tz = "UTC"),
                by = "10 min", length.out = 20)
   depths <- c(rep(0.1, 15), rep(NA, 5))

   path <- make_logger_csv(serial, times, depths)
   on.exit(unlink(path))

   deployments <- tibble::tibble(
      serial = serial,
      date_time_deployed = as.POSIXct("2022-12-31 23:55:00", tz = "UTC"),
      date_time_pulled = as.POSIXct("2023-01-01 04:00:00", tz = "UTC"),
      elevation = 1,
      type = "Plat"
   )

   expect_message(
      data <- process_logger(path, deployments),
      "dropped 5 trailing row"
   )

   expect_equal(nrow(data), 15)
   expect_false(any(is.na(data$depth)))
})

test_that("process_logger() errors when all depth is NA", {
   serial <- "12345678"
   times <- seq(as.POSIXct("2023-01-01 00:00:00", tz = "UTC"),
                by = "10 min", length.out = 20)
   depths <- rep(NA, 20)

   path <- make_logger_csv(serial, times, depths)
   on.exit(unlink(path))

   deployments <- tibble::tibble(
      serial = serial,
      date_time_deployed = as.POSIXct("2022-12-31 23:55:00", tz = "UTC"),
      date_time_pulled = as.POSIXct("2023-01-01 04:00:00", tz = "UTC"),
      elevation = 1,
      type = "Plat"
   )

   expect_error(process_logger(path, deployments),
                "no valid depth readings")
})

test_that("process_logger() errors on missing deployed time", {
   serial <- "12345678"
   times <- seq(as.POSIXct("2023-01-01 00:00:00", tz = "UTC"),
                by = "10 min", length.out = 20)
   depths <- rep(0.1, 20)

   path <- make_logger_csv(serial, times, depths)
   on.exit(unlink(path))

   deployments <- tibble::tibble(
      serial = serial,
      date_time_deployed = as.POSIXct(NA),
      date_time_pulled = as.POSIXct("2023-01-01 04:00:00", tz = "UTC"),
      elevation = 1,
      type = "Plat"
   )

   expect_error(process_logger(path, deployments),
                "missing deployed or pulled date/time")
})
