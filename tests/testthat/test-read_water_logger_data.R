make_logger_csv <- function(serial, times, depths) {
   path <- file.path(tempdir(), paste0(serial, "_cal.csv"))

   header <- sprintf(
      paste0(
         '"#","Date Time, GMT-04:00",',
         '"Abs Pres, kPa (LGR S/N: %s, SEN S/N: %s, LBL: kPa)",',
         '"Temp, C (LGR S/N: %s)",',
         '"Abs Pres Barom., kPa (LGR S/N: 99999999)",',
         '"Water Level, meters (LGR S/N: %s)"'
      ),
      serial, serial, serial, serial
   )

   rows <- sprintf("%d,%s,100,15,100,%s",
                   seq_along(times),
                   format(times, "%m/%d/%y %I:%M:%S %p"),
                   depths)

   writeLines(c(sprintf('"Plot Title: %s"', serial), header, rows), path)
   path
}

test_that("read_water_logger_data() reads a csv water_level file", {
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

   data <- read_water_logger_data(path, deployments)

   expect_true(all(c("date_time", "depth") %in% names(data)))
   expect_equal(nrow(data), 20)
   expect_equal(unique(data$serial), serial)
   expect_true(all(data$depth %in% c(0.1, 0.3)))
})

test_that("read_water_logger_data() trims a trailing run of NA depth", {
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
      data <- read_water_logger_data(path, deployments),
      "dropped 5 trailing row"
   )

   expect_equal(nrow(data), 15)
   expect_false(any(is.na(data$depth)))
})

test_that("read_water_logger_data() errors when all depth is NA", {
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

   expect_error(read_water_logger_data(path, deployments),
                "no valid depth readings")
})

test_that("read_water_logger_data() errors on missing deployed time", {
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

   expect_error(read_water_logger_data(path, deployments),
                "missing deployed or pulled date/time")
})
