test_that("read_logger() standardizes column names and renames depth", {
   serial <- "12345678"
   times <- seq(as.POSIXct("2023-01-01 00:00:00", tz = "UTC"),
                by = "10 min", length.out = 20)
   depths <- rep(c(0.1, 0.3), 10)

   path <- make_logger_csv(serial, times, depths)
   on.exit(unlink(path))

   data <- read_logger(path)

   expect_true(all(c("date_time", "depth", "serial") %in% names(data)))
   expect_false(any(grepl("water_level|sensor_depth", names(data))))
   expect_equal(unique(data$serial), serial)
   expect_equal(nrow(data), 20)
})

test_that("read_logger() does not drop or trim any rows", {
   serial <- "12345678"
   times <- seq(as.POSIXct("2023-01-01 00:00:00", tz = "UTC"),
                by = "10 min", length.out = 20)
   # A trailing run of NA depth (logger ran out of storage) -- unlike
   # process_logger(), read_logger() must return it untouched.
   depths <- c(rep(0.1, 15), rep(NA, 5))

   path <- make_logger_csv(serial, times, depths)
   on.exit(unlink(path))

   data <- read_logger(path)

   expect_equal(nrow(data), 20)
   expect_equal(sum(is.na(data$depth)), 5)
})

test_that("read_logger() errors when the header serial doesn't match the filename", {
   serial <- "12345678"
   times <- seq(as.POSIXct("2023-01-01 00:00:00", tz = "UTC"),
                by = "10 min", length.out = 20)
   depths <- rep(0.1, 20)

   path <- make_logger_csv(serial, times, depths, header_serial = "99999999")
   on.exit(unlink(path))

   expect_error(read_logger(path))
})
