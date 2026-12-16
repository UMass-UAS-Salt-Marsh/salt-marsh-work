type_synonyms <- tibble::tribble(
   ~type,   ~synonym,
   "Plat",  "Plat",
   "Plat",  "plat",
   "Plat",  "Platform",
   "Edge",  "Edge",
   "Ditch", "Ditch",
   "Creek", "Creek",
   "Creek", "chan",
   "Pond",  "Pond",
   "Baro",  "baro"
)

test_that("read_water_logger_deployments() reads a csv file", {
   tmp <- tempfile(fileext = ".csv")
   on.exit(unlink(tmp))

   readr::write_csv(
      tibble::tibble(
         `Serial #`      = 12345678,
         `Date Deployed` = "9/15/2022",
         `Time Deployed` = "4:00:00 PM",
         `Date Pulled`   = "10/7/2022",
         `Time Pulled`   = "1:30:00 PM",
         Northings       = 4613715.8,
         Eastings        = 413682.3,
         Elevation       = 0.158,
         Type            = "Plat"
      ),
      tmp
   )

   deployments <- read_water_logger_deployments(tmp, type_synonyms)

   expect_equal(deployments$serial, 12345678)
   expect_s3_class(deployments$date_time_deployed, "POSIXct")
   expect_equal(
      format(deployments$date_time_deployed, "%Y-%m-%d %H:%M:%S"),
      "2022-09-15 16:00:00"
   )
   expect_equal(
      format(deployments$date_time_pulled, "%Y-%m-%d %H:%M:%S"),
      "2022-10-07 13:30:00"
   )
   expect_equal(deployments$elevation, 0.158)
   expect_equal(deployments$type, "Plat")
})

test_that("read_water_logger_deployments() reads an xlsx file", {
   fixture <- test_path("fixtures", "deployment_sample.xlsx")

   deployments <- read_water_logger_deployments(fixture, type_synonyms)

   expect_s3_class(deployments$date_time_deployed, "POSIXct")
   expect_true(20358395 %in% deployments$serial)

   row <- deployments[deployments$serial == 20358395, ]
   expect_equal(
      format(row$date_time_deployed, "%Y-%m-%d %H:%M:%S"),
      "2022-10-19 16:00:00"
   )
})

test_that("read_water_logger_deployments() canonicalizes type, drops Baro", {
   tmp <- tempfile(fileext = ".csv")
   on.exit(unlink(tmp))

   readr::write_csv(
      tibble::tibble(
         `Serial #`      = c(12345678, 87654321),
         `Date Deployed` = c("9/15/2022", "9/15/2022"),
         `Time Deployed` = c("4:00:00 PM", "4:00:00 PM"),
         `Date Pulled`   = c("10/7/2022", "10/7/2022"),
         `Time Pulled`   = c("1:30:00 PM", "1:30:00 PM"),
         Northings       = c(4613715.8, 4613700.1),
         Eastings        = c(413682.3, 413670.4),
         Elevation       = c(0.158, 0.2),
         Type            = c("plat", "baro")
      ),
      tmp
   )

   deployments <- read_water_logger_deployments(tmp, type_synonyms)

   expect_equal(deployments$serial, 12345678)
   expect_equal(deployments$type, "Plat")
})

test_that("read_water_logger_deployments() drops rows via Exclude column", {
   tmp <- tempfile(fileext = ".csv")
   on.exit(unlink(tmp))

   readr::write_csv(
      tibble::tibble(
         `Serial #`      = c(11111111, 22222222, 33333333, 44444444),
         `Date Deployed` = rep("9/15/2022", 4),
         `Time Deployed` = rep("4:00:00 PM", 4),
         `Date Pulled`   = rep("10/7/2022", 4),
         `Time Pulled`   = rep("1:30:00 PM", 4),
         Northings       = rep(4613715.8, 4),
         Eastings        = rep(413682.3, 4),
         Elevation       = rep(0.158, 4),
         Type            = rep("Plat", 4),
         Exclude         = c("TRUE", "FALSE", NA, NA)
      ),
      tmp
   )

   deployments <- read_water_logger_deployments(tmp, type_synonyms)

   expect_equal(deployments$serial, c(22222222, 33333333, 44444444))
   expect_false("exclude" %in% names(deployments))
})

test_that("read_water_logger_deployments() treats numeric Exclude as a flag", {
   tmp <- tempfile(fileext = ".csv")
   on.exit(unlink(tmp))

   readr::write_csv(
      tibble::tibble(
         `Serial #`      = c(11111111, 22222222, 33333333),
         `Date Deployed` = rep("9/15/2022", 3),
         `Time Deployed` = rep("4:00:00 PM", 3),
         `Date Pulled`   = rep("10/7/2022", 3),
         `Time Pulled`   = rep("1:30:00 PM", 3),
         Northings       = rep(4613715.8, 3),
         Eastings        = rep(413682.3, 3),
         Elevation       = rep(0.158, 3),
         Type            = rep("Plat", 3),
         Exclude         = c(1, 0, NA)
      ),
      tmp
   )

   deployments <- read_water_logger_deployments(tmp, type_synonyms)

   expect_equal(deployments$serial, c(22222222, 33333333))
})

test_that("read_water_logger_deployments() errors on an unmapped type", {
   tmp <- tempfile(fileext = ".csv")
   on.exit(unlink(tmp))

   readr::write_csv(
      tibble::tibble(
         `Serial #`      = 12345678,
         `Date Deployed` = "9/15/2022",
         `Time Deployed` = "4:00:00 PM",
         `Date Pulled`   = "10/7/2022",
         `Time Pulled`   = "1:30:00 PM",
         Northings       = 4613715.8,
         Eastings        = 413682.3,
         Elevation       = 0.158,
         Type            = "mystery"
      ),
      tmp
   )

   expect_error(
      read_water_logger_deployments(tmp, type_synonyms),
      "mystery"
   )
})
