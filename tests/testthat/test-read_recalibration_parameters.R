test_that("read_recalibration_parameters() creates a missing file", {
   path <- tempfile(fileext = ".yml")
   on.exit(unlink(path))

   expect_false(file.exists(path))

   parameters <- read_recalibration_parameters(path)

   expect_true(file.exists(path))
   expect_equal(parameters, list(no_manual_exclusion = FALSE,
                                 no_recalibration = FALSE,
                                 recalibration_complete = FALSE))

   on_disk <- yaml::read_yaml(path)
   flags <- c("no_manual_exclusion", "no_recalibration",
              "recalibration_complete")
   expect_equal(on_disk[flags],
                list(no_manual_exclusion = FALSE, no_recalibration = FALSE,
                     recalibration_complete = FALSE))
})

test_that("read_recalibration_parameters() backfills missing flags", {
   path <- tempfile(fileext = ".yml")
   on.exit(unlink(path))

   yaml::write_yaml(list(recalibration_complete = TRUE), path)

   parameters <- read_recalibration_parameters(path)

   expect_equal(parameters, list(recalibration_complete = TRUE,
                                 no_manual_exclusion = FALSE,
                                 no_recalibration = FALSE))

   on_disk <- yaml::read_yaml(path)
   expect_true(on_disk$recalibration_complete)
   expect_false(on_disk$no_manual_exclusion)
   expect_false(on_disk$no_recalibration)
})

test_that("read_recalibration_parameters() leaves a complete file untouched", {
   path <- tempfile(fileext = ".yml")
   on.exit(unlink(path))

   yaml::write_yaml(list(no_manual_exclusion = TRUE, no_recalibration = FALSE,
                         recalibration_complete = TRUE), path)
   mtime_before <- file.info(path)$mtime

   Sys.sleep(0.1)
   parameters <- read_recalibration_parameters(path)

   expect_equal(parameters, list(no_manual_exclusion = TRUE,
                                 no_recalibration = FALSE,
                                 recalibration_complete = TRUE))
   expect_equal(file.info(path)$mtime, mtime_before)
})
