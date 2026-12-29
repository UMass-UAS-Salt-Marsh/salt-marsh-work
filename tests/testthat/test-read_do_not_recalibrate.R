test_that("read_do_not_recalibrate() returns empty for a missing file", {
   path <- tempfile(fileext = ".csv")

   d <- read_do_not_recalibrate(path)

   expect_equal(names(d), c("serial", "reason"))
   expect_equal(nrow(d), 0)
})

test_that("read_do_not_recalibrate() reads an existing file", {
   path <- tempfile(fileext = ".csv")
   on.exit(unlink(path))

   readr::write_csv(
      tibble::tibble(serial = c(11111111, 22222222),
                     reason = c("sinking in mud", "known bad elevation")),
      path
   )

   d <- read_do_not_recalibrate(path)

   expect_equal(d$serial, c("11111111", "22222222"))
   expect_true(is.character(d$serial))
   expect_equal(d$reason, c("sinking in mud", "known bad elevation"))
})
