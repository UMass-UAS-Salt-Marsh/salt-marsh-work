test_that("add_exclude_column() appends a blank Exclude column", {
   tmp <- tempfile(fileext = ".csv")
   writeLines(c(
      "Serial #,Date Deployed,Type",
      "12345678,9/15/2022,Plat",
      "87654321,9/15/2022,Edge"
   ), tmp)
   backup <- sub("\\.csv$", "_original.csv", tmp)
   on.exit(unlink(c(tmp, backup)))

   suppressMessages(add_exclude_column(tmp))

   expect_equal(readLines(tmp), c(
      "Serial #,Date Deployed,Type,Exclude",
      "12345678,9/15/2022,Plat,",
      "87654321,9/15/2022,Edge,"
   ))

   # Original content is preserved as a backup.
   expect_true(file.exists(backup))
   expect_equal(readLines(backup), c(
      "Serial #,Date Deployed,Type",
      "12345678,9/15/2022,Plat",
      "87654321,9/15/2022,Edge"
   ))

   # The new column reads back as blank/NA, not as literal text.
   deployments <- read.csv(tmp)
   expect_true(all(is.na(deployments$Exclude)))
})

test_that("add_exclude_column() leaves a file with Exclude untouched", {
   tmp <- tempfile(fileext = ".csv")
   writeLines(c(
      "Serial #,Date Deployed,Type,Exclude",
      "12345678,9/15/2022,Plat,TRUE"
   ), tmp)
   backup <- sub("\\.csv$", "_original.csv", tmp)
   on.exit(unlink(c(tmp, backup)))

   expect_message(add_exclude_column(tmp), "already has an Exclude column")

   expect_equal(readLines(tmp), c(
      "Serial #,Date Deployed,Type,Exclude",
      "12345678,9/15/2022,Plat,TRUE"
   ))
   expect_false(file.exists(backup))
})

test_that("add_exclude_column() errors if the file doesn't exist", {
   expect_error(add_exclude_column(tempfile(fileext = ".csv")))
})

test_that("add_exclude_column() errors on a non-csv file", {
   tmp <- tempfile(fileext = ".txt")
   writeLines("Serial #,Date Deployed,Type", tmp)
   on.exit(unlink(tmp))

   expect_error(add_exclude_column(tmp))
})

test_that("add_exclude_column() errors if a backup already exists", {
   tmp <- tempfile(fileext = ".csv")
   writeLines("Serial #,Date Deployed,Type", tmp)
   backup <- sub("\\.csv$", "_original.csv", tmp)
   writeLines("leftover", backup)
   on.exit(unlink(c(tmp, backup)))

   expect_error(add_exclude_column(tmp), "backup copy already exists")
})
