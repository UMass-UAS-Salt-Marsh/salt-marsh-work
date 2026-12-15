make_water_logger_scheme <- function(sites_data_root) {
   scheme_file <- tempfile(fileext = ".yml")
   yaml::write_yaml(
      list(
         paths = list(
            sites_data_root = sites_data_root,
            water_logger_root = list(
               template = "{@sites_data_root}/{site}/water_logger",
               type = "dir"
            )
         ),
         parameters = list(site = list("testsite", "nosite"))
      ),
      scheme_file
   )
   pathtools::path_scheme(scheme_file)
}

test_that("list_deployment_dates() finds date-named subdirectories", {
   site_root <- tempfile()
   dir.create(site_root)
   on.exit(unlink(site_root, recursive = TRUE))

   wl_root <- file.path(site_root, "testsite", "water_logger")
   dir.create(file.path(wl_root, "2023_08_03"), recursive = TRUE)
   dir.create(file.path(wl_root, "2025_10_28"), recursive = TRUE)
   dir.create(file.path(wl_root, "2022"), recursive = TRUE) # not YYYY_MM_DD

   scheme <- make_water_logger_scheme(site_root)

   pathtools::with_path_scheme(scheme, {
      expect_equal(list_deployment_dates("testsite"),
                   c("2023_08_03", "2025_10_28"))
   })
})

test_that("list_deployment_dates() returns character(0) when absent", {
   site_root <- tempfile()
   dir.create(site_root)
   on.exit(unlink(site_root, recursive = TRUE))

   scheme <- make_water_logger_scheme(site_root)

   pathtools::with_path_scheme(scheme, {
      expect_equal(list_deployment_dates("nosite"), character(0))
   })
})
