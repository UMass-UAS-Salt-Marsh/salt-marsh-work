make_deployment_scheme <- function(sites_data_root) {
   scheme_file <- tempfile(fileext = ".yml")
   deployment_template <- "{@deployment_dir}/{site}_{date_deployed}_deployments"
   yaml::write_yaml(
      list(
         paths = list(
            sites_data_root = sites_data_root,
            water_logger_root = list(
               template = "{@sites_data_root}/{site}/water_logger",
               type = "dir"
            ),
            deployment_dir = list(
               template = "{@water_logger_root}/{date_deployed}",
               type = "dir"
            ),
            deployment_file_csv = list(
               template = paste0(deployment_template, ".csv"),
               type = "file"
            ),
            deployment_file_xlsx = list(
               template = paste0(deployment_template, ".xlsx"),
               type = "file"
            )
         ),
         parameters = list(site = list("testsite"), date_deployed = NULL)
      ),
      scheme_file
   )
   pathtools::path_scheme(scheme_file)
}

test_that("resolve_deployment_file() finds a csv deployment file", {
   site_root <- tempfile()
   deployment_dir <- file.path(site_root, "testsite", "water_logger",
                               "2023_08_03")
   dir.create(deployment_dir, recursive = TRUE)
   on.exit(unlink(site_root, recursive = TRUE))

   csv_path <- file.path(deployment_dir,
                         "testsite_2023_08_03_deployments.csv")
   file.create(csv_path)

   scheme <- make_deployment_scheme(site_root)

   pathtools::with_path_scheme(scheme, {
      resolved <- resolve_deployment_file("testsite", "2023_08_03")
      expect_equal(normalizePath(resolved), normalizePath(csv_path))
   })
})

test_that("resolve_deployment_file() falls back to xlsx", {
   site_root <- tempfile()
   deployment_dir <- file.path(site_root, "testsite", "water_logger",
                               "2023_08_03")
   dir.create(deployment_dir, recursive = TRUE)
   on.exit(unlink(site_root, recursive = TRUE))

   xlsx_path <- file.path(deployment_dir,
                          "testsite_2023_08_03_deployments.xlsx")
   file.create(xlsx_path)

   scheme <- make_deployment_scheme(site_root)

   pathtools::with_path_scheme(scheme, {
      resolved <- resolve_deployment_file("testsite", "2023_08_03")
      expect_equal(normalizePath(resolved), normalizePath(xlsx_path))
   })
})

test_that("resolve_deployment_file() errors clearly when neither exists", {
   site_root <- tempfile()
   deployment_dir <- file.path(site_root, "testsite", "water_logger",
                               "2023_08_03")
   dir.create(deployment_dir, recursive = TRUE)
   on.exit(unlink(site_root, recursive = TRUE))

   scheme <- make_deployment_scheme(site_root)

   pathtools::with_path_scheme(scheme, {
      expect_error(resolve_deployment_file("testsite", "2023_08_03"),
                   "No deployment file found")
   })
})
