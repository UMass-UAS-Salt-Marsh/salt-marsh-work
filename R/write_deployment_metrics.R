#' Write one deployment's inundation metrics to its analysis directory
#'
#' Writes `im` (the per-logger metrics table from
#' [calculate_inundation_metrics()], as tagged with `Site` and
#' `deployment_date` in `01_calculate_metrics_and_combine.R`) to
#' `output_file`, and also writes a GeoPackage version
#' (`{site}_inundation_metrics.gpkg`, alongside `output_file`) so the
#' metrics can be opened directly in QGIS, with the site code in the
#' filename so it's clear which site is loaded when several are open
#' at once. This is the deployment-level counterpart to the combined
#' `sites_combined.Rds` -- written unconditionally for every
#' successfully processed deployment, independent of recalibration
#' sign-off, alongside the per-deployment `hydrology_report.html`. See
#' `dev/workplan.md`, Phase 8.
#'
#' Rows are placed using `im`'s `Easting`/`Northing` columns, in
#' **EPSG:26919** (NAD83 / UTM zone 19N) -- the legacy CRS field
#' survey coordinates for loggers (and ECPs) are recorded in, matching
#' [`prep_spatial_data()`]'s existing precedent for these same
#' columns; see `CRS.md`. A row with a missing `Easting`/`Northing`
#' can't be placed and is dropped from the GeoPackage (with a
#' warning), but is still written to the `.csv`.
#'
#' @param im Per-logger inundation metrics for one deployment, as
#'    returned by [calculate_inundation_metrics()], with a `Site`
#'    column already set to a single, consistent site code (as
#'    `01_calculate_metrics_and_combine.R` does before calling this).
#' @param output_file Path to write the resulting `.csv` file to --
#'    normally `{analysis_dir}/inundation_metrics.csv`, where
#'    `analysis_dir` is resolved via
#'    `pathtools::get_path("analysis_dir", site =, date_deployed =)`.
#'    The parent directory is created if it doesn't exist yet; the
#'    GeoPackage is written to that same directory.
#'
#' @return `c(output_file, gpkg_file)`, invisibly.
#' @export
#'
#' @examples
#' \dontrun{
#' write_deployment_metrics(im, "inundation_metrics.csv")
#' }
write_deployment_metrics <- function(im, output_file) {
   dir.create(dirname(output_file), recursive = TRUE, showWarnings = FALSE)
   readr::write_csv(im, output_file)

   site <- unique(im$Site)
   if (length(site) != 1L) {
      stop("write_deployment_metrics(): `im$Site` must be a single, ",
           "consistent site code -- found: ", paste(site, collapse = ", "))
   }

   gpkg_file <- file.path(dirname(output_file),
                          paste0(site, "_inundation_metrics.gpkg"))

   has_coords <- !is.na(im$Easting) & !is.na(im$Northing)
   if (!all(has_coords)) {
      warning("write_deployment_metrics(): ", sum(!has_coords), " of ",
              nrow(im), " row(s) missing Easting/Northing, excluded from ",
              gpkg_file)
   }

   im_sf <- sf::st_as_sf(im[has_coords, , drop = FALSE],
                         coords = c("Easting", "Northing"),
                         crs = 26919, remove = FALSE)
   sf::st_write(im_sf, gpkg_file, delete_dsn = TRUE, quiet = TRUE)

   invisible(c(output_file, gpkg_file))
}
