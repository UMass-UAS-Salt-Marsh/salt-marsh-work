#' Write a deployment file's elevation-corrected counterpart
#'
#' Copies a raw `<site>_<date_deployed>_deployments.{csv,xlsx}` file
#' verbatim (every column, every logger -- not just the ones
#' recalibration scored), adds an `Original Elevation` column holding
#' the surveyed value, and overwrites `Elevation` with the corrected
#' value for loggers [prep_spatial_data()] flagged `use == TRUE`:
#' `elevation - mean_wse_diff`. A logger absent from `spatial`, or
#' present with `use == FALSE`, keeps its surveyed elevation in both
#' columns.
#'
#' @param deployment_file Path to the raw deployment file (`.csv` or
#'    `.xlsx`), read as-is -- unlike [read_water_logger_deployments()],
#'    column names and row set are not normalized or filtered.
#' @param spatial Per-logger summary from [prep_spatial_data()];
#'    must have `serial`, `mean_wse_diff`, and `use` columns.
#' @param output_file Path to write the resulting `.csv` file to
#'    (e.g. `<site>_<date_deployed>_recalibrated.csv`).
#'
#' @return `output_file`, invisibly.
#' @export
#'
#' @examples
#' \dontrun{
#' write_recalibrated_deployments(deployment_file, spatial,
#'                                "peg_2023_08_03_recalibrated.csv")
#' }
write_recalibrated_deployments <- function(deployment_file, spatial,
                                           output_file) {

   raw <- if (grepl("\\.xlsx?$", deployment_file, ignore.case = TRUE)) {
      readxl::read_excel(deployment_file)
   } else {
      readr::read_csv(deployment_file, show_col_types = FALSE)
   }

   serial_col <- if ("Serial #" %in% names(raw)) "Serial #" else "Serial"
   if (!serial_col %in% names(raw) || !"Elevation" %in% names(raw)) {
      stop("write_recalibrated_deployments(): deployment file is missing ",
           "a 'Serial'/'Serial #' or 'Elevation' column: ", deployment_file)
   }

   raw[["Original Elevation"]] <- raw[["Elevation"]]

   serials <- as.character(raw[[serial_col]])
   match_idx <- match(serials, spatial$serial)
   use <- !is.na(match_idx) & spatial$use[match_idx]

   correction <- rep(0, length(serials))
   correction[use] <- spatial$mean_wse_diff[match_idx[use]]
   raw[["Elevation"]] <- raw[["Elevation"]] - correction

   readr::write_csv(raw, output_file)

   invisible(output_file)
}
