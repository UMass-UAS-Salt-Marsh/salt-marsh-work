#' Write one deployment's inundation metrics to its analysis directory
#'
#' Writes `im` (the per-logger metrics table from
#' [calculate_inundation_metrics()], as tagged with `Site` and
#' `deployment_date` in `01_calculate_metrics_and_combine.R`) to
#' `output_file`. This is the deployment-level counterpart to the
#' combined `sites_combined.Rds` -- written unconditionally for every
#' successfully processed deployment, independent of recalibration
#' sign-off, alongside the per-deployment `hydrology_report.html`. See
#' `dev/workplan.md`, Phase 8.
#'
#' @param im Per-logger inundation metrics for one deployment, as
#'    returned by [calculate_inundation_metrics()].
#' @param output_file Path to write the resulting `.csv` file to --
#'    normally `{analysis_dir}/inundation_metrics.csv`, where
#'    `analysis_dir` is resolved via
#'    `pathtools::get_path("analysis_dir", site =, date_deployed =)`.
#'    The parent directory is created if it doesn't exist yet.
#'
#' @return `output_file`, invisibly.
#' @export
#'
#' @examples
#' \dontrun{
#' write_deployment_metrics(im, "inundation_metrics.csv")
#' }
write_deployment_metrics <- function(im, output_file) {
   dir.create(dirname(output_file), recursive = TRUE, showWarnings = FALSE)
   readr::write_csv(im, output_file)
   invisible(output_file)
}
