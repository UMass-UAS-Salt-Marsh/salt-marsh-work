#' Resolve a deployment's info file, trying `.csv` then `.xlsx`
#'
#' The deployment-info file for a given site/deployment-date keeps a
#' fixed basename (`<site>_<date_deployed>_deployments`) but either a
#' `.csv` or `.xlsx` extension, depending on how it was delivered --
#' see the data-layout convention in `CLAUDE.md`. `pathtools` has no
#' alternate-extension mechanism, so this tries both templates from
#' `inundation_metrics/paths.yml` in turn.
#'
#' @param site Lidar-style lowercase site code (e.g. `"rr"`, `"peg"`).
#' @param date_deployed Deployment date string, `"YYYY_MM_DD"`.
#' @param apply_recalibration If `FALSE` (the default), always returns
#'    the raw deployment file -- used by [recalibrate()] itself (which
#'    must never read its own recalibrated output back as input, or
#'    each rerun would compound the correction) and by the
#'    recalibration report `.Rmd`s. If `TRUE` (used by
#'    `02_calculate_metrics_and_combine.R`), reads
#'    `recalibration_parameters_file` (see
#'    [read_recalibration_parameters()]) and returns
#'    `recalibrated_deployment_file` instead when
#'    `recalibration_complete: true`, or falls back to the raw file
#'    when `no_recalibration: true`. Errors if neither flag licenses a
#'    clear choice, or if `recalibration_complete: true` but the
#'    recalibrated file doesn't actually exist yet.
#'
#' @return Path to the resolved deployment-info file.
#'
#' @examples
#' \dontrun{
#' pathtools::set_path_scheme("inundation_metrics/paths.yml")
#' resolve_deployment_file("peg", "2023_08_03")
#' resolve_deployment_file("peg", "2023_08_03", apply_recalibration = TRUE)
#' }
resolve_deployment_file <- function(site, date_deployed,
                                    apply_recalibration = FALSE) {

   csv_path <- pathtools::get_path("deployment_file_csv", site = site,
                                   date_deployed = date_deployed)
   xlsx_path <- pathtools::get_path("deployment_file_xlsx", site = site,
                                    date_deployed = date_deployed)

   if (file.exists(csv_path)) {
      raw_path <- csv_path
   } else if (file.exists(xlsx_path)) {
      raw_path <- xlsx_path
   } else {
      stop(sprintf(
         "No deployment file found for site '%s', date '%s' (tried %s and %s).",
         site, date_deployed, csv_path, xlsx_path
      ))
   }

   if (!apply_recalibration) {
      return(raw_path)
   }

   parameters_file <- pathtools::get_path(
      "recalibration_parameters_file", site = site,
      date_deployed = date_deployed
   )
   parameters <- read_recalibration_parameters(parameters_file)

   if (parameters$recalibration_complete) {
      recalibrated_path <- pathtools::get_path(
         "recalibrated_deployment_file", site = site,
         date_deployed = date_deployed
      )
      if (!file.exists(recalibrated_path)) {
         stop(sprintf(
            paste("resolve_deployment_file(): recalibration_complete is",
                  "TRUE in %s but %s does not exist."),
            parameters_file, recalibrated_path
         ))
      }
      return(recalibrated_path)
   }

   if (parameters$no_recalibration) {
      return(raw_path)
   }

   stop(sprintf(
      paste("resolve_deployment_file(): recalibration for site '%s', date",
            "'%s' hasn't been marked complete; set recalibration_complete:",
            "true in %s once reviewed, or no_recalibration: true to use raw",
            "surveyed elevations."),
      site, date_deployed, parameters_file
   ))
}
