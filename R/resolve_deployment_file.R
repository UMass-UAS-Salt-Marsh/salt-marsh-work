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
#'
#' @return Path to the resolved deployment-info file.
#'
#' @examples
#' \dontrun{
#' pathtools::set_path_scheme("inundation_metrics/paths.yml")
#' resolve_deployment_file("peg", "2023_08_03")
#' }
resolve_deployment_file <- function(site, date_deployed) {

   csv_path <- pathtools::get_path("deployment_file_csv", site = site,
                                   date_deployed = date_deployed)
   if (file.exists(csv_path)) {
      return(csv_path)
   }

   xlsx_path <- pathtools::get_path("deployment_file_xlsx", site = site,
                                    date_deployed = date_deployed)
   if (file.exists(xlsx_path)) {
      return(xlsx_path)
   }

   stop(sprintf(
      "No deployment file found for site '%s', date '%s' (tried %s and %s).",
      site, date_deployed, csv_path, xlsx_path
   ))
}
