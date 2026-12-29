#' List a site's water-logger deployment dates
#'
#' Scans a site's `water_logger` directory (resolved via
#' [pathtools::get_path()] against the `water_logger_root` template
#' in `inundation_metrics/paths.yml`) for deployment-date
#' subdirectories named `YYYY_MM_DD`, per the site data layout
#' documented in `CLAUDE.md`. A site can have more than one
#' deployment on record -- PEG currently has both `"2023_08_03"` and
#' `"2025_10_28"`.
#'
#' @param site Lidar-style lowercase site code (e.g. `"rr"`, `"peg"`),
#'    matching `inundation_metrics/paths.yml`'s `site` parameter.
#'
#' @return Character vector of `date_deployed` strings found, sorted
#'    ascending. `character(0)` if the site's `water_logger`
#'    directory doesn't exist yet or has no deployment-date
#'    subdirectories.
#'
#' @examples
#' \dontrun{
#' pathtools::set_path_scheme("inundation_metrics/paths.yml")
#' list_deployment_dates("peg")
#' }
list_deployment_dates <- function(site) {

   root <- pathtools::get_path("water_logger_root", site = site)

   if (!dir.exists(root)) {
      return(character(0))
   }

   entries <- list.dirs(root, full.names = FALSE, recursive = FALSE)
   sort(entries[grepl("^[0-9]{4}_[0-9]{2}_[0-9]{2}$", entries)])
}
