#' Read a deployment's do-not-recalibrate list
#'
#' Reads the optional per-deployment list of loggers that should never
#' get an elevation correction, even if [assess_water_logger_errors()]
#' flags them as a candidate (e.g. because something about the site
#' makes a correction misleading for that specific logger). Most
#' deployments don't have one of these files yet -- see
#' `do_not_recalibrate_file` in `inundation_metrics/paths.yml`.
#'
#' @param path Path to a `<site>_<date_deployed>_do_not_recalibrate.csv`
#'    file, with `serial` and `reason` columns. A missing file is not
#'    an error -- it just means no logger is blocked for this
#'    deployment.
#' @return A data frame with `serial` (character) and `reason`
#'    columns, one row per blocked logger. Zero rows if `path` doesn't
#'    exist.
#' @export
#'
#' @examples
#' \dontrun{
#' pathtools::set_path_scheme("inundation_metrics/paths.yml")
#' path <- pathtools::get_path("do_not_recalibrate_file", site = "peg",
#'                             date_deployed = "2023_08_03")
#' read_do_not_recalibrate(path)
#' }
read_do_not_recalibrate <- function(path) {
   if (!file.exists(path)) {
      return(tibble::tibble(serial = character(0), reason = character(0)))
   }

   readr::read_csv(
      path, show_col_types = FALSE,
      col_types = readr::cols(serial = readr::col_character())
   )
}
