#' Read (or create) a deployment's recalibration_parameters.yml
#'
#' Reads the three flags [recalibrate()] and
#' [resolve_deployment_file()] use to gate recalibration:
#' `no_manual_exclusion`, `no_recalibration`, and
#' `recalibration_complete` (all defaulting to `FALSE`). Keeps the
#' file forward-compatible as flags get added over time:
#'
#' - **Missing entirely** -- created with all three flags at their
#'   default values.
#' - **Exists, but missing one or more of the three flags** -- the
#'   missing flags are added at their default values and the file is
#'   written back; flags already present are left untouched.
#' - **Exists with all three flags present** -- left alone entirely,
#'   so a human's `recalibration_complete: true` (or either other
#'   flag) is never clobbered by a later call.
#'
#' @param path Path to `recalibration_parameters.yml` -- no
#'    `<site>_<date_deployed>_` prefix, since its deployment folder
#'    already scopes that (see `recalibration_parameters_file` in
#'    `inundation_metrics/paths.yml`).
#'
#' @return Named list with the three flags (`no_manual_exclusion`,
#'    `no_recalibration`, `recalibration_complete`), each coerced to
#'    `TRUE`/`FALSE`. Any other keys already present in the file are
#'    preserved in the returned list as-is.
#' @export
#'
#' @examples
#' \dontrun{
#' pathtools::set_path_scheme("inundation_metrics/paths.yml")
#' path <- pathtools::get_path("recalibration_parameters_file",
#'                             site = "peg", date_deployed = "2023_08_03")
#' read_recalibration_parameters(path)
#' }
read_recalibration_parameters <- function(path) {

   defaults <- list(no_manual_exclusion = FALSE,
                    no_recalibration = FALSE,
                    recalibration_complete = FALSE)

   if (!file.exists(path)) {
      yaml::write_yaml(defaults, path)
      return(defaults)
   }

   parameters <- yaml::read_yaml(path)

   missing_flags <- setdiff(names(defaults), names(parameters))
   if (length(missing_flags) > 0) {
      parameters[missing_flags] <- defaults[missing_flags]
      yaml::write_yaml(parameters, path)
   }

   for (flag in names(defaults)) {
      parameters[[flag]] <- isTRUE(parameters[[flag]])
   }

   parameters
}
