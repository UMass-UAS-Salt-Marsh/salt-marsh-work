#' Quantify logger recalibration and render its report for one deployment
#'
#' Single-call per-deployment pipeline: quantifies one site/
#' deployment's logger errors and (by default) renders its report.
#' `logger_recalibration/01_quantify_recalibration.R` calls this once
#' per deployment to avoid duplicating the pipeline itself; this
#' function is also useful on its own for rerunning just one
#' site/deployment -- e.g. after hand-editing a deployment file's
#' `Exclude` column to drop an outlier logger.
#'
#' @param site Lidar-style lowercase site code (e.g. `"peg"`).
#' @param date_deployed Deployment date string (e.g. `"2023_08_03"`),
#'    matching a subdirectory under the site's `water_logger_root`.
#' @param min_depth Minimum logger depth (meters) passed through to
#'    [find_common_high_tides()] and [assess_water_logger_errors()].
#' @param min_tide_fraction Passed through to
#'    [assess_water_logger_errors()]; see its `@param` for details.
#'    Default `0.9`; `0` keeps every common high tide.
#' @param render_report If `TRUE` (the default), also renders
#'    `logger_recalibration/recalibration_report.Rmd` to
#'    `analysis_dir`. The report re-derives its own
#'    `calibrated_dir`/`analysis_dir`/`deployment_file` from `site`
#'    and `date_deployed` rather than using this function's
#'    arguments, so it only works for a real, on-disk deployment; set
#'    `FALSE` to regenerate just the summary/consensus CSVs (e.g. for
#'    testing with overridden paths below).
#' @param type_synonyms Canonical type lookup table, as read from
#'    `inundation_metrics/Data/type_synonyms.txt` (see
#'    [read_water_logger_deployments()]). Defaults to reading that
#'    file; override for testing.
#' @param calibrated_dir,analysis_dir,deployment_file,do_not_recalibrate_file
#' @param recalibration_parameters_file,recalibrated_file
#'    Paths normally resolved via
#'    [pathtools::get_path()]/[resolve_deployment_file()] for
#'    `site`/`date_deployed`. Override any of them (e.g. to point at a
#'    temporary directory) for testing; `NULL` (the default) resolves
#'    them the normal way. `do_not_recalibrate_file` need not exist --
#'    see [read_do_not_recalibrate()]; `recalibration_parameters_file`
#'    is created with default values if it doesn't exist -- see
#'    [read_recalibration_parameters()]; `recalibrated_file` is only
#'    used (and only resolved via `pathtools` if `NULL`) when the
#'    flags say this call should write one -- see Details.
#'
#' @details
#' Assumes `pathtools::set_path_scheme("inundation_metrics/paths.yml")`
#' has already been called this session (same assumption
#' [list_deployment_dates()] and [resolve_deployment_file()] make).
#'
#' Unlike the batch driver scripts, a failure here is not caught and
#' skipped -- it's surfaced directly, since this function targets one
#' deployment the caller already cares about.
#'
#' Once a deployment's `recalibration_parameters_file` says
#' `recalibration_complete: true` *and* `no_recalibration: false`,
#' this also writes `<site>_<date_deployed>_recalibrated.csv` (see
#' [write_recalibrated_deployments()]) -- the elevation-corrected
#' counterpart to the raw deployment file that
#' `resolve_deployment_file(..., apply_recalibration = TRUE)` reads
#' downstream. Before that, it errors if `recalibration_complete:
#' true` but `do_not_recalibrate_file` doesn't exist *and*
#' `no_manual_exclusion` isn't `true` -- that combination claims the
#' manual geographic-pattern review is done while showing no sign it
#' ever happened.
#'
#' @return Invisibly, a list with `spatial` (the per-logger summary,
#'    including `candidate`/`blocked`/`use` -- see
#'    [prep_spatial_data()] -- also written to
#'    `recalibration_summary.csv`), `consensus` (the
#'    per-common-high-tide consensus, also written to
#'    `recalibration_consensus.csv`), `report_path` (the rendered
#'    report's path, or `NULL` if `render_report = FALSE`), and
#'    `recalibrated_file` (path to
#'    `<site>_<date_deployed>_recalibrated.csv`, or `NULL` if this
#'    call didn't write one).
#' @export
#'
#' @examples
#' \dontrun{
#' pathtools::set_path_scheme("inundation_metrics/paths.yml")
#' recalibrate("peg", "2023_08_03")
#' }
recalibrate <- function(site, date_deployed, min_depth = 0.1,
                        min_tide_fraction = 0.9, render_report = TRUE,
                        type_synonyms = NULL, calibrated_dir = NULL,
                        analysis_dir = NULL, deployment_file = NULL,
                        do_not_recalibrate_file = NULL,
                        recalibration_parameters_file = NULL,
                        recalibrated_file = NULL) {

   if (is.null(type_synonyms)) {
      type_synonyms <- readr::read_tsv(
         "inundation_metrics/Data/type_synonyms.txt",
         show_col_types = FALSE
      )
   }
   if (is.null(calibrated_dir)) {
      calibrated_dir <- pathtools::get_path(
         "calibrated_dir", site = site, date_deployed = date_deployed
      )
   }
   if (is.null(deployment_file)) {
      deployment_file <- resolve_deployment_file(site, date_deployed)
   }
   if (is.null(analysis_dir)) {
      analysis_dir <- pathtools::get_path(
         "analysis_dir", site = site, date_deployed = date_deployed
      )
   }
   if (is.null(do_not_recalibrate_file)) {
      do_not_recalibrate_file <- pathtools::get_path(
         "do_not_recalibrate_file", site = site, date_deployed = date_deployed
      )
   }
   if (is.null(recalibration_parameters_file)) {
      recalibration_parameters_file <- pathtools::get_path(
         "recalibration_parameters_file", site = site,
         date_deployed = date_deployed
      )
   }

   message("Processing ", site, " deployment ", date_deployed)

   parameters <- read_recalibration_parameters(recalibration_parameters_file)

   deployments <- read_water_logger_deployments(deployment_file,
                                                type_synonyms)

   tides <- find_common_high_tides(calibrated_dir, deployments,
                                   min_depth = min_depth)
   results <- assess_water_logger_errors(calibrated_dir, deployments,
                                         tides$common_high_tides,
                                         min_depth = min_depth,
                                         min_tide_fraction = min_tide_fraction)

   consensus <- results$consensus
   # Marks official high tides, as opposed to the +/-2 10-minute
   # padding points find_common_high_tides() adds around each -- lets
   # a per-logger drill-down report overlay only the official tide
   # instants without re-deriving them.
   consensus$is_official <- consensus$date_time %in%
      tides$official_common_high_tides_clean

   blocked <- read_do_not_recalibrate(do_not_recalibrate_file)

   spatial <- prep_spatial_data(results$summary, deployments,
                                blocked_serials = blocked$serial)
   spatial$site <- site
   spatial$deployment_date <- date_deployed
   spatial$min_tide_fraction <- min_tide_fraction
   consensus$site <- site
   consensus$deployment_date <- date_deployed
   consensus$min_tide_fraction <- min_tide_fraction

   dir.create(analysis_dir, recursive = TRUE, showWarnings = FALSE)
   summary_file <- file.path(analysis_dir, "recalibration_summary.csv")
   consensus_file <- file.path(analysis_dir, "recalibration_consensus.csv")
   readr::write_csv(spatial, summary_file)
   readr::write_csv(consensus, consensus_file)
   message("Wrote: ", summary_file)
   message("Wrote: ", consensus_file)

   report_path <- NULL
   if (render_report) {
      report_path <- rmarkdown::render(
         input       = "logger_recalibration/recalibration_report.Rmd",
         params      = list(site = site, date_deployed = date_deployed),
         output_file = "recalibration_report.html",
         output_dir  = analysis_dir,
         envir       = new.env(parent = globalenv()),
         quiet       = TRUE
      )
      message("Rendered report: ", report_path)
   }

   if (parameters$recalibration_complete &&
          !file.exists(do_not_recalibrate_file) &&
          !parameters$no_manual_exclusion) {
      stop(sprintf(
         paste("recalibrate(): recalibration_complete is TRUE in %s but",
               "no do_not_recalibrate.csv was found (%s) and",
               "no_manual_exclusion is not TRUE -- was the manual",
               "geographic-pattern review actually done?"),
         recalibration_parameters_file, do_not_recalibrate_file
      ))
   }

   if (parameters$recalibration_complete && !parameters$no_recalibration) {
      if (is.null(recalibrated_file)) {
         recalibrated_file <- pathtools::get_path(
            "recalibrated_deployment_file", site = site,
            date_deployed = date_deployed
         )
      }
      write_recalibrated_deployments(deployment_file, spatial,
                                     recalibrated_file)
      message("Wrote: ", recalibrated_file)
   } else {
      recalibrated_file <- NULL
   }

   invisible(list(spatial = spatial, consensus = consensus,
                  report_path = report_path,
                  recalibrated_file = recalibrated_file))
}
