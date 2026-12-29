#' Process a single calibrated water-logger file for a deployment
#'
#' Reads one logger's calibrated output (via [read_logger()]) and
#' restricts it to the window it was actually deployed, per
#' `deployments`.
#'
#' @param file Path to a calibrated logger file (`.csv` or `.xlsx`).
#'    The file's basename must start with the 8-digit logger serial
#'    number.
#' @param deployments Deployment table as returned by
#'    [read_water_logger_deployments()].
#'
#' @details
#' A logger that runs out of storage before being physically pulled
#' stops recording silently -- `depth` goes `NA` and never recovers
#' for the rest of the file, even though the deployment sheet's "Date
#' Pulled" reflects retrieval, not when recording actually stopped
#' (confirmed for ESS's `2023_07_07` deployment). Any such trailing
#' run of `NA` depth is trimmed from the returned data, so downstream
#' metrics are computed only over real readings.
#'
#' @return A data frame with (at least) `date_time`, `depth`, and
#'    `serial` columns, filtered to the logger's deployment window and
#'    trimmed of any trailing run of `NA` depth readings.
#'
#' @examples
process_logger <- function(file, deployments) {

   data <- read_logger(file)
   serial_number <- data$serial[1]

   # Lookup deployment info for this logger
   logger_row <- which(deployments$serial == serial_number)

   if (length(logger_row) == 0) {
      stop(serial_number, " is missing from the ",
           "deployments table")
   }

   if (length(logger_row) != 1) {
      stop("There should be one and only one row for each logger",
           "in the deployment file for logger SN:", serial_number)
   }

   start <- deployments$date_time_deployed[logger_row]
   end <- deployments$date_time_pulled[logger_row]

   if (is.na(start) || is.na(end)) {
      stop("Logger ", serial_number, " has a missing deployed or ",
           "pulled date/time in the deployment file (often a blank ",
           "\"Time Deployed\"/\"Time Pulled\" cell).")
   }

   # Filter to deployed times based on deployment table
   is_deployed <- data$date_time > start & data$date_time < end
   if (sum(is_deployed) < 10) {
      stop("Logger appears to have less than 10 observations in ",
           "the deployment window.")
   }
   data <- data[is_deployed, , drop = FALSE]

   # Trim a trailing run of NA depth (logger ran out of storage) --
   # see @details above.
   valid_rows <- which(!is.na(data$depth))
   if (length(valid_rows) == 0) {
      stop("Logger ", serial_number, " has no valid depth readings ",
           "in its deployment window.")
   }
   last_valid <- max(valid_rows)
   if (last_valid < nrow(data)) {
      message("Logger ", serial_number, ": dropped ",
              nrow(data) - last_valid, " trailing row(s) after its ",
              "last valid depth reading at ", data$date_time[last_valid],
              " (likely ran out of storage before being pulled).")
      data <- data[seq_len(last_valid), , drop = FALSE]
   }

   data
}
