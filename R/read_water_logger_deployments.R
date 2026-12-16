#' Read table of water logger deployments
#'
#' @param deployment_file path to file with water logger deployment
#'    information. Either a `.csv` or a `.xlsx` file.
#' @param type_synonyms Data frame with columns `type` (canonical) and
#'    `synonym` (a raw `type` value that maps to it), e.g. read from
#'    `inundation_metrics/Data/type_synonyms.txt`. Used to
#'    canonicalize the deployment file's `type` column (see
#'    [canonicalize_logger_type()]). Rows whose canonical type is
#'    `"Baro"` (a barometric reference logger, not a marsh position)
#'    are dropped from the result.
#'
#' @details
#' Deployment files may optionally include an `Exclude` column to flag
#' loggers that should be dropped from analysis (e.g. ones a field
#' note marks as compromised). `TRUE` or `1` excludes a row; blank,
#' `FALSE`, `0`, or a missing column includes it. The column itself is
#' dropped from the returned table either way.
#'
#' @returns reformatted water logger deployment table
#' @export
#'
#' @examples
read_water_logger_deployments <- function(deployment_file, type_synonyms) {

   # Read deployment data  (AKA elevation data "elev")
   if (grepl("\\.xlsx?$", deployment_file, ignore.case = TRUE)) {
      deployments <- readxl::read_excel(deployment_file)
   } else {
      deployments <- read_csv(deployment_file, show_col_types = FALSE)
   }
   if ("Serial #" %in% names(deployments))
      deployments <- rename(deployments, Serial = `Serial #`)
   names(deployments) <- gsub("[[:blank:]]", "_", names(deployments)) |>
      tolower()

   # Canonical column names are singular ("northing"/"easting"); most
   # deployment files (the legacy RED/OTH/WES/WEL array sheets, and
   # PEG's 2023_08_03 sheet) use the plural "northings"/"eastings"
   # instead, so normalize those to singular.
   if ("northings" %in% names(deployments))
      deployments <- rename(deployments, northing = northings)
   if ("eastings" %in% names(deployments))
      deployments <- rename(deployments, easting = eastings)

   required_deployment_cols <- c("serial", "date_deployed", "time_deployed",
                                 "date_pulled", "time_pulled", "northing",
                                 "easting", "elevation", "type")

   if (!all(required_deployment_cols %in% names(deployments))) {
      stop("Some expected columns missing from deployment file:",
           paste(setdiff(required_deployment_cols, names(deployments)),
                 collapse = ", "))
   }

   deployments <- filter(deployments, !is.na(serial), !is.na(elevation))

   deployments$type <- canonicalize_logger_type(deployments$type,
                                                type_synonyms)

   is_baro <- deployments$type == "Baro"
   if (any(is_baro)) {
      message(sum(is_baro), " barometric-reference logger(s) excluded ",
              "(not a marsh position): SN ",
              paste(deployments$serial[is_baro], collapse = ", "))
      deployments <- deployments[!is_baro, , drop = FALSE]
   }

   if ("exclude" %in% names(deployments)) {
      is_excluded <- deployments$exclude
      if (is.character(is_excluded)) {
         is_excluded <- tolower(trimws(is_excluded)) %in% c("1", "true")
      } else {
         is_excluded <- as.logical(is_excluded)
      }
      is_excluded[is.na(is_excluded)] <- FALSE
      if (any(is_excluded)) {
         message(sum(is_excluded), " logger(s) excluded via deployment ",
                 "file's `Exclude` column: SN ",
                 paste(deployments$serial[is_excluded], collapse = ", "))
         deployments <- deployments[!is_excluded, , drop = FALSE]
      }
   }

   # Reformat deployment date time info
   date_cols <- c("date_deployed", "date_pulled")
   for (col in date_cols) {

      dates <- deployments[[col]]

      # xlsx files (read via readxl) deliver date cells as POSIXct
      # already, rather than the varying text formats below.
      if (inherits(dates, "POSIXct")) {
         dates <- as.Date(dates)
      }

      # eg: "21Jul2022"  see WES/15Aug2022_WES_ArrayDataSheet.csv
      if (!lubridate::is.Date(dates) &&
             grepl("^[[:digit:]]+[[:alpha:]]+[[:digit:]]+$", dates[1])) {
         dates <- lubridate::dmy(dates)
      }

      # month/day/year   e.g. 9/15/2022  used in most files
      if (!lubridate::is.Date(dates) &&
             grepl("^[[:digit:]]+/[[:digit:]]+/[[:digit:]]+$", dates[1])) {
         dates <- lubridate::mdy(dates)
      }

      if (!lubridate::is.Date(dates)) {
         stop("Dates not processed correctly from ", deployment_file,
              " : ", col)
      }
      deployments[[col]] <- dates
   }

   # xlsx time-of-day cells come back as POSIXct anchored to the Excel
   # epoch (1899-12-31); reduce them to an "HH:MM:SS" string so they
   # combine with date_cols below the same way text times from csv
   # files do.
   time_cols <- c("time_deployed", "time_pulled")
   for (col in time_cols) {
      if (inherits(deployments[[col]], "POSIXct")) {
         deployments[[col]] <- format(deployments[[col]], "%H:%M:%S")
      }
   }

   deployments$date_time_deployed <-
      paste(deployments$date_deployed, deployments$time_deployed, sep = " ") |>
      lubridate::ymd_hms()
   deployments$date_time_pulled <-
      paste(deployments$date_pulled, deployments$time_pulled, sep = " ") |>
      lubridate::ymd_hms()

   date_time_cols <- c("date_time_deployed", "date_time_pulled")
   final_cols <- c(required_deployment_cols[
      !grepl("date|time", required_deployment_cols)
   ], date_time_cols)

   deployments <- select(deployments, all_of(final_cols))

   deployments
}
