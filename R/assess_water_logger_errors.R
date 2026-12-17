logger_data_file_pattern <- "^[[:digit:]]+.*\\.(xlsx|csv)$"


#' assess_water_logger_errors
#'
#' Processes a folder of calibrated water logger CSV files, 
#' calculating water surface elevation, sd, and mean
#' near high tide using a supplied deployment metadata file, 
#' common high tide times.
#'
#' @param calibrated_dir Character. Path to folder containing calibrated logger files
#' @param deployment_file Character. Path to the deployment metadata CSV file
#' @param min_depth Numeric. Minimum valid depth (meters) (default = 0.1)
#' @param min_count Minimum number of observations above `min_depth` required
#' to include in calibration.
#' @param min_tide_fraction Numeric in `[0, 1]` (default `0.9`). A
#'    common high tide is dropped unless its across-logger consensus
#'    `mean_wse` is at least `min_tide_fraction` times the deployment's
#'    peak consensus `mean_wse` (the max over all retained common
#'    high tides, including the +/-2 padding points
#'    [find_common_high_tides()] adds around each official tide).
#'    Each common-high-tide row is evaluated on its own `mean_wse`,
#'    independent of its neighboring padding points. Intended to drop
#'    lower (e.g. neap-like) tides where logger discrepancies tend to
#'    be noisier, prior to and independent of any later decision about
#'    whether to use the result to adjust a logger's elevation. `0`
#'    keeps every common high tide.
#' @param min_n_for_adjustment,min_ratio_for_adjustment Thresholds
#'    (defaults `10` and `1.5`) for flagging a logger as a candidate
#'    for an elevation adjustment based on its mean difference from
#'    consensus: `n >= min_n_for_adjustment` (enough retained common
#'    high tides to trust the estimate) and `ratio >=
#'    min_ratio_for_adjustment` (the mean difference is large relative
#'    to its own spread, not noise-sized). These two criteria are
#'    quantitative only -- a third, whether the bias shows a clear
#'    geographic pattern, isn't encoded here and is left to manual
#'    review (e.g. via [map_logger_error()]).
#' @return A list with two elements: `summary`, a data frame of
#'    per-logger water surface elevation stats for all valid files
#'    (including a `candidate_adjustment` logical column -- see
#'    `@param min_n_for_adjustment`/`min_ratio_for_adjustment`), and
#'    `consensus`, a data frame with one row per common high tide
#'    giving the across-logger `mean_wse`/`sd_wse` at that `date_time`
#'    (used by the per-logger drill-down report to compute a single
#'    logger's difference from the consensus without re-reading every
#'    other logger's file).
#' @export
assess_water_logger_errors <- function(calibrated_dir, deployments,
                                       common_high_tides, min_depth  = 0.1,
                                       min_tide_fraction = 0.9,
                                       min_n_for_adjustment = 10,
                                       min_ratio_for_adjustment = 1.5) {
  
   
   # List files
   files <- list.files(calibrated_dir, 
                       pattern = logger_data_file_pattern, 
                       full.names = TRUE)
   files <- gsub("\\\\", "/", files)
   
   serials <- gsub("^.*/([[:digit:]]*)[^/]*$", "\\1", files, perl = TRUE)
   if(any(duplicated(serials))){
      cat("There's more than one file for these serial numbers:\n\t", 
          paste(serials[duplicated(serials)], collapse = "\n\t"), 
          "\n\n")
      
      stop("More than one file per serial number.  Check for duplicated files")
      
   }
   total_files <- length(files)
 
   if(total_files == 0)
      stop("No calibratd logger files identified")
   results_list <- list()
   success_count <- 0
   
   problems <- data.frame(serial = character(0), message = character(0))
   
   for (i in seq_along(files)) {
      file <- files[[i]]
      
      serial_number <- basename(file) |> substring(1, 8)
      
      # message("\n[", i, "/", total_files, "] Processing: ", serial_number)
      
      result <- tryCatch({
         tide_data <- calculate_water_surface_elevation(file, common_high_tides,
                                                        deployments)
         message("→ Rows read: ", nrow(tide_data))
         success_count <- success_count + 1
      }, error = function(e) e )
      
      if(inherits(result, "error")) {
         tide_data <- NULL
         problems <- rbind(problems, data.frame(serial = serial_number, 
                                                error = result$message))
      }
      results_list[[i]] <- tide_data
   }
   
   data <- bind_rows(results_list)
   
   
   
   deep_data <- filter(data, depth > min_depth)
   
   dropped_due_to_depth <- setdiff(data$serial, deep_data$serial)
   
   data <- deep_data
   
   data <- data %>%
      group_by(date_time) %>%
      mutate(
         mean_wse = mean(water_surface_elevation, na.rm = TRUE),
         sd_wse = sd(water_surface_elevation, na.rm = TRUE),
         difference_wse = water_surface_elevation - mean_wse
      ) %>%
      ungroup()

   # Drop common high tides too far below the deployment's peak
   # consensus elevation (e.g. lower, neap-like tides where logger
   # discrepancies tend to be noisier) -- see @param min_tide_fraction.
   if (min_tide_fraction > 0) {
      peak_wse <- max(data$mean_wse, na.rm = TRUE)
      data <- filter(data, mean_wse >= min_tide_fraction * peak_wse)
   }

   # Per-tide consensus (across all loggers), for the per-logger
   # drill-down report to compare a single logger against without
   # re-reading every other logger's file.
   consensus <- data |>
      distinct(date_time, mean_wse, sd_wse) |>
      arrange(date_time)

   logger_data <- data |>
      group_by(serial) |>
      summarize(
         mean_wse_diff = mean(difference_wse, na.rm = TRUE),
         sd_wse_diff = sd(difference_wse, na.rm = TRUE),
         n = n()
      ) |>
      mutate(
         # abs(mean difference) in SD units -- large values mean the
         # difference is big relative to its own spread (more likely a
         # real, systematic offset); small values mean it's noise-sized.
         ratio = abs(mean_wse_diff / sd_wse_diff),
         # Quantitative half of the adjustment criteria -- see
         # @param min_n_for_adjustment/min_ratio_for_adjustment.
         candidate_adjustment = !is.na(ratio) &
            n >= min_n_for_adjustment & ratio >= min_ratio_for_adjustment
      )


   # Add back in loggers where there weren't enough observations
   if(length(dropped_due_to_depth) > 0){
      logger_data <- rbind(logger_data,
                    data.frame(
                       serial = dropped_due_to_depth,
                       mean_wse_diff = NA,
                       sd_wse_diff = NA,
                       n = 0,
                       ratio = NA,
                       candidate_adjustment = FALSE))
   }
   data <- logger_data
   
   # Check for loggers in deployments that weren't processed
   missing_serials <- deployments$serial[!deployments$serial %in% data$serial]
   
   if(length(missing_serials) > 0){
      problems <- rbind(problems,
                        data.frame(serial = missing_serials,
                                   error = "Serial number in deployments file but calibrated file was not processed"))
   }
   
   
   message("✅ Successfully processed ", success_count, " of ", total_files, 
           " files.")
   
   if(nrow(problems) > 0) {
      message("❌ ", nrow(problems), " errors")
      cat("Errors:\n")
      print(problems)
   }



   return(list(summary = data, consensus = consensus))
}
