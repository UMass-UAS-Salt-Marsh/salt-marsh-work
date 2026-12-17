library(tidyverse)
library(readr)
library(readxl)
library(VulnToolkit)
library(pracma) # Used by find_high_tides() to find peaks accurately
library(sf)

# Source files in R directory
invisible(
   list.files("R/", pattern = "\\.[Rr]$", full.names = TRUE) |> lapply(source)
)

pathtools::set_path_scheme("inundation_metrics/paths.yml")

min_depth <- 0.1
min_tide_fraction <- 0.9

# Read in standard site table with site abbreviation and name. `site`
# is the lowercase code shared by the lidar and hydrology pipelines
# (matching paths.yml and the sites_data_root layout); `site_name` is
# its human-readable full name, used only for messages.
sites <- readr::read_tsv("inundation_metrics/Data/sites.txt",
                         show_col_types = FALSE) |>
   select(site, site_name)

selected_sites <- c("rr", "oth", "wes", "wel", "peg", "ess")
sites <- sites[match(selected_sites, sites$site), ]

# Canonical logger-type lookup, see inundation_metrics/Data/types.txt
# and canonicalize_logger_type().
type_synonyms <- readr::read_tsv("inundation_metrics/Data/type_synonyms.txt",
                                 show_col_types = FALSE)

# A site can have more than one deployment on record (e.g. PEG has
# both 2023_08_03 and 2025_10_28) -- every deployment found gets
# quantified and stacked, tagged with its own deployment_date. A site
# whose water-logger data hasn't landed on the NAS yet (see
# dev/workplan.md) is skipped rather than failing the whole run.
result <- list()
for (i in seq_len(nrow(sites))) {
   site <- sites$site[i]
   site_name <- sites$site_name[i]

   deployment_dates <- list_deployment_dates(site)
   if (length(deployment_dates) == 0) {
      message("Skipping ", site, " (", site_name, "): ",
              "no water-logger deployments found on the NAS yet.")
      next
   }

   for (date_deployed in deployment_dates) {
      message("Processing ", site, " (", site_name, "), ",
              "deployment ", date_deployed)

      out <- tryCatch({
         calibrated_dir <- pathtools::get_path("calibrated_dir", site = site,
                                               date_deployed = date_deployed)
         deployment_file <- resolve_deployment_file(site, date_deployed)
         deployments <- read_water_logger_deployments(deployment_file,
                                                      type_synonyms)

         tides <- find_common_high_tides(calibrated_dir, deployments,
                                         min_depth = min_depth)
         results <- assess_water_logger_errors(calibrated_dir, deployments,
                                               tides$common_high_tides,
                                               min_depth = min_depth,
                                               min_tide_fraction =
                                                  min_tide_fraction)

         consensus <- results$consensus
         # Marks official high tides, as opposed to the +/-2 10-minute
         # padding points find_common_high_tides() adds around each --
         # lets a per-logger drill-down report overlay only the
         # official tide instants without re-deriving them.
         consensus$is_official <- consensus$date_time %in%
            tides$official_common_high_tides_clean

         list(spatial = prep_spatial_data(results$summary, deployments),
              consensus = consensus)
      }, error = function(e) {
         message("Skipping ", site, " deployment ", date_deployed,
                 ": ", conditionMessage(e))
         NULL
      })

      if (is.null(out)) next

      spatial <- out$spatial
      consensus <- out$consensus

      spatial$site <- site
      spatial$deployment_date <- date_deployed
      spatial$min_tide_fraction <- min_tide_fraction
      consensus$site <- site
      consensus$deployment_date <- date_deployed
      consensus$min_tide_fraction <- min_tide_fraction

      # Written per deployment, on the NAS, near the source data --
      # not combined across deployments, not committed to the repo
      # (see dev/workplan.md, Phase 1).
      analysis_dir <- pathtools::get_path("analysis_dir", site = site,
                                          date_deployed = date_deployed)
      dir.create(analysis_dir, recursive = TRUE, showWarnings = FALSE)
      readr::write_csv(
         spatial,
         file.path(analysis_dir, "recalibration_summary.csv")
      )
      readr::write_csv(
         consensus,
         file.path(analysis_dir, "recalibration_consensus.csv")
      )

      result[[length(result) + 1]] <- spatial
   }
}

summary <- do.call(rbind, result)

# Cross-site rollup for review -- console only; re-run this script to
# regenerate it rather than reading a combined file from disk.
summary |>
   group_by(site, deployment_date) |>
   summarise(
      n_loggers = n(),
      mean_abs_diff = mean(abs(mean_wse_diff), na.rm = TRUE),
      mean_sd = mean(sd_wse_diff, na.rm = TRUE),
      .groups = "drop"
   ) |>
   print(n = Inf)
