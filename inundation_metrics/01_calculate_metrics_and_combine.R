library(tidyverse)
library(readr)
library(readxl)
library(VulnToolkit)
library(mblm)

# Source files in R directory
invisible(
   list.files("R/", pattern = "\\.[Rr]$", full.names = TRUE) |> lapply(source)
)

pathtools::set_path_scheme("inundation_metrics/paths.yml")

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
# processed and stacked, tagged with its own deployment_date. A site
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

      im <- tryCatch({
         calibrated_dir <- pathtools::get_path("calibrated_dir", site = site,
                                               date_deployed = date_deployed)
         deployment_file <- resolve_deployment_file(site, date_deployed,
                                                    apply_recalibration = TRUE)
         calculate_inundation_metrics(calibrated_dir = calibrated_dir,
                                      deployment_file = deployment_file,
                                      type_synonyms = type_synonyms)
      }, error = function(e) {
         message("Skipping ", site, " deployment ", date_deployed,
                 ": ", conditionMessage(e))
         NULL
      })

      if (is.null(im)) next

      im$Site <- site
      im$deployment_date <- date_deployed

      analysis_dir <- pathtools::get_path("analysis_dir", site = site,
                                          date_deployed = date_deployed)
      write_deployment_metrics(im, file.path(analysis_dir,
                                             "inundation_metrics.csv"))

      result[[length(result) + 1]] <- im
   }
}

data <- do.call(rbind, result)

readr::write_rds(data, "inundation_metrics/Data/sites_combined.Rds")

# Per-deployment hydrology report -- rendered after sites_combined.Rds
# is refreshed above, so each render reads current data rather than a
# previous run's stale copy. Runs unconditionally for every
# successfully processed deployment, independent of recalibration
# sign-off, so a deployment's metrics are visible before its sign-off
# too. See dev/workplan.md, Phase 8.
deployment_keys <- unique(data[c("Site", "deployment_date")])
for (i in seq_len(nrow(deployment_keys))) {
   site <- deployment_keys$Site[i]
   date_deployed <- deployment_keys$deployment_date[i]
   analysis_dir <- pathtools::get_path("analysis_dir", site = site,
                                       date_deployed = date_deployed)
   report_path <- rmarkdown::render(
      input       = "inundation_metrics/02_hydrology_regression_and_plots.Rmd",
      params      = list(site = site, date_deployed = date_deployed),
      output_file = "hydrology_report.html",
      output_dir  = analysis_dir,
      envir       = new.env(parent = globalenv()),
      quiet       = TRUE
   )
   message("Rendered: ", report_path)
}
