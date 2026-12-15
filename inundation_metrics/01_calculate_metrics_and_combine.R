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
# stays the lidar-style lowercase code (matching paths.yml and the
# sites_data_root layout); `display_site` is the uppercase hydrology
# code used historically in this pipeline's output.
sites <- readr::read_tsv("inundation_metrics/Data/sites.txt",
                         show_col_types = FALSE) |>
   select(site, site_name)

selected_sites <- c("rr", "oth", "wes", "wel", "peg")
sites <- sites[match(selected_sites, sites$site), ]
sites$display_site <- toupper(sites$site)
sites$display_site[sites$display_site == "RR"] <- "RED"

# A site can have more than one deployment on record (e.g. PEG has
# both 2023_08_03 and 2025_10_28) -- every deployment found gets
# processed and stacked, tagged with its own deployment_date. A site
# whose water-logger data hasn't landed on the NAS yet (see
# dev/workplan.md) is skipped rather than failing the whole run.
result <- list()
for (i in seq_len(nrow(sites))) {
   site <- sites$site[i]
   display_site <- sites$display_site[i]
   site_name <- sites$site_name[i]

   deployment_dates <- list_deployment_dates(site)
   if (length(deployment_dates) == 0) {
      message("Skipping ", display_site, " (", site_name, "): ",
              "no water-logger deployments found on the NAS yet.")
      next
   }

   for (date_deployed in deployment_dates) {
      message("Processing ", display_site, " (", site_name, "), ",
              "deployment ", date_deployed)

      im <- tryCatch({
         calibrated_dir <- pathtools::get_path("calibrated_dir", site = site,
                                               date_deployed = date_deployed)
         deployment_file <- resolve_deployment_file(site, date_deployed)
         calculate_inundation_metrics(calibrated_dir = calibrated_dir,
                                      deployment_file = deployment_file)
      }, error = function(e) {
         message("Skipping ", display_site, " deployment ", date_deployed,
                 ": ", conditionMessage(e))
         NULL
      })

      if (is.null(im)) next

      im$Site <- display_site
      im$deployment_date <- date_deployed

      result[[length(result) + 1]] <- im
   }
}

data <- do.call(rbind, result)

# TODO(Phase 2): rename to a count-free filename (e.g.
# sites_combined.Rds) and update 02_hydrology_regression_and_plots.Rmd
# to match -- see dev/workplan.md.
readr::write_rds(data, "inundation_metrics/Data/four_sites.Rds")
