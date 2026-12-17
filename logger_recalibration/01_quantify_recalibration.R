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
# recalibrate() (in R/) does the actual per-deployment work
# (quantify + write the CSVs); this loop just finds which
# sites/deployments exist and calls it, so that logic isn't
# duplicated here.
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
      out <- tryCatch(
         recalibrate(site, date_deployed, min_depth = min_depth,
                     min_tide_fraction = min_tide_fraction,
                     render_report = FALSE,
                     type_synonyms = type_synonyms),
         error = function(e) {
            message("Skipping ", site, " deployment ", date_deployed,
                    ": ", conditionMessage(e))
            NULL
         }
      )

      if (is.null(out)) next

      result[[length(result) + 1]] <- out$spatial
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
