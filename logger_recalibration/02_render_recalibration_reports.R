library(tidyverse)
library(rmarkdown)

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

rmd <- "logger_recalibration/recalibration_report.Rmd"

# A site can have more than one deployment on record (e.g. PEG has
# both 2023_08_03 and 2025_10_28) -- each deployment gets its own
# rendered report, written beside its own recalibration_summary.csv
# (see dev/workplan.md, Phase 1 -- per-deployment output, not combined
# across a site, not committed to the repo). A site whose water-logger
# data hasn't landed on the NAS yet is skipped rather than failing the
# whole run.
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
      message("Rendering ", site, " (", site_name, "), ",
              "deployment ", date_deployed)

      analysis_dir <- pathtools::get_path("analysis_dir", site = site,
                                          date_deployed = date_deployed)
      dir.create(analysis_dir, recursive = TRUE, showWarnings = FALSE)

      out_path <- tryCatch({
         # render()'s default envir = parent.frame() would evaluate
         # the Rmd in this very loop's environment, letting its
         # chunks (e.g. the Rmd's own unfiltered `sites` table)
         # overwrite this script's `sites`/`site`/etc. and corrupt
         # later iterations -- give it an isolated environment.
         rmarkdown::render(
            input       = rmd,
            params      = list(site = site, date_deployed = date_deployed),
            output_file = "recalibration_report.html",
            output_dir  = analysis_dir,
            envir       = new.env(parent = globalenv()),
            quiet       = TRUE
         )
      }, error = function(e) {
         message("Skipping ", site, " deployment ", date_deployed,
                 ": ", conditionMessage(e))
         NULL
      })

      if (!is.null(out_path)) {
         message("  -> ", out_path)
      }
   }
}
