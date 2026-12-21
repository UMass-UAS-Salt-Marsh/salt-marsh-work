library(rmarkdown)

pathtools::set_path_scheme("inundation_metrics/paths.yml")

# Edit these three and source the script to render one logger's
# drill-down report. Unlike 01/02 (always run for every migrated
# site/deployment), this is requested ad hoc for a specific logger
# flagged by recalibration_report.Rmd.
site <- "wes"
date_deployed <- "2025_10_21"
serial <- "21071951"


analysis_dir <- pathtools::get_path("analysis_dir", site = site,
                                    date_deployed = date_deployed)
dir.create(analysis_dir, recursive = TRUE, showWarnings = FALSE)

out_path <- rmarkdown::render(
   input       = "logger_recalibration/logger_detail_report.Rmd",
   params      = list(site = site, date_deployed = date_deployed,
                      serial = serial),
   output_file = paste0("logger_detail_", serial, ".html"),
   output_dir  = analysis_dir,
   envir       = new.env(parent = globalenv()),
   quiet       = TRUE
)

message("-> ", out_path)
