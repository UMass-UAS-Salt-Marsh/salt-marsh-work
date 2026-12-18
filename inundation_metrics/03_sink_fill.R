#------------------------------------------------------------------------------#
# Sink-fill ground rasters -- one ground_source method, every site
#------------------------------------------------------------------------------#
#
# Builds a filled DTM and fill-height raster (resolve_ground_source() +
# fill_sinks()) for each of the six hydrology sites, for a single
# `ground_source` method set below. See dev/workplan.md's Phase 3 for
# the design and current status:
#
#   - "usgs" and "photo_dem" are usable right now -- both resolve
#     without the lidar scratch drive (E:).
#   - "csf" and "usgs_plus_floor" require E: (and, for "csf", a prior
#     lidar/tuning/01_csf_tuning.R run) -- deferred until the drive is
#     back.
#
# A site without a resolvable footprint/USGS-tile lookup (oth, ess, as
# of this writing) is skipped with a message rather than failing the
# whole run, matching 01_calculate_metrics_and_combine.R's pattern.
#
# Run from the project root in RStudio so relative paths resolve.
#------------------------------------------------------------------------------#

invisible(
   list.files("R/", pattern = "\\.[Rr]$", full.names = TRUE) |> lapply(source)
)

pathtools::set_path_scheme("inundation_metrics/paths.yml")

sites <- c("rr", "oth", "wes", "wel", "peg", "ess")
ground_source_method <- "usgs"  # "usgs", "photo_dem", "csf", "usgs_plus_floor"

for (site in sites) {

   ground <- tryCatch(
      resolve_ground_source(site, method = ground_source_method),
      error = function(e) {
         message("Skipping ", site, ": ", conditionMessage(e))
         NULL
      }
   )
   if (is.null(ground)) next

   fill_sinks(
      input              = ground,
      output             = pathtools::get_path(
         "filled_ground_raster", site = site,
         ground_source = ground_source_method
      ),
      fill_height_output = pathtools::get_path(
         "fill_height_raster", site = site,
         ground_source = ground_source_method
      )
   )
}
