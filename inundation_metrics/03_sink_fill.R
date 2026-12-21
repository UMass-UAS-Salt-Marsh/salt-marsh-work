#------------------------------------------------------------------------------#
# Sink-fill ground rasters -- one ground_source method, every site
#------------------------------------------------------------------------------#
#
# Builds a filled DTM and fill-height raster (resolve_ground_source() +
# breach_roads() + fill_sinks(), clipped to the site footprint) for
# each of the six hydrology sites, for a single `ground_source` method
# set below. See dev/workplan.md's Phase 3 and dev/breach_roads.md for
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
# A site with no <site>_breaches.gpkg (see dev/breach_roads.md) runs
# unbreached, with a warning -- inspect its fill-height raster for
# implausible pooling behind roads to decide whether breach lines need
# digitizing for it. A site that's been reviewed and genuinely has no
# crossings to breach gets an empty (zero-feature) <site>_breaches.gpkg
# instead of no file at all -- that runs unbreached silently (a
# message, not a warning), recording that the review happened.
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

   breaches_path <- pathtools::get_path("road_breaches_file", site = site)
   segments <- read_road_breaches(breaches_path,
                                  raster_crs = terra::crs(ground))
   if (!is.null(segments)) {
      ground <- breach_roads(ground, segments)
   }

   filled_path      <- pathtools::get_path(
      "filled_ground_raster", site = site,
      ground_source = ground_source_method
   )
   fill_height_path <- pathtools::get_path(
      "fill_height_raster", site = site,
      ground_source = ground_source_method
   )

   fill_sinks(
      input              = ground,
      output             = filled_path,
      fill_height_output = fill_height_path
   )

   # Final step: clip both outputs to the site footprint so delivered
   # rasters don't extend past the surveyed extent. Overwrites
   # fill_sinks()'s own output in place -- these paths are the
   # canonical, final product, not an intermediate. Written via a temp
   # file rather than straight back to `path`, since `path` is still
   # open for reading inside crop_to_footprint() at that point.
   footprint <- pathtools::with_path_scheme("lidar/paths.yml", {
      pathtools::get_path("site_footprint", site = site)
   })
   for (path in c(filled_path, fill_height_path)) {
      clipped <- crop_to_footprint(path, footprint)
      tmp <- tempfile(fileext = ".tif")
      terra::writeRaster(clipped, tmp, overwrite = TRUE)
      file.copy(tmp, path, overwrite = TRUE)
      unlink(tmp)
   }
}
