#' Resolve a ground elevation raster for sink-fill analysis
#'
#' Read-only lookup of a single ground elevation raster for `site`,
#' reprojected to `target_epsg`, for use as [`fill_sinks()`]'s
#' `input`. Unlike [`build_ground_raster()`], `method` is chosen by
#' the caller rather than read from `lidar/runs.yml`'s
#' `ground_reference` decision -- sink-fill analysis picks its ground
#' source independently of each site's committed veg-height
#' ground-truth choice.
#'
#' All four methods resolve paths against `lidar/paths.yml`
#' (temporarily, via [`pathtools::with_path_scheme()`], so this works
#' regardless of which scheme the caller currently has active):
#'
#' - `"usgs"` -- the site's USGS mosaic ([`merge_usgs_tiles()`]),
#'   unmodified. Lives under `usgs_root`, not the lidar scratch
#'   drive.
#' - `"photo_dem"` -- an orthophoto-derived DEM, selected by
#'   `photo_dem_source` from `lidar/paths.yml`'s `photo_dem`
#'   overrides for `site`. Lives under `legacy_data_root`, not the
#'   lidar scratch drive.
#' - `"csf"` -- `date`'s already-built, unmodified CSF ground raster
#'   (`lidar/tuning/01_csf_tuning.R`'s winner, recorded in
#'   `runs.yml` as that flight's `best_csf`). Lives on the lidar
#'   scratch drive; errors if it hasn't been built yet.
#' - `"usgs_plus_floor"` -- `site`'s floor-bias-corrected USGS
#'   raster (`lidar/tuning/02_ground_reference_selection.R`'s
#'   output). Lives on the lidar scratch drive; errors if it hasn't
#'   been built yet.
#'
#' @param site Lidar/hydrology site code (e.g. `"rr"`).
#' @param method One of `"usgs"`, `"photo_dem"`, `"csf"`,
#'    `"usgs_plus_floor"`.
#' @param date Flight date string in `"yyyy_mm_dd"` format. Required
#'    for `method = "csf"` or `"usgs_plus_floor"`; ignored otherwise.
#' @param photo_dem_source `source` key into `lidar/paths.yml`'s
#'    `photo_dem` overrides (e.g. `"spring_hesai"`). Required for
#'    `method = "photo_dem"`; ignored otherwise.
#' @param target_epsg Target horizontal CRS EPSG code. Default
#'    `6491L` (this project's standard, per `CRS.md`).
#'
#' @return A single-band `terra::SpatRaster`, reprojected to
#'    `target_epsg`.
#'
#' @examples
#' \dontrun{
#' usgs_ground <- resolve_ground_source("rr", method = "usgs")
#' photo_ground <- resolve_ground_source(
#'    "rr",
#'    method           = "photo_dem",
#'    photo_dem_source = "spring_hesai"
#' )
#' }
resolve_ground_source <- function(
      site,
      method,
      date             = NULL,
      photo_dem_source = NULL,
      target_epsg      = 6491L) {

   stopifnot(
      is.character(site), length(site) == 1L,
      is.character(method), length(method) == 1L,
      method %in% c("usgs", "photo_dem", "csf", "usgs_plus_floor")
   )

   pathtools::with_path_scheme("lidar/paths.yml", {

      if (identical(method, "usgs")) {

         usgs_path <- merge_usgs_tiles(site)
         ground <- terra::rast(usgs_path)

      } else if (identical(method, "photo_dem")) {

         if (is.null(photo_dem_source)) {
            stop("resolve_ground_source(): `photo_dem_source` is ",
                 "required for method = \"photo_dem\".")
         }
         photo_path <- pathtools::get_path(
            "photo_dem", site = site, source = photo_dem_source
         )
         ground <- terra::rast(photo_path)

      } else if (identical(method, "csf")) {

         if (is.null(date)) {
            stop("resolve_ground_source(): `date` is required for ",
                 "method = \"csf\".")
         }
         best_csf <- get_run_config(site, date)$flight$best_csf
         csf_path <- pathtools::get_path(
            "ground_raster", site = site, date = date,
            target_epsg = target_epsg, csf_threshold = best_csf$csf_threshold,
            csf_res = best_csf$csf_res, csf_rigidness = best_csf$csf_rigidness,
            raster_res = best_csf$raster_res
         )
         if (!file.exists(csf_path)) {
            stop("resolve_ground_source(): no CSF ground raster at ",
                 csf_path, " -- run lidar/tuning/01_csf_tuning.R for '",
                 site, "'/'", date, "' first.")
         }
         ground <- terra::rast(csf_path)

      } else {  # usgs_plus_floor

         if (is.null(date)) {
            stop("resolve_ground_source(): `date` is required for ",
                 "method = \"usgs_plus_floor\".")
         }
         corrected_path <- pathtools::get_path(
            "corrected_ground_raster", site = site, date = date,
            target_epsg = target_epsg
         )
         if (!file.exists(corrected_path)) {
            stop("resolve_ground_source(): no floor-corrected USGS ",
                 "raster at ", corrected_path, " -- run ",
                 "lidar/tuning/02_ground_reference_selection.R for '",
                 site, "' first.")
         }
         ground <- terra::rast(corrected_path)
      }

      if (!terra::same.crs(ground, paste0("EPSG:", target_epsg))) {
         ground <- terra::project(ground, paste0("EPSG:", target_epsg))
      }

      ground
   })
}
