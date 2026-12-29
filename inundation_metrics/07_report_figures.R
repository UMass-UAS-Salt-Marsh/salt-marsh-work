#------------------------------------------------------------------------------#
# Report figures -- predicted-metric raster maps
#------------------------------------------------------------------------------#
#
# Builds the raster-map figures for report.md's "Predicting metrics
# across each site" section and its appendix:
#
#   - Main figure (predicted-maps-Percentile_95_Depth.png): one panel
#     per site for Percentile_95_Depth, plus a 6th panel locus map
#     showing where the five sites are.
#   - Appendix figures (predicted-maps-{metric}.png, one per metric):
#     the same 5-site-panel layout, no locus map, for all 4 retained
#     metrics -- so the full report's author has every site/metric
#     combination to pick from.
#   - Standalone single-panel PNGs (predicted_maps/predicted_{metric}_
#     {site}.png) for all 20 site/metric combinations, including the
#     five already shown in the main figure.
#
# Each panel shows the predicted-metric raster (06_predict_metric_
# rasters.R's output) as a sequential blue fill, with a stippled
# overlay marking cells flagged as extrapolated. Color-scale limits
# are shared across a metric's five site panels (1st/99th percentile
# of in-footprint predicted values, squished at the ends) so
# magnitudes are comparable site to site.
#
# Depends on 06_predict_metric_rasters.R having written
# predicted_{metric}_{ground_source}.tif and extrapolated_{metric}_
# {ground_source}.tif for every site/metric.
#
# Run from the project root in RStudio so relative paths resolve.
#------------------------------------------------------------------------------#

invisible(
   list.files("R/", pattern = "\\.[Rr]$", full.names = TRUE) |> lapply(source)
)

library(ggplot2)
library(tidyterra)
library(patchwork)

pathtools::set_path_scheme("inundation_metrics/paths.yml")

ground_source <- "usgs"
sites         <- c("ess", "peg", "rr", "wel", "wes")
metrics       <- c("Proportion_Time_Inundated", "Median_Time_Inundated",
                   "Wet_75_Percentile_Depth", "Percentile_95_Depth")

metric_labels <- c(
   Proportion_Time_Inundated = "Proportion of Time Inundated",
   Median_Time_Inundated     = "Median Duration of Inundation Events (hours)",
   Percentile_95_Depth       = "95th Percentile Depth (m)",
   Wet_75_Percentile_Depth   = "75th Percentile Wet Depth (m)"
)

# Matches 05_vegetation_metrics_report.Rmd's constants, so the locus
# map's visual language matches that report's site legend.
site_colors <- c(ess = "#257de0", peg = "#f47230", rr = "#00b894",
                 wel = "#f2a600", wes = "#ee7fac")
site_shapes <- c(ess = 16, peg = 17, rr = 15, wel = 18, wes = 8)
site_labels <- c(ess = "Essex Bay", peg = "Peggotty Beach",
                 rr = "Red River", wel = "Wellfleet Bay",
                 wes = "Westport")

# dataviz skill's documented default sequential ramp (one hue, blue,
# light -> dark; references/palette.md steps 100-700), already
# validated -- used as-is.
seq_blue <- c("#cce3fd", "#b6d5f8", "#9dc8f7", "#84b9f3", "#6aabf1",
              "#519ced", "#338ced", "#257de0", "#2370cd", "#1b64be",
              "#1757ac", "#0f4a96", "#0e3d7e")

# Loads a site/metric's predicted-value and extrapolation-flag
# rasters.
load_site_rasters <- function(site, metric) {
   predicted_path <- pathtools::get_path(
      "predicted_metric_raster", site = site, metric = metric,
      ground_source = ground_source
   )
   flag_path <- pathtools::get_path(
      "extrapolation_flag_raster", site = site, metric = metric,
      ground_source = ground_source
   )
   list(predicted = terra::rast(predicted_path),
        flagged   = terra::rast(flag_path))
}

# Shared color-scale limits for one metric, across all five sites:
# 1st/99th percentile of each site's in-footprint predicted values.
metric_fill_limits <- function(metric) {
   qs <- lapply(sites, function(site) {
      r <- load_site_rasters(site, metric)$predicted
      stats::quantile(terra::values(r, na.rm = TRUE), c(0.01, 0.99))
   })
   range(unlist(qs))
}

# Thins an extrapolation-flag raster to a sparse set of point
# coordinates for a stippled overlay -- aggregating first (modal
# vote) avoids plotting one point per native raster cell, which
# would overplot into a solid wash rather than a legible stipple.
stipple_points <- function(flagged, fact = 15) {
   coarse <- terra::aggregate(flagged, fact = fact, fun = "modal",
                              na.rm = TRUE)
   coarse[coarse != 1] <- NA
   pts <- terra::as.points(coarse)
   if (length(pts) == 0) return(data.frame(x = numeric(0), y = numeric(0)))
   as.data.frame(terra::crds(pts))
}

# Percentile_95_Depth's predicted values go meaningfully negative
# (depth relative to each site's logger datum), but negative cells
# are a small minority (~10% of cells, vs. ~40% of the shared color
# range) -- so the blue ramp spends most of its steps on a value
# range the map barely shows. Floored to a flat beige instead,
# leaving the full ramp for the 0-to-max range that actually varies
# across most of the footprint.
neg_beige <- "#ddc9a0"

# Builds the fill scale for one metric/panel. Percentile_95_Depth
# gets the beige-floored treatment above (when its limits actually
# include negative values); every other metric gets a plain
# sequential ramp across its own limits.
make_fill_scale <- function(metric, limits) {
   if (metric != "Percentile_95_Depth" || limits[1] >= 0) {
      return(scale_fill_gradientn(colours = seq_blue, limits = limits,
                                  oob = scales::squish, na.value = NA,
                                  name = metric_labels[[metric]]))
   }
   breaks_pos <- seq(0, limits[2], length.out = length(seq_blue))
   eps <- (limits[2] - limits[1]) * 1e-6
   breaks <- c(limits[1], -eps, breaks_pos)
   scale_fill_gradientn(colours = c(neg_beige, neg_beige, seq_blue),
                        values  = scales::rescale(breaks, from = limits),
                        limits  = limits, oob = scales::squish,
                        na.value = NA, name = metric_labels[[metric]])
}

# One site panel: predicted-metric fill + stippled extrapolation
# overlay, cropped to the raster's own (already footprint-clipped)
# extent.
make_site_panel <- function(site, metric, limits) {

   rasters <- load_site_rasters(site, metric)
   stipple <- stipple_points(rasters$flagged)

   ggplot() +
      geom_spatraster(data = rasters$predicted) +
      make_fill_scale(metric, limits) +
      geom_point(data = stipple, aes(x = x, y = y), inherit.aes = FALSE,
                 size = 0.15, alpha = 0.5, color = "#444444") +
      labs(title = site_labels[[site]]) +
      theme_void(base_size = 10) +
      theme(plot.title    = element_text(face = "bold", size = 10,
                                         hjust = 0.5),
            legend.title   = element_text(size = 9),
            plot.background  = element_rect(fill = "white", color = NA),
            panel.background = element_rect(fill = "white", color = NA))
}

# Locus map: a Massachusetts/Rhode Island/New Hampshire/Connecticut
# outline (base `maps` package -- no new dependency, no network
# fetch) with the five sites plotted at their footprint centroids,
# colored/shaped to match 05_vegetation_metrics_report.Rmd's site
# legend.
make_locus_map <- function() {

   region_sf <- maps::map(
      "state",
      region = c("massachusetts", "rhode island", "new hampshire",
                 "connecticut"),
      plot = FALSE, fill = TRUE
   ) |>
      sf::st_as_sf() |>
      sf::st_set_crs(4326)

   centroids <- lapply(sites, function(site) {
      footprint_path <- pathtools::with_path_scheme("lidar/paths.yml", {
         pathtools::get_path("site_footprint", site = site)
      })
      g <- sf::st_read(footprint_path, quiet = TRUE) |> sf::st_make_valid()
      cent <- sf::st_union(g) |> sf::st_centroid() |> sf::st_transform(4326)
      coords <- sf::st_coordinates(cent)
      data.frame(Site = site, lon = coords[1], lat = coords[2])
   })
   centroids <- do.call(rbind, centroids)

   pad <- 0.35
   xlim <- range(centroids$lon) + c(-pad, pad)
   ylim <- range(centroids$lat) + c(-pad, pad)

   ggplot() +
      geom_sf(data = region_sf, fill = "#f2f2f2", color = "#b0b0b0",
              linewidth = 0.3) +
      geom_point(data = centroids,
                 aes(x = lon, y = lat, color = Site, shape = Site),
                 size = 2.5) +
      scale_color_manual(values = site_colors, labels = site_labels) +
      scale_shape_manual(values = site_shapes, labels = site_labels) +
      coord_sf(xlim = xlim, ylim = ylim) +
      labs(title = "Site Locations", color = "Site", shape = "Site") +
      theme_void(base_size = 10) +
      theme(plot.title    = element_text(face = "bold", size = 10,
                                         hjust = 0.5),
            legend.title   = element_text(size = 9),
            plot.background  = element_rect(fill = "white", color = NA),
            panel.background = element_rect(fill = "white", color = NA))
}

# --- Standalone single-panel PNGs: every site x metric (20) ------------------

# Composite panels are sized to match this exactly (not just scaled to
# fit an overall figure size) -- geom_point()'s stipple dots are a
# fixed physical size, so a panel squeezed smaller than this makes the
# same dots look far denser than they do here.
panel_width  <- 6
panel_height <- 5

standalone_dir <- here::here("inundation_metrics", "predicted_maps")
dir.create(standalone_dir, recursive = TRUE, showWarnings = FALSE)

for (metric in metrics) {

   limits <- metric_fill_limits(metric)

   for (site in sites) {
      p <- make_site_panel(site, metric, limits)
      ggsave(file.path(standalone_dir,
                       paste0("predicted_", metric, "_", site, ".png")),
             p, width = panel_width, height = panel_height, dpi = 300,
             bg = "white")
   }

   # --- Appendix composite: 5 site panels, no locus map ---------------------
   # ncol = 3 leaves the 2nd row's 3rd cell empty (5 panels, not 6) --
   # intentional, keeps each panel at panel_width x panel_height.

   panels <- lapply(sites, make_site_panel, metric = metric, limits = limits)
   appendix_fig <- wrap_plots(panels, ncol = 3) +
      plot_layout(guides = "collect")
   ggsave(here::here("inundation_metrics",
                     paste0("predicted-maps-appendix-", metric, ".png")),
          appendix_fig, width = panel_width * 3, height = panel_height * 2,
          dpi = 300, bg = "white")

   message("Wrote standalone + appendix figure for ", metric, ".")
}

# --- Main figure: Percentile_95_Depth, 5 sites + locus map -------------------

main_metric <- "Percentile_95_Depth"
main_limits <- metric_fill_limits(main_metric)

main_panels <- lapply(sites, make_site_panel, metric = main_metric,
                      limits = main_limits)
main_fig <- wrap_plots(c(main_panels, list(make_locus_map())), ncol = 3) +
   plot_layout(guides = "collect")

ggsave(here::here("inundation_metrics",
                  paste0("predicted-maps-", main_metric, ".png")),
       main_fig, width = panel_width * 3, height = panel_height * 2,
       dpi = 300, bg = "white")

message("Wrote main figure (", main_metric, " + locus map).")
