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

# Shared color-scale limits for one metric: 1st/99th percentile of
# each site's in-footprint predicted values, across the sites in
# `limit_sites` (all five by default). A site can be left out --
# Median_Time_Inundated excludes Westport, whose model for that
# metric isn't even statistically significant (Table 1) and whose
# extrapolated p99 (over 150 hours) would otherwise stretch the
# shared scale so far that the other four sites' real variation
# disappears. The excluded site still renders against the resulting
# (tighter) limits, via `oob = scales::squish` -- its extreme cells
# just read as the ramp's darkest color rather than their own.
metric_fill_limits <- function(metric, limit_sites = sites) {
   qs <- lapply(limit_sites, function(site) {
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

# Flat colors for predicted values outside a metric's physically
# meaningful range -- a minority of cells at every site, but one
# that would otherwise eat a disproportionate share of the shared
# blue ramp's steps. `neg_beige` marks values below a metric's
# natural floor (e.g. negative depth-relative-to-datum, negative
# proportion inundated); `overflow_navy` marks values above a
# natural ceiling (e.g. proportion inundated > 1), kept visibly
# darker than the ramp's own top step so it reads as "out of range"
# rather than just "very high."
neg_beige     <- "#ddc9a0"
overflow_navy <- "#061a33"

# How much of a padding segment's own width would need to be added
# (to both it and the total range) so it reaches `min_frac` of the
# total -- 0 if it already meets that share. Solving
# (seg + x) / (total + x) >= min_frac for the smallest such x.
pad_needed <- function(seg_width, total_width, min_frac) {
   max(0, (min_frac * total_width - seg_width) / (1 - min_frac))
}

# Builds a fill scale where predicted values inside `valid_range` get
# the normal blue ramp (so the full ramp is devoted to the range that
# actually varies site to site), and values outside it get a flat,
# distinct color instead of stretching the ramp to cover them.
# `below_color`/`above_color` of NULL means "no flagging on that
# side" -- the ramp just extends normally to `limits` as before. A
# flagged side's real headroom can be a tiny sliver of the total
# range (e.g. values barely exceeding 1 in an otherwise wide range) --
# `min_frac` pads the *rendered* range so its flat color still reads
# as a visible band in the legend, without changing which color any
# actual value gets (every real value still falls on one flat-colored
# side or the other, however that side is padded).
make_bounded_fill_scale <- function(metric, limits, valid_range,
                                    below_color = NULL,
                                    above_color = NULL,
                                    min_frac = 0.08) {

   has_below <- !is.null(below_color) && limits[1] < valid_range[1]
   has_above <- !is.null(above_color) && limits[2] > valid_range[2]

   total_width <- limits[2] - limits[1]
   pad_lo <- if (has_below) {
      pad_needed(valid_range[1] - limits[1], total_width, min_frac)
   } else {
      0
   }
   pad_hi <- if (has_above) {
      pad_needed(limits[2] - valid_range[2], total_width, min_frac)
   } else {
      0
   }

   render_limits <- c(limits[1] - pad_lo, limits[2] + pad_hi)
   eps <- (render_limits[2] - render_limits[1]) * 1e-6

   mid_lo <- max(limits[1], valid_range[1])
   mid_hi <- min(limits[2], valid_range[2])
   breaks  <- seq(mid_lo, mid_hi, length.out = length(seq_blue))
   colours <- seq_blue

   if (has_below) {
      breaks  <- c(render_limits[1], valid_range[1] - eps, breaks)
      colours <- c(below_color, below_color, colours)
   }
   if (has_above) {
      breaks  <- c(breaks, valid_range[2] + eps, render_limits[2])
      colours <- c(colours, above_color, above_color)
   }

   scale_fill_gradientn(colours = colours,
                        values  = scales::rescale(breaks, from = render_limits),
                        limits  = render_limits, oob = scales::squish,
                        na.value = NA, name = metric_labels[[metric]])
}

# Builds the fill scale for one metric/panel. Proportion_Time_
# Inundated gets beige below 0 and dark navy above 1 (its valid
# range); Percentile_95_Depth, Wet_75_Percentile_Depth, and Median_
# Time_Inundated are all logically non-negative (a depth during
# inundation; an event duration), so each gets beige below 0 with no
# upper flag.
make_fill_scale <- function(metric, limits) {
   if (metric == "Proportion_Time_Inundated") {
      return(make_bounded_fill_scale(metric, limits, valid_range = c(0, 1),
                                     below_color = neg_beige,
                                     above_color = overflow_navy))
   }
   if (metric %in% c("Percentile_95_Depth", "Wet_75_Percentile_Depth",
                     "Median_Time_Inundated")) {
      return(make_bounded_fill_scale(metric, limits, valid_range = c(0, Inf),
                                     below_color = neg_beige))
   }
   scale_fill_gradientn(colours = seq_blue, limits = limits,
                        oob = scales::squish, na.value = NA,
                        name = metric_labels[[metric]])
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

   limit_sites <- if (metric == "Median_Time_Inundated") {
      setdiff(sites, "wes")
   } else {
      sites
   }
   limits <- metric_fill_limits(metric, limit_sites)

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
