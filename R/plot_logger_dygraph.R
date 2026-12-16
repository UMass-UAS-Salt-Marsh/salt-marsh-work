#' Plot a logger's full depth record as a zoomable time series
#'
#' Builds an interactive [dygraphs::dygraph()] of one logger's entire
#' depth record, with a drag-to-zoom range selector and a vertical
#' marker at each official common high tide. Unlike
#' [plot_all_loggers_with_high_tides()], which windows every logger to
#' the first two days of the deployment, this is meant to show the
#' whole record and let the viewer zoom into whatever part looks
#' anomalous.
#'
#' @param data Data frame with (at least) `date_time` and `depth`
#'    columns, as returned by [process_logger()] -- unwindowed, i.e.
#'    the logger's whole deployment, not trimmed to a shorter window.
#' @param official_high_tides POSIXct vector of official common high
#'    tide instants to mark, e.g.
#'    `consensus$date_time[consensus$is_official]`, where `consensus`
#'    is read from `recalibration_consensus.csv`.
#' @param min_depth Numeric. Minimum valid depth (m), drawn as a
#'    horizontal reference line. Default `0.1`.
#'
#' @return A `dygraphs` htmlwidget.
#' @export
plot_logger_dygraph <- function(data, official_high_tides, min_depth = 0.1) {

   series <- xts(data$depth, order.by = data$date_time)

   widget <- dygraph(series, main = "Depth", ylab = "Depth (m)") |>
      dyRangeSelector() |>
      dyOptions(drawPoints = FALSE) |>
      dyLimit(min_depth, color = "blue")

   for (tide in official_high_tides) {
      widget <- dyEvent(widget, tide, color = "red", strokePattern = "solid")
   }

   widget
}
