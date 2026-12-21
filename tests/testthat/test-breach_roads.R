make_flat_raster <- function(nrows, ncols, value = 10) {
   r <- terra::rast(nrows = nrows, ncols = ncols, xmin = 0, xmax = ncols,
                    ymin = 0, ymax = nrows, crs = "local")
   terra::values(r) <- value
   r
}

test_that("breach_roads() lowers a ridge to the interpolated grade", {

   # 10 x 5 raster, cell size 1. A "road" ridge sits in column 5
   # (x in [4, 5]) at elevation 20; everything else is at 10.
   r <- make_flat_raster(nrows = 5, ncols = 10)
   road_cells <- terra::cellFromRowCol(r, row = 1:5, col = 5)
   r[road_cells] <- 20

   segments <- data.frame(x1 = 0.5, y1 = 2.5, x2 = 9.5, y2 = 2.5)
   breached <- breach_roads(r, segments)

   row3_road_cell <- terra::cellFromRowCol(r, row = 3, col = 5)
   expect_equal(as.numeric(breached[row3_road_cell][[1]]), 10)

   # Other rows' road cells are untouched by this single-row segment.
   other_road_cells <- terra::cellFromRowCol(r, row = c(1, 2, 4, 5), col = 5)
   expect_true(all(as.numeric(breached[other_road_cells][[1]]) == 20))
})

test_that("all_touched = TRUE breaches cells the render path alone skips", {

   r <- make_flat_raster(nrows = 5, ncols = 5)

   # For the (0.5,0.5)-(4.5,4.5) diagonal on a 5x5/1-unit grid,
   # terra::cells(touches = TRUE) returns cells 5, 9, 10, 13, 14, 17,
   # 18, 21, 22; touches = FALSE (the render path only) returns just
   # 5, 9, 13, 17, 21 -- confirmed empirically against terra 1.8.93.
   extra_cells <- c(10, 14, 18, 22)
   r[extra_cells] <- 30

   segments <- data.frame(x1 = 0.5, y1 = 0.5, x2 = 4.5, y2 = 4.5)

   breached_all    <- breach_roads(r, segments, all_touched = TRUE)
   breached_render <- breach_roads(r, segments, all_touched = FALSE)

   expect_true(all(as.numeric(breached_all[extra_cells][[1]]) == 10))
   expect_true(all(as.numeric(breached_render[extra_cells][[1]]) == 30))
})

test_that("only_lower = TRUE never raises a cell above its original value", {

   r <- make_flat_raster(nrows = 1, ncols = 5)
   r[2] <- 5  # a dip below the 10-to-10 line's flat interpolation

   segments <- data.frame(x1 = 0.5, y1 = 0.5, x2 = 4.5, y2 = 0.5)

   breached_kept    <- breach_roads(r, segments, only_lower = TRUE)
   breached_raised  <- breach_roads(r, segments, only_lower = FALSE)

   expect_equal(as.numeric(breached_kept[2][[1]]), 5)
   expect_equal(as.numeric(breached_raised[2][[1]]), 10)
})

test_that("overlapping segments compose independent of row order", {

   make_raster <- function() {
      r <- make_flat_raster(nrows = 1, ncols = 5, value = 100)
      r[1] <- 5
      r[5] <- 25
      r
   }

   segments <- data.frame(
      x1 = c(0.5, 0.5), y1 = c(0.5, 0.5),
      x2 = c(4.5, 2.5), y2 = c(0.5, 0.5)
   )

   reversed <- segments[rev(seq_len(nrow(segments))), ]
   breached_fwd <- breach_roads(make_raster(), segments)
   breached_rev <- breach_roads(make_raster(), reversed)

   expect_equal(terra::values(breached_fwd), terra::values(breached_rev))
})

test_that("breach_roads() errors on a degenerate (zero-length) segment", {

   r <- make_flat_raster(nrows = 3, ncols = 3)
   segments <- data.frame(x1 = 1, y1 = 1, x2 = 1, y2 = 1)

   expect_error(breach_roads(r, segments), "identical start and end")
})

test_that("breach_roads() errors when an endpoint falls outside the raster", {

   r <- make_flat_raster(nrows = 3, ncols = 3)
   segments <- data.frame(x1 = 0.5, y1 = 0.5, x2 = 100, y2 = 100)

   expect_error(breach_roads(r, segments), "outside")
})
