test_that("prep_spatial_data() joins lon/lat using singular easting/northing", {
   deployments <- tibble::tibble(
      serial = c("1", "2"),
      easting = c(413682.3, 413700.1),
      northing = c(4613715.8, 4613720.2),
      type = c("Plat", "Edge")
   )
   selected_data <- tibble::tibble(
      serial = c("1", "1", "2", "2"),
      mean_wse_diff = c(0.1, 0.1, -0.2, -0.2),
      sd_wse_diff = c(0.05, 0.05, 0.03, 0.03),
      ratio = c(1, 1, 1, 1),
      n = c(10, 10, 12, 12),
      candidate = c(FALSE, FALSE, TRUE, TRUE)
   )

   d <- prep_spatial_data(selected_data, deployments)

   expect_true(all(c("lon", "lat", "easting", "northing", "type") %in%
                      names(d)))
   expect_equal(sort(d$serial), c("1", "2"))
   expect_equal(d$type[d$serial == "1"], "Plat")
   expect_equal(d$type[d$serial == "2"], "Edge")
   expect_equal(d$candidate[d$serial == "1"], FALSE)
   expect_equal(d$candidate[d$serial == "2"], TRUE)
   # Nothing passed for blocked_serials -> blocked is FALSE for both,
   # so use just mirrors candidate.
   expect_equal(d$blocked, c(FALSE, FALSE))
   expect_equal(d$use[d$serial == "1"], FALSE)
   expect_equal(d$use[d$serial == "2"], TRUE)
})

test_that("prep_spatial_data() computes blocked/use from blocked_serials", {
   deployments <- tibble::tibble(
      serial = c("1", "2", "3"),
      easting = c(413682.3, 413700.1, 413710.0),
      northing = c(4613715.8, 4613720.2, 4613725.0),
      type = c("Plat", "Edge", "Plat")
   )
   selected_data <- tibble::tibble(
      serial = c("1", "2", "3"),
      mean_wse_diff = c(0.1, -0.2, 0.3),
      sd_wse_diff = c(0.05, 0.03, 0.04),
      ratio = c(1, 1, 1),
      n = c(10, 12, 14),
      # 1: not a candidate, blocked anyway (FALSE-Blocked).
      # 2: a blocked candidate (TRUE-Blocked).
      # 3: a candidate, not blocked (the one actually used).
      candidate = c(FALSE, TRUE, TRUE)
   )

   d <- prep_spatial_data(selected_data, deployments,
                          blocked_serials = c("1", "2"))

   expect_equal(d$blocked[d$serial == "1"], TRUE)
   expect_equal(d$blocked[d$serial == "2"], TRUE)
   expect_equal(d$blocked[d$serial == "3"], FALSE)
   expect_equal(d$use[d$serial == "1"], FALSE)
   expect_equal(d$use[d$serial == "2"], FALSE)
   expect_equal(d$use[d$serial == "3"], TRUE)
})
