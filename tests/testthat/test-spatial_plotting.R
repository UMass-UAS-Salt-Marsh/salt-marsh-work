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
      candidate_adjustment = c(FALSE, FALSE, TRUE, TRUE)
   )

   d <- prep_spatial_data(selected_data, deployments)

   expect_true(all(c("lon", "lat", "easting", "northing", "type") %in%
                      names(d)))
   expect_equal(sort(d$serial), c("1", "2"))
   expect_equal(d$type[d$serial == "1"], "Plat")
   expect_equal(d$type[d$serial == "2"], "Edge")
   expect_equal(d$candidate_adjustment[d$serial == "1"], FALSE)
   expect_equal(d$candidate_adjustment[d$serial == "2"], TRUE)
})
