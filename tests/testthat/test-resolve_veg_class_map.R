test_that("resolve_veg_class_map() finds a single matching map", {

   maps_dir <- file.path(tempdir(), "rr_maps")
   dir.create(maps_dir, showWarnings = FALSE)
   on.exit(unlink(maps_dir, recursive = TRUE))

   file.create(file.path(maps_dir, "map_rr_1756_all.tif"))

   found <- resolve_veg_class_map("rr", maps_dir = maps_dir)
   expect_identical(found, file.path(maps_dir, "map_rr_1756_all.tif"))
})

test_that("resolve_veg_class_map() errors when no map is found", {

   maps_dir <- file.path(tempdir(), "oth_maps_empty")
   dir.create(maps_dir, showWarnings = FALSE)
   on.exit(unlink(maps_dir, recursive = TRUE))

   expect_error(resolve_veg_class_map("oth", maps_dir = maps_dir),
                "no vegetation map found")
})

test_that("resolve_veg_class_map() errors when multiple maps are found", {

   maps_dir <- file.path(tempdir(), "wes_maps_dup")
   dir.create(maps_dir, showWarnings = FALSE)
   on.exit(unlink(maps_dir, recursive = TRUE))

   file.create(file.path(maps_dir, "map_wes_1753_all.tif"))
   file.create(file.path(maps_dir, "map_wes_9999_all.tif"))

   expect_error(resolve_veg_class_map("wes", maps_dir = maps_dir),
                "multiple vegetation maps found")
})
