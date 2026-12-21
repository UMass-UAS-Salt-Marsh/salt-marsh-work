test_that("read_road_breaches() reads single-segment lines as-is", {

   path <- tempfile(fileext = ".gpkg")
   on.exit(unlink(path))

   l1 <- sf::st_linestring(rbind(c(0, 0), c(1, 1)))
   l2 <- sf::st_linestring(rbind(c(2, 2), c(3, 2)))
   lines <- sf::st_sf(id = 1:2, geometry = sf::st_sfc(l1, l2, crs = 4326))
   sf::st_write(lines, path, quiet = TRUE)

   segments <- read_road_breaches(path, raster_crs = 4326)

   expect_equal(nrow(segments), 2)
   expect_equal(segments$x1, c(0, 2))
   expect_equal(segments$y1, c(0, 2))
   expect_equal(segments$x2, c(1, 3))
   expect_equal(segments$y2, c(1, 2))
})

test_that("read_road_breaches() reprojects to the target CRS", {

   path <- tempfile(fileext = ".gpkg")
   on.exit(unlink(path))

   l1 <- sf::st_linestring(rbind(c(-70, 42), c(-70.001, 42.001)))
   lines <- sf::st_sf(id = 1, geometry = sf::st_sfc(l1, crs = 4326))
   sf::st_write(lines, path, quiet = TRUE)

   segments <- read_road_breaches(path, raster_crs = 3857)

   expect_equal(nrow(segments), 1)
   expect_gt(abs(segments$x1), 1000)  # Web Mercator meters, not degrees
})

test_that("read_road_breaches() accepts single-part MULTILINESTRINGs", {

   # QGIS/GDAL commonly declares a line layer as "Multi" even when
   # every feature drawn in it is a single part -- confirmed against
   # a real digitized file (peg_breaches.gpkg).
   path <- tempfile(fileext = ".gpkg")
   on.exit(unlink(path))

   ml1 <- sf::st_multilinestring(list(rbind(c(0, 0), c(1, 1))))
   ml2 <- sf::st_multilinestring(list(rbind(c(2, 2), c(3, 2))))
   lines <- sf::st_sf(id = 1:2, geometry = sf::st_sfc(ml1, ml2, crs = 4326))
   sf::st_write(lines, path, quiet = TRUE)

   segments <- read_road_breaches(path, raster_crs = 4326)

   expect_equal(nrow(segments), 2)
   expect_equal(segments$x1, c(0, 2))
   expect_equal(segments$x2, c(1, 3))
})

test_that("read_road_breaches() collapses a duplicated trailing vertex", {

   # A double-click to end a line while digitizing in QGIS can record
   # the endpoint twice -- this is a harmless artifact, not a second
   # segment, and shouldn't be rejected.
   path <- tempfile(fileext = ".gpkg")
   on.exit(unlink(path))

   l1 <- sf::st_linestring(rbind(c(0, 0), c(1, 1), c(1, 1)))
   lines <- sf::st_sf(id = 1, geometry = sf::st_sfc(l1, crs = 4326))
   sf::st_write(lines, path, quiet = TRUE)

   segments <- read_road_breaches(path, raster_crs = 4326)

   expect_equal(nrow(segments), 1)
   expect_equal(c(segments$x1, segments$y1, segments$x2, segments$y2),
                c(0, 0, 1, 1))
})

test_that("read_road_breaches() errors on a genuinely multi-part feature", {

   path <- tempfile(fileext = ".gpkg")
   on.exit(unlink(path))

   ml <- sf::st_multilinestring(list(
      rbind(c(0, 0), c(1, 1)),
      rbind(c(2, 2), c(3, 3))
   ))
   lines <- sf::st_sf(id = 1, geometry = sf::st_sfc(ml, crs = 4326))
   sf::st_write(lines, path, quiet = TRUE)

   expect_error(read_road_breaches(path, raster_crs = 4326),
                "multi-part")
})

test_that("read_road_breaches() warns and returns NULL for a missing file", {

   path <- tempfile(fileext = ".gpkg")

   expect_warning(result <- read_road_breaches(path, raster_crs = 4326),
                  "no breaches file")
   expect_null(result)
})

test_that("read_road_breaches() messages, not warns, on an empty file", {

   # An empty-but-valid GeoPackage marks a site that's been reviewed
   # and genuinely has no crossings to breach -- distinct from a
   # missing file, which means "not yet assessed."
   path <- tempfile(fileext = ".gpkg")
   on.exit(unlink(path))

   lines <- sf::st_sf(id = integer(0),
                      geometry = sf::st_sfc(crs = 4326))
   sf::st_write(lines, path, quiet = TRUE)

   expect_no_warning(
      expect_message(result <- read_road_breaches(path, raster_crs = 4326),
                     "no breaches needed")
   )
   expect_null(result)
})

test_that("read_road_breaches() errors on a line with more than two vertices", {

   path <- tempfile(fileext = ".gpkg")
   on.exit(unlink(path))

   l1 <- sf::st_linestring(rbind(c(0, 0), c(1, 1), c(2, 0)))
   lines <- sf::st_sf(id = 1, geometry = sf::st_sfc(l1, crs = 4326))
   sf::st_write(lines, path, quiet = TRUE)

   expect_error(read_road_breaches(path, raster_crs = 4326),
                "more than two distinct vertices")
})
