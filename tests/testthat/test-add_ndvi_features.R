test_that("tiled NDVI agrees with the full pixel search across tile boundaries", {
  path <- withr::local_tempdir()
  r <- terra::rast(nrows = 9, ncols = 260, xmin = 0, xmax = 2.6,
                   ymin = 60, ymax = 60.09, crs = "EPSG:4326")
  terra::values(r) <- NA_real_
  # The first report is in the left half, but its nearest match is in the right.
  # At this latitude a degree of longitude is shorter than a degree of latitude.
  r[5, 131] <- 0.5
  r[4, 130] <- 0.75
  r[5, 130] <- 0.25
  r[9, 260] <- 0.875
  r <- terra::writeRaster(r, file.path(path, "spatial_test_ndvi.tif"))
  reports <- data.frame(
    lon = c(1.295, NA, 2.7, 0.1, 1.295), lat = c(60.045, 60, 60, 60.01, 60.045)
  )
  attr(reports, "output_path") <- "model_prep_test_base_wx_lc.Rds"
  attr(reports, "custom") <- "preserved"
  result <- add_ndvi_features(reports, path, ndvi_threshold = 0.5, verbose = FALSE)

  valid <- !is.na(reports$lon)
  pts <- sf::st_as_sf(reports[valid, ], coords = c("lon", "lat"), crs = 4326)
  pixels <- sf::st_as_sf(terra::as.points(terra::ifel(r >= 0.5, r, NA_real_)))
  nearest <- pixels[sf::st_nearest_feature(pts, pixels), ]
  distance <- as.numeric(sf::st_distance(pts, nearest, by_element = TRUE))
  expect_equal(result$ndvi_distance_m[valid], distance)
  expect_equal(result$ndvi_value_nearest[valid], nearest[[1]])
  expect_equal(result$ndvi_ddf_proximity[valid], exp(-0.01 * distance))
  expect_true(all(is.na(result[2, grep("^ndvi_", names(result))])))
  expect_identical(attr(result, "custom"), "preserved")
  expect_identical(readRDS(file.path(path, "model_prep_test_base_wx_lc_ndvi.Rds")), result)
})

test_that("NDVI search crosses the antimeridian and handles empty rasters", {
  skip_if_not(sf::sf_use_s2())
  path <- withr::local_tempdir()
  r <- terra::rast(nrows = 1, ncols = 360, xmin = -180, xmax = 180, ymin = -0.5, ymax = 0.5)
  terra::values(r) <- NA_real_
  r[1] <- 0.75
  r[358] <- 0.5
  terra::writeRaster(r, file.path(path, "spatial_test_ndvi.tif"))
  input <- file.path(path, "model_prep_test_base.Rds")
  saveRDS(data.frame(lon = 179.9, lat = 0), input)

  result <- add_ndvi_features(input, path, decay_alpha = NULL, write_output = FALSE, verbose = FALSE)
  expect_equal(result$ndvi_value_nearest, 0.75)
  expect_false("ndvi_ddf_proximity" %in% names(result))
  expect_false(file.exists(attr(result, "output_path")))
  expect_error(
    add_ndvi_features(input, path, ndvi_threshold = 0.9, verbose = FALSE),
    "No NDVI pixels met the threshold"
  )
})

test_that("planar NDVI search breaks ties in raster order and checks all bands", {
  r <- terra::rast(nrows = 2, ncols = 4, nlyrs = 2, xmin = 0, xmax = 4,
                   ymin = 0, ymax = 2, crs = "EPSG:3857")
  terra::values(r) <- cbind(c(0.7, 0.8, 0.9, 0.4, rep(NA, 4)),
                            c(0.6, NA, 0.1, 0.5, rep(NA, 4)))
  pts <- sf::st_as_sf(data.frame(x = c(2, 2.1), y = 1.5), coords = c("x", "y"), crs = 3857)
  match <- nearest_ndvi_cells(r, pts, threshold = 0.3, tile_size = 1L)
  expect_equal(match["cell", ], c(1, 4))
  expect_equal(match["value", ], c(0.7, 0.4))
})
