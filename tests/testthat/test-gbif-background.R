test_that("background downloads keep focal files intact and retain TGB columns", {
  skip_if_not_installed("rgbif")
  skip_if_not_installed("countrycode")
  skip_if_not_installed("testthat", "3.2.0")
  path <- withr::local_tempdir()
  perimeter <- sf::st_as_sfc(sf::st_bbox(
    c(xmin = -65, xmax = -64, ymin = -10, ymax = -9), crs = 4326
  ))
  saveRDS(sf::st_sf(geometry = perimeter), file.path(path, "spatial_bra_2_porto_velho_perimeter.Rds"))

  records <- data.frame(
    speciesKey = c(1651891, 21, 22, 23), taxonKey = c(1651891, 21, 22, 23),
    species = c("Aedes aegypti", "other", "other", "other"),
    decimalLatitude = -9.25, decimalLongitude = c(-64.5, -64.5, -64.5, -60),
    eventDate = "2013-01-01T00:00", year = 2013, month = 1, day = c(1, 1, NA, 1),
    occurrenceStatus = "DETECTED", extra = "unused"
  )
  testthat::local_mocked_bindings(
    occ_download = function(...) "test-download",
    occ_download_wait = function(...) NULL,
    occ_download_get = function(...) file.path(path, "test.zip"),
    occ_download_import = function(...) records,
    .package = "rgbif"
  )

  download <- function(key, ...) {
    get_gbif_data(
      key, "BRA", 2, "Porto Velho", out_dir = path, perimeter_dir = path,
      desired_cols = "species", gbif_user = "test", gbif_pwd = "test",
      gbif_email = "test@example.org", verbose = FALSE, ...
    )
  }
  focal <- download(1651891)
  expect_identical(names(focal), "species")
  expect_equal(attr(focal, "gbif_raw_table_path"), file.path(path, "vector_bra_gbif.Rds"))
  expect_equal(attr(focal, "gbif_table_path"), file.path(path, "vector_bra_2_porto_velho_gbif.Rds"))

  records <- transform(records, extra = "background")
  background <- download(3346, purpose = "background")
  expect_identical(attr(background, "purpose"), "background")
  expect_equal(attr(background, "gbif_raw_table_path"), file.path(path, "vector_bra_gbif_tgb.Rds"))
  expect_equal(attr(background, "gbif_table_path"), file.path(path, "vector_bra_2_porto_velho_gbif_tgb.Rds"))
  expect_equal(nrow(readRDS(attr(background, "gbif_raw_table_path"))), 4L)
  expect_equal(nrow(background), 3L)
  expect_false("extra" %in% names(background))
  expect_identical(names(readRDS(attr(focal, "gbif_table_path"))), "species")
  expect_true(all(readRDS(attr(focal, "gbif_raw_table_path"))$extra == "unused"))

  result <- build_tgb_daily("BRA", 2, "Porto Velho", path, path, exclude_taxon_keys = 1651891)
  expect_equal(result$tgb_w, 1L)
  expect_identical(attr(result, "gbif_source"), attr(background, "gbif_table_path"))
  expect_identical(readRDS(attr(result, "output_path")), result)
  expect_error(download(3346, purpose = "unknown"), "arg")
})

test_that("TGB excludes focal taxa before counting and keeps year-only data for annual bins", {
  path <- withr::local_tempdir()
  records <- data.frame(
    speciesKey = c(1, 2, 3, 3, 3, 3, 3, 3, 3, NA, 3, 3),
    taxonKey = c(10, 2, 1, 3, 3, 3, 3, 3, 3, 99, 3, 3),
    occurrenceStatus = c(rep("PRESENT", 10), "NOT_DETECTED", " detected "),
    eventDate = c(rep("2013-01-01", 4), "2013", "2013-02", NA,
                  "2013-02-01/2013-02-03", "2013-02-30", rep("2013-01-01", 3)),
    year = 2013, decimalLatitude = -9.25, decimalLongitude = -64.5
  )
  legacy <- file.path(path, "vector_bra_2_porto_velho_gbif.Rds")
  dedicated <- file.path(path, "vector_bra_2_porto_velho_gbif_tgb.Rds")
  saveRDS(records[1, ], legacy)
  build <- function(keys = c(1, 2), ...) {
    build_tgb_daily("BRA", 2, "Porto Velho", path, write_output = FALSE,
                    exclude_taxon_keys = keys, ...)
  }
  expect_error(build(), "purpose = 'background'")
  saveRDS(records, dedicated)
  expect_identical(attr(build(NULL), "gbif_source"), dedicated)
  expect_equal(build()$tgb_w, 2L)
  expect_equal(build(time_bin = "year")$tgb_w, 7L)
  expect_error(build(c(1, NA)), "positive integer")
  expect_error(build(c(1, 2, 3)), "taxon exclusion")

  records$speciesKey <- NULL
  saveRDS(records, dedicated)
  expect_equal(build(c(1, 2, 10, 99))$tgb_w, 2L)
  records$taxonKey <- NULL
  saveRDS(records, dedicated)
  expect_error(build(), "speciesKey or taxonKey")
})
