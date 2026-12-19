write_gbif_records <- function(path, statuses) {
  records <- data.frame(
    occurrenceStatus = statuses,
    decimalLatitude = -9.242806,
    decimalLongitude = -64.61772,
    eventDate = "2014-02-01T00:00",
    year = 2014L,
    occurrenceID = seq_along(statuses)
  )
  saveRDS(records, file.path(path, "vector_bra_2_porto_velho_gbif.Rds"))
}

test_that("daily weights count only PRESENT and DETECTED records by default", {
  path <- withr::local_tempdir()
  write_gbif_records(path, c("DETECTED", " detected ", "Present", "ABSENT", "NOT_DETECTED", NA))

  result <- build_tgb_daily("BRA", 2, "Porto Velho", vector_dir = path, write_output = FALSE)
  expect_equal(result$tgb_w, 3L)
  expect_equal(result$date, as.Date("2014-02-01"))

  all_records <- build_tgb_daily(
    "BRA", 2, "Porto Velho", vector_dir = path, write_output = FALSE, presence_only = FALSE
  )
  expect_equal(all_records$tgb_w, 6L)
})

test_that("presence-only filtering reports both accepted statuses when none match", {
  path <- withr::local_tempdir()
  write_gbif_records(path, c("ABSENT", "NOT_DETECTED", NA))
  expect_error(
    build_tgb_daily("BRA", 2, "Porto Velho", vector_dir = path, write_output = FALSE),
    "PRESENT or DETECTED"
  )
})

test_that("GBIF detections are marked as presences in the unified dataset", {
  path <- withr::local_tempdir()
  write_gbif_records(path, c("DETECTED", "PRESENT", "ABSENT", NA))
  result <- initialize_vector_dataset(
    "BRA", 2, "Porto Velho", sources = "gbif", vector_dirs = path, output_dir = path
  )
  expect_equal(result$presence, c("TRUE", "TRUE", "FALSE", NA))
})
