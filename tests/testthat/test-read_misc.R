test_that("read_status parses real status messages as UTC with numeric fields", {
  out <- read_status(test_path("fixtures", "143961-Status.csv"))
  expect_s3_class(out, "tbl_df")
  expect_type(out$ptt, "character")
  expect_equal(attr(out$received, "tzone"), "UTC")
  expect_false(anyNA(out$received))
  expect_true("wet_dry_threshold" %in% names(out))
  expect_false(is.unsorted(out$received))
})

test_that("read_minmaxdepth parses real file", {
  out <- read_minmaxdepth(test_path("fixtures", "39489-MinMaxDepth.csv"))
  expect_type(out$min_depth, "double")
  expect_false(anyNA(out$date_time))
  expect_false("latitude" %in% names(out))
})

test_that("read_series_range and read_sst parse", {
  r <- read_series_range(test_path("fixtures", "synthetic-SeriesRange.csv"))
  expect_equal(r$max_depth, 40.5)
  expect_equal(attr(r$start, "tzone"), "UTC")
  s <- read_sst(test_path("fixtures", "synthetic-SST.csv"))
  expect_equal(s$temperature, 9.25)
})
