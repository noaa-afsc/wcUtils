test_that("classify_wc_file handles hyphenated DeployIDs and run numbers", {
  f <- c(
    "x/164834-FastGPS.csv",
    "x/PV2016_3001_16A0227-164834-1-FastGPS.csv",
    "x/PV2016_3001_16A0227-164834-2-FastGPS.csv",
    "x/164834-Locations.csv",
    "x/PV2016_3001_16A0227-164834-1-Locations.csv",
    "x/PV-2016-01-Behavior.csv",
    "x/PV-2016-01-Histos.csv",
    "x/PV-2016-01-All.csv",
    "x/PV-2016-01-SeriesRange.csv",
    "x/PV-2016-01-Series.csv",
    "x/PV-2016-01-RTC.csv"
  )
  out <- classify_wc_file(f)
  expect_equal(out$fastgps_raw, f[1])
  expect_equal(out$fastgps, f[3])
  expect_equal(out$locations, f[4])
  expect_equal(out$all_locations, f[5])
  expect_equal(out$behavior, f[6])
  expect_equal(out$histos, f[7])
  expect_equal(out$messages, f[8])
  expect_equal(out$series_range, f[9])
  expect_false("series" %in% names(out))
  expect_false("rtc" %in% names(out))
})

test_that("parse_deployment_dir reads classified files and selective tidy", {
  d <- withr::local_tempdir()
  file.copy(test_path("fixtures", "39489-Histos.csv"), file.path(d, "EB-2011-39489-Histos.csv"))
  file.copy(test_path("fixtures", "164834-FastGPS.csv"), file.path(d, "164834-FastGPS.csv"))
  out <- suppressWarnings(parse_deployment_dir(d, tidy = "timelines"))
  expect_setequal(names(out), c("histos", "fastgps_raw", "timelines"))
  expect_s3_class(out$fastgps_raw, "tbl_df")
  out2 <- parse_deployment_dir(d, tidy = FALSE)
  expect_setequal(names(out2), c("histos", "fastgps_raw"))
  expect_error(parse_deployment_dir(d, tidy = "nope"))
})
