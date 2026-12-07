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
  expect_equal(out$series, f[10])
  expect_false("rtc" %in% names(out))
})
