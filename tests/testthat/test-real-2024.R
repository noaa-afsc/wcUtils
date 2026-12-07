# Trimmed fixtures from a 2024 Portal export (HF2024_1015_22U3184, PTT 264697)

test_that("read_fastgps handles header on line 1 and 50CI/95CI columns", {
  g <- read_fastgps(test_path("fixtures", "HF2024_1015_22U3184-264697-1-FastGPS.csv"))
  expect_gt(nrow(g), 0)
  expect_type(g$latitude, "double")
  expect_true(all(c("x50ci", "x95ci") %in% names(g)))
  expect_equal(g$deployid[1], "HF2024_1015_22U3184")
  expect_false(anyNA(g$date_time))
})

test_that("read_pdt tolerates ragged rows without warnings", {
  expect_no_warning(p <- read_pdt(test_path("fixtures", "264697-PDTs.csv")))
  expect_gt(nrow(p), 0)
  expect_false(anyNA(p$depth))
  expect_true(all(is.na(p$discont) | p$discont %in% 0:1))
})

test_that("read_status renames duplicate MaxDepth to deployment_max_depth", {
  s <- read_status(test_path("fixtures", "264697-Status.csv"))
  expect_true(all(c("max_depth", "deployment_max_depth") %in% names(s)))
  expect_false(any(grepl("\\.\\.\\.", names(s))))
})

test_that("read_ecdf on real data gives monotone ECDFs ending at 1", {
  e <- read_ecdf(test_path("fixtures", "264697-ECDHistos.csv"))
  ok <- e$full_ecdf[e$ecdf_status == "ok"]
  expect_gt(length(ok), 0)
  for (x in ok) {
    expect_false(is.unsorted(x$depth_break))
    expect_false(is.unsorted(x$ecd_prop))
    expect_equal(tail(x$ecd_prop, 1), 1)
  }
  expect_true(all(e$percent_dry[e$ecdf_status == "no_wet_time"] == 100))
})

# HF2024_1015_17U2932 (PTT 174814): SPOT6 (no pressure sensor) - locations +
# hourly Percent dry timelines only. Its MinMaxDepth file is a Portal artifact
# (MinDepth 0 from Status, MaxDepth empty), used here only as a parser edge case.
test_that("Percent-only Histos without LIMITS tidies to hourly timelines", {
  h <- read_histos(test_path("fixtures", "174814-Histos.csv"))
  expect_equal(unique(h$histos$hist_type), "Percent")
  expect_equal(nrow(h$limits), 0)
  tl <- tidy_timelines(h)
  n_days <- sum(lubridate::hour(h$histos$date) == 0)
  expect_equal(nrow(tl), 24 * n_days)
  expect_true(all(tl$percent_dry >= 0 & tl$percent_dry <= 100))
  expect_warning(expect_null(tidy_dive_depths(h)), "No Dive Depth")
})

test_that("all-empty columns are read as numeric NA (SPOT6 MinMaxDepth artifact)", {
  m <- read_minmaxdepth(test_path("fixtures", "174814-MinMaxDepth.csv"))
  expect_type(m$max_depth, "double")
  expect_true(all(is.na(m$max_depth)))
  expect_equal(attr(m$date_time, "tzone"), "UTC")
})
