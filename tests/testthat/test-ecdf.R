test_that("drop_deep_zero keeps all rows when no zero-depth rows exist", {
  e <- data.frame(depth_break = c(10, 20, 30), ecd_prop = c(0.2, 0.6, 1))
  expect_equal(drop_deep_zero(e), e)
})

test_that("drop_deep_zero drops zero-depth rows with positive ecd_prop", {
  e <- data.frame(depth_break = c(0, 0, 10, 20), ecd_prop = c(0, 0.2, 0.6, 1))
  out <- drop_deep_zero(e)
  expect_equal(out$depth_break, c(0, 10, 20))
  expect_equal(out$ecd_prop, c(0, 0.6, 1))
})

test_that("drop_ecd_duplicates keeps max ecd_prop per depth for every group", {
  e <- data.frame(
    ecd_prop = c(0, 0.2, 0.33, 0.4, 0.6, 0.66, 1),
    depth_break = c(0, 10, 10, 20, 30, 30, 40)
  )
  out <- drop_ecd_duplicates(e)
  expect_equal(out$depth_break, c(0, 10, 20, 30, 40))
  expect_equal(out$ecd_prop, c(0, 0.33, 0.4, 0.66, 1))
})

test_that("drop_ecd_duplicates is a no-op without duplicates", {
  e <- data.frame(ecd_prop = c(0, 0.5, 1), depth_break = c(0, 5, 10))
  expect_equal(drop_ecd_duplicates(e), e)
})

mk <- function(type, pt, props = c(0, 0.5, 1), depths = c(0, 5, 10)) {
  structure(
    list(
      type = type,
      percent_time = pt,
      ecdf = tibble::tibble(ecd_prop = props, depth_break = depths)
    ),
    class = "wcECDF"
  )
}

test_that("combine_ecdf applies the weighted formula", {
  s <- mk("shallow", 0.4)
  d <- mk("deep", 0.6, depths = c(10, 50, 100))
  out <- combine_ecdf(s, d, return = "ecdf")
  w1 <- 0.4 / 1.0
  w2 <- 0.6 / 1.0
  expect_equal(out$ecd_prop, c(w1 * c(0, 0.5, 1), w1 + w2 * c(0, 0.5, 1)))
  expect_equal(max(out$ecd_prop), 1)
})

test_that("combine_ecdf returns the single present region unweighted", {
  s <- mk("shallow", 0.4)
  d <- mk("deep", 0.6, depths = c(10, 50, 100))
  expect_equal(combine_ecdf(s, NULL, return = "ecdf")$ecd_prop, c(0, 0.5, 1))
  expect_equal(
    combine_ecdf(NULL, d, return = "ecdf")$depth_break,
    c(10, 50, 100)
  )
  expect_equal(
    combine_ecdf(mk("shallow", 0), d, return = "ecdf")$depth_break,
    c(10, 50, 100)
  )
  expect_equal(
    combine_ecdf(s, mk("deep", 0), return = "ecdf")$ecd_prop,
    c(0, 0.5, 1)
  )
})

test_that("combine_ecdf: both absent is NULL, both zero time is empty", {
  expect_null(combine_ecdf(NULL, NULL))
  out <- combine_ecdf(mk("shallow", 0), mk("deep", 0), return = "ecdf")
  expect_s3_class(out, "data.frame")
  expect_equal(nrow(out), 0)
  expect_named(out, c("ecd_prop", "depth_break"))
})

test_that("ecdf_status classifies periods", {
  s <- mk("shallow", 0.4)
  d <- mk("deep", 0.6, depths = c(10, 50, 100))
  expect_equal(ecdf_status(NULL, NULL), "no_data")
  expect_equal(ecdf_status(mk("shallow", 0), mk("deep", 0)), "no_wet_time")
  expect_equal(ecdf_status(s, d), "ok")
  expect_equal(ecdf_status(s, NULL), "ok")
  bad <- mk("deep", 0.6, props = numeric(), depths = numeric())
  expect_equal(ecdf_status(s, bad), "invalid_breaks")
})

test_that("as_ecdf flags unsorted breaks without erroring", {
  df <- data.frame(
    percent_time = 50,
    ecd_pct = c(0, 50, 100),
    depth_break = c(0, 20, 10)
  )
  expect_warning(out <- as_ecdf("shallow", df), "unsorted")
  expect_equal(nrow(out$ecdf), 0)
})

test_that("combine_ecdf validates return argument", {
  expect_error(combine_ecdf(mk("shallow", 1), NULL, return = "foo"))
})

test_that("smooth_ecdf clamps values to <= 1", {
  e <- data.frame(depth_break = c(0, 10), ecd_prop = c(0, 1))
  out <- smooth_ecdf(e, bin.width = 3)
  expect_true(all(out$ecd_prop <= 1))
})

test_that("combine_ecdf: blank deep MinDepth (0 m anchor) does not step backward", {
  # Real 2024 Portal case: deep MinDepth blank -> as_ecdf adds (0, 0)
  s <- mk("shallow", 0.205, props = c(0, 0.33, 0.66, 1), depths = c(0, 2, 3, 15))
  d <- mk("deep", 0.157, props = c(0, 0.2, 0.4, 0.6, 0.8, 1),
          depths = c(0, 44, 59, 64, 68, 84))
  out <- combine_ecdf(s, d, return = "ecdf")
  expect_false(is.unsorted(out$depth_break))
  expect_false(is.unsorted(out$ecd_prop))
  expect_equal(tail(out$ecd_prop, 1), 1)
  w1 <- 0.205 / (0.205 + 0.157)
  expect_equal(out$ecd_prop[out$depth_break == 44], w1 + 0.2 * (1 - w1))
})
