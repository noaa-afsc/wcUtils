test_that("read_ecdf parses any Percent_## columns by name (incl. 25/50)", {
  out <- suppressWarnings(read_ecdf(test_path("fixtures", "synthetic-ECDHistos.csv")))
  expect_s3_class(out, "tbl_df")
  expect_type(out$ptt, "character")
  expect_true("deployid" %in% names(out))
  expect_false(any(c("n_dives_shallow", "n_dives_deep", "deploy_id") %in% names(out)))
  d1 <- out[1, ]
  expect_equal(d1$percent_dry, 20)
  expect_equal(d1$max_dives, 12)
  expect_equal(d1$ecdf_status, "ok")
  sh <- d1$shallow_ecdf[[1]]$ecdf
  expect_equal(sh$depth_break, c(0, 2, 5, 8, 10))
  expect_equal(sh$ecd_prop, c(0, 0.25, 0.5, 0.8, 1))
  # combined: shallow weight 0.75, deep weight 0.25 offset by 0.75
  expect_equal(tail(d1$full_ecdf[[1]]$ecd_prop, 1), 1)
})

test_that("read_ecdf flags haulout days and keeps unhandled ECD types", {
  expect_warning(
    out <- read_ecdf(test_path("fixtures", "synthetic-ECDHistos.csv")),
    "coasted"
  )
  expect_equal(out$ecdf_status, c("ok", "no_wet_time", "other_type"))
  expect_equal(out$percent_dry[2], 100)
  expect_equal(nrow(out$full_ecdf[[2]]), 0)
  expect_equal(out$other_types[[3]]$type, "coasted")
})
