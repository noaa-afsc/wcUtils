test_that("read_haulout parses and sorts haulouts", {
  out <- read_haulout(test_path("fixtures", "synthetic-HaulOut.csv"))
  expect_named(
    out,
    c(
      "deployid",
      "ptt",
      "instr",
      "id",
      "start",
      "end",
      "duration_min_minutes",
      "duration_max_minutes"
    )
  )
  expect_equal(out$id, c(3L, 4L))
  expect_equal(out$start[1], as.POSIXct("2020-01-01 06:00:00", tz = "UTC"))
  expect_equal(out$duration_max_minutes, c(220, 400))
})

test_that("read_allmsg is not overridden by read_haulout", {
  expect_true(any(grepl("allmsg_file", deparse(args(read_allmsg)))))
})

test_that("read_haulout errors on wrong file", {
  expect_error(
    read_haulout(test_path("fixtures", "synthetic-PDTs.csv")),
    "missing"
  )
})
