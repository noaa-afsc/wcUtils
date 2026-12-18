raw_file <- test_path("fixtures", "264702-RawArgos.csv")
corrupt_file <- test_path("fixtures", "264702-Corrupt.csv")

test_that("read_rawargos parses rows, drops the totals block, and checks it", {
  r <- expect_no_warning(read_rawargos(raw_file, corrupt_file))
  expect_s3_class(r, "tbl_df")
  expect_equal(nrow(r), 11)
  expect_false(any(r$ptt %in% c("PTT", "0")))
  expect_equal(attr(r, "total_msgs"), 15L)
  expect_equal(attr(r, "total_passes"), 6L)
  expect_equal(sum(r$copies), attr(r, "total_msgs"))
  expect_equal(r$copies, 1L + r$dups)
  expect_s3_class(r$msg_date, "POSIXct")
  expect_equal(attr(r$msg_date, "tzone"), "UTC")
  expect_false(is.unsorted(r$msg_date))
  expect_equal(r$msg_date[[1]], as.POSIXct("2026-12-07 23:00:33", tz = "UTC"))
})

test_that("read_rawargos builds a hex payload from the sensor bytes", {
  r <- read_rawargos(raw_file)
  expect_equal(r$payload[[1]], "49ee03")
  expect_equal(r$len[[1]], 3L)
  expect_equal(nchar(r$payload), 2 * r$len)
})

test_that("read_rawargos flags corrupt copies only when Corrupt.csv is given", {
  r <- read_rawargos(raw_file, corrupt_file)
  expect_equal(sum(r$corrupt), 3)
  expect_true(all(r$corrupt_reason[r$corrupt] == "CRC"))
  expect_true(all(is.na(r$corrupt_reason[!r$corrupt])))
  expect_true(all(is.na(read_rawargos(raw_file)$corrupt)))
})

test_that("read_rawargos warns when copies disagree with the file total", {
  f <- withr::local_tempfile(fileext = ".csv")
  x <- readLines(raw_file)
  x[length(x)] <- sub(",[0-9]+$", ",99", x[length(x)])
  writeLines(x, f)
  expect_warning(read_rawargos(f), "do not match")
})

test_that("classify_wc_file and parse_deployment_dir handle RawArgos", {
  f <- c("x/264702-RawArgos.csv", "x/264702-Corrupt.csv", "x/264702-Argos.csv")
  out <- classify_wc_file(f)
  expect_equal(out$rawargos, f[1])
  expect_equal(out$corrupt, f[2])
  expect_false("messages" %in% names(out))

  d <- withr::local_tempdir()
  file.copy(raw_file, file.path(d, "264702-RawArgos.csv"))
  file.copy(corrupt_file, file.path(d, "264702-Corrupt.csv"))
  res <- parse_deployment_dir(d, tidy = FALSE)
  expect_named(res, "rawargos")
  expect_equal(sum(res$rawargos$corrupt), 3)
})
