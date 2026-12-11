doc <- function() xml2::read_xml(test_path("fixtures", "deployments.xml"))

test_that("wc_get_ids returns all ids", {
  expect_equal(
    wc_get_ids(doc()),
    c(
      "5329f0c7a86a2318a060f1a6",
      "5329f0c7a86a2318a060f1a8",
      "5329f0c7a86a2318a060f1b0"
    )
  )
})

test_that("wc_get_deploy_id works on xml_document (multi-class) input", {
  expect_warning(res <- wc_get_deploy_id(doc(), "PV2020_0001"), "More than one")
  expect_equal(
    res$ids,
    c("5329f0c7a86a2318a060f1a6", "5329f0c7a86a2318a060f1b0")
  )
  expect_equal(attr(res$df$argos_first, "tzone"), "UTC")
  expect_equal(
    res$df$argos_first[1],
    as.POSIXct("2014-03-17 20:08:36", tz = "UTC")
  )
})

test_that("wc_get_deploy_id returns empty df on no match", {
  expect_warning(res <- wc_get_deploy_id(doc(), "nope"), "No deployment")
  expect_length(res$ids, 0)
  expect_equal(nrow(res$df), 0)
})

test_that("lookup values are safely quoted", {
  expect_warning(res <- wc_get_deploy_id(doc(), "x' or '1'='1"), "No deployment")
  expect_length(res$ids, 0)
})

test_that("wc_get_ptt_id matches ptt and handles missing deploy_id", {
  expect_warning(res <- wc_get_ptt_id(doc(), 5603), NA)
  expect_equal(res$ids, "5329f0c7a86a2318a060f1a8")
  expect_true(is.na(res$df$deployid))
})

test_that("wc_get_project_ids filters by Project label", {
  expect_equal(wc_get_project_ids(doc(), "Bering"), "5329f0c7a86a2318a060f1a6")
  expect_length(wc_get_project_ids(doc(), "Nope"), 0)
})

test_that("wc_get_recent_ids uses last uplink window", {
  now <- as.POSIXct(1500100000 + 86400, origin = "1970-01-01", tz = "UTC")
  expect_equal(
    wc_get_recent_ids(doc(), days = 14, now = now),
    "5329f0c7a86a2318a060f1b0"
  )
})

test_that("invalid input errors informatively", {
  expect_error(wc_get_ids(list()), "must be")
})
