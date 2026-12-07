doc <- function() xml2::read_xml(test_path("fixtures", "deployments.xml"))

test_that("wcGetIDs returns all ids", {
  expect_equal(
    wcGetIDs(doc()),
    c(
      "5329f0c7a86a2318a060f1a6",
      "5329f0c7a86a2318a060f1a8",
      "5329f0c7a86a2318a060f1b0"
    )
  )
})

test_that("wcGetDeployID works on xml_document (multi-class) input", {
  expect_warning(res <- wcGetDeployID(doc(), "PV2020_0001"), "More than one")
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

test_that("wcGetDeployID returns empty df on no match", {
  expect_warning(res <- wcGetDeployID(doc(), "nope"), "No deployment")
  expect_length(res$ids, 0)
  expect_equal(nrow(res$df), 0)
})

test_that("lookup values are safely quoted", {
  expect_warning(res <- wcGetDeployID(doc(), "x' or '1'='1"), "No deployment")
  expect_length(res$ids, 0)
})

test_that("wcGetPttID matches ptt and handles missing deploy_id", {
  expect_warning(res <- wcGetPttID(doc(), 5603), NA)
  expect_equal(res$ids, "5329f0c7a86a2318a060f1a8")
  expect_true(is.na(res$df$deployid))
})

test_that("wcGetProjectIDs filters by Project label", {
  expect_equal(wcGetProjectIDs(doc(), "Bering"), "5329f0c7a86a2318a060f1a6")
  expect_length(wcGetProjectIDs(doc(), "Nope"), 0)
})

test_that("wcGetRecentIDs uses last uplink window", {
  now <- as.POSIXct(1500100000 + 86400, origin = "1970-01-01", tz = "UTC")
  expect_equal(
    wcGetRecentIDs(doc(), days = 14, now = now),
    "5329f0c7a86a2318a060f1b0"
  )
})

test_that("invalid input errors informatively", {
  expect_error(wcGetIDs(list()), "must be")
})
