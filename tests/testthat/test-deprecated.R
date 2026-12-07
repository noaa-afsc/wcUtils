test_that("camelCase aliases keep signatures and forward to snake_case", {
  expect_equal(formals(wcGetZip), formals(wc_get_zip))
  expect_equal(formals(tidyTimelines), formals(tidy_timelines))
  doc <- xml2::read_xml(test_path("fixtures", "deployments.xml"))
  lifecycle::expect_deprecated(ids <- wcGetIDs(doc))
  expect_equal(ids, wc_get_ids(doc))
})
