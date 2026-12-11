# Characterization tests: lock in current output of readers/tidiers so that
# refactors preserve behavior. Update snapshots only for intentional changes.

test_that("read_locs output is stable", {
  expect_snapshot_value(
    df_signature(read_locs(test_path("fixtures", "164834-Locations.csv"))),
    style = "json2"
  )
  expect_snapshot_value(
    df_signature(read_locs(test_path("fixtures", "39489-Locations.csv"))),
    style = "json2"
  )
})

test_that("read_behav output is stable", {
  expect_snapshot_value(
    df_signature(read_behav(test_path("fixtures", "66977-Behavior.csv"))),
    style = "json2"
  )
})

test_that("read_allmsg output is stable", {
  expect_snapshot_value(
    df_signature(read_allmsg(test_path("fixtures", "39489-All.csv"))),
    style = "json2"
  )
})

test_that("read_fastgps output is stable", {
  expect_snapshot_value(
    df_signature(read_fastgps(test_path("fixtures", "164834-FastGPS.csv"))),
    style = "json2"
  )
})

test_that("tidy histogram outputs are stable", {
  h <- read_histos(test_path("fixtures", "39489-Histos.csv"))
  expect_snapshot_value(df_signature(tidy_timelines(h)), style = "json2")
  expect_snapshot_value(df_signature(tidy_dive_depths(h)), style = "json2")
  expect_snapshot_value(df_signature(tidy_dive_durations(h)), style = "json2")
  expect_snapshot_value(df_signature(tidy_time_at_depth(h)), style = "json2")
})
