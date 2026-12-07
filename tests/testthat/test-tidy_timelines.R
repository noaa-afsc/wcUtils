test_that("Test tidy_timelines: return tibble of expected dimensions", {
  histos_file <- test_path('fixtures', '39489-Histos.csv')
  histos <- read_histos(histos_file)
  expect_equal(dim(tidy_timelines(histos)), c(6864,4))
})

test_that("Test tidy_timelines: check names", {
  histos_file <- test_path('fixtures', '39489-Histos.csv')
  histos <- read_histos(histos_file)
  expect_equal(names(tidy_timelines(histos)), c("deployid", "hist_type", 
                                               "timeline_start_dt", "percent_dry"))
})

test_that("Test tidy_timelines: check for hourly data", {
  histos_file <- test_path('fixtures', '39489-Histos.csv')
  histos <- read_histos(histos_file)
  t <- tidy_timelines(histos)
  expected_hours <- seq.int(0,23)
  t_hours <- unique(lubridate::hour(t$timeline_start_dt))
  expect_equal(expected_hours, t_hours)
  expected_minutes <- 0
  t_minutes <- unique(lubridate::minute(t$timeline_start_dt))
  expect_equal(expected_minutes, t_minutes)
})

test_that("Test tidy_timelines: percent_dry values from 0-100", {
  histos_file <- test_path('fixtures', '39489-Histos.csv')
  histos <- read_histos(histos_file)
  t <- tidy_timelines(histos)
  expect_equal(range(t$percent_dry), c(0,100))
})

test_that("Test tidy_timelines: return tibble of expected dimensions for 20min", {
  histos_file <- test_path('fixtures', '41823-Histos.csv')
  histos <- read_histos(histos_file)
  expect_equal(dim(tidy_timelines(histos)), c(7560,4))
})

test_that("Test tidy_timelines: check for 20min data", {
  histos_file <- test_path('fixtures', '41823-Histos.csv')
  histos <- read_histos(histos_file)
  t <- tidy_timelines(histos)
  expected_hours <- seq.int(0,23)
  t_hours <- unique(lubridate::hour(t$timeline_start_dt))
  expect_equal(expected_hours, t_hours)
  expected_minutes <- c(0,20,40)
  t_minutes <- unique(lubridate::minute(t$timeline_start_dt))
  expect_equal(expected_minutes, t_minutes)
})
test_that("TwentyMinTimeline: bin 0 (dry > 50% of period) maps to percent_dry 100", {
  histos <- read_histos(test_path("fixtures", "41823-Histos.csv"))
  raw <- histos$histos |>
    dplyr::filter(hist_type == "TwentyMinTimeline") |>
    dplyr::slice(1)
  t <- tidy_timelines(histos)
  first_day <- t[t$timeline_start_dt >= raw$date &
                   t$timeline_start_dt < raw$date + 86400, ]
  first_day <- first_day[order(first_day$timeline_start_dt), ]
  bins <- unlist(raw[paste0("bin", 1:72)])
  expect_equal(first_day$percent_dry, ifelse(bins == 0, 100, 0), ignore_attr = TRUE)
  expect_equal(attr(t$timeline_start_dt, "tzone"), "UTC")
})
