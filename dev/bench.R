# Benchmark core readers/tidiers on the largest local files in data-raw/.
# Run interactively with devtools::load_all(); results recorded in dev/bench-notes.md.
devtools::load_all(quiet = TRUE)
big <- function(pat) {
  f <- list.files("data-raw/deployments", pat, recursive = TRUE, full.names = TRUE)
  f[which.max(file.size(f))]
}
histos <- read_histos(big("-Histos\\.csv$"))
bench::mark(
  read_histos = read_histos(big("-Histos\\.csv$")),
  read_locs = read_locs(big("^[^-]+-Locations\\.csv$")),
  read_allmsg = read_allmsg(big("-All\\.csv$")),
  tidy_timelines = tidy_timelines(histos),
  tidy_dive_depths = suppressWarnings(tidy_dive_depths(histos)),
  tidy_time_at_depth = suppressWarnings(tidy_time_at_depth(histos)),
  check = FALSE, iterations = 5
)[, c("expression", "median", "mem_alloc")]
