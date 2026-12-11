#' Apply 'tidy' data principles to the timeline histogram data stream
#'
#' \code{tidy_timelines} returns a 'tidy'd' data frame of timeline data
#'
#' The histogram data stream is provided in a 'wide' format (each row represents
#' a time period and the observed values are provided in 1 to 72 'bin' columns).
#' This format can be difficult to work with in R and other data analysis
#' platforms (e.g. database tables), so we use the \code{tidyr} and \code{dplyr}
#' packages to manipulate the data into a more flexible, 'narrow' format. This
#' results in a data structure where every row represents a single observation.
#'
#' This is implemented, here, with the timeline data. For timeline data, tag
#' 'dryness' is provided as either a percentage of each hour the tag was dry
#' (`Percent`/`1Percent`) or as a binary value per 20-minute period
#' (`TwentyMinTimeline`). In the binary form, **0 indicates the tag was dry for
#' more than 50% of the 20-minute period** and 1 indicates it was wet for the
#' majority; these are converted to `percent_dry` values of 100 and 0
#' respectively. Binary-derived `percent_dry` is therefore a majority
#' classification, not a measured percentage. Timestamps are UTC. For both of these situations, the values for the
#' 'bin' columns are predictable and we can, in addition to tidying the data
#' structure, also turn the bin values into actual time periods.
#'
#' @param histos a list returned from \code{read_histos}
#' @param row_min user defined minimum timeline records required; \code{row_min
#'   = 2} will return NULL unless at least 1 records are found.
#'
#' @return a data frame with tidy, narrow data structure and actual time periods
#'   in place of bins
#' @export

tidy_timelines <- function(histos, row_min = 1) {
  histos <- dplyr::filter(
    histos$histos,
    .data$hist_type %in% c("Percent", "1Percent", "TwentyMinTimeline")
  )
  if (nrow(histos) == 0) {
    cli::cli_warn(c("x" = "No timeline histogram types found.", "i" = "Returning NULL."))
    return(NULL)
  }
  if (nrow(histos) < row_min) {
    cli::cli_warn(c(
      "x" = "Fewer timeline rows than {.arg row_min}.",
      "i" = "{nrow(histos)} row{?s} found; returning NULL."
    ))
    return(NULL)
  }
  types <- unique(histos$hist_type)
  if (length(types) > 1) {
    cli::cli_inform(c("i" = "Multiple timeline types found: {.val {types}}."))
  }

  # Only rows starting at 00:00 UTC are full-day timelines
  histos <- histos |>
    dplyr::filter(lubridate::hour(.data$date) == 0) |>
    dplyr::select("deployid", "hist_type", "date", dplyr::starts_with("bin"))

  long <- histos |>
    tidyr::pivot_longer(
      dplyr::starts_with("bin"),
      names_to = "bin",
      names_prefix = "bin",
      names_transform = list(bin = as.integer),
      values_to = "value"
    )
  twenty <- long$hist_type == "TwentyMinTimeline"
  # Percent/1Percent: 24 hourly bins; TwentyMinTimeline: 72 bins of 1200 s
  keep <- ifelse(twenty, long$bin <= 72, long$bin <= 24)
  long <- long[keep, ]
  twenty <- twenty[keep]
  step <- ifelse(twenty, 1200, 3600)
  long$timeline_start_dt <- long$date + (long$bin - 1L) * step
  # TwentyMinTimeline: 0 = dry for >50% of the period
  long$percent_dry <- ifelse(twenty, ifelse(long$value == 0, 100, 0), long$value)

  long |>
    dplyr::select("deployid", "hist_type", "timeline_start_dt", "percent_dry") |>
    dplyr::arrange(.data$deployid, .data$timeline_start_dt) |>
    as.data.frame()
}
