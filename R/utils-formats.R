# Datetime formats used across Wildlife Computers portal/DAP CSV outputs
# %OS keeps fractional seconds (e.g. FastGPS times in X-Locations)
wc_dt_fmt <- "%H:%M:%OS %d-%b-%Y"
argos_dt_fmt <- "%m/%d/%Y %H:%M:%S"

#' Generate a named list of identical readr column specs
#'
#' e.g. `rep_col_spec("Bin%d", 1:72, readr::col_character())` for Histos bins.
#' @noRd
rep_col_spec <- function(fmt, i, spec) {
  stats::setNames(rep(list(spec), length(i)), sprintf(fmt, i))
}

#' Finalize a reader's output: ungrouped tibble sorted by deployid and time
#' @noRd
finalize_reader <- function(df, time_col) {
  df <- dplyr::ungroup(tibble::as_tibble(df))
  if (!is.null(time_col) && time_col %in% names(df)) {
    df <- dplyr::arrange(df, .data$deployid, .data[[time_col]])
  }
  df
}

#' Satellite system of an Argos/Kineis location or message type
#'
#' After Kineis data are imported into the Portal, `-Locations.csv` `Type` and
#' `-All.csv` `Loc. type` contain "Argos" or "Kineis".
#' @noRd
satellite_system <- function(type) {
  factor(
    dplyr::case_when(
      type == "Kineis" ~ "Kineis",
      type == "Argos" ~ "Argos",
      .default = NA_character_
    ),
    levels = c("Argos", "Kineis")
  )
}

#' Normalize known capitalization variants of Wildlife Computers headers
#'
#' Some files use title case (e.g. "Error Semi-Major Axis"); the spreadsheet
#' description uses sentence case ("Error Semi-major axis").
#' @noRd
normalize_wc_names <- function(x) {
  canon <- c(
    "Error radius", "Error Semi-major axis", "Error Semi-minor axis",
    "Error Ellipse orientation", "Offset orientation"
  )
  i <- match(tolower(x), tolower(canon))
  x[!is.na(i)] <- canon[i[!is.na(i)]]
  x
}
