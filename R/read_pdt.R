#' Read and Tidy PDT Data File
#'
#' Reads a `*-PDTs.csv` (Profile of Depth and Temperature) file from the
#' Wildlife Computers Data Portal or DAP and returns one row per profile
#' point.
#'
#' Per-profile columns kept: `deployid`, `ptt`, `date` (start of the PDT
#' summary period, UTC), `duration` (minutes), `bad_therm`, and `partial`
#' (`NA` = complete profile, `1` = only the shallow part was received, `2` =
#' only the deep part). Per-point columns: `bin` (profile point index),
#' `depth`, `depth_error` (+/- m), `min_temp`, `max_temp`, `pct_ox` and
#' `discont` (1 = discontinuity at this depth) when present in the file. Empty
#' profile slots are dropped. The meaning of `min_temp`/`max_temp` depends on
#' tag type; see the Wildlife Computers spreadsheet descriptions.
#'
#' @param pdt_csv file path for the `*-PDTs.csv`
#'
#' @return A tibble sorted by `deployid`, `date`, `depth`
#' @export
read_pdt <- function(pdt_csv) {
  raw <- readr::read_csv(
    pdt_csv,
    col_types = readr::cols(.default = readr::col_character()),
    progress = FALSE
  )
  per_profile <- intersect(
    c("DeployID", "Ptt", "PTT", "Date", "Duration", "BadTherm", "Partial"),
    names(raw)
  )
  point_pattern <- "^(Depth|MinTemp|MaxTemp|%Ox|Discont)(\\d+)(Error)?$"
  point_cols <- grep(point_pattern, names(raw), value = TRUE)
  stems <- c(Depth = "depth", DepthError = "depth_error", MinTemp = "min_temp",
             MaxTemp = "max_temp", `%Ox` = "pct_ox", Discont = "discont")

  long <- raw |>
    dplyr::select(dplyr::all_of(c(per_profile, point_cols))) |>
    tidyr::pivot_longer(
      dplyr::all_of(point_cols),
      names_to = c(".value", "bin"),
      names_pattern = "^(Depth|MinTemp|MaxTemp|%Ox|Discont)(\\d+(?:Error)?)$",
      values_drop_na = FALSE
    )
  # Move "Error" suffix from the bin index to the variable name
  err <- grepl("Error$", long$bin)
  if (any(err)) {
    errs <- long[err, c(per_profile, "bin", "Depth")]
    errs$bin <- sub("Error$", "", errs$bin)
    names(errs)[names(errs) == "Depth"] <- "DepthError"
    long <- dplyr::left_join(long[!err, ], errs, by = c(per_profile, "bin"))
  }
  names(long) <- ifelse(names(long) %in% names(stems), stems[names(long)], names(long))

  long |>
    dplyr::filter(!is.na(.data$depth)) |>
    dplyr::rename_with(~"ptt", dplyr::any_of(c("Ptt", "PTT"))) |>
    dplyr::rename(deployid = "DeployID", date = "Date") |>
    janitor::clean_names() |>
    dplyr::mutate(
      date = lubridate::parse_date_time(.data$date, .orders, tz = "UTC"),
      bin = as.integer(.data$bin),
      dplyr::across(
        dplyr::any_of(c("depth", "depth_error", "min_temp", "max_temp",
                        "pct_ox", "duration")),
        as.numeric
      ),
      dplyr::across(dplyr::any_of(c("partial", "discont", "bad_therm")), as.integer)
    ) |>
    dplyr::arrange(.data$deployid, .data$date, .data$depth)
}
