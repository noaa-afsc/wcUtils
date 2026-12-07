#' Parse a *-HaulOut.csv file into a tidy data frame
#'
#' Each row of a `*-HaulOut.csv` (Wildlife Computers Data Portal or DAP)
#' describes one haulout. Per the Wildlife Computers spreadsheet file
#' descriptions, `Start` is the tag clock after the first dry minute and `End`
#' after the first wet minute; the true duration lies between
#' `duration_min_minutes` and `duration_max_minutes` (capped at ~2 d 18 h).
#' The historical columns `Duration`, `LocationQuality`, `Latitude`, and
#' `Longitude` are dropped. Datetimes are parsed as UTC.
#'
#' @param haulout_file file path to a `*-HaulOut.csv` file
#'
#' @return a data frame with columns `deployid`, `ptt`, `instr`, `id`,
#'   `start`, `end`, `duration_min_minutes`, `duration_max_minutes`, sorted by
#'   `deployid` and `start`
#' @export
read_haulout <- function(haulout_file) {
  ho <- readr::read_csv(
    haulout_file,
    col_types = readr::cols(.default = readr::col_character()),
    progress = FALSE,
    show_col_types = FALSE
  ) |>
    janitor::clean_names()

  required <- c("deploy_id", "ptt", "start", "end")
  missing <- setdiff(required, names(ho))
  if (length(missing) > 0) {
    cli::cli_abort("{.file {haulout_file}} is missing column{?s} {.val {missing}}.")
  }

  historical <- c("duration", "location_quality", "latitude", "longitude")
  ho |>
    dplyr::select(-dplyr::any_of(historical)) |>
    dplyr::rename(deployid = "deploy_id") |>
    dplyr::mutate(
      start = lubridate::parse_date_time(.data$start, .orders, tz = "UTC"),
      end = lubridate::parse_date_time(.data$end, .orders, tz = "UTC"),
      dplyr::across(dplyr::any_of("id"), as.integer),
      dplyr::across(dplyr::any_of(c("duration_min_minutes",
                                    "duration_max_minutes")), as.numeric)
    ) |>
    dplyr::arrange(.data$deployid, .data$start) |>
    as.data.frame()
}
