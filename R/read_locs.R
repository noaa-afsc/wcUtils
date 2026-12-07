#' Parse a *-Locations.csv file
#'
#' Reads `*-Locations.csv` and `*-X-Locations.csv` (consolidated Argos and
#' Fastloc GPS locations from GPS Solver run X).
#'
#' Columns follow the Wildlife Computers spreadsheet description. `offset`
#' (m) and `offset_orientation` (degrees) are numeric. Dates keep fractional
#' seconds and are UTC. `satellite_system` is `"Argos"` or `"Kineis"` for
#' satellite locations (the Portal labels Kineis-derived locations with
#' `Type = "Kineis"`), otherwise `NA`.
#'
#' @param loc_file file path to a *-Locations.csv file
#' @param fix_csv `r lifecycle::badge("deprecated")` no longer supported; ignored with a warning.
#'
#' @return a tibble sorted by `deployid` and `date_time`
#' @export
read_locs <- function(loc_file, fix_csv = FALSE) {
  check_fix_csv(fix_csv)

  col_types <- readr::cols(
    .default = readr::col_character(),
    Date = readr::col_datetime(wc_dt_fmt),
    Latitude = readr::col_double(),
    Longitude = readr::col_double(),
    `Error radius` = readr::col_integer(),
    `Error Semi-major axis` = readr::col_integer(),
    `Error Semi-minor axis` = readr::col_integer(),
    `Error Ellipse orientation` = readr::col_integer(),
    Offset = readr::col_double(),
    `Offset orientation` = readr::col_double(),
    `GPE MSD` = readr::col_double(),
    `GPE U` = readr::col_double(),
    Count = readr::col_integer()
  )

  readr::read_csv(
    loc_file,
    col_types = col_types,
    name_repair = normalize_wc_names,
    progress = FALSE
  ) |>
    janitor::clean_names() |>
    dplyr::rename(deployid = "deploy_id", date_time = "date") |>
    dplyr::mutate(satellite_system = satellite_system(.data$type)) |>
    finalize_reader("date_time")
}
