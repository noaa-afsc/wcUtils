#' Parse a *-FastGPS.csv files into a proper data.frame
#'
#' @param gps_file file path or file connection to a *-FastGPS.csv file
#' @param to_lower `r lifecycle::badge("deprecated")` column names are always snake_case.
#' @param fix_csv `r lifecycle::badge("deprecated")` no longer supported; ignored with a warning.
#'
#' @return a tibble sorted by `deployid` and time (UTC)
#' @export
read_fastgps <- function(gps_file,to_lower = lifecycle::deprecated(), fix_csv = FALSE) {
  check_fix_csv(fix_csv)
  if (lifecycle::is_present(to_lower)) {
    lifecycle::deprecate_warn("0.3.0", "read_fastgps(to_lower)",
                              details = "Column names are always snake_case.")
  }
  
  col_types <- readr::cols_only(
    Name = readr::col_character(),
    Day = readr::col_character(),
    Time = readr::col_character(),
    Count = readr::col_integer(),
    `Time Offset` = readr::col_double(),
    LocNumber = readr::col_integer(),
    Failures = readr::col_integer(),
    `Hauled Out` = readr::col_integer(),
    Satellites = readr::col_integer(),
    InitLat = readr::col_double(),
    InitLon = readr::col_double(),
    InitTime = readr::col_character(),
    InitType = readr::col_character(),
    Latitude = readr::col_double(),
    Longitude = readr::col_double(),
    Height = readr::col_character(),
    `Bad Sats` = readr::col_character(),
    Residual = readr::col_character(),
    `Time Error` = readr::col_character(),
    `TWIC Power` = readr::col_character(),
    `Fastloc Power` = readr::col_character(),
    Noise = readr::col_character(),
    `Range Bits` = readr::col_integer()
    # per-satellite Id/Range/Signal/Doppler/CNR columns repeat and are dropped
)
  
  gps_df <- readr::read_csv(gps_file, col_types = col_types,
                            skip = 3, name_repair = "minimal",
                            progress = FALSE, show_col_types = FALSE) |>
    janitor::clean_names() |>
    dplyr::rename(deployid = name)
  
  gps_df <- gps_df |>
    dplyr::mutate(date_time = lubridate::parse_date_time(paste(day,time),"dbYHMS",tz = "UTC")) |>
    dplyr::select(-day,-time) |>
    finalize_reader("date_time")
  
  return(gps_df)
}