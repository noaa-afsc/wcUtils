#' Parse a *-FastGPS.csv files into a proper data.frame
#'
#' @param gps_file file path or file connection to a *-FastGPS.csv file
#' @param to_lower `r lifecycle::badge("deprecated")` column names are always snake_case.
#' @param fix_csv `r lifecycle::badge("deprecated")` no longer supported; ignored with a warning.
#'
#' @return a tibble sorted by `deployid` and time (UTC)
#' @export
read_fastgps <- function(
  gps_file,
  to_lower = lifecycle::deprecated(),
  fix_csv = FALSE
) {
  check_fix_csv(fix_csv)
  if (lifecycle::is_present(to_lower)) {
    lifecycle::deprecate_warn(
      "0.3.0",
      "read_fastgps(to_lower)",
      details = "Column names are always snake_case."
    )
  }

  # Older Portal exports have blank lines before the header; newer do not
  first <- readLines(gps_file, n = 10, warn = FALSE)
  skip <- max(0L, which(grepl("^Name,Day,Time", first))[1] - 1L, na.rm = TRUE)

  keep <- c(
    Name = "c",
    Day = "c",
    Time = "c",
    Count = "i",
    `Time Offset` = "d",
    LocNumber = "i",
    Failures = "i",
    `Hauled Out` = "i",
    Satellites = "i",
    InitLat = "d",
    InitLon = "d",
    InitTime = "c",
    InitType = "c",
    Latitude = "d",
    Longitude = "d",
    Height = "d",
    `Bad Sats` = "i",
    `50CI` = "d",
    `95CI` = "d",
    R95 = "d",
    Residual = "d",
    `Time Error` = "d",
    `TWIC Power` = "d",
    `Fastloc Power` = "d",
    Noise = "d",
    `Range Bits` = "i"
  )
  # Per-satellite Id/Range/Signal/Doppler/CNR columns repeat and are dropped
  raw <- readr::read_csv(
    gps_file,
    col_types = readr::cols(.default = readr::col_character()),
    skip = skip,
    name_repair = "minimal",
    progress = FALSE,
    show_col_types = FALSE
  )
  raw <- raw[,
    !duplicated(names(raw)) & names(raw) %in% names(keep),
    drop = FALSE
  ]
  gps_df <- readr::type_convert(
    raw,
    col_types = do.call(readr::cols, as.list(keep[names(raw)])),
    na = c("", "NA")
  ) |>
    janitor::clean_names() |>
    dplyr::rename(deployid = name)

  gps_df <- gps_df |>
    dplyr::mutate(
      date_time = lubridate::parse_date_time(
        paste(day, time),
        "dbYHMS",
        tz = "UTC"
      )
    ) |>
    dplyr::select(-day, -time) |>
    finalize_reader("date_time")

  return(gps_df)
}
