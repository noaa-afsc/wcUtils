#' Parse a *-Histos.csv files into a proper data.frame
#'
#' @param histo_file file path or file connection to a *-Histos.csv file
#' @param to_lower `r lifecycle::badge("deprecated")` column names are always snake_case.
#' @param dt_fmt format for the Date column
#' @param fix_csv `r lifecycle::badge("deprecated")` no longer supported; ignored with a warning.
#'
#' @return a list with `histos` (tibble) and `limits` (the *LIMITS rows)
#' @export
read_histos <- function(
  histo_file,
  to_lower = lifecycle::deprecated(),
  dt_fmt = wc_dt_fmt,
  fix_csv = FALSE
) {
  check_fix_csv(fix_csv)
  if (lifecycle::is_present(to_lower)) {
    lifecycle::deprecate_warn("0.3.0", "read_histos(to_lower)",
                              details = "Column names are always snake_case.")
  }

  col_types <- do.call(readr::cols, c(
    list(
      DeployID = readr::col_character(),
      Ptt = readr::col_character(),
      DepthSensor = readr::col_character(),
      Source = readr::col_character(),
      Instr = readr::col_character(),
      HistType = readr::col_character(),
      Date = readr::col_datetime(dt_fmt),
      `Time Offset` = readr::col_double(),
      Count = readr::col_integer(),
      BadTherm = readr::col_integer(),
      LocationQuality = readr::col_character(),
      Latitude = readr::col_double(),
      Longitude = readr::col_double(),
      NumBins = readr::col_integer(),
      Sum = readr::col_double()
    ),
    rep_col_spec("Bin%d", 1:72, readr::col_character())
  ))

  histos_df <- readr::read_csv(histo_file, col_types = col_types, progress = FALSE) |>
    janitor::clean_names() |>
    dplyr::rename(deployid = deploy_id)

  #find the rows with the histo limit values and populate the histo_limits df
  histo_limits <- histos_df |>
    dplyr::filter(grepl("LIMITS", hist_type))

  if (nrow(histo_limits) > 0) {
    histo_limits <- histo_limits[,
      colSums(is.na(histo_limits)) < nrow(histo_limits)
    ]
  }

  histos_df <- histos_df |>
    dplyr::filter(!grepl("LIMITS", hist_type)) |>
    dplyr::mutate(dplyr::across(dplyr::starts_with("bin"), as.numeric)) |>
    finalize_reader("date")

  return(list(histos = histos_df, limits = histo_limits))
}
