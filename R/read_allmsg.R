#' Parse a *-All.csv file into a proper data.frame
#'
#' @param allmsg_file file path or file connection to a *-All.csv file
#' @param to_lower `r lifecycle::badge("deprecated")` column names are always snake_case.
#' @param fix_csv `r lifecycle::badge("deprecated")` no longer supported; ignored with a warning.
#'
#' @return a tibble sorted by `deployid` and `msg_date` (UTC). `satellite_system` is "Argos" or "Kineis" (from `Loc. type`; the Portal mixes both after Kineis import).
#' @export
read_allmsg <- function(allmsg_file,to_lower = lifecycle::deprecated(), fix_csv = FALSE) {
  check_fix_csv(fix_csv)
  if (lifecycle::is_present(to_lower)) {
    lifecycle::deprecate_warn("0.3.0", "read_allmsg(to_lower)",
                              details = "Column names are always snake_case.")
  }
  
  col_types <- readr::cols(
    DeployID = readr::col_character(),
    `Platform ID No.` = readr::col_character(),
    `Prg No.` = readr::col_integer(),
    Latitude = readr::col_double(),
    Longitude = readr::col_double(),
    `Loc. quality` = readr::col_character(),
    `Loc. date` = readr::col_datetime(format = argos_dt_fmt),
    `Loc. type` = readr::col_character(),
    Altitude = readr::col_integer(),
    Pass = readr::col_integer(),
    Sat. = readr::col_character(),
    `Mote Id` = readr::col_character(),
    Frequency = readr::col_double(),
    `Msg Date` = readr::col_datetime(format = argos_dt_fmt),
    Comp. = readr::col_integer(),
    Msg = readr::col_integer(),
    `> - 120 DB` = readr::col_integer(),
    `Best level` = readr::col_integer(),
    `Delta freq.` = readr::col_double(),
    `Long. 1` = readr::col_double(),
    `Lat. sol. 1` = readr::col_double(),
    `Long. 2` = readr::col_double(),
    `Lat. sol. 2` = readr::col_double(),
    `Loc. idx` = readr::col_integer(),
    Nopc = readr::col_integer(),
    `Error radius` = readr::col_integer(),
    `Semi-major axis` = readr::col_integer(),
    `Semi-minor axis` = readr::col_integer(),
    `Ellipse orientation` = readr::col_integer(),
    GDOP = readr::col_integer(),
    !!!rep_col_spec("SENSOR #%02d", 1:31, readr::col_integer()),
    `SENSOR #32` = readr::col_character()
  )
  
  allmsg_df <- readr::read_csv(allmsg_file, col_types = col_types, progress = FALSE) |>
    janitor::clean_names() |>
    dplyr::rename(deployid = deploy_id)
  
  allmsg_df <- allmsg_df |>
    dplyr::rename(ptt = platform_id_no) |>
    dplyr::mutate(satellite_system = satellite_system(.data$loc_type)) |>
    finalize_reader("msg_date")
  
  return(allmsg_df)
  
}