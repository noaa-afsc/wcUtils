#' Parse a *-Behavior.csv file into a proper data.frame
#'
#' @param behav_file file path or file connection to a *-Behavior.csv file
#' @param to_lower `r lifecycle::badge("deprecated")` column names are always snake_case.
#' @param fix_csv `r lifecycle::badge("deprecated")` no longer supported; ignored with a warning.
#'
#' @return a tibble sorted by `deployid` and time (UTC)
#' @export
read_behav <- function(behav_file,to_lower = lifecycle::deprecated(), fix_csv = FALSE) {
  check_fix_csv(fix_csv)
  if (lifecycle::is_present(to_lower)) {
    lifecycle::deprecate_warn("0.3.0", "read_behav(to_lower)",
                              details = "Column names are always snake_case.")
  }

  col_types <- readr::cols_only(
    DeployID = readr::col_character(),
    Ptt = readr::col_character(),
    DepthSensor = readr::col_character(),
    Source = readr::col_character(),
    Instr = readr::col_character(),
    Count = readr::col_integer(),
    Start = readr::col_datetime(wc_dt_fmt),
    End = readr::col_datetime(wc_dt_fmt),
    What = readr::col_character(),
    Number = readr::col_integer(),
    Shape = readr::col_character(),
    DepthMin = readr::col_double(),
    DepthMax = readr::col_double(),
    DurationMin = readr::col_double(),
    DurationMax = readr::col_double(),
    Shallow = readr::col_integer(),
    Deep = readr::col_integer()
  )
  
  behav_df <- readr::read_csv(behav_file, col_types = col_types, progress = FALSE) |>
    janitor::clean_names() |>
    dplyr::rename(deployid = deploy_id)
  
  behav_df <- finalize_reader(behav_df, "start")
  
  return(behav_df)
  
}