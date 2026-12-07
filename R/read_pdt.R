#' Read and Tidy PDT Data File
#'
#' All PDT data are stored within a `*-PDTs.csv` file that is output from
#' either the Wildlife Computers Data Portal or DAP processing software. The
#' function presumes the file is provided as-is from these sources and has not
#' been edited. The result is a long `tibble` with five columns (`deploy_id`,
#' `date`, `depth`, `min_te`, `max_te`), one row per depth record. Rows where a
#' depth slot is empty are dropped (`values_drop_na`); dates are parsed as UTC.
#'
#' @param pdt_csv file path for the `*-PDTs.csv`
#'
#' @return A tibble
#' @export
read_pdt <- function(pdt_csv) {
  readr::read_csv(pdt_csv,
                  col_types = readr::cols(.default = readr::col_character()),
                  progress = FALSE,
                  show_col_types = FALSE) %>%
    dplyr::select("DeployID", "Date",
                  dplyr::starts_with(c("Depth", "MinTemp", "MaxTemp"))) %>%
    dplyr::select(-dplyr::ends_with("Error"), -dplyr::any_of("DepthSensor")) %>%
    tidyr::pivot_longer(dplyr::starts_with(c("Depth", "MinTemp", "MaxTemp")),
                        names_to = ".value",
                        names_pattern = "(^.{0,5})",
                        values_drop_na = TRUE) %>%
    dplyr::mutate(
      Date = lubridate::parse_date_time(.data$Date, .orders, tz = "UTC"),
      dplyr::across(c("Depth", "MinTe", "MaxTe"), as.numeric)
    ) %>%
    dplyr::arrange(.data$DeployID, .data$Date, .data$Depth) %>%
    janitor::clean_names()
}
