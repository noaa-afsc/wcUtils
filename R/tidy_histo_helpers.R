#' Tidy a binned histogram type (shared by tidy_dive_depths/durations/TAD)
#'
#' @param histos list from [read_histos()]
#' @param types HistType values to keep (aliases allowed)
#' @param limit_types matching `*LIMITS` HistType values
#' @param label human-readable name used in messages
#' @param time_col,value_col output column names
#' @noRd
tidy_binned_histo <- function(histos, types, limit_types, label,
                              time_col, value_col) {
  histos_tbl <- dplyr::filter(histos$histos, .data$hist_type %in% types)
  if (nrow(histos_tbl) == 0) {
    cli::cli_warn(c("x" = "No {label} histogram types found.", "i" = "Returning NULL."))
    return(NULL)
  }
  limits <- dplyr::filter(histos$limits, .data$hist_type %in% limit_types)
  if (nrow(limits) == 0) {
    cli::cli_warn(c(
      "x" = "{label} limits not correctly specified.",
      "i" = "Will use generic bin labels."
    ))
  }

  out <- histos_tbl |>
    dplyr::select("deployid", "date", dplyr::starts_with("bin")) |>
    tidyr::pivot_longer(dplyr::starts_with("bin"), names_to = "bin",
                        values_to = value_col)
  if (nrow(limits) > 0) {
    limits <- limits |>
      dplyr::select("deployid", dplyr::starts_with("bin")) |>
      tidyr::pivot_longer(dplyr::starts_with("bin"), names_to = "bin",
                          values_to = "bin_upper_limit")
    out <- dplyr::inner_join(out, limits, by = c("deployid", "bin")) |>
      dplyr::relocate("bin_upper_limit", .before = dplyr::all_of(value_col))
  }
  out |>
    dplyr::rename(!!time_col := "date") |>
    dplyr::mutate(bin = factor(.data$bin, levels = paste0("bin", 1:72), ordered = TRUE)) |>
    dplyr::arrange(.data$deployid, .data[[time_col]], .data$bin)
}
