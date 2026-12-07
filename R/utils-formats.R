# Datetime formats used across Wildlife Computers portal/DAP CSV outputs
wc_dt_fmt <- "%H:%M:%S %d-%b-%Y"
argos_dt_fmt <- "%m/%d/%Y %H:%M:%S"

#' Generate a named list of identical readr column specs
#'
#' e.g. `rep_col_spec("Bin%d", 1:72, readr::col_character())` for Histos bins.
#' @noRd
rep_col_spec <- function(fmt, i, spec) {
  stats::setNames(rep(list(spec), length(i)), sprintf(fmt, i))
}
