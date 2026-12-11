#' Warn that `fix_csv` is deprecated (fixCSV was removed for licensing reasons)
#' @noRd
check_fix_csv <- function(fix_csv, env = rlang::caller_env()) {
  if (isTRUE(fix_csv)) {
    fn <- rlang::call_name(rlang::frame_call(env)) %||% "read_*"
    lifecycle::deprecate_warn(
      "0.2.0",
      paste0(fn, "(fix_csv)"),
      details = "CSV repair is no longer performed; the argument is ignored.",
      env = env
    )
  }
  invisible()
}
