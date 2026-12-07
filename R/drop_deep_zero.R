#' Drop spurious zero-depth records from a deep-region ECDF
#'
#' Deep-region ECDFs can carry a `depth_break` of 0 with a positive
#' `ecd_prop`, which is not physically meaningful. Those rows are removed.
#' Rows at depth 0 with `ecd_prop == 0` (the ECDF origin) are retained.
#'
#' @param e data.frame with columns `depth_break` and `ecd_prop`
#'
#' @return `e` with offending rows removed
#' @export
drop_deep_zero <- function(e) {
  drop <- e$depth_break == 0 & e$ecd_prop > 0
  drop[is.na(drop)] <- FALSE
  if (!any(drop)) {
    return(e)
  }
  e[!drop, , drop = FALSE]
}
