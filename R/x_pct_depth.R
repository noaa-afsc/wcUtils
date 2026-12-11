#' Depth above which a given proportion of time was spent
#'
#' Interpolates the ECDF onto a 1 m grid with [spline_ecdf()] and returns the
#' depth whose cumulative proportion is closest to `pct_tad` (e.g. `0.5` for
#' the median depth of time-at-depth).
#'
#' @param ecdf data.frame with `depth_break` and `ecd_prop`, or `NULL`
#' @param pct_tad target cumulative proportion of time, in `[0, 1]`
#'
#' @return a single depth (m), or `NA` if `ecdf` is `NULL` or empty
#' @export
x_pct_depth <- function(ecdf, pct_tad) {
  if (is.null(ecdf) || nrow(ecdf) == 0) {
    return(NA_real_)
  }
  t <- spline_ecdf(ecdf = ecdf, bin.width = 1)
  t$depth_break[which.min(abs(pct_tad - t$ecd_prop))]
}
