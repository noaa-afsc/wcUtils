#' Combine Shallow and Deep `wcECDF` Objects Into a Single ECDF
#'
#' The shallow (\eqn{F_s}) and deep (\eqn{F_d}) ECDFs are weighted by the
#' proportion of wet time spent in each region,
#' \eqn{w_1 = p_s / (p_s + p_d)} and \eqn{w_2 = p_d / (p_s + p_d)}, giving
#' \deqn{F(d) = w_1 F_s(d)} over shallow depths and
#' \deqn{F(d) = w_1 + w_2 F_d(d)} over deep depths.
#'
#' Edge cases:
#' * both regions absent (`NULL`): returns `NULL` (no data).
#' * only one region present, or the other has zero time: that region's ECDF
#'   is returned unweighted.
#' * both present with zero time (e.g. hauled out for the whole period): the
#'   weights are undefined (0/0) and an empty (0-row) ECDF is returned.
#'
#' @param ecdf1 object of class `wcECDF`; the *shallow* region, or `NULL`
#' @param ecdf2 object of class `wcECDF`; the *deep* region, or `NULL`
#' @param return either `"pdf"` (default; adds `pdf` and `propTAD` columns via
#'   [to_pdf()]) or `"ecdf"`
#'
#' @return a data.frame with `ecd_prop` and `depth_break` (plus `pdf` and
#'   `propTAD` when `return = "pdf"`), or `NULL`
#' @export
combine_ecdf <- function(ecdf1, ecdf2, return = c("pdf", "ecdf")) {
  return <- match.arg(return)
  if (is.null(ecdf1) && is.null(ecdf2)) {
    return(NULL)
  }
  for (x in list(ecdf1, ecdf2)) {
    if (!is.null(x) && !inherits(x, "wcECDF")) {
      cli::cli_abort(
        "{.arg ecdf1} and {.arg ecdf2} must be of class {.cls wcECDF} or NULL."
      )
    }
  }

  has_time <- function(x) !is.null(x) && isTRUE(x$percent_time > 0)
  finish <- function(dat) if (return == "pdf") to_pdf(dat) else dat

  if (!has_time(ecdf1) && !has_time(ecdf2)) {
    empty <- tibble::tibble(ecd_prop = numeric(), depth_break = numeric())
    return(finish(empty))
  }
  if (!has_time(ecdf2)) {
    return(finish(drop_ecd_duplicates(ecdf1$ecdf)))
  }
  if (!has_time(ecdf1)) {
    return(finish(drop_ecd_duplicates(ecdf2$ecdf)))
  }

  total <- ecdf1$percent_time + ecdf2$percent_time
  w1 <- ecdf1$percent_time / total
  w2 <- ecdf2$percent_time / total

  dat1 <- ecdf1$ecdf
  dat1$ecd_prop <- dat1$ecd_prop * w1
  dat2 <- ecdf2$ecdf
  # Deep MinDepth is often blank, so as_ecdf() anchors deep at (0 m, 0).
  # The formula applies w1 + w2*F_d on deep depths only; drop deep points
  # shallower than the last shallow break (they would step the ECDF backward).
  if (nrow(dat1) > 0) {
    dat2 <- dat2[dat2$depth_break >= max(dat1$depth_break), , drop = FALSE]
  }
  dat2$ecd_prop <- w1 + dat2$ecd_prop * w2

  finish(rbind(dat1, dat2))
}
