#' Drop duplicated depth breaks within an ECDF
#'
#' When multiple ECDF percentiles share the same `depth_break`, only the row
#' with the largest `ecd_prop` is kept for that depth. This preserves the ECDF
#' as a right-continuous, non-decreasing step function. Original row order is
#' otherwise maintained.
#'
#' @param e data.frame with columns `depth_break` and `ecd_prop`
#'
#' @return `e` with one row per unique `depth_break`
#' @export
drop_ecd_duplicates <- function(e) {
  d <- e$depth_break
  if (!anyDuplicated(d)) {
    return(e)
  }
  grp_max <- stats::ave(e$ecd_prop, d, FUN = function(x) max(x, na.rm = TRUE))
  keep <- e$ecd_prop == grp_max
  keep[is.na(keep)] <- FALSE
  # ties at the group max: keep the last occurrence
  keep <- keep & !duplicated(data.frame(d, keep), fromLast = TRUE)
  e[keep, , drop = FALSE]
}
