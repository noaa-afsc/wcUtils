#' Classify the state of a shallow/deep ECDF pair
#'
#' @param shallow,deep `wcECDF` objects or `NULL`
#' @return one of `"no_data"`, `"no_wet_time"`, `"invalid_breaks"`, `"ok"`
#' @noRd
ecdf_status <- function(shallow, deep) {
  present <- Filter(Negate(is.null), list(shallow, deep))
  if (length(present) == 0) {
    return("no_data")
  }
  pt <- vapply(present, function(x) as.numeric(x$percent_time), numeric(1))
  if (all(is.na(pt) | pt == 0)) {
    return("no_wet_time")
  }
  timed <- present[!is.na(pt) & pt > 0]
  if (any(vapply(timed, function(x) nrow(x$ecdf) == 0, logical(1)))) {
    return("invalid_breaks")
  }
  "ok"
}
