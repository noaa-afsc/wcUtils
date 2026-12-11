#' Transform an ECDF Into a Probability Density Function
#'
#' @param ecdf data.frame with `ecd_prop` and `depth_break`, sorted by depth
#'
#' @return `ecdf` with two added columns: `pdf` (density per meter between
#'   successive breaks) and `propTAD` (proportion of time between successive
#'   breaks). The first row of each is 0. A 0-row input returns a 0-row output.
#' @export
to_pdf <- function(ecdf) {
  if (is.null(ecdf)) {
    return(NULL)
  }
  if (nrow(ecdf) == 0) {
    ecdf$pdf <- numeric()
    ecdf$propTAD <- numeric()
    return(ecdf)
  }
  ecdf$pdf <- c(0, diff(ecdf$ecd_prop) / diff(ecdf$depth_break))
  ecdf$propTAD <- c(0, diff(ecdf$ecd_prop))
  ecdf
}
