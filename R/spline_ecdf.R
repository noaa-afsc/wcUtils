#' Interpolate an ECDF onto a regular depth grid with a monotone spline
#'
#' Uses a Hyman-filtered cubic spline ([stats::spline()], `method = "hyman"`),
#' which preserves monotonicity of the ECDF. Spurious zero-depth rows are
#' first removed with [drop_deep_zero()].
#'
#' @param ecdf data.frame with `depth_break` and `ecd_prop`, or `NULL`
#' @param bin.width depth interval (m) of the output grid
#'
#' @return a tibble with `depth_break` (0 to max depth by `bin.width`) and
#'   `ecd_prop`, or `NULL` if `ecdf` is `NULL`
#' @export
spline_ecdf <- function(ecdf, bin.width) {
  if (is.null(ecdf)) {
    return(NULL)
  }
  
  ecdf <- ecdf %>% drop_deep_zero() %>% 
    dplyr::arrange(depth_break)
  
  n <- nrow(ecdf)
  max.depth <- max(ecdf$depth_break)
  
  if(max.depth < bin.width) {
    ecdf[nrow(ecdf), "depth_break"] <- bin.width
    max.depth <- bin.width
  }
  
  depth_out <- c(ecdf$depth_break, 
                 seq.int(0,max.depth,bin.width)) |> 
    sort()
  
  depth_out <- depth_out[!duplicated(depth_out)]
  
  spline_ecdf <- stats::spline(ecdf$depth_break, ecdf$ecd_prop, method = "hyman",
                        xout = depth_out)
  
  dat <- tibble::tibble(
    depth_break = spline_ecdf$x,
    ecd_prop = spline_ecdf$y
  ) |> 
    dplyr::filter(depth_break %in% seq.int(0,max.depth,bin.width)) |> 
    dplyr::arrange(depth_break)
  
  return(dat)
}
