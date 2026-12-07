#' Create a smoothed ECDF on a regular depth grid
#'
#' Fits a monotone curve to ECDF depth breaks and predicts at regular depth
#' intervals. With 2-3 breaks a weighted zero-intercept linear model is used;
#' with more breaks a shape-constrained (monotone increasing, `bs = "mpi"`)
#' additive model is fitted with `scam`. Predictions are clamped to `[0, 1]`.
#'
#' @param ecdf data.frame with `depth_break` and `ecd_prop`
#' @param bin.width depth interval (m) of the output grid
#'
#' @return data.frame with `depth_break` and `ecd_prop`
#' @export
smooth_ecdf <- function(ecdf, bin.width) {
  if (is.null(ecdf)) {
    return(NULL)
  }

  ecdf <- ecdf[order(ecdf$depth_break), , drop = FALSE]
  n <- nrow(ecdf)
  max.depth <- max(ecdf$depth_break)

  if (max.depth < bin.width) {
    ecdf[n, "depth_break"] <- bin.width
    max.depth <- bin.width
  }

  if (n == 2) {
    fit <- stats::lm(ecd_prop ~ 0 + depth_break,
                     data = ecdf, weights = c(1, 10))
  }
  if (n == 3) {
    fit <- stats::lm(ecd_prop ~ 0 + depth_break,
                     data = ecdf, weights = c(1, 1, 10))
  }
  if (n > 3) {
    rlang::check_installed("scam", reason = "to smooth ECDFs with > 3 breaks.")
    k <- if (n >= 7) n - 1 else n
    fit <- scam::scam(ecd_prop ~ s(depth_break, bs = "mpi", k = k),
                      data = ecdf, optimizer = "efs",
                      weights = c(1 * n, rep(1, n - 2), 10 * n))
  }
  grid <- seq.int(0, max.depth, bin.width)
  pred <- stats::predict(fit, newdata = data.frame(depth_break = grid))
  data.frame(depth_break = grid, ecd_prop = pmin(pmax(as.numeric(pred), 0), 1))
}
