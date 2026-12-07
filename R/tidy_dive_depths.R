#' Apply 'tidy' data principles to the dive-depth histogram data stream
#' 
#' \code{tidy_dive_depths} returns a 'tidy'd' data frame of dive depth data
#' 
#' The histogram data stream is provided in a 'wide' format (each row represents a time period and the observed values are provided in 1 to 72 'bin' columns). This format can be difficult to work with in R and other data analysis platforms (e.g. database tables), so we use the \code{tidyr} and \code{dplyr} packages to manipulate the data into a more flexible, 'narrow' format. This results in a data structure where every row represents a single observation.
#' 
#' This is implemented, here, with the dive depth data. For dive depth data, the tag records the maximum depth experienced during a qualifying dive and tallies those dives into user-sepcified depth bins and user-specified time bins. This, unlike with timeline data, requires some knowledge of these user-specified bins. As long as the user has uploaded a configuration/report file to the Wildlife Computers Data Portal, then the *-Histos.csv file provides information on the dive depth bins. If the bin information is not available, the function will produce a warning and output files with generic 'Bin' labels.
#' 
#' @param histos a list returned from \code{read_histos}
#'
#' @return a data frame with tidy, narrow data structure and actual dive depths bin limits (when provided)
#' @export
tidy_dive_depths <- function(histos) {
  tidy_binned_histo(
    histos,
    types = c("DiveDepth", "DiveMaxDepth"),
    limit_types = c("DiveDepthLIMITS", "DiveMaxDepthLIMITS"),
    label = "Dive Depth",
    time_col = "divedepth_dt",
    value_col = "num_dives"
  )
}
