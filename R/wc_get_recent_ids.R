#' Return deployment IDs with new data in the last `days` days
#'
#' \code{wc_get_recent_ids} returns a vector of deployment IDs
#'
#' Returns the subset of deployment IDs whose last Argos uplink falls within
#' the last `days` days (relative to the current time). Default is 14 days.
#'
#' @param xml_content response from [wc_post()] (with `action=get_deployments`)
#'   or an `xml_document`
#' @param days numeric time window in days
#' @param now reference time (POSIXct); defaults to the current time. Mainly
#'   for testing.
#'
#' @return character vector of deployment IDs
#' @export
wc_get_recent_ids <- function(xml_content, days = 14, now = Sys.time()) {
  doc <- wc_as_xml(xml_content)
  start_epoch <- as.numeric(now) - days * 86400
  xpath <- paste0(
    "//data/deployment[number(argos/last_uplink_date) > ",
    format(start_epoch, scientific = FALSE), "]/id"
  )
  xml2::xml_text(xml2::xml_find_all(doc, xpath))
}
