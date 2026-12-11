#' Return a vector of deployment IDs
#'
#' \code{wc_get_ids} returns a vector of deployment IDs
#'
#' Each deployment in the Wildlife Computers Data Portal is identified by a
#' unique alpha-numeric value. This function searches the XML response and
#' extracts those IDs.
#'
#' @param xml_content response from [wc_post()] (with `action=get_deployments`)
#'   or an `xml_document`
#' @param xpath optional custom XPath; defaults to `//data/deployment/id`
#'
#' @return character vector of deployment IDs
#' @export
wc_get_ids <- function(xml_content, xpath = NULL) {
  doc <- wc_as_xml(xml_content)
  xpath <- xpath %||% "//data/deployment/id"
  xml2::xml_text(xml2::xml_find_all(doc, xpath))
}
