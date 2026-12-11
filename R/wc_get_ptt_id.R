#' Return data portal unique IDs associated with a given PTT
#'
#' \code{wc_get_ptt_id} returns a vector of deployment ID(s)
#'
#' This function presumes a PTT has been set up for deployments on the
#' Wildlife Computers Data Portal. The vector of deployment ID(s) returned will
#' be the subset that match `ptt`. The list returned also includes a data frame
#' with summary information one can use to determine the appropriate id.
#' Argos uplink dates are returned in UTC.
#'
#' @param xml_content response from [wc_post()] (with `action=get_deployments`)
#'   or an `xml_document`
#' @param ptt valid PTT (decimal) value (required)
#'
#' @return a list with `ids` (character vector of deployment ids) and `df`
#'   (data frame of deployment summaries; 0 rows if none matched)
#' @export
wc_get_ptt_id <- function(xml_content, ptt = NULL) {
  doc <- wc_as_xml(xml_content)
  if (is.null(ptt)) {
    cli::cli_abort("You must provide a PTT ID.")
  }
  find_deployments(doc, paste0("argos/ptt_decimal = ", xpath_literal(ptt)))
}
