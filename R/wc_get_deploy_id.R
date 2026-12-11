#' Return data portal unique IDs associated with a given DeployID
#'
#' \code{wc_get_deploy_id} returns a vector of data portal unique ID(s)
#'
#' This function presumes a DeployID has been set up for deployments on the
#' Wildlife Computers Data Portal. The vector of deployment ID(s) returned will
#' be the subset that match `deployid`. The list returned also includes a data
#' frame with summary information one can use to determine the appropriate id.
#' Argos uplink dates are returned in UTC.
#'
#' @param xml_content response from [wc_post()] (with `action=get_deployments`)
#'   or an `xml_document`
#' @param deployid valid deployid character (required)
#'
#' @return a list with `ids` (character vector of deployment ids) and `df`
#'   (data frame of deployment summaries; 0 rows if none matched)
#' @export
wc_get_deploy_id <- function(xml_content, deployid = NULL) {
  doc <- wc_as_xml(xml_content)
  if (is.null(deployid)) {
    cli::cli_abort("You must provide a valid {.arg deployid}.")
  }
  find_deployments(doc, paste0("deploy_id = ", xpath_literal(deployid)))
}
