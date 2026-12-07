#' Return deployment IDs associated with a given Project label
#'
#' \code{wc_get_project_ids} returns a vector of deployment IDs
#'
#' This function presumes a custom label category, 'Project', has been set up
#' for deployments on the Wildlife Computers Data Portal. The deployment IDs
#' returned are those whose Project label matches `project`.
#'
#' @param xml_content response from [wc_post()] (with `action=get_deployments`)
#'   or an `xml_document`
#' @param project valid project name (required)
#'
#' @return character vector of deployment IDs
#' @export
wc_get_project_ids <- function(xml_content, project = NULL) {
  doc <- wc_as_xml(xml_content)
  if (is.null(project)) {
    cli::cli_abort("You must provide a {.arg project} name.")
  }
  cat_xpath <- "//data/deployment/labels/category[name = 'Project']"
  if (length(xml2::xml_find_all(doc, cat_xpath)) == 0) {
    cli::cli_abort("No 'Project' label found.")
  }
  xpath <- paste0(
    "//data/deployment[labels/category[name = 'Project']/label = ",
    xpath_literal(project), "]/id"
  )
  xml2::xml_text(xml2::xml_find_all(doc, xpath))
}
