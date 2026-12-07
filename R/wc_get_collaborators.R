#' Retrieve collaborator deployments from the Data Portal
#'
#' Returns deployments shared with you by other portal users
#' (`action=get_collaborators`).
#'
#' @inheritParams wc_post
#'
#' @return a data frame with columns `id` (deployment id) and `email_address`
#'   (owner)
#' @examples
#' \dontrun{
#' wc_get_collaborators()
#' }
#' @export
wc_get_collaborators <- function(wc.key = Sys.getenv("WCACCESSKEY"),
                               wc.secret = Sys.getenv("WCSECRETKEY"),
                               keyfile = NULL) {
  keys <- wc_keys(wc.key, wc.secret, keyfile)
  r <- wc_request("action=get_collaborators", keys)
  parse_collaborators(wc_as_xml(r))
}

#' @noRd
parse_collaborators <- function(doc) {
  nodes <- xml2::xml_find_all(doc, "//collaborator")
  data.frame(
    id = xml_child_text(nodes, "./id"),
    email_address = xml_child_text(nodes, "./email_address"),
    stringsAsFactors = FALSE
  )
}
