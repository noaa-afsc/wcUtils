#' Coerce portal API output to an xml2 document
#'
#' Accepts an `httr` response (from [wc_post()]), an `httr2` response, an
#' `xml_document`, or a raw/character XML string.
#' @noRd
wc_as_xml <- function(x, call = rlang::caller_env()) {
  if (inherits(x, "xml_document")) {
    return(x)
  }
  if (inherits(x, "response")) {
    return(xml2::read_xml(httr::content(x, as = "raw")))
  }
  if (inherits(x, "httr2_response")) {
    return(xml2::read_xml(httr2::resp_body_raw(x)))
  }
  if (is.raw(x) || (is.character(x) && length(x) == 1)) {
    return(xml2::read_xml(x))
  }
  cli::cli_abort(
    "{.arg xml_content} must be a {.cls response} or {.cls xml_document}, not {.obj_type_friendly {x}}.",
    call = call
  )
}

#' Quote a string as an XPath 1.0 literal (safe against embedded quotes)
#' @noRd
xpath_literal <- function(x) {
  x <- as.character(x)
  if (!grepl("'", x, fixed = TRUE)) {
    return(paste0("'", x, "'"))
  }
  if (!grepl('"', x, fixed = TRUE)) {
    return(paste0('"', x, '"'))
  }
  parts <- strsplit(x, "'", fixed = TRUE)[[1]]
  paste0("concat('", paste(parts, collapse = "', \"'\", '"), "')")
}

#' Text of the first matching child node, NA if absent
#' @noRd
xml_child_text <- function(nodes, xpath) {
  xml2::xml_text(xml2::xml_find_first(nodes, xpath))
}

#' Epoch seconds (character) to UTC POSIXct
#' @noRd
epoch_to_utc <- function(x) {
  as.POSIXct(as.numeric(x), origin = "1970-01-01", tz = "UTC")
}

#' Summarise deployment nodes into a data frame
#' @noRd
parse_deployments <- function(rows) {
  data.frame(
    deployid = xml_child_text(rows, "./deploy_id"),
    argos_program = xml_child_text(rows, "./argos/program_number"),
    ptt = xml_child_text(rows, "./argos/ptt_decimal"),
    argos_first = epoch_to_utc(xml_child_text(
      rows,
      "./argos/first_uplink_date"
    )),
    argos_last = epoch_to_utc(xml_child_text(rows, "./argos/last_uplink_date")),
    id = xml_child_text(rows, "./id"),
    stringsAsFactors = FALSE
  )
}

#' Find deployments by an XPath predicate and return ids + summary df
#' @noRd
find_deployments <- function(doc, predicate) {
  rows <- xml2::xml_find_all(doc, paste0("//deployment[", predicate, "]"))
  if (length(rows) < 1) {
    cli::cli_warn("No deployment record was found.")
  }
  if (length(rows) > 1) {
    cli::cli_warn("More than one deployment record found.")
  }
  df <- parse_deployments(rows)
  list(ids = df$id, df = df)
}
