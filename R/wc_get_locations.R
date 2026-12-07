#' Retrieve Argos and Fastloc locations for a deployment via the API
#'
#' Wraps the `get_locations` web-service action, which returns locations as
#' XML without downloading the full deployment archive. Useful for quick,
#' incremental location updates.
#'
#' @param id a single data portal unique deployment identifier
#' @param start,end optional POSIXct (or anything coercible with
#'   [as.POSIXct()], interpreted as UTC) bounding the request; both inclusive
#'   per the API documentation
#' @inheritParams wc_post
#'
#' @return a tibble with one row per location: `id`, `source` (`"argos"` or
#'   `"fastloc"`), `date_time` (UTC), `latitude`, `longitude`, and the
#'   source-specific fields `location_class`, `error_radius`,
#'   `error_semi_major_axis`, `error_semi_minor_axis`,
#'   `error_ellipse_orientation` (Argos; metres/degrees) and `residual`,
#'   `time_error` (s), `satellites`, `bad_satellites` (Fastloc). Fields not
#'   applicable to a source are `NA`.
#' @examples
#' \dontrun{
#' wc_get_locations("5329f0c7a86a2318a060f1a6",
#'                  start = as.POSIXct("2024-01-01", tz = "UTC"))
#' }
#' @export
wc_get_locations <- function(
  id,
  start = NULL,
  end = NULL,
  wc.key = Sys.getenv("WCACCESSKEY"),
  wc.secret = Sys.getenv("WCSECRETKEY"),
  keyfile = NULL
) {
  keys <- wc_keys(wc.key, wc.secret, keyfile)
  params <- paste0("action=get_locations&id=", id)
  epoch <- function(x) {
    format(as.numeric(as.POSIXct(x, tz = "UTC")), scientific = FALSE)
  }
  if (!is.null(start)) {
    params <- paste0(params, "&start_date=", epoch(start))
  }
  if (!is.null(end)) {
    params <- paste0(params, "&end_date=", epoch(end))
  }
  r <- wc_request(params, keys)
  parse_locations_xml(wc_as_xml(r), id = id)
}

#' @noRd
parse_locations_xml <- function(doc, id = NA_character_) {
  num <- c(
    "latitude",
    "longitude",
    "error_radius",
    "error_semi_major_axis",
    "error_semi_minor_axis",
    "error_ellipse_orientation",
    "residual",
    "time_error",
    "satellites",
    "bad_satellites"
  )
  one <- function(src) {
    nodes <- xml2::xml_find_all(doc, paste0("//", src, "/location"))
    fields <- c("date", "location_class", num)
    cols <- lapply(fields, function(f) xml_child_text(nodes, paste0("./", f)))
    names(cols) <- fields
    tibble::as_tibble(cols) |>
      dplyr::mutate(source = rep(src, length(nodes)), .before = 1)
  }
  dplyr::bind_rows(one("argos"), one("fastloc")) |>
    dplyr::mutate(
      id = rep(as.character(id), dplyr::n()),
      date_time = as.POSIXct(
        as.numeric(.data$date),
        origin = "1970-01-01",
        tz = "UTC"
      ),
      dplyr::across(dplyr::all_of(num), as.numeric),
      .keep = "unused",
      .before = 1
    ) |>
    dplyr::relocate("id", "source", "date_time") |>
    dplyr::arrange(.data$date_time)
}
