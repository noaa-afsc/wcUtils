#' List devices available to your Kineis/CLS account
#'
#' Calls the Telemetry API `retrieve-device-list` endpoint.
#'
#' @return a tibble with one row per device: `ptt` (the Kineis `deviceRef`,
#'   i.e. the Argos/Kineis PTT, as character), `device_uid`, `program_ref`,
#'   `customer_id`, `customer_name`, and `modems` (list-column of tibbles).
#' @seealso [kineis_auth()] for credentials.
#' @export
#' @examples
#' \dontrun{
#' kineis_devices()
#' }
kineis_devices <- function() {
  res <- kineis_request("retrieve-device-list", list())
  tidy_kineis_devices(res$contents)
}

tidy_kineis_devices <- function(contents) {
  chr <- function(x) if (is.null(x)) NA_character_ else as.character(x)
  rows <- lapply(contents, function(d) {
    tibble::tibble(
      ptt = chr(d$deviceRef),
      device_uid = chr(d$deviceUid),
      program_ref = chr(d$programRef),
      customer_id = chr(d$customerId),
      customer_name = chr(d$customerName),
      modems = list(dplyr::bind_rows(lapply(d$modems, function(m) {
        tibble::tibble(
          modem_ref = chr(m$modemRef),
          modem_address = chr(m$modemAddress),
          modem_type = chr(m$modemType),
          modem_model = chr(m$modemModel)
        )
      })))
    )
  })
  out <- dplyr::bind_rows(rows)
  if (nrow(out) == 0) {
    out <- tibble::tibble(
      ptt = character(),
      device_uid = character(),
      program_ref = character(),
      customer_id = character(),
      customer_name = character(),
      modems = list()
    )
  }
  dplyr::arrange(out, .data$ptt)
}

#' Retrieve Kineis messages for a date range (bulk)
#'
#' Downloads raw messages (with Doppler and GPS locations when available)
#' from the Kineis/CLS Telemetry API `retrieve-bulk` endpoint, following
#' pagination until all pages are retrieved. Requires the
#' `api_telemetry_bulk` role.
#'
#' Sensor data are not decoded here: write the result with
#' [kineis_write_wc_upload()] and upload it to the Wildlife Computers Portal,
#' which decodes the messages. See `vignette("kineis", package = "wcUtils")`.
#'
#' @param ptt character or numeric vector of device references (PTTs). `NULL`
#'   (default) retrieves all devices on the account.
#' @param from,to start and end of the interval, as POSIXct, Date, or
#'   `"YYYY-MM-DD[ HH:MM:SS]"` strings; all interpreted as UTC.
#' @param page_size messages per request (API `pagination.first`).
#' @param max_pages safety limit on the number of pages.
#' @param tidy if `TRUE` (default) return a tibble (see
#'   [tidy_kineis_messages()]); if `FALSE` return the list of raw API records.
#'
#' @return a tibble with one row per API message record, sorted by `ptt` and
#'   `msg_date` (UTC).
#' @export
#' @examples
#' \dontrun{
#' msgs <- kineis_messages(ptt = 264702, from = "2026-12-01", to = "2026-12-08")
#' }
kineis_messages <- function(
  ptt = NULL,
  from,
  to = Sys.time(),
  page_size = 1000,
  max_pages = 1000,
  tidy = TRUE
) {
  body <- c(
    list(pagination = list(first = as.integer(page_size))),
    kineis_retrieve_flags(),
    kineis_device_filter(ptt),
    list(fromDatetime = kineis_datetime(from), toDatetime = kineis_datetime(to))
  )
  records <- kineis_paginate("retrieve-bulk", body, max_pages = max_pages)
  if (isTRUE(tidy)) tidy_kineis_messages(records) else records
}

#' Follow `pageInfo$endCursor` until `hasNextPage` is FALSE
#' @noRd
kineis_paginate <- function(
  endpoint,
  body,
  max_pages = 1000,
  call = rlang::caller_env()
) {
  out <- list()
  for (i in seq_len(max_pages)) {
    res <- kineis_request(endpoint, body, call = call)
    out <- c(out, res$contents)
    pi <- res$pageInfo
    if (is.null(pi) || !isTRUE(pi$hasNextPage) || is.null(pi$endCursor)) {
      return(out)
    }
    body$pagination$after <- as.character(pi$endCursor)
  }
  cli::cli_warn(c(
    "Stopped after {.arg max_pages} = {max_pages} pages; results are incomplete.",
    i = "Narrow the date range or increase {.arg max_pages}."
  ))
  out
}

#' Count Kineis messages for a date range
#'
#' Uses the `retrieve-bulk-count` endpoint; useful before a large download.
#'
#' @inheritParams kineis_messages
#' @return the total number of messages (numeric).
#' @export
kineis_message_count <- function(ptt = NULL, from, to = Sys.time()) {
  body <- c(
    kineis_device_filter(ptt),
    list(fromDatetime = kineis_datetime(from), toDatetime = kineis_datetime(to))
  )
  res <- kineis_request("retrieve-bulk-count", body)
  as.numeric(res$totalCount %||% NA)
}

#' Retrieve new Kineis messages since a checkpoint (realtime)
#'
#' Calls the `retrieve-realtime` endpoint. With `checkpoint = 0` the API
#' returns roughly the last 6 hours. Pass the returned checkpoint to the next
#' call to get only newer messages. Requires the `api_telemetry_realtime` role.
#'
#' @inheritParams kineis_messages
#' @param checkpoint checkpoint from a previous call, or 0.
#' @return like [kineis_messages()], with the new checkpoint in
#'   `attr(x, "checkpoint")` (character, to keep 64-bit values exact).
#' @export
#' @examples
#' \dontrun{
#' x <- kineis_realtime()
#' later <- kineis_realtime(checkpoint = attr(x, "checkpoint"))
#' }
kineis_realtime <- function(ptt = NULL, checkpoint = 0, tidy = TRUE) {
  body <- c(
    kineis_retrieve_flags(),
    kineis_device_filter(ptt),
    list(fromCheckpoint = checkpoint)
  )
  if (is.character(checkpoint)) {
    # Keep large checkpoints exact: insert as a bare JSON number
    body$fromCheckpoint <- structure(checkpoint, class = "json")
  }
  res <- kineis_request("retrieve-realtime", body)
  out <- if (isTRUE(tidy)) tidy_kineis_messages(res$contents) else res$contents
  attr(out, "checkpoint") <- as.character(res$checkpoint %||% checkpoint)
  out
}
