#' Low-level Telemetry API POST (separate function so tests can mock it)
#' @noRd
kineis_http_post <- function(endpoint, body, token, times = 3) {
  httr::RETRY(
    "POST",
    paste0(kineis_base_url(), "/", endpoint),
    body = body,
    encode = "raw",
    httr::add_headers(
      Authorization = paste("Bearer", token),
      `Content-Type` = "application/json",
      Accept = "application/json"
    ),
    httr::user_agent("wcUtils (https://github.com/jmlondon/wcUtils)"),
    times = times,
    pause_base = 2,
    terminate_on = c(400, 401, 403, 404),
    quiet = TRUE
  )
}

#' Authenticated Telemetry API request; returns parsed JSON (lists)
#'
#' A 401 clears the cached token and retries once. 64-bit integer ids are
#' kept as character so they stay exact.
#' @noRd
kineis_request <- function(
  endpoint,
  body = list(),
  call = rlang::caller_env()
) {
  json <- jsonlite::toJSON(
    body,
    auto_unbox = TRUE,
    null = "null",
    digits = NA,
    json_verbatim = TRUE
  )
  if (identical(as.character(json), "[]")) {
    json <- "{}"
  }
  r <- kineis_http_post(endpoint, json, kineis_token(call = call))
  if (httr::status_code(r) == 401) {
    kineis_auth_clear()
    r <- kineis_http_post(endpoint, json, kineis_token(call = call))
  }
  status <- httr::status_code(r)
  txt <- httr::content(r, as = "text", encoding = "UTF-8")
  if (status >= 400) {
    msg <- tryCatch(jsonlite::fromJSON(txt)$msg, error = function(e) NULL)
    hint <- switch(
      as.character(status),
      "401" = "Authentication was rejected. Check your credentials.",
      "403" = "Your account may lack the API role for this endpoint (e.g. {.val api_telemetry_bulk} or {.val api_telemetry_realtime}).",
      NULL
    )
    cli::cli_abort(
      c(
        "Kineis/CLS request to {.field {endpoint}} failed (HTTP {status}).",
        x = msg,
        i = hint
      ),
      call = call,
      class = "wcUtils_kineis_http_error"
    )
  }
  jsonlite::fromJSON(txt, simplifyVector = FALSE, bigint_as_char = TRUE)
}

#' Convert user date-times to the API's UTC ISO-8601 format
#' @noRd
kineis_datetime <- function(
  x,
  arg = rlang::caller_arg(x),
  call = rlang::caller_env()
) {
  if (is.null(x)) {
    return(NULL)
  }
  if (length(x) != 1) {
    cli::cli_abort("{.arg {arg}} must be a single date-time.", call = call)
  }
  if (inherits(x, "Date")) {
    x <- as.POSIXct(format(x), tz = "UTC")
  } else if (is.character(x)) {
    x <- suppressWarnings(lubridate::parse_date_time(
      x,
      orders = c("Ymd HMOS", "Ymd HMS", "Ymd HM", "Ymd"),
      tz = "UTC"
    ))
  }
  if (!inherits(x, "POSIXct") || is.na(x)) {
    cli::cli_abort(
      "{.arg {arg}} must be a POSIXct, Date, or \"YYYY-MM-DD[ HH:MM:SS]\" string (UTC).",
      call = call
    )
  }
  format(x, "%Y-%m-%dT%H:%M:%OS3Z", tz = "UTC")
}

kineis_retrieve_flags <- function(sensors = TRUE) {
  list(
    retrieveMetadata = TRUE,
    retrieveRawData = TRUE,
    retrieveDoppler = TRUE,
    retrieveGpsLoc = TRUE,
    retrieveSensors = isTRUE(sensors),
    retrieveAdditionnalProperties = TRUE,
    datetimeFormat = "DATETIME"
  )
}

kineis_device_filter <- function(device_refs) {
  if (is.null(device_refs) || length(device_refs) == 0) {
    return(list())
  }
  list(deviceRefs = as.list(as.character(device_refs)))
}
