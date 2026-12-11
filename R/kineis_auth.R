kineis_auth_url <- function() {
  getOption(
    "wcUtils.kineis_auth_url",
    "https://account.groupcls.com/auth/realms/cls/protocol/openid-connect/token"
  )
}

kineis_base_url <- function() {
  getOption(
    "wcUtils.kineis_base_url",
    "https://api.groupcls.com/telemetry/api/v1"
  )
}

kineis_client_id <- "api-telemetry"

# Token cache (one token per session; cleared by kineis_auth_clear())
.kineis_cache <- new.env(parent = emptyenv())

#' Resolve Kineis/CLS credentials
#'
#' Explicit arguments, then the `KINEIS_USERNAME` / `KINEIS_PASSWORD`
#' environment variables. Empty strings are treated as missing.
#' @noRd
kineis_credentials <- function(
  username = Sys.getenv("KINEIS_USERNAME"),
  password = Sys.getenv("KINEIS_PASSWORD"),
  call = rlang::caller_env()
) {
  bad <- function(x) is.null(x) || length(x) != 1 || is.na(x) || !nzchar(x)
  if (bad(username) || bad(password)) {
    cli::cli_abort(
      c(
        "Kineis/CLS API credentials not found.",
        i = "Set {.envvar KINEIS_USERNAME} and {.envvar KINEIS_PASSWORD} in {.file ~/.Renviron} and restart R.",
        i = "See {.code vignette(\"kineis\", package = \"wcUtils\")}."
      ),
      call = call,
      class = "wcUtils_kineis_auth_error"
    )
  }
  list(username = username, password = password)
}

#' Low-level token request (separate function so tests can mock it)
#' @noRd
kineis_http_token <- function(form) {
  httr::RETRY(
    "POST",
    kineis_auth_url(),
    body = form,
    encode = "form",
    httr::user_agent("wcUtils (https://github.com/jmlondon/wcUtils)"),
    times = 3,
    pause_base = 2,
    terminate_on = c(400, 401, 403, 404),
    quiet = TRUE
  )
}

kineis_parse_token <- function(r, call) {
  status <- httr::status_code(r)
  if (status >= 400) {
    detail <- tryCatch(
      jsonlite::fromJSON(httr::content(
        r,
        as = "text",
        encoding = "UTF-8"
      ))$error_description,
      error = function(e) NULL
    )
    cli::cli_abort(
      c(
        "Kineis/CLS authentication failed (HTTP {status}).",
        x = detail,
        i = "Check {.envvar KINEIS_USERNAME}/{.envvar KINEIS_PASSWORD} and that Telemetry API access is enabled for your account."
      ),
      call = call,
      class = "wcUtils_kineis_auth_error"
    )
  }
  tok <- jsonlite::fromJSON(httr::content(r, as = "text", encoding = "UTF-8"))
  if (is.null(tok$access_token)) {
    cli::cli_abort(
      "Kineis/CLS token response had no access token.",
      call = call,
      class = "wcUtils_kineis_auth_error"
    )
  }
  now <- Sys.time()
  # 30 s margin so a token does not expire mid-request
  list(
    access_token = tok$access_token,
    expires = now + (tok$expires_in %||% 300) - 30,
    refresh_token = tok$refresh_token,
    refresh_expires = now + (tok$refresh_expires_in %||% 0) - 30
  )
}

#' Get a valid access token, using the cache, then refresh, then password grant
#' @noRd
kineis_token <- function(
  username = Sys.getenv("KINEIS_USERNAME"),
  password = Sys.getenv("KINEIS_PASSWORD"),
  call = rlang::caller_env()
) {
  creds <- kineis_credentials(username, password, call = call)
  tok <- .kineis_cache$token
  if (!is.null(tok) && identical(.kineis_cache$username, creds$username)) {
    if (Sys.time() < tok$expires) {
      return(tok$access_token)
    }
    if (!is.null(tok$refresh_token) && Sys.time() < tok$refresh_expires) {
      new <- tryCatch(
        kineis_parse_token(
          kineis_http_token(list(
            grant_type = "refresh_token",
            client_id = kineis_client_id,
            refresh_token = tok$refresh_token
          )),
          call = call
        ),
        wcUtils_kineis_auth_error = function(e) NULL
      )
      if (!is.null(new)) {
        .kineis_cache$token <- new
        return(new$access_token)
      }
    }
  }
  new <- kineis_parse_token(
    kineis_http_token(list(
      grant_type = "password",
      client_id = kineis_client_id,
      username = creds$username,
      password = creds$password
    )),
    call = call
  )
  .kineis_cache$token <- new
  .kineis_cache$username <- creds$username
  new$access_token
}

#' Authenticate with the Kineis/CLS Telemetry API
#'
#' Kineis (CLS) uses a different login from the Wildlife Computers Portal:
#' your Kineis/CLS web-portal username and password are exchanged for a
#' short-lived access token (OpenID Connect password grant, client
#' `api-telemetry`). Tokens are cached for the R session and renewed
#' automatically, so calling this is optional; use it to check your setup.
#'
#' Credentials are read from the `KINEIS_USERNAME` and `KINEIS_PASSWORD`
#' environment variables (set them in `~/.Renviron`). Your account needs the
#' Telemetry API enabled by Kineis/CLS, with role `api_telemetry_bulk` for
#' [kineis_messages()] and `api_telemetry_realtime` for [kineis_realtime()].
#' See `vignette("kineis", package = "wcUtils")`.
#'
#' The endpoints can be changed (e.g. to the CLS test environment) with
#' `options(wcUtils.kineis_auth_url = , wcUtils.kineis_base_url = )`.
#'
#' @param username,password Kineis/CLS credentials. Defaults read the
#'   environment variables; avoid typing passwords into scripts.
#' @return `kineis_auth()` invisibly returns `TRUE` on success and errors
#'   otherwise. The token is never printed.
#' @export
#' @examples
#' \dontrun{
#' kineis_auth()
#' }
kineis_auth <- function(
  username = Sys.getenv("KINEIS_USERNAME"),
  password = Sys.getenv("KINEIS_PASSWORD")
) {
  kineis_auth_clear()
  kineis_token(username, password)
  cli::cli_inform(c(
    v = "Authenticated with Kineis/CLS as {.val {username}}.",
    i = "Token valid until {format(.kineis_cache$token$expires, tz = 'UTC', usetz = TRUE)}; it renews automatically."
  ))
  invisible(TRUE)
}

#' @rdname kineis_auth
#' @return `kineis_auth_clear()` removes the cached token (invisibly `NULL`).
#' @export
kineis_auth_clear <- function() {
  rm(list = ls(.kineis_cache), envir = .kineis_cache)
  invisible(NULL)
}
