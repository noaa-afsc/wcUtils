wc_base_url <- function() {
  getOption("wcUtils.base_url", "https://my.wildlifecomputers.com/services/")
}

#' Resolve Wildlife Computers API keys
#'
#' Order of precedence: a JSON `keyfile` (fields `WCACCESSKEY` and
#' `WCSECRETKEY`), then explicit arguments, then environment variables.
#' Empty strings are treated as missing.
#' @noRd
wc_keys <- function(
  wc.key = Sys.getenv("WCACCESSKEY"),
  wc.secret = Sys.getenv("WCSECRETKEY"),
  keyfile = NULL,
  call = rlang::caller_env()
) {
  if (!is.null(keyfile)) {
    if (!file.exists(keyfile)) {
      cli::cli_abort("Keyfile {.file {keyfile}} does not exist.", call = call)
    }
    keys <- jsonlite::fromJSON(keyfile)
    wc.key <- keys$WCACCESSKEY
    wc.secret <- keys$WCSECRETKEY
  }
  bad <- function(x) is.null(x) || length(x) != 1 || is.na(x) || !nzchar(x)
  if (bad(wc.key) || bad(wc.secret)) {
    cli::cli_abort(
      c(
        "Wildlife Computers API keys not found.",
        i = "Set {.envvar WCACCESSKEY} and {.envvar WCSECRETKEY} in {.file ~/.Renviron}, or supply a JSON {.arg keyfile}."
      ),
      call = call
    )
  }
  list(key = wc.key, secret = wc.secret)
}

#' Low-level authenticated POST (separate function so tests can mock it)
#' @noRd
wc_http_post <- function(params, keys, path = NULL, times = 3) {
  x.hash <- digest::hmac(keys$secret, params, algo = "sha256")
  args <- list(
    verb = "POST",
    url = wc_base_url(),
    body = params,
    httr::add_headers("X-Access" = keys$key, "X-Hash" = x.hash),
    httr::user_agent("wcUtils (https://github.com/jmlondon/wcUtils)"),
    times = times,
    pause_base = 2,
    terminate_on = c(400, 401, 403, 404),
    quiet = TRUE
  )
  if (!is.null(path)) {
    args <- c(args, list(httr::write_disk(path, overwrite = TRUE)))
  }
  do.call(httr::RETRY, args)
}

#' Authenticated request with status checking
#' @noRd
wc_request <- function(
  params,
  keys,
  path = NULL,
  times = 3,
  call = rlang::caller_env()
) {
  r <- wc_http_post(params, keys, path = path, times = times)
  status <- httr::status_code(r)
  if (status >= 400) {
    hint <- if (status %in% c(401, 403)) {
      "Check that your access and secret keys are correct."
    } else {
      NULL
    }
    cli::cli_abort(
      c(
        "Wildlife Computers Data Portal request failed (HTTP {status}).",
        x = "Request: {.code {params}}",
        i = hint
      ),
      call = call,
      class = "wcUtils_http_error"
    )
  }
  r
}

#' Download a deployment zip, retrying when the archive is corrupt
#'
#' @return path to a validated zip file
#' @noRd
wc_download_zip <- function(
  id,
  keys,
  dest,
  max_tries = 3,
  gpe3 = FALSE,
  call = rlang::caller_env()
) {
  params <- paste0("action=download_deployment&id=", id)
  if (isTRUE(gpe3)) params <- paste0(params, "&flags=gpe3")
  for (i in seq_len(max_tries)) {
    wc_request(params, keys, path = dest, call = call)
    ok <- tryCatch(
      {
        utils::unzip(dest, list = TRUE)
        TRUE
      },
      error = function(e) FALSE,
      warning = function(w) FALSE
    )
    if (ok) {
      return(dest)
    }
    cli::cli_inform(
      "Corrupt zip for deployment {.val {id}} (attempt {i}/{max_tries})."
    )
    if (i < max_tries) Sys.sleep(2^i)
  }
  cli::cli_abort(
    "Could not download a valid zip for deployment {.val {id}} after {max_tries} attempts.",
    call = call,
    class = "wcUtils_zip_error"
  )
}
