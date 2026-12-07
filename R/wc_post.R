#' Send POST to Wildlife Computers Data Portal API
#'
#' \code{wc_post} returns a response from a POST to the API
#'
#' This function provides basic access to the API via POST. The `params` value
#' contains the string to include in the body of the POST. The default action
#' returns a list of deployments associated with your account. Most users will
#' rely on the helper/wrapper functions within the package instead.
#'
#' The API uses a keyed-hash message authentication code (HMAC-SHA256). Your
#' 'Access Key' and 'Secret Key' can be obtained from the data portal website
#' (Account Settings > Web Services Security). Do NOT include the keys as
#' plain text in scripts. Requests are sent over HTTPS and transient failures
#' are retried with exponential backoff; HTTP errors raise an R error of class
#' `wcUtils_http_error`.
#'
#' @section Setting key values within .Renviron:
#'   Store keys in `~/.Renviron` (never in version control), e.g.
#'   ```
#'   WCACCESSKEY=your-access-key
#'   WCSECRETKEY=your-secret-key
#'   ```
#'   Alternatively, supply a JSON `keyfile` with fields `WCACCESSKEY` and
#'   `WCSECRETKEY`.
#'
#' @param wc.key public access key (default: `WCACCESSKEY` env var)
#' @param wc.secret secret access key (default: `WCSECRETKEY` env var)
#' @param keyfile path to a JSON keyfile with `WCACCESSKEY` and `WCSECRETKEY`;
#'   takes precedence over `wc.key`/`wc.secret`
#' @param params POST message (default returns a list of deployments)
#'
#' @return an `httr` response object. Content can be obtained with
#'   `httr::content()`.
#' @examples
#' \dontrun{
#' r <- wc_post()
#' ids <- wc_get_ids(r)
#' }
#' @export
wc_post <- function(wc.key = Sys.getenv("WCACCESSKEY"),
                   wc.secret = Sys.getenv("WCSECRETKEY"),
                   keyfile = NULL,
                   params = "action=get_deployments") {
  keys <- wc_keys(wc.key, wc.secret, keyfile)
  wc_request(params, keys)
}
