#' Retrieve a single zip file from Wildlife Computers Data Portal
#'
#' \code{wc_get_zip} downloads a deployment's zip archive and returns its path.
#' The archive is validated and re-downloaded (with backoff) up to `max_tries`
#' times if corrupt.
#'
#' @param id data portal unique deployment identifier
#' @inheritParams wc_post
#' @param dest_dir directory to write the zip to (default: session temp dir)
#' @param max_tries maximum download attempts for a corrupt archive
#'
#' @return path to the zip file
#' @examples
#' \dontrun{
#' zip <- wc_get_zip("5329f0c7a86a2318a060f1a6")
#' }
#' @export
wc_get_zip <- function(id,
                     wc.key = Sys.getenv("WCACCESSKEY"),
                     wc.secret = Sys.getenv("WCSECRETKEY"),
                     keyfile = NULL,
                     dest_dir = tempdir(),
                     max_tries = 3) {
  keys <- wc_keys(wc.key, wc.secret, keyfile)
  dest <- fs::path(dest_dir, id, ext = "zip")
  wc_download_zip(id, keys, dest, max_tries = max_tries)
}
