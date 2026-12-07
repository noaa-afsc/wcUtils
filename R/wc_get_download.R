#' Retrieve data from Wildlife Computers Data Portal
#'
#' \code{wc_get_download} returns a list of data frames containing deployment
#' data.
#'
#' The portal returns deployment data as a zip archive of comma-separated
#' files. This function downloads (validating the archive and retrying if it
#' is corrupt), extracts to a temporary directory that is always cleaned up,
#' and parses the recognised data streams. Elements are only present when the
#' corresponding file exists in the archive:
#'
#' | element | source file | parser |
#' |---|---|---|
#' | `locations` | `*-Locations.csv` | [read_locs()] |
#' | `fastgps` | `*-<n>-FastGPS.csv` | [read_fastgps()] |
#' | `all_locations` | `*-<n>-Locations.csv` | [read_locs()] |
#' | `behavior` | `*-Behavior.csv` | [read_behav()] |
#' | `ecdf` | `*-ECDHistos.csv` | [read_ecdf()] |
#' | `pdt` | `*-PDTs.csv` | [read_pdt()] |
#' | `haulout` | `*-HaulOut.csv` | [read_haulout()] |
#' | `histos` | `*-Histos.csv` | [read_histos()] |
#' | `messages` | `*-All.csv` | [read_allmsg()] |
#'
#' When `tidy = TRUE` and histogram data exist, `timelines`, `dive_depths`,
#' `dive_durations`, and `time_depth` are added via the `tidy*` functions.
#'
#' @param id a single data portal unique deployment identifier
#' @inheritParams wc_post
#' @param tidy whether to tidy the histogram data streams
#' @param owner reserved for future use; currently ignored
#' @param max_tries maximum download attempts for a corrupt archive
#'
#' @return a named list of data frames
#' @examples
#' \dontrun{
#' dat <- wc_get_download("5329f0c7a86a2318a060f1a6")
#' names(dat)
#' }
#' @export
wc_get_download <- function(id,
                          wc.key = Sys.getenv("WCACCESSKEY"),
                          wc.secret = Sys.getenv("WCSECRETKEY"),
                          keyfile = NULL,
                          tidy = TRUE,
                          owner = NULL,
                          max_tries = 3) {
  keys <- wc_keys(wc.key, wc.secret, keyfile)
  tmp <- withr::local_tempdir(pattern = "wcUtils-")
  zip_file <- wc_download_zip(id, keys, file.path(tmp, "download.zip"),
                              max_tries = max_tries)
  exdir <- file.path(tmp, "extract")
  utils::unzip(zip_file, exdir = exdir)
  parse_deployment_dir(exdir, tidy = tidy)
}

#' Parse an extracted deployment directory into a list of data frames
#' @noRd
parse_deployment_dir <- function(path, tidy = TRUE) {
  find <- function(pattern) {
    list.files(path, full.names = TRUE, pattern = pattern, recursive = TRUE)
  }
  files <- list(
    locations = find("^\\w+-Locations\\.csv$"),
    fastgps = find("^\\w+-\\d+-FastGPS\\.csv$"),
    all_locations = find("-[0-9]+-Locations\\.csv$"),
    behavior = find("^\\w+-Behavior\\.csv$"),
    ecdf = find("^\\w+-ECDHistos\\.csv$"),
    pdt = find("^\\w+-PDTs\\.csv$"),
    haulout = find("^\\w+-HaulOut\\.csv$"),
    histos = find("^\\w+-Histos\\.csv$"),
    messages = find("^\\w+-All\\.csv$")
  )
  readers <- list(
    locations = read_locs, fastgps = read_fastgps, all_locations = read_locs,
    behavior = read_behav, ecdf = read_ecdf, pdt = read_pdt,
    haulout = read_haulout, histos = read_histos, messages = read_allmsg
  )

  out <- list()
  for (nm in names(files)) {
    f <- files[[nm]]
    if (length(f) == 0) next
    if (length(f) > 1) {
      cli::cli_warn("Multiple {nm} files found; using {.file {basename(f[1])}}.")
      f <- f[1]
    }
    out[[nm]] <- readers[[nm]](f)
  }

  if (tidy && !is.null(out$histos)) {
    out$timelines <- tidy_timelines(out$histos)
    out$dive_depths <- tidy_dive_depths(out$histos)
    out$dive_durations <- tidy_dive_durations(out$histos)
    out$time_depth <- tidy_time_at_depth(out$histos)
  }
  out
}
