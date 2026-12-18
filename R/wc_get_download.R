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
#' | `fastgps_raw` | `*-FastGPS.csv` (raw snapshots) | [read_fastgps()] |
#' | `fastgps` | `*-<n>-FastGPS.csv` (highest GPS Solver run) | [read_fastgps()] |
#' | `all_locations` | `*-<n>-Locations.csv` (highest run) | [read_locs()] |
#' | `behavior` | `*-Behavior.csv` | [read_behav()] |
#' | `ecdf` | `*-ECDHistos.csv` | [read_ecdf()] |
#' | `pdt` | `*-PDTs.csv` | [read_pdt()] |
#' | `haulout` | `*-HaulOut.csv` | [read_haulout()] |
#' | `histos` | `*-Histos.csv` | [read_histos()] |
#' | `messages` | `*-All.csv` | [read_allmsg()] |
#' | `rawargos` | `*-RawArgos.csv` (with `*-Corrupt.csv`) | [read_rawargos()] |
#' | `status` | `*-Status.csv` | [read_status()] |
#' | `minmaxdepth` | `*-MinMaxDepth.csv` | [read_minmaxdepth()] |
#' | `series_range` | `*-SeriesRange.csv` | [read_series_range()] |
#' | `sst` | `*-SST.csv` | [read_sst()] |
#'
#' When `tidy = TRUE` and histogram data exist, `timelines`, `dive_depths`,
#' `dive_durations`, and `time_depth` are added via the `tidy*` functions.
#'
#' @param id a single data portal unique deployment identifier
#' @inheritParams wc_post
#' @param tidy `TRUE` (all), `FALSE` (none), or a character vector of the
#'   tidied histogram outputs to compute: any of `"timelines"`,
#'   `"dive_depths"`, `"dive_durations"`, `"time_depth"`.
#' @param owner `r lifecycle::badge("deprecated")` never had an effect; ignored
#'   with a warning. To filter deployments by owner use
#'   `wc_post(params = "action=get_deployments&owner_id=...")`.
#' @param max_tries maximum download attempts for a corrupt archive
#' @param gpe3 if `TRUE`, include the default GPE3 run (`flags=gpe3`)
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
                          max_tries = 3,
                          gpe3 = FALSE) {
  if (!is.null(owner)) {
    lifecycle::deprecate_warn("0.3.0", "wc_get_download(owner)",
                              details = "The argument never had an effect.")
  }
  keys <- wc_keys(wc.key, wc.secret, keyfile)
  tmp <- withr::local_tempdir(pattern = "wcUtils-")
  zip_file <- wc_download_zip(id, keys, file.path(tmp, "download.zip"),
                              max_tries = max_tries, gpe3 = gpe3)
  exdir <- file.path(tmp, "extract")
  utils::unzip(zip_file, exdir = exdir)
  parse_deployment_dir(exdir, tidy = tidy)
}

#' Classify Wildlife Computers output files by data stream
#'
#' Matches on the file-name suffix only, so DeployIDs containing hyphens or
#' other non-word characters are handled. Processed run files (`-X-FastGPS`,
#' `-X-Locations`) are distinguished from raw files; when several runs exist,
#' the highest run number is selected.
#'
#' @param files character vector of file paths
#' @return a named list of single file paths (missing streams omitted)
#' @noRd
classify_wc_file <- function(files) {
  b <- basename(files)
  run <- suppressWarnings(as.integer(
    sub("^.*-(\\d+)-(FastGPS|Locations)\\.csv$", "\\1", b)
  ))
  is_run <- grepl("-\\d+-(FastGPS|Locations)\\.csv$", b)
  pick <- function(idx) {
    if (!any(idx)) return(NULL)
    f <- files[idx]
    r <- run[idx]
    if (all(is.na(r))) return(f[1])
    f[which.max(r)]
  }
  suffix <- function(s) grepl(paste0("-", s, "\\.csv$"), b, ignore.case = TRUE)
  out <- list(
    locations = pick(suffix("Locations") & !is_run),
    all_locations = pick(suffix("Locations") & is_run),
    fastgps_raw = pick(suffix("FastGPS") & !is_run),
    fastgps = pick(suffix("FastGPS") & is_run),
    behavior = pick(suffix("Behavior")),
    ecdf = pick(suffix("ECDHistos")),
    pdt = pick(suffix("PDTs")),
    haulout = pick(suffix("HaulOut")),
    histos = pick(suffix("Histos")),
    messages = pick(suffix("All")),
    rawargos = pick(suffix("RawArgos")),
    corrupt = pick(suffix("Corrupt")),
    status = pick(suffix("Status")),
    minmaxdepth = pick(suffix("MinMaxDepth")),
    series_range = pick(suffix("SeriesRange")),
    sst = pick(suffix("SST"))
  )
  out[!vapply(out, is.null, logical(1))]
}

#' Parse an extracted deployment directory into a list of data frames
#' @noRd
parse_deployment_dir <- function(path, tidy = TRUE) {
  files <- classify_wc_file(
    list.files(path, pattern = "\\.csv$", full.names = TRUE, recursive = TRUE)
  )
  readers <- wc_readers()
  out <- list()
  for (nm in intersect(names(files), names(readers))) {
    out[[nm]] <- readers[[nm]](files[[nm]])
  }
  # RawArgos is read together with Corrupt, which flags the failed copies
  if (!is.null(files$rawargos)) {
    out$rawargos <- read_rawargos(files$rawargos, files$corrupt)
  }

  tidiers <- list(
    timelines = tidy_timelines, dive_depths = tidy_dive_depths,
    dive_durations = tidy_dive_durations, time_depth = tidy_time_at_depth
  )
  which <- if (isTRUE(tidy)) {
    names(tidiers)
  } else if (isFALSE(tidy)) {
    character()
  } else {
    rlang::arg_match(tidy, names(tidiers), multiple = TRUE)
  }
  if (!is.null(out$histos)) {
    for (nm in which) out[[nm]] <- tidiers[[nm]](out$histos)
  }
  out
}

#' Map data-stream names to reader functions
#' @noRd
wc_readers <- function() {
  list(
    locations = read_locs, all_locations = read_locs,
    fastgps_raw = read_fastgps, fastgps = read_fastgps,
    behavior = read_behav, ecdf = read_ecdf, pdt = read_pdt,
    haulout = read_haulout, histos = read_histos, messages = read_allmsg,
    status = read_status, minmaxdepth = read_minmaxdepth,
    series_range = read_series_range, sst = read_sst
  )
}
