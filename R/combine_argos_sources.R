#' Combine Wildlife Computers and Kineis message data with provenance
#'
#' Merges messages from a Wildlife Computers `-All.csv` ([read_allmsg()]) with
#' raw Kineis messages ([kineis_messages()], [kineis_realtime()], or
#' [read_kineis_csv()]) into one table in the [read_allmsg()] schema, so
#' Kineis-only messages can be inspected before they are uploaded to and
#' decoded by the Portal.
#'
#' The same transmission is often received through both systems. A Kineis
#' message matches a WC message when the PTT and payload are identical and the
#' message times differ by at most `tolerance` seconds (observed offsets are
#' up to 1 s). Matched WC rows are kept (they carry Portal metadata) and
#' flagged `in_kineis = TRUE`; only unmatched Kineis messages are added.
#'
#' The WC payload is reconstructed from `sensor_number_01`...`_31` (one byte
#' each). For added Kineis rows the sensor columns are filled from the
#' payload bytes in the same way; the bytes are not decoded.
#'
#' Kineis records repeated for the same message (with and without a Doppler
#' location) are collapsed to one row, keeping the Doppler location if any.
#'
#' @param wc a tibble from [read_allmsg()] (or `NULL`).
#' @param kineis a Kineis tibble (or `NULL`).
#' @param tolerance maximum time difference in seconds for a match.
#' @return a tibble in the [read_allmsg()] schema plus `raw_data`,
#'   `source` ("wc_portal" or "kineis"), and `in_kineis` (for WC rows:
#'   whether the message was also in `kineis`; `NA` for Kineis rows), sorted
#'   by `ptt` and `msg_date`. `deployid` is filled from `wc` by PTT when
#'   unique.
#' @export
combine_argos_sources <- function(wc, kineis, tolerance = 1) {
  if (is.null(wc) && is.null(kineis)) {
    return(NULL)
  }
  wc <- wc %||% kineis_template_allmsg()
  kineis <- kineis %||% kineis_template()
  need_wc <- c("ptt", "msg_date", sprintf("sensor_number_%02d", 1:31))
  absent <- setdiff(need_wc, names(wc))
  if (length(absent) > 0) {
    cli::cli_abort(
      "{.arg wc} must come from {.fn read_allmsg}; missing {.val {absent}}."
    )
  }
  absent <- setdiff(c("ptt", "msg_date", "raw_data"), names(kineis))
  if (length(absent) > 0) {
    cli::cli_abort("{.arg kineis} is missing {.val {absent}}.")
  }

  sensors <- as.matrix(dplyr::mutate(
    wc[sprintf("sensor_number_%02d", 1:31)],
    dplyr::across(dplyr::everything(), as.integer)
  ))
  wc$raw_data <- vapply(
    seq_len(nrow(sensors)),
    function(i) {
      r <- sensors[i, ]
      r <- r[!is.na(r)]
      if (length(r) == 0) {
        NA_character_
      } else {
        paste(sprintf("%02x", r), collapse = "")
      }
    },
    character(1)
  )
  wc$ptt <- as.character(wc$ptt)
  wc$source <- rep("wc_portal", nrow(wc))

  k <- collapse_kineis(kineis, tolerance)
  k$raw_data <- tolower(k$raw_data)

  matched_k <- logical(nrow(k))
  in_kineis <- logical(nrow(wc))
  key_w <- paste(wc$ptt, wc$raw_data)
  key_k <- paste(k$ptt, k$raw_data)
  for (i in which(key_k %in% key_w)) {
    j <- which(
      key_w == key_k[i] &
        abs(as.numeric(wc$msg_date) - as.numeric(k$msg_date[i])) <= tolerance
    )
    if (length(j) > 0) {
      matched_k[i] <- TRUE
      in_kineis[j] <- TRUE
    }
  }
  wc$in_kineis <- if (nrow(kineis) > 0) in_kineis else rep(NA, nrow(wc))

  add <- k[!matched_k, ]
  if (nrow(add) > 0 && sum(matched_k) == 0 && nrow(wc) > 0) {
    cli::cli_inform(
      "No Kineis messages matched {.arg wc}; check that PTTs and date ranges overlap."
    )
  }
  add_df <- kineis_as_allmsg(add, wc)
  out <- dplyr::bind_rows(wc, add_df)
  dplyr::arrange(out, .data$ptt, .data$msg_date)
}

collapse_kineis <- function(k, tolerance = 1) {
  if (nrow(k) == 0) {
    return(k)
  }
  # Group receptions of one transmission (same PTT and payload, times within
  # `tolerance` s, e.g. received by several satellites); keep a located row
  k <- k[order(k$ptt, k$raw_data, k$msg_date), ]
  t <- as.numeric(k$msg_date)
  same <- c(
    FALSE,
    k$ptt[-1] == k$ptt[-nrow(k)] &
      k$raw_data[-1] == k$raw_data[-nrow(k)] &
      diff(t) <= tolerance
  )
  same[is.na(same)] <- FALSE
  grp <- cumsum(!same)
  o <- order(grp, is.na(k$loc_date), k$msg_date)
  k <- k[o, ]
  k[!duplicated(grp[o]), ]
}

kineis_template_allmsg <- function() {
  tibble::tibble(
    deployid = character(),
    ptt = character(),
    msg_date = as.POSIXct(character(), tz = "UTC"),
    !!!rep_col_spec("sensor_number_%02d", 1:31, integer())
  )
}

kineis_as_allmsg <- function(k, wc) {
  n <- nrow(k)
  bytes <- lapply(k$raw_data, function(h) {
    if (is.na(h) || nchar(h) < 2) {
      return(integer())
    }
    strtoi(substring(h, seq(1, nchar(h) - 1, 2), seq(2, nchar(h), 2)), 16L)
  })
  sens <- lapply(1:31, function(i) {
    vapply(
      bytes,
      function(b) if (length(b) >= i) b[i] else NA_integer_,
      integer(1)
    )
  })
  names(sens) <- sprintf("sensor_number_%02d", 1:31)
  ids <- dplyr::distinct(wc[intersect(c("ptt", "deployid"), names(wc))])
  dep <- if ("deployid" %in% names(ids)) {
    ids <- ids[!is.na(ids$deployid), ]
    ids <- ids[!ids$ptt %in% ids$ptt[duplicated(ids$ptt)], ]
    ids$deployid[match(k$ptt, ids$ptt)]
  } else {
    rep(NA_character_, n)
  }
  tibble::tibble(
    deployid = dep,
    ptt = as.character(k$ptt),
    prg_no = suppressWarnings(as.integer(k$program_ref)),
    latitude = k$latitude,
    longitude = k$longitude,
    loc_quality = k$loc_quality,
    loc_date = k$loc_date,
    loc_type = ifelse(is.na(k$loc_date), NA_character_, "Kineis"),
    sat = k$sat,
    frequency = k$frequency,
    msg_date = k$msg_date,
    error_radius = as.integer(round(k$error_radius)),
    !!!sens,
    satellite_system = satellite_system(rep("Kineis", n)),
    raw_data = k$raw_data,
    source = rep("kineis", n),
    in_kineis = rep(NA, n)
  )
}
