#' Hexadecimal payload string from per-byte columns
#'
#' @param df data frame holding one integer column per payload byte
#' @param cols names of the byte columns, in order
#' @return character vector; lower-case hex, no separators. Empty (`NA`)
#'   bytes (beyond the message length) are omitted.
#' @noRd
payload_hex <- function(df, cols) {
  bytes <- lapply(df[cols], function(x) {
    v <- suppressWarnings(as.integer(x))
    ifelse(is.na(v), "", sprintf("%02x", v))
  })
  out <- do.call(paste0, unname(bytes))
  out[out == ""] <- NA_character_
  out
}

#' Parse a *-Corrupt.csv file
#'
#' Argos messages that were received but failed a check (CRC, length, type or
#' timestamp). Each row is one message copy; a copy heard with more than one
#' location solution can appear on more than one row.
#'
#' @param corrupt_file path to a `*-Corrupt.csv` file
#' @return a tibble with `deployid`, `ptt`, `msg_date` (UTC), `reason`, and
#'   `payload` (hex), sorted by `deployid` and `msg_date`
#' @noRd
read_corrupt <- function(corrupt_file) {
  df <- read_wc_chr(corrupt_file)
  byte_cols <- grep("^Byte \\d+$", names(df), value = TRUE)
  tibble::tibble(
    deployid = df[["DeployID"]],
    ptt = df[["Ptt"]],
    msg_date = lubridate::parse_date_time(
      df[["Date"]],
      c("HMS dmY", "HMS dmy"),
      tz = "UTC",
      quiet = TRUE
    ),
    reason = df[["Reason"]],
    payload = payload_hex(df, byte_cols)
  ) |>
    finalize_reader("msg_date")
}

#' Parse a *-RawArgos.csv file
#'
#' Every Argos message copy received for a tag, whether or not it passed the
#' Portal's decoding checks. This is the most complete record of Argos
#' receptions; `*-All.csv` holds only decoded messages that have a location.
#'
#' Each row is one received message. `dups` is the number of additional,
#' identical copies that the Portal folded into the row, so the number of
#' copies received is `copies = 1 + dups`. The file ends with a totals block
#' (`PTT,Diags,Passes,Msgs`); its message total is returned as the
#' `total_msgs` attribute, equals `sum(copies)`, and is checked (a mismatch
#' warns). The file has no DeployID column, so none is returned; callers
#' attach it from the deployment.
#'
#' When `corrupt_file` is supplied, a copy whose message time and payload
#' appear in `*-Corrupt.csv` is flagged `corrupt = TRUE` (`corrupt_reason`
#' holds the reason). Without it `corrupt` is `NA`: unknown, not intact.
#'
#' @param rawargos_file path to a `*-RawArgos.csv` file
#' @param corrupt_file optional path to the matching `*-Corrupt.csv` file
#' @return a tibble sorted by `msg_date` with columns `ptt`, `prog_no`,
#'   `satellite`, `loc_class`, `pass`, `pass_date`, `msg_date` (UTC),
#'   `latitude`, `longitude`, `frequency`, `power`, `iq`, `dups`, `copies`,
#'   `len` (payload bytes), `payload` (hex), `corrupt`, `corrupt_reason`.
#'   Attributes: `total_msgs`, `total_passes`.
#' @export
read_rawargos <- function(rawargos_file, corrupt_file = NULL) {
  df <- read_wc_chr(rawargos_file)
  marker <- which(df[["Prog"]] %in% "PTT")
  total_msgs <- NA_integer_
  total_passes <- NA_integer_
  if (length(marker) > 0) {
    first <- marker[[1]]
    totals <- df[first + 1, , drop = FALSE]
    total_passes <- suppressWarnings(as.integer(totals[["Len"]]))
    total_msgs <- suppressWarnings(as.integer(totals[["Satellite"]]))
    df <- df[seq_len(first - 1), , drop = FALSE]
  }
  int <- function(x) suppressWarnings(as.integer(x))
  num <- function(x) suppressWarnings(as.numeric(x))
  when <- function(d, t) {
    lubridate::parse_date_time(
      paste(d, t),
      "dmY HMS",
      tz = "UTC",
      quiet = TRUE
    )
  }
  sensor_cols <- grep("^SENSOR #\\d+$", names(df), value = TRUE)
  out <- tibble::tibble(
    ptt = df[["PTT"]],
    prog_no = int(df[["Prog"]]),
    satellite = df[["Satellite"]],
    loc_class = df[["Class"]],
    pass = int(df[["Pass"]]),
    pass_date = when(df[["PassDate"]], df[["PassTime"]]),
    msg_date = when(df[["MsgDate"]], df[["MsgTime"]]),
    latitude = num(df[["Latitude"]]),
    longitude = num(df[["Longitude"]]),
    frequency = num(df[["Frequency"]]),
    power = int(df[["Power"]]),
    iq = int(df[["IQ"]]),
    dups = int(df[["Dups"]]),
    len = int(df[["Len"]]),
    payload = payload_hex(df, sensor_cols)
  )
  # A blank Dups means no folded duplicates.
  out$dups[is.na(out$dups)] <- 0L
  out$copies <- 1L + out$dups
  out$corrupt <- NA
  out$corrupt_reason <- NA_character_
  if (!is.null(corrupt_file)) {
    bad <- read_corrupt(corrupt_file)
    key <- function(t, p) paste(format(t, "%Y-%m-%d %H:%M:%S"), p)
    bad <- bad[!duplicated(key(bad$msg_date, bad$payload)), ]
    hit <- match(key(out$msg_date, out$payload), key(bad$msg_date, bad$payload))
    out$corrupt <- !is.na(hit)
    out$corrupt_reason <- bad$reason[hit]
  }
  out <- finalize_reader(
    dplyr::relocate(out, "copies", .after = "dups"),
    NULL
  )
  out <- out[order(out$msg_date), ]
  if (!is.na(total_msgs) && sum(out$copies) != total_msgs) {
    cli::cli_warn(c(
      "RawArgos message copies do not match the file's own total.",
      i = "Summed {.code 1 + dups} = {sum(out$copies)}; file total = {total_msgs}."
    ))
  }
  attr(out, "total_msgs") <- total_msgs
  attr(out, "total_passes") <- total_passes
  out
}
