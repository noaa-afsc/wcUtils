#' Columns shared by tidy Kineis outputs (API and portal CSV)
#' @noRd
kineis_template <- function() {
  tibble::tibble(
    ptt = character(),
    program_ref = character(),
    msg_date = as.POSIXct(character(), tz = "UTC"),
    raw_data = character(),
    bit_length = integer(),
    sensors = character(),
    loc_date = as.POSIXct(character(), tz = "UTC"),
    longitude = double(),
    latitude = double(),
    altitude = double(),
    error_radius = double(),
    loc_quality = character(),
    nb_msg = integer(),
    gps_date = as.POSIXct(character(), tz = "UTC"),
    gps_longitude = double(),
    gps_latitude = double(),
    gps_altitude = double(),
    gps_speed = double(),
    gps_heading = double(),
    device_uid = character(),
    device_msg_uid = character(),
    provider_msg_id = character(),
    msg_type = character(),
    acq_date = as.POSIXct(character(), tz = "UTC"),
    sat = character(),
    modulation = character(),
    level = double(),
    snr = double(),
    frequency = double(),
    doppler_loc_id = character(),
    doppler_revision = integer(),
    satellite_system = factor(character(), levels = c("Argos", "Kineis")),
    source = character()
  )
}

kineis_finalize <- function(df, source) {
  tmpl <- kineis_template()
  for (nm in setdiff(names(tmpl), names(df))) {
    df[[nm]] <- rep(tmpl[[nm]][NA_integer_], nrow(df))
  }
  df$satellite_system <- satellite_system(rep("Kineis", nrow(df)))
  df$source <- rep(source, nrow(df))
  df <- df[names(tmpl)]
  dplyr::arrange(tibble::as_tibble(df), .data$ptt, .data$msg_date)
}

parse_kineis_dt <- function(x) {
  x <- as.character(x)
  x[!nzchar(x)] <- NA_character_
  out <- lubridate::ymd_hms(x, tz = "UTC", quiet = TRUE)
  bad <- !is.na(x) & is.na(out)
  if (any(bad)) {
    cli::cli_warn(
      "{sum(bad)} Kineis date-time{?s} could not be parsed and are NA (e.g. {.val {x[bad][1]}})."
    )
  }
  out
}

#' Format API sensor values as the Kineis portal "Sensors" string
#'
#' The portal sorts names lexically ("SENSOR #1", "SENSOR #10", ...).
#' @noRd
kineis_sensor_string <- function(s) {
  if (is.null(s) || length(s) == 0) {
    return(NA_character_)
  }
  if (is.character(s) && length(s) == 1 && is.null(names(s))) {
    if (!nzchar(s)) {
      return(NA_character_)
    }
    # The API returns JSON object members without braces:
    # "SENSOR #1": "31","SENSOR #2": "100"
    if (startsWith(trimws(s), "\"")) {
      parsed <- tryCatch(
        jsonlite::fromJSON(paste0("{", s, "}")),
        error = function(e) NULL
      )
      if (!is.null(parsed)) {
        return(kineis_sensor_string(parsed))
      }
    }
    return(s)
  }
  s <- unlist(s)
  s <- s[order(names(s), method = "radix")]
  paste0(names(s), "=", s, collapse = ",")
}

#' Tidy Kineis Telemetry API message records
#'
#' Flattens records returned by [kineis_messages()] or [kineis_realtime()]
#' (with `tidy = FALSE`) to one row per record. The API (like the Kineis
#' portal export) can return the same message more than once, e.g. once
#' before and once after a Doppler location is computed; rows are kept as
#' returned. `ptt` is the Kineis `deviceRef`. All times are UTC. 64-bit ids
#' (`device_uid`, `device_msg_uid`, ...) are character to stay exact.
#'
#' @param records list of message records (parsed JSON).
#' @return a tibble sorted by `ptt` and `msg_date`, with `satellite_system`
#'   "Kineis" and `source` "kineis_api". Locations: `loc_date`, `longitude`,
#'   `latitude`, `error_radius`, `loc_quality` (Doppler class), `nb_msg`;
#'   GPS fields are prefixed `gps_`.
#' @export
tidy_kineis_messages <- function(records) {
  if (length(records) == 0) {
    return(kineis_finalize(kineis_template(), "kineis_api"))
  }
  chr <- function(x) if (is.null(x)) NA_character_ else as.character(x)
  num <- function(x) if (is.null(x)) NA_real_ else as.numeric(x)
  int <- function(x) if (is.null(x)) NA_integer_ else as.integer(x)
  rows <- lapply(records, function(m) {
    md <- m$kineisMetadata %||% list()
    list(
      ptt = chr(m$deviceRef),
      program_ref = chr(m$programRef),
      msg_date = chr(m$msgDatetime),
      raw_data = chr(m$rawData),
      bit_length = int(m$bitLength),
      sensors = kineis_sensor_string(m$sensors %||% m$jsonSensors),
      loc_date = chr(m$dopplerDatetime),
      longitude = num(m$dopplerLocLon),
      latitude = num(m$dopplerLocLat),
      altitude = num(m$dopplerLocAlt),
      error_radius = num(m$dopplerLocErrorRadius),
      loc_quality = chr(m$dopplerLocClass),
      nb_msg = int(m$dopplerNbMsg),
      gps_date = chr(m$gpsLocDatetime),
      gps_longitude = num(m$gpsLocLon),
      gps_latitude = num(m$gpsLocLat),
      gps_altitude = num(m$gpsLocAlt),
      gps_speed = num(m$gpsLocSpeed),
      gps_heading = num(m$gpsLocHeading),
      device_uid = chr(m$deviceUid),
      device_msg_uid = chr(m$deviceMsgUid),
      provider_msg_id = chr(m$providerMsgId),
      msg_type = chr(m$msgType),
      acq_date = chr(m$acqDatetime),
      sat = chr(md$sat),
      modulation = chr(md$mod),
      level = num(md$level),
      snr = num(md$snr),
      frequency = num(md$freq %||% m$dopplerDeviceFrequency),
      doppler_loc_id = chr(m$dopplerLocId),
      doppler_revision = int(m$dopplerRevision)
    )
  })
  df <- dplyr::bind_rows(rows)
  for (nm in c("msg_date", "loc_date", "gps_date", "acq_date")) {
    df[[nm]] <- parse_kineis_dt(df[[nm]])
  }
  kineis_finalize(df, "kineis_api")
}

#' Read a Kineis portal CSV export
#'
#' Reads the CSV downloaded manually from the Kineis portal (columns
#' `Device ID`, `Program Ref`, `Message date`, `Raw data`, `Size (bits)`,
#' `GPS ...`, `Sensors`, `Doppler ...`) into the same schema as
#' [tidy_kineis_messages()], with `source` "kineis_csv".
#'
#' @param file path to the CSV.
#' @return a tibble sorted by `ptt` and `msg_date` (UTC).
#' @export
read_kineis_csv <- function(file) {
  cols <- readr::cols(
    `Device ID` = readr::col_character(),
    `Program Ref` = readr::col_character(),
    `Message date` = readr::col_character(),
    `Raw data` = readr::col_character(),
    `Size (bits)` = readr::col_integer(),
    `GPS Date of position` = readr::col_character(),
    `GPS Longitude` = readr::col_double(),
    `GPS Latitude` = readr::col_double(),
    Sensors = readr::col_character(),
    `Doppler Date` = readr::col_character(),
    `Doppler Longitude` = readr::col_double(),
    `Doppler Latitude` = readr::col_double(),
    `Doppler Error radius` = readr::col_double(),
    `Doppler Class` = readr::col_character(),
    `Doppler Nb. Msg` = readr::col_integer()
  )
  raw <- readr::read_csv(file, col_types = cols, progress = FALSE)
  missing <- setdiff(kineis_csv_names, names(raw))
  if (length(missing) > 0) {
    cli::cli_abort(
      "{.file {file}} is missing Kineis export column{?s} {.val {missing}}."
    )
  }
  df <- tibble::tibble(
    ptt = raw$`Device ID`,
    program_ref = raw$`Program Ref`,
    msg_date = parse_kineis_dt(raw$`Message date`),
    raw_data = raw$`Raw data`,
    bit_length = raw$`Size (bits)`,
    sensors = raw$Sensors,
    loc_date = parse_kineis_dt(raw$`Doppler Date`),
    longitude = raw$`Doppler Longitude`,
    latitude = raw$`Doppler Latitude`,
    error_radius = raw$`Doppler Error radius`,
    loc_quality = raw$`Doppler Class`,
    nb_msg = raw$`Doppler Nb. Msg`,
    gps_date = parse_kineis_dt(raw$`GPS Date of position`),
    gps_longitude = raw$`GPS Longitude`,
    gps_latitude = raw$`GPS Latitude`
  )
  kineis_finalize(df, "kineis_csv")
}

kineis_csv_names <- c(
  "Device ID",
  "Program Ref",
  "Message date",
  "Raw data",
  "Size (bits)",
  "GPS Date of position",
  "GPS Longitude",
  "GPS Latitude",
  "Sensors",
  "Doppler Date",
  "Doppler Longitude",
  "Doppler Latitude",
  "Doppler Error radius",
  "Doppler Class",
  "Doppler Nb. Msg"
)

#' Write Kineis messages for upload to the Wildlife Computers Portal
#'
#' Writes a CSV in the Kineis portal export format, which the Wildlife
#' Computers Portal accepts for Kineis data import and decoding. Upload it
#' manually in the Portal (see `vignette("kineis", package = "wcUtils")`).
#'
#' Rows are written in the order given (newest first if `newest_first`).
#' Messages with a missing `ptt`, `msg_date`, or `raw_data` cannot be decoded
#' and are dropped with a warning. If `sensors` is missing it is derived from
#' `raw_data` as one value per byte (`SENSOR #1` = first byte), which is how
#' the Kineis portal export represents it.
#'
#' @param x a tibble from [kineis_messages()], [kineis_realtime()], or
#'   [read_kineis_csv()].
#' @param path output file path.
#' @param newest_first sort by `ptt` then descending `msg_date`, as in the
#'   portal export. `FALSE` keeps the row order of `x`.
#' @return `path`, invisibly.
#' @export
kineis_write_wc_upload <- function(x, path, newest_first = TRUE) {
  need <- c("ptt", "msg_date", "raw_data")
  absent <- setdiff(need, names(x))
  if (length(absent) > 0) {
    cli::cli_abort("{.arg x} is missing column{?s} {.val {absent}}.")
  }
  x <- kineis_finalize_cols(x)
  drop <- is.na(x$ptt) |
    is.na(x$msg_date) |
    is.na(x$raw_data) |
    !nzchar(x$raw_data)
  if (any(drop)) {
    cli::cli_warn(
      "Dropped {sum(drop)} row{?s} with missing {.field ptt}, {.field msg_date}, or {.field raw_data} (cannot be decoded)."
    )
    x <- x[!drop, ]
  }
  if (isTRUE(newest_first)) {
    x <- x[order(x$ptt, -as.numeric(x$msg_date)), ]
  }
  sens <- x$sensors
  sens[is.na(sens)] <- raw_to_sensor_string(x$raw_data[is.na(sens)])
  bits <- x$bit_length
  bits[is.na(bits)] <- 4L * nchar(x$raw_data[is.na(bits)])
  dt <- function(v) format(v, "%Y-%m-%d %H:%M:%S", tz = "UTC")
  num <- function(v) ifelse(is.na(v), NA_character_, format_num(v))
  out <- tibble::tibble(
    `Device ID` = x$ptt,
    `Program Ref` = x$program_ref,
    `Message date` = dt(x$msg_date),
    `Raw data` = x$raw_data,
    `Size (bits)` = as.character(bits),
    `GPS Date of position` = dt(x$gps_date),
    `GPS Longitude` = num(x$gps_longitude),
    `GPS Latitude` = num(x$gps_latitude),
    Sensors = sens,
    `Doppler Date` = dt(x$loc_date),
    `Doppler Longitude` = num(x$longitude),
    `Doppler Latitude` = num(x$latitude),
    `Doppler Error radius` = ifelse(
      is.na(x$error_radius),
      NA_character_,
      sprintf("%.1f", x$error_radius)
    ),
    `Doppler Class` = x$loc_quality,
    `Doppler Nb. Msg` = as.character(x$nb_msg)
  )
  # The API returns one record per satellite reception (ms apart); these
  # become identical lines once times are written to the second, and the
  # Kineis portal export lists them once.
  out <- out[!duplicated(out), ]
  # The Kineis portal export has a UTF-8 BOM, minimal quoting, CRLF endings
  con <- file(path, open = "wb")
  on.exit(close(con), add = TRUE)
  writeBin(as.raw(c(0xef, 0xbb, 0xbf)), con)
  writeBin(charToRaw(readr::format_csv(out, na = "", eol = "\r\n")), con)
  invisible(path)
}

kineis_finalize_cols <- function(x) {
  tmpl <- kineis_template()
  for (nm in setdiff(names(tmpl), names(x))) {
    x[[nm]] <- rep(tmpl[[nm]][NA_integer_], nrow(x))
  }
  x
}

format_num <- function(v) {
  formatC(v, digits = 15, format = "fg", flag = "") |> trimws()
}

#' One sensor value per byte of the hex payload
#' @noRd
raw_to_sensor_string <- function(hex) {
  vapply(
    hex,
    function(h) {
      if (is.na(h) || nchar(h) < 2) {
        return(NA_character_)
      }
      bytes <- strtoi(
        substring(h, seq(1, nchar(h) - 1, 2), seq(2, nchar(h), 2)),
        16L
      )
      s <- stats::setNames(bytes, paste0("SENSOR #", seq_along(bytes)))
      kineis_sensor_string(as.list(s))
    },
    character(1),
    USE.NAMES = FALSE
  )
}
