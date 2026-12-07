#' Generic reader for Wildlife Computers spreadsheets with variable columns
#'
#' Reads all columns as character, applies snake_case names, renames
#' `deploy_id` to `deployid`, keeps `ptt` as character, parses `date_cols` as
#' UTC, type-converts the remaining columns, and drops the spec's
#' "Historical. No longer applicable." location columns only when entirely
#' empty.
#' @noRd
read_wc_generic <- function(file, date_cols = character(), sort_col = NULL,
                            rename_dups = NULL) {
  df <- read_wc_chr(file)
  # Portal Status files repeat MaxDepth; the second is the spec's
  # DeploymentMaxDepth (verified against a 2024 Portal export)
  for (nm in names(rename_dups)) {
    i <- which(names(df) == nm)
    if (length(i) > 1) names(df)[i[2]] <- rename_dups[[nm]]
  }
  df <- janitor::clean_names(df)
  if ("deploy_id" %in% names(df)) {
    df <- dplyr::rename(df, deployid = "deploy_id")
  }
  historical <- intersect(
    c("location_quality", "latitude", "longitude"),
    names(df)
  )
  empty <- historical[vapply(
    df[historical],
    function(x) all(is.na(x) | x == ""),
    TRUE
  )]
  df <- dplyr::select(df, -dplyr::all_of(empty))

  protect <- intersect(
    c("deployid", "ptt", "day", "time", date_cols),
    names(df)
  )
  rest <- setdiff(names(df), protect)
  df[rest] <- suppressMessages(readr::type_convert(
    df[rest],
    col_types = readr::cols(.default = readr::col_guess()),
    na = c("", "NA"),
    guess_integer = FALSE
  ))
  # Columns empty in this file guess as logical; numeric NA is a safer default
  all_na_lgl <- vapply(df, function(x) is.logical(x) && all(is.na(x)), TRUE)
  df[all_na_lgl] <- lapply(df[all_na_lgl], as.numeric)
  for (d in intersect(date_cols, names(df))) {
    df[[d]] <- lubridate::parse_date_time(
      df[[d]],
      .orders,
      tz = "UTC",
      quiet = TRUE
    )
  }
  finalize_reader(df, sort_col)
}

#' Parse a *-Status.csv file
#'
#' Tag status messages (battery, wet/dry sensor, depth offsets, release
#' information). Columns vary by tag type. `rtc`, `received`, and
#' `release_time` are parsed as UTC. Per the Wildlife Computers spreadsheet
#' description, wet/dry sensor values above `wet_dry_threshold` indicate the
#' tag is dry.
#'
#' @param status_file path to a `*-Status.csv` file
#' @return a tibble sorted by `deployid` and `received`
#' @export
read_status <- function(status_file) {
  read_wc_generic(
    status_file,
    c("rtc", "received", "release_time"),
    "received",
    rename_dups = c(MaxDepth = "DeploymentMaxDepth")
  )
}

#' Parse a *-DDN.csv (Dry/Deep/Neither) file
#'
#' Each row classifies one hour as dry, deep, or neither, using definitions set
#' when the tag was configured. `code` is converted to a factor `disposition`
#' using the documented coding: 0 = dry, 1 = deep, 2 = neither.
#'
#' @param ddn_file path to a `*-DDN.csv` file
#' @return a tibble with `date_time` (start of the hour, UTC), `code`
#'   (integer), and `disposition` (factor: dry, deep, neither)
#' @export
read_ddn <- function(ddn_file) {
  df <- read_wc_generic(ddn_file, "date", NULL) |>
    dplyr::rename(date_time = "date")
  df$code <- as.integer(df$code)
  df$disposition <- factor(
    c("dry", "deep", "neither")[df$code + 1L],
    levels = c("dry", "deep", "neither")
  )
  finalize_reader(df, "date_time")
}

#' Parse a *-MinMaxDepth.csv file
#'
#' Minimum and maximum depth per summary period, with accuracy (m) and the
#' message source of each value.
#'
#' @param minmax_file path to a `*-MinMaxDepth.csv` file
#' @return a tibble with `date_time` (UTC) sorted by `deployid`
#' @export
read_minmaxdepth <- function(minmax_file) {
  read_wc_generic(minmax_file, "date", NULL) |>
    dplyr::rename(date_time = "date") |>
    finalize_reader("date_time")
}

#' Parse a *-Series.csv (time-series depth/temperature) file
#'
#' `Day` and `Time` are combined into `date_time` (UTC). `d_range` and
#' `a_range` give the +/- range of the depth and activity values.
#'
#' @param series_file path to a `*-Series.csv` file
#' @return a tibble sorted by `deployid` and `date_time`
#' @export
read_series <- function(series_file) {
  df <- read_wc_generic(series_file)
  df$date_time <- lubridate::parse_date_time(
    paste(df$day, df$time),
    c("dbY HMS", "dmY HMS"),
    tz = "UTC",
    quiet = TRUE
  )
  df <- dplyr::relocate(df, "date_time", .after = "time") |>
    dplyr::select(-"day", -"time")
  finalize_reader(df, "date_time")
}

#' Parse a *-SeriesRange.csv file
#'
#' Companion to `*-Series.csv`: minimum/maximum depth and temperature and
#' summarized activity per period. Values come from higher-rate sampling and
#' may not appear in the Series file.
#'
#' @param range_file path to a `*-SeriesRange.csv` file
#' @return a tibble with `start`/`end` (UTC) sorted by `deployid` and `start`
#' @export
read_series_range <- function(range_file) {
  read_wc_generic(range_file, c("start", "end"), "start")
}

#' Parse a *-SST.csv (sea surface temperature) file
#'
#' @param sst_file path to a `*-SST.csv` file
#' @return a tibble with `date_time` (UTC) sorted by `deployid`
#' @export
read_sst <- function(sst_file) {
  read_wc_generic(sst_file, "date", NULL) |>
    dplyr::rename(date_time = "date") |>
    finalize_reader("date_time")
}

#' Read a WC CSV with all columns as character
#'
#' Some Portal exports (e.g. PDTs) have rows narrower or wider than the
#' header, where the extra fields are empty. readr then folds the surplus into
#' the last column (e.g. ",,,,,"). That residue is set to `NA`. Any other
#' parsing problem, or surplus fields that contain data, still warns.
#' @noRd
read_wc_chr <- function(file) {
  df <- withCallingHandlers(
    readr::read_csv(
      file,
      col_types = readr::cols(.default = readr::col_character()),
      name_repair = "minimal",
      progress = FALSE
    ),
    warning = function(w) {
      if (grepl("parsing issues", conditionMessage(w))) {
        invokeRestart("muffleWarning")
      }
    }
  )
  probs <- readr::problems(df)
  n <- ncol(df)
  if (n > 0) {
    last <- df[[n]]
    resid <- !is.na(last) & grepl("^[^,]*,[,]*$", last)
    last[resid] <- sub(",+$", "", last[resid])
    last[!is.na(last) & last == ""] <- NA
    df[[n]] <- last
    lossy <- !is.na(df[[n]]) & grepl(",", df[[n]])
  } else {
    lossy <- logical()
  }
  width_only <- grepl("columns$", probs$expected)
  if (any(!width_only) || any(lossy)) {
    cli::cli_warn(c(
      "Parsing problems in {.file {basename(file)}}.",
      i = "Inspect with {.code readr::problems(readr::read_csv(file))}."
    ))
  }
  attr(df, "problems") <- NULL
  df
}
