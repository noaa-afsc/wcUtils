#' Read and Tidy ECDF Data File
#'
#' All ECDF data are
#' stored within a `*-ECDHistos.csv` file that is output from either the
#' Wildlife Computers Data Portal or DAP processing software. The function
#' presumes the `*-ECDHistos.csv` data file is provided as-is from these sources
#' and has not been edited. The resulting output is a nested `tibble` with one
#' row per summary period and list-columns `shallow_ecdf`, `deep_ecdf`,
#' `full_ecdf`, and `other_types`.
#'
#' Columns are described below.
#'
#' **shallow_ecdf**
#' The `shallow_ecdf` column is a list-col that contains nested S3 objects of
#' class `wcECDF` representing the portion of the water column defined as `shallow`.
#'
#' **deep_ecdf**
#' The `deep_ecdf` column is a list-col that contains nested S3 objects of class
#' `wcECDF` representing the portion of the water column defined as `deep`.
#'
#' **full_ecdf**
#' The combined ECDF for both shallow and deep regions. The resulting ECDF is
#' weighted based on the reported proportion of time spent within each region.
#' Use [to_pdf()] to convert it to a density.
#'
#' **percent_dry** and **max_dives**
#' `percent_dry` is the `PercentTime` of the `dry` row. `max_dives` is the
#' `MaxDives` value; per the Wildlife Computers spreadsheet description it is
#' repeated on the shallow and deep rows and "does not represent the number of
#' dives occurring in each depth threshold".
#'
#' **Percentiles**
#' All `Percent_##` columns present are used (## may be 20, 25, 33, 40, 50, 60,
#' 66, 80, or 100 depending on tag type); `MinDepth` is the 0th percentile.
#'
#' **other_types**
#' Rows whose `Type` is not shallow, deep, or dry (e.g. coasted, interpolated,
#' observed) are not combined; they are kept in this list-column and a warning
#' is issued.
#'
#' **ecdf_status**
#' One of `"ok"`, `"no_data"` (neither region reported), `"no_wet_time"`
#' (both regions report 0% time, typically hauled out; `full_ecdf` is an empty
#' 0-row ECDF rather than `NULL`; compare with `percent_dry`),
#' `"invalid_breaks"` (non-increasing depth breaks), or `"other_type"` (only
#' non-shallow/deep types reported). Times are UTC; `ptt` is character.
#'
#' @param ecdf_csv file path for the `*-ECDHistos.csv`
#'
#' @return A nested tibble
#' @export
#'
read_ecdf <- function(ecdf_csv) {
  .cols <- readr::cols(
    .default = readr::col_double(),
    DeployID = readr::col_character(),
    Ptt = readr::col_character(),
    Source = readr::col_character(),
    Instr = readr::col_character(),
    Start = readr::col_datetime(wc_dt_fmt),
    End = readr::col_datetime(wc_dt_fmt),
    Kind = readr::col_character(),
    Type = readr::col_character()
  )
  keys <- c("deployid", "ptt", "source", "instr", "start", "end", "kind")

  raw <- readr::read_csv(ecdf_csv, col_types = .cols, progress = FALSE) |>
    janitor::clean_names(case = "snake") |>
    dplyr::rename(deployid = "deploy_id")

  # Period-level summaries computed once on the wide data (vectorized)
  periods <- raw |>
    dplyr::summarise(
      percent_dry = sum(.data$percent_time[.data$type == "dry"], na.rm = TRUE),
      # MaxDives is repeated on shallow/deep rows; not a per-region count
      max_dives = suppressWarnings(max(
        .data$max_dives[.data$type %in% c("shallow", "deep")],
        na.rm = TRUE
      )),
      .by = dplyr::all_of(keys)
    ) |>
    dplyr::mutate(
      max_dives = ifelse(is.finite(.data$max_dives), .data$max_dives, NA_real_)
    )

  other <- raw |> dplyr::filter(!.data$type %in% c("shallow", "deep", "dry"))
  if (nrow(other) > 0) {
    cli::cli_warn(c(
      "ECD types {.val {unique(other$type)}} are not combined into {.field full_ecdf}.",
      i = "They are retained in the {.field other_types} list-column."
    ))
  }
  other_nested <- other |>
    tidyr::nest(other_types = -dplyr::all_of(keys))

  pct_cols <- grep("^percent_\\d+$", names(raw), value = TRUE)
  regions <- raw |>
    dplyr::filter(.data$type %in% c("shallow", "deep")) |>
    dplyr::select(dplyr::all_of(c(
      keys,
      "type",
      "percent_time",
      "min_depth",
      pct_cols
    ))) |>
    tidyr::pivot_longer(
      cols = dplyr::all_of(c("min_depth", pct_cols)),
      names_to = "ecd_pct",
      values_to = "depth_break"
    ) |>
    dplyr::mutate(
      ecd_pct = as.numeric(
        sub("^min_depth$", "0", sub("^percent_", "", .data$ecd_pct))
      )
    ) |>
    dplyr::arrange(
      dplyr::across(dplyr::all_of(keys)),
      .data$type,
      .data$ecd_pct
    ) |>
    tidyr::nest(data = c("percent_time", "ecd_pct", "depth_break")) |>
    tidyr::pivot_wider(names_from = "type", values_from = "data")
  for (r in c("shallow", "deep")) {
    if (!r %in% names(regions)) regions[[r]] <- list(NULL)
  }

  out <- periods |>
    dplyr::left_join(regions, by = keys) |>
    dplyr::left_join(other_nested, by = keys) |>
    dplyr::arrange(.data$deployid, .data$start)
  if (!"other_types" %in% names(out)) {
    out$other_types <- list(NULL)
  }

  out$shallow_ecdf <- lapply(out$shallow, function(x) as_ecdf("shallow", x))
  out$deep_ecdf <- lapply(out$deep, function(x) as_ecdf("deep", x))
  out$ecdf_status <- mapply(
    ecdf_status,
    out$shallow_ecdf,
    out$deep_ecdf,
    USE.NAMES = FALSE
  )
  out$ecdf_status[
    vapply(out$shallow_ecdf, is.null, TRUE) &
      vapply(out$deep_ecdf, is.null, TRUE) &
      !vapply(out$other_types, is.null, TRUE)
  ] <- "other_type"
  out$full_ecdf <- mapply(
    combine_ecdf,
    out$shallow_ecdf,
    out$deep_ecdf,
    MoreArgs = list(return = "ecdf"),
    SIMPLIFY = FALSE,
    USE.NAMES = FALSE
  )
  dplyr::select(out, -dplyr::any_of(c("shallow", "deep")))
}
