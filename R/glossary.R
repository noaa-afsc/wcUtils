#' Glossary of Wildlife Computers identifiers and conventions
#'
#' Terminology used throughout wcUtils, following the Wildlife Computers
#' Portal API whitepaper and *Spreadsheet File Descriptions*.
#'
#' @section Identifiers:
#' \describe{
#'   \item{`id`}{Data Portal unique deployment identifier (e.g.
#'     `"5329f0c7a86a2318a060f1a6"`). Required by the API (`download_deployment`,
#'     `get_locations`). Returned by [wc_get_ids()].}
#'   \item{`deployid`}{User-defined "friendly name" (`DeployID` in spreadsheets,
#'     `deploy_id` in API XML). If none is set it equals the PTT. Not
#'     guaranteed unique; may contain hyphens.}
#'   \item{`ptt`}{Argos Platform Transmitter Terminal decimal ID. Always
#'     returned as character. PTTs may be reused across deployments.}
#' }
#'
#' @section Time:
#' All date-times are POSIXct in UTC, consistent with Argos. Point events use
#' `date_time`; intervals use `start`/`end`. Spreadsheets do not record a
#' time zone.
#'
#' @section Histogram types (`hist_type` in [read_histos()]):
#' \describe{
#'   \item{`Percent`, `1Percent`}{Hourly percent of time dry (24 bins).}
#'   \item{`TwentyMinTimeline`}{72 binary 20-minute bins; **0 = dry for more
#'     than 50% of the period**. See [tidy_timelines()].}
#'   \item{`TAD`}{Time at depth. See [tidy_time_at_depth()].}
#'   \item{`DiveDepth` / `DiveMaxDepth`}{Dive maximum depth counts. See
#'     [tidy_dive_depths()].}
#'   \item{`DiveDuration`}{Dive duration counts. See [tidy_dive_durations()].}
#'   \item{`*LIMITS`}{Bin upper limits for the matching type; returned in
#'     `limits`.}
#' }
#'
#' @section Satellite systems:
#' After Kineis (CLS) data are imported into the Portal, `-All.csv` and
#' `-Locations.csv` contain both Argos-Classic and Argos-Kineis rows. Readers
#' add `satellite_system` (`"Argos"`/`"Kineis"`) so the sources can be
#' separated or de-duplicated.
#'
#' @name wc_glossary
#' @keywords documentation
NULL
