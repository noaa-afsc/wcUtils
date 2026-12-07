#' wcUtils: access and tidy Wildlife Computers biologger data
#'
#' wcUtils provides access to the Wildlife Computers Data Portal API and
#' functions to parse and tidy data products (locations, behavior,
#' histograms, ECD histograms, PDTs, messages) produced by the portal or DAP.
#'
#' API keys are read from the `WCACCESSKEY` and `WCSECRETKEY` environment
#' variables (e.g. set in `~/.Renviron`) or from a JSON keyfile. See
#' [wc_post()].
#'
#' All date-times are parsed and returned in UTC, consistent with Argos.
#' Wildlife Computers spreadsheets do not record a time zone.
#'
#' @keywords internal
"_PACKAGE"

#' @importFrom rlang %||% .data :=
NULL

# Datetime orders used to parse portal/DAP timestamps
.orders <- c("dmY HMS", "Ymd HMS", "HMS dbY", "dbY HMS")
