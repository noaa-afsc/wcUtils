#' Deprecated camelCase functions
#'
#' `r lifecycle::badge("deprecated")`
#'
#' wcUtils has standardised on snake_case function names. These camelCase
#' names still work (same arguments) but are soft-deprecated:
#'
#' | deprecated | use instead |
#' |---|---|
#' | `wcPOST()` | [wc_post()] |
#' | `wcGetDownload()` | [wc_get_download()] |
#' | `wcGetZip()` | [wc_get_zip()] |
#' | `wcGetIDs()` | [wc_get_ids()] |
#' | `wcGetDeployID()` | [wc_get_deploy_id()] |
#' | `wcGetPttID()` | [wc_get_ptt_id()] |
#' | `wcGetProjectIDs()` | [wc_get_project_ids()] |
#' | `wcGetRecentIDs()` | [wc_get_recent_ids()] |
#' | `wcGetCollaborators()` | [wc_get_collaborators()] |
#' | `tidyTimelines()` | [tidy_timelines()] |
#' | `tidyDiveDepths()` | [tidy_dive_depths()] |
#' | `tidyDiveDurations()` | [tidy_dive_durations()] |
#' | `tidyTimeAtDepth()` | [tidy_time_at_depth()] |
#' | `read_fastGPS()` | [read_fastgps()] |
#'
#' @name wcUtils-deprecated
#' @aliases wcPOST wcGetDownload wcGetZip wcGetIDs wcGetDeployID wcGetPttID wcGetProjectIDs wcGetRecentIDs wcGetCollaborators tidyTimelines tidyDiveDepths tidyDiveDurations tidyTimeAtDepth read_fastGPS
#' @usage NULL
#' @format NULL
#' @keywords internal
#' @export wcPOST wcGetDownload wcGetZip wcGetIDs wcGetDeployID wcGetPttID
#' @export wcGetProjectIDs wcGetRecentIDs wcGetCollaborators tidyTimelines
#' @export tidyDiveDepths tidyDiveDurations tidyTimeAtDepth read_fastGPS
NULL

wcPOST <- deprecated_alias("wcPOST", "wc_post")
wcGetDownload <- deprecated_alias("wcGetDownload", "wc_get_download")
wcGetZip <- deprecated_alias("wcGetZip", "wc_get_zip")
wcGetIDs <- deprecated_alias("wcGetIDs", "wc_get_ids")
wcGetDeployID <- deprecated_alias("wcGetDeployID", "wc_get_deploy_id")
wcGetPttID <- deprecated_alias("wcGetPttID", "wc_get_ptt_id")
wcGetProjectIDs <- deprecated_alias("wcGetProjectIDs", "wc_get_project_ids")
wcGetRecentIDs <- deprecated_alias("wcGetRecentIDs", "wc_get_recent_ids")
wcGetCollaborators <- deprecated_alias(
  "wcGetCollaborators",
  "wc_get_collaborators"
)
tidyTimelines <- deprecated_alias("tidyTimelines", "tidy_timelines")
tidyDiveDepths <- deprecated_alias("tidyDiveDepths", "tidy_dive_depths")
tidyDiveDurations <- deprecated_alias(
  "tidyDiveDurations",
  "tidy_dive_durations"
)
tidyTimeAtDepth <- deprecated_alias("tidyTimeAtDepth", "tidy_time_at_depth")
read_fastGPS <- deprecated_alias("read_fastGPS", "read_fastgps")
