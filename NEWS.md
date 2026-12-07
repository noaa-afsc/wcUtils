# wcUtils 0.2.0

## Breaking changes and deprecations

* All exported functions now use snake_case names (`wc_post()`, `wc_get_download()`,
  `wc_get_zip()`, `wc_get_ids()`, `wc_get_deploy_id()`, `wc_get_ptt_id()`,
  `wc_get_project_ids()`, `wc_get_recent_ids()`, `wc_get_collaborators()`,
  `tidy_timelines()`, `tidy_dive_depths()`, `tidy_dive_durations()`,
  `tidy_time_at_depth()`, `read_fastgps()`). The camelCase names still work
  but are soft-deprecated.
* `fixCSV()` was removed. The `fix_csv` argument on the readers is deprecated
  and ignored with a warning.
* Requires R >= 4.1. magrittr is no longer a dependency; the package uses the
  base pipe internally.
* Raw deployment folders moved out of `inst/` into the buildignored `data-raw/`.

## Bug fixes

* `drop_deep_zero()` no longer returns zero rows when there is no 0 m break.
* `drop_ecd_duplicates()` keeps the max `ecd_prop` for each `depth_break`,
  instead of dropping rows across all duplicate groups.
* `combine_ecdf()` handles deep-only or shallow-only periods. When both regions
  have 0% time (e.g. haulout), it returns a 0-row ECDF rather than NULL.
* `read_ecdf()` gains `ecdf_status` (`"ok"`, `"no_wet_time"`, `"no_data"`,
  `"invalid_breaks"`).
* `smooth_ecdf()` now actually clamps predictions to `[0, 1]`.
* `wc_get_zip()` now uses the correct secret key environment variable and
  keyfile field.
* `wc_get_deploy_id()` and `wc_get_ptt_id()` work with `xml_document` input
  and with zero matches, and return UTC times.
* `read_pdt()` is exported (previously `.orders` was exported by mistake).

## New features

* `read_haulout()` parses `*-Haulout.csv`, and `wc_get_download()` reads it.
* Shared API layer: key resolution (empty env vars are treated as missing),
  HTTPS, retry with backoff, HTTP status errors, bounded retries for corrupt
  zips, and temp-file cleanup.
* `wc_get_collaborators()` is exported and documented.
