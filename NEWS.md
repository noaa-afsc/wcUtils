# wcUtils (development version)

## Argos message receptions

* New `read_rawargos()` reads `*-RawArgos.csv`, the complete record of Argos
  message copies received (including copies that failed decoding). Each row
  carries `dups` (extra identical copies folded into the row) and
  `copies = 1 + dups`; the sum is checked against the file's own message
  total. A hex `payload` is derived from the sensor bytes. Given the matching
  `*-Corrupt.csv`, copies that failed a check are flagged `corrupt`.
* `wc_get_download()` returns this as a new `rawargos` element.

## Kineis/CLS Telemetry API

* New `kineis_auth()` / `kineis_auth_clear()`: authenticate with the Kineis
  (CLS) Telemetry API using `KINEIS_USERNAME` / `KINEIS_PASSWORD`. Tokens are
  cached and renewed automatically.
* New `kineis_devices()`, `kineis_messages()` (bulk, paginated),
  `kineis_message_count()`, and `kineis_realtime()` (checkpoint polling).
* New `tidy_kineis_messages()` and `read_kineis_csv()` (Kineis portal export)
  return a common tibble schema (UTC times, 64-bit ids as character).
* New `kineis_write_wc_upload()` writes messages in the Kineis portal export
  format for manual upload to the Wildlife Computers Portal; output is
  byte-identical to a Kineis portal export.
* New `combine_argos_sources()` merges `read_allmsg()` and Kineis messages,
  matching on PTT, payload, and time (±1 s), with `source` / `in_kineis`
  provenance.
* New vignette `vignette("kineis")` covering account setup and workflow.

# wcUtils 0.3.0

## Breaking changes

* All readers return ungrouped tibbles sorted by `deployid` and time (previously
  grouped-then-converted data.frames).
* `read_ecdf()`: `deploy_id` is now `deployid`; `ptt` is character; the
  `n_dives_shallow`/`n_dives_deep` columns are replaced by a single `max_dives`.
  Per the WC spec, MaxDives is repeated on shallow/deep rows and is not a
  per-region count.
* `read_pdt()`: output columns are `deployid`, `ptt`, `date`, `duration`,
  `partial`, `bin`, `depth`, `depth_error`, `min_temp`, `max_temp`, and
  `discont` when present (previously `deploy_id`, `min_te`, `max_te`).
* `read_locs()`: `offset`, `offset_orientation`, `gpe_msd`, and `gpe_u` are numeric.
* `wc_get_download()`: raw `*-FastGPS.csv` is returned as `fastgps_raw`;
  `fastgps` and `all_locations` use the highest GPS Solver run.

## Bug fixes (consistency with WC Spreadsheet File Descriptions)

* File discovery in `wc_get_download()` matched neither real FastGPS file name
  and failed for DeployIDs containing hyphens. It now classifies files by
  suffix.
* `read_ecdf()` now handles every `Percent_##` column (including 25 and 50), not
  only a fixed set. ECD types other than shallow/deep/dry are kept in
  `other_types`, with a warning.
* `read_locs()` keeps fractional seconds (e.g. FastGPS times in X-Locations).
  A dead title-case column branch was removed; header capitalization variants
  are normalized.
* `tidy_dive_depths()` accepts the spec name `DiveMaxDepth`.

## New features

* New readers: `read_status()`, `read_minmaxdepth()`, `read_series_range()`,
  `read_sst()`. All are wired into
  `wc_get_download()`.
* `wc_get_locations()` wraps the API `get_locations` action.
* `wc_get_download(gpe3 = TRUE)` requests the default GPE3 run, and `tidy` can
  select specific outputs.
* `read_locs()` and `read_allmsg()` add `satellite_system` (`"Argos"`/`"Kineis"`).
* New `?wc_glossary` help topic covering identifiers, UTC, histogram types, and
  timeline coding.

## Deprecations

* `to_lower` (readers) and `owner` (`wc_get_download()`) never had an effect;
  using them now warns.

## Performance

* `tidy_timelines()` is about 2.6x faster and uses about 2.6x less memory
  (base `merge()` removed). The binned `tidy_*` functions share one
  implementation and use about 36% less memory. `read_ecdf()` computes period
  summaries in vectorized form instead of per-row `purrr::pluck()`.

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
