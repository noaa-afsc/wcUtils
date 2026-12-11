# wcUtils: access and tidy Wildlife Computers biologger data

## Purpose
R access to the Wildlife Computers (WC) Data Portal API and the Kineis/CLS Telemetry API, plus readers and tidiers for portal/DAP CSV products. Small user base and used in critical workflows: preserve behavior; any change must come with tests.

## Current state (v0.3.0 + Kineis layer, dev branch; R CMD check clean, 355 expectations; WC live API verified 2026-12-07)
- API layer (`R/wc_api.R`):
  - `wc_keys()`: env vars `WCACCESSKEY`/`WCSECRETKEY` or a JSON keyfile; `""` counts as missing.
  - `wc_request()`: httr RETRY, HTTPS, typed errors (`wcUtils_http_error`).
  - `wc_download_zip()`: bounded retry when the zip is corrupt.
  - Endpoint overridable via `options(wcUtils.base_url=)`.
- Exports are snake_case. camelCase names are soft-deprecated aliases (`R/zzz-deprecated.R`, `deprecated_alias()`).
- `wc_get_download()` → `classify_wc_file()` (matches file-name suffix; hyphenated DeployIDs OK; picks highest run X for `-X-FastGPS`/`-X-Locations`) → `wc_readers()`. The `tidy` arg accepts TRUE, FALSE, or a vector of output names.
- Readers return ungrouped tibbles sorted by `deployid` and time (`finalize_reader()`).
  - Variable-column files (Status, MinMaxDepth, SeriesRange, SST) use `read_wc_generic()`.
  - `tidy_dive_depths()`, `tidy_dive_durations()`, and `tidy_time_at_depth()` share `tidy_binned_histo()`.
- Shared formats live in `R/utils-formats.R`: `wc_dt_fmt` (`%OS`, keeps fractional seconds), `argos_dt_fmt`, `rep_col_spec()`, `normalize_wc_names()`, `satellite_system()`. `.orders` is in `R/wcUtils.R`.
- Tests:
  - Characterization snapshots (`df_signature()`) in `tests/testthat/_snaps`. Update them only for intentional changes, and verify old vs new values first.
  - Fixtures in `tests/testthat/fixtures`. `synthetic-*` files are built from spec headers. `264697-*` / `HF2024_*` are trimmed real files from a 2024 Portal export (`test-real-2024.R`). Trim ECDHistos at period boundaries (3 rows/period).
- Raw deployments are in `data-raw/` (buildignored; GCS move pending). `dev/bench.R` and `dev/bench-notes.md` hold the performance baseline.

## Confirmed domain facts (do not re-derive)
- All times are UTC (consistent with Argos).
- TwentyMinTimeline bin 0 = dry >50% of the 20 min → `percent_dry` 100. It is a majority classification, not a measured percentage. Pinned by a test.
- ECD MaxDives is repeated on shallow/deep rows and is not a per-region count → single `max_dives` column.
- combine_ecdf: F = w1·F_s on shallow depths, w1 + w2·F_d on deep, with w_i = p_i/(p_s+p_d).
  - One region absent or at 0% → return the other, unweighted.
  - Both at 0% (haulout) → 0-row ECDF, `ecdf_status = "no_wet_time"`.
  - Both absent → NULL.
- drop_ecd_duplicates keeps the max `ecd_prop` per `depth_break`.
- After Kineis import, Portal `-All.csv` (`Loc. type`) and `-Locations.csv` (`Type`) contain both "Argos" and "Kineis" rows → `satellite_system` column.
- 2024 Portal export quirks (handled):
  - FastGPS header is on line 1 (older exports had 3 blank lines first); extra columns `50CI`, `95CI`, `R95`.
  - PDT rows are ragged (trailing empty fields) → `read_wc_chr()`.
  - Status repeats `MaxDepth`; the second one = `deployment_max_depth`.
  - ECD deep `MinDepth` is blank, so deep points shallower than the last shallow break are dropped in `combine_ecdf`.
- `-All.csv` rows without a location have `loc_type` NA, so `satellite_system` is NA (expected).
- ID terms: `id` = Portal deployment id (used by the API); `deployid` = user friendly name (may contain hyphens); `ptt` = Argos PTT, always character.

## Decisions
- Distribution: GitHub/r-universe only (not CRAN).
- fixCSV removed (GPL licensing); the `fix_csv` arg is deprecated.
- Raw data → GCS bucket; package keeps only small fixtures. Data is not restricted.
- Kineis de-dup key: PTT + hex payload + |Δt| ≤ 1 s (satellite not used: WC labels Kineis-received messages with Argos sat codes).
- Kineis credentials: env vars only (no keyring).
- Kineis → WC upload stays manual (no WC upload API).

## Kineis layer (R/kineis_*.R, R/combine_argos_sources.R, test-kineis.R, vignettes/kineis.Rmd)
- Exports: `kineis_auth()`/`_clear()`, `kineis_devices()`, `kineis_messages()` (bulk, cursor pagination, `max_pages` warn), `kineis_message_count()`, `kineis_realtime()` (checkpoint attr, chr), `tidy_kineis_messages()`, `read_kineis_csv()`, `kineis_write_wc_upload()`, `combine_argos_sources()`.
- Auth: OpenID password grant (client `api-telemetry`); token cached in `.kineis_cache`, refresh-token renewal; 401 → re-auth once; 403 hint names roles. Mock points: `kineis_http_token()`, `kineis_http_post()`. URLs: `options(wcUtils.kineis_auth_url=, wcUtils.kineis_base_url=)`.
- Tidy schema = `kineis_template()`; 64-bit ids chr (`bigint_as_char`); `source` = kineis_api|kineis_csv.
- Upload writer is byte-identical to the Kineis portal export (BOM, CRLF, minimal quoting, newest first); fixture `kineis-264702-export.csv` (35 rows). Missing sensors/bit length derived from `raw_data`.
- Rows without a location carry sensor data and must never be dropped (pinned by test). Writer drops only rows lacking ptt/msg_date/raw_data, with a warning.
- Export facts: Sensors = one value per payload byte, names sorted lexically; a message appears once without and once with each Doppler location (11/35 rows no location; 22:54:33 only without).
- `combine_argos_sources()`: WC `sensor_number_01..31` = payload bytes; keeps WC rows (`in_kineis` flag), adds unmatched Kineis rows (`source = "kineis"`), collapses Kineis receptions of one transmission (same PTT+payload, Δt ≤ tolerance) preferring a located row.
- Live API facts (verified 2026-12-08, 264702 device_uid 73420, 116 devices on account):
  - API returns one record per satellite reception: KIN* sats and Argos sats (MC, CS, O3, MB) for the same transmission, ms apart, different `device_msg_uid`.
  - `msgDatetime` has ms and no `Z` (UTC); export truncates to seconds.
  - `sensors` is brace-less JSON (`"SENSOR #1": "31",...`) → converted to portal format; values equal payload bytes.
  - Bulk returns the latest Doppler revision for every record, so no location-less rows; the export snapshot had older revisions and 11 rows without a location. Doppler values (class, nb_msg, error radius) can differ from an earlier export.
  - API has messages acquired after the export (7 extra); all 25 export messages are in the API.
  - Writer de-dups identical output lines (multi-sat receptions).
  - Real fixture: `kineis-264702-bulk.json` (19 records, 22:44–22:57).

## TODO
1. Kineis: live API verified 2026-12-08. Remaining: confirm the WC Portal accepts a file written from API data (user action).
2. Meaning of ECD Type `coasted`/`interpolated`/`observed`: unknown. Currently kept in `other_types` and not modeled.
3. Move `data-raw/deployments` to GCS; write a getting-started vignette (key setup, download workflow).
4. Optional: migrate httr → httr2; add a pkgdown site; readers for Argos/RawArgos/Corrupt (QA).

## Live API testing
- Keys are in the R session env (`WCACCESSKEY`/`WCSECRETKEY`; later `KINEIS_*`); only check `nzchar()`, never print them. Read-only actions only (never `update_deployment`).
- PTT 264702 (Kineis test tag, prg 522): WC id `6b165d1317e84815b46a685c` (2026-12-07; older 2024 record id `6660fdd2...` also exists).
- Test deployments (both returned by a `HF2024_1015` deploy_id search):
  - PTT 264697, `HF2024_1015_22U3184`, id `66495c4617e84813dcd50860`: ECDHistos, PDTs, SST, SeriesRange, Status, FastGPS.
  - PTT 174814, `HF2024_1015_17U2932`, id `66495c4517e84813dcd50857`: SPOT6 with no pressure sensor, so only locations + hourly Percent dry timelines are meaningful. Its MinMaxDepth file is a Portal artifact, not depth data.
  - PTT 264709, `PL2024_1010_22U3198`, id `66417b8217e84813dcd27ad8`: SPLASH on a different seal. ECDHistos, PDTs, FastGPS (780/785 solved), SST, Status; Percent timelines; no SeriesRange. Status MaxDepth is empty in the source.

## Resources
- Spreadsheet field spec: https://static.wildlifecomputers.com/Spreadsheet-File-Descriptions-4.pdf (authoritative for columns).
- Portal guide: https://static.wildlifecomputers.com/Portal-and-Tag-Agent-User-Guide-2.pdf
- Kineis integration guide: https://static.wildlifecomputers.com/Kineis-Data-Integration-Quick-Guide.pdf
- Portal API: `inst/api_docs/Portal_API_Whitepaper.txt`. Actions: get_deployments (owner_id, ptt_decimal), download_deployment (flags=gpe3), get_locations, get_collaborators, update_deployment.
- Kineis docs (`inst/api_docs/`): `openapi.json`, `kineis_example_scripts/`, `API-Telemetry UserManual-v1.4.pdf`, postman collection, `264702_kineis_demo_export.csv`.
