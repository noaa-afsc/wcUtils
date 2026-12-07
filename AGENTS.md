# wcUtils: access and tidy Wildlife Computers biologger data

## Purpose
R access to the Wildlife Computers (WC) Data Portal API, plus readers and tidiers for portal/DAP CSV products. Small user base and used in critical workflows: preserve behavior; any change must come with tests.

## Current state (v0.3.0, dev branch; R CMD check clean, 204 tests; live API verified 2026-12-07)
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
- Kineis de-dup key: PTT + message datetime (±1 s) + satellite.

## TODO
1. Phase 6: Kineis/CLS API (`inst/api_docs/openapi.json`: `/telemetry/api/v1/retrieve-bulk|realtime|device-list`; JWT/OpenID auth). Map to the `read_allmsg` schema; add `combine_argos_sources()` with provenance. Enter Plan mode first.
2. Meaning of ECD Type `coasted`/`interpolated`/`observed`: unknown. Currently kept in `other_types` and not modeled.
3. Move `data-raw/deployments` to GCS; write a getting-started vignette (key setup, download workflow).
4. Optional: migrate httr → httr2; add a pkgdown site; readers for Argos/RawArgos/Corrupt (QA).

## Live API testing
- Keys are in the R session env (`WCACCESSKEY`/`WCSECRETKEY`); only check `nzchar()`, never print them. Read-only actions only (never `update_deployment`).
- Test deployments (both returned by a `HF2024_1015` deploy_id search):
  - PTT 264697, `HF2024_1015_22U3184`, id `66495c4617e84813dcd50860`: ECDHistos, PDTs, SST, SeriesRange, Status, FastGPS.
  - PTT 174814, `HF2024_1015_17U2932`, id `66495c4517e84813dcd50857`: SPOT6 with no pressure sensor, so only locations + hourly Percent dry timelines are meaningful. Its MinMaxDepth file is a Portal artifact, not depth data.
  - PTT 264709, `PL2024_1010_22U3198`, id `66417b8217e84813dcd27ad8`: SPLASH on a different seal. ECDHistos, PDTs, FastGPS (780/785 solved), SST, Status; Percent timelines; no SeriesRange. Status MaxDepth is empty in the source.

## Resources
- Spreadsheet field spec: https://static.wildlifecomputers.com/Spreadsheet-File-Descriptions-4.pdf (authoritative for columns).
- Portal guide: https://static.wildlifecomputers.com/Portal-and-Tag-Agent-User-Guide-2.pdf
- Kineis integration guide: https://static.wildlifecomputers.com/Kineis-Data-Integration-Quick-Guide.pdf
- Portal API: `inst/api_docs/Portal_API_Whitepaper.txt`. Actions: get_deployments (owner_id, ptt_decimal), download_deployment (flags=gpe3), get_locations, get_collaborators, update_deployment.
- Kineis/CLS API: `inst/api_docs/openapi.json`.
