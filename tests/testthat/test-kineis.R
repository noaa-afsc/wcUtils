fixture_json <- function(name) {
  readChar(test_path("fixtures", name), file.size(test_path("fixtures", name)))
}

fake_json_response <- function(status = 200, body = "{}") {
  structure(
    list(
      status_code = status,
      content = charToRaw(body),
      url = "https://example.org/telemetry",
      headers = list(`content-type` = "application/json")
    ),
    class = "response"
  )
}

token_body <- function(expires_in = 300) {
  sprintf(
    '{"access_token":"tok-%s","expires_in":%d,"refresh_token":"ref","refresh_expires_in":1800}',
    format(Sys.time(), "%OS6"),
    expires_in
  )
}

local_kineis_creds <- function(env = parent.frame()) {
  withr::local_envvar(
    KINEIS_USERNAME = "user",
    KINEIS_PASSWORD = "pw",
    .local_envir = env
  )
  kineis_auth_clear()
  withr::defer(kineis_auth_clear(), envir = env)
}

# ---- auth -------------------------------------------------------------------

test_that("missing or empty credentials give a typed error", {
  withr::local_envvar(KINEIS_USERNAME = "", KINEIS_PASSWORD = "")
  expect_error(kineis_token(), class = "wcUtils_kineis_auth_error")
  expect_error(kineis_token(), "KINEIS_USERNAME")
})

test_that("password grant uses client api-telemetry and the token is cached", {
  local_kineis_creds()
  calls <- list()
  local_mocked_bindings(kineis_http_token = function(form) {
    calls[[length(calls) + 1]] <<- form
    fake_json_response(200, token_body())
  })
  t1 <- kineis_token()
  t2 <- kineis_token()
  expect_identical(t1, t2)
  expect_length(calls, 1)
  expect_equal(calls[[1]]$grant_type, "password")
  expect_equal(calls[[1]]$client_id, "api-telemetry")
  expect_equal(calls[[1]]$username, "user")
})

test_that("expired token is refreshed with the refresh token", {
  local_kineis_creds()
  grants <- character()
  local_mocked_bindings(kineis_http_token = function(form) {
    grants <<- c(grants, form$grant_type)
    # expires_in 0 -> already expired (30 s margin)
    fake_json_response(200, token_body(expires_in = 0))
  })
  kineis_token()
  kineis_token()
  expect_equal(grants, c("password", "refresh_token"))
})

test_that("rejected credentials error without echoing the password", {
  local_kineis_creds()
  local_mocked_bindings(kineis_http_token = function(form) {
    fake_json_response(
      401,
      '{"error":"invalid_grant","error_description":"Invalid user credentials"}'
    )
  })
  err <- expect_error(kineis_token(), class = "wcUtils_kineis_auth_error")
  expect_match(conditionMessage(err), "Invalid user credentials")
  expect_no_match(conditionMessage(err), "pw")
})

# ---- requests ---------------------------------------------------------------

test_that("a 401 clears the token and retries once", {
  local_kineis_creds()
  local_mocked_bindings(kineis_http_token = function(form) {
    fake_json_response(200, token_body())
  })
  n <- 0
  local_mocked_bindings(kineis_http_post = function(
    endpoint,
    body,
    token,
    ...
  ) {
    n <<- n + 1
    if (n == 1) {
      fake_json_response(401, "{}")
    } else {
      fake_json_response(200, fixture_json("kineis-devices.json"))
    }
  })
  expect_no_error(kineis_devices())
  expect_equal(n, 2)
})

test_that("HTTP errors are typed and mention roles on 403", {
  local_kineis_creds()
  local_mocked_bindings(kineis_http_token = function(form) {
    fake_json_response(200, token_body())
  })
  local_mocked_bindings(kineis_http_post = function(...) {
    fake_json_response(
      403,
      '{"origin":"x","type":"x","code":"x","msg":"Forbidden"}'
    )
  })
  err <- expect_error(
    kineis_messages(from = "2026-12-01"),
    class = "wcUtils_kineis_http_error"
  )
  expect_match(conditionMessage(err), "api_telemetry_bulk")
})

test_that("kineis_messages builds the request and follows pagination", {
  local_kineis_creds()
  local_mocked_bindings(kineis_http_token = function(form) {
    fake_json_response(200, token_body())
  })
  bodies <- list()
  local_mocked_bindings(kineis_http_post = function(
    endpoint,
    body,
    token,
    ...
  ) {
    expect_equal(endpoint, "retrieve-bulk")
    bodies[[length(bodies) + 1]] <<- jsonlite::fromJSON(body)
    page <- if (length(bodies) == 1) {
      "kineis-bulk-page1.json"
    } else {
      "kineis-bulk-page2.json"
    }
    fake_json_response(200, fixture_json(page))
  })
  x <- kineis_messages(
    ptt = 264702,
    from = as.Date("2026-12-07"),
    to = "2026-12-08 00:00:00"
  )
  expect_length(bodies, 2)
  expect_equal(bodies[[1]]$deviceRefs, "264702")
  expect_equal(bodies[[1]]$fromDatetime, "2026-12-07T00:00:00.000Z")
  expect_equal(bodies[[1]]$toDatetime, "2026-12-08T00:00:00.000Z")
  expect_true(bodies[[1]]$retrieveRawData)
  expect_null(bodies[[1]]$pagination$after)
  expect_equal(bodies[[2]]$pagination$after, "1")
  expect_equal(nrow(x), 2)
})

test_that("pagination stops at max_pages with a warning", {
  local_kineis_creds()
  local_mocked_bindings(kineis_http_token = function(form) {
    fake_json_response(200, token_body())
  })
  local_mocked_bindings(kineis_http_post = function(...) {
    fake_json_response(200, fixture_json("kineis-bulk-page1.json"))
  })
  expect_warning(
    x <- kineis_messages(from = "2026-12-07", max_pages = 3),
    "incomplete"
  )
  expect_equal(nrow(x), 3)
})

test_that("bad date input errors clearly", {
  expect_error(kineis_datetime("not a date"), "POSIXct")
  expect_error(kineis_datetime(c("2026-01-01", "2026-01-02")), "single")
})

test_that("realtime returns the new checkpoint exactly", {
  local_kineis_creds()
  local_mocked_bindings(kineis_http_token = function(form) {
    fake_json_response(200, token_body())
  })
  sent <- NULL
  local_mocked_bindings(kineis_http_post = function(
    endpoint,
    body,
    token,
    ...
  ) {
    sent <<- body
    fake_json_response(200, '{"checkpoint":9007199254740993,"contents":[]}')
  })
  x <- kineis_realtime(checkpoint = "9007199254740991")
  expect_equal(attr(x, "checkpoint"), "9007199254740993")
  expect_match(sent, '"fromCheckpoint":9007199254740991')
  expect_equal(nrow(x), 0)
})

# ---- tidy -------------------------------------------------------------------

test_that("tidy_kineis_messages flattens records; ids stay exact", {
  recs <- c(
    jsonlite::fromJSON(
      fixture_json("kineis-bulk-page1.json"),
      simplifyVector = FALSE,
      bigint_as_char = TRUE
    )$contents,
    jsonlite::fromJSON(
      fixture_json("kineis-bulk-page2.json"),
      simplifyVector = FALSE,
      bigint_as_char = TRUE
    )$contents
  )
  x <- tidy_kineis_messages(recs)
  expect_equal(names(x), names(kineis_template()))
  expect_equal(x$device_msg_uid, c("59220647342112783", "59220647342112784"))
  expect_equal(x$provider_msg_id[1], "1229782859166781441")
  expect_equal(x$msg_date[1], as.POSIXct("2026-12-07 22:19:15", tz = "UTC"))
  expect_equal(attr(x$msg_date, "tzone"), "UTC")
  expect_equal(x$loc_quality, c("0", NA))
  expect_equal(x$gps_latitude, c(NA, 57.2))
  expect_equal(x$sensors[2], "SENSOR #1=31,SENSOR #2=100,SENSOR #3=30")
  expect_equal(as.character(x$satellite_system), c("Kineis", "Kineis"))
  expect_equal(x$source, c("kineis_api", "kineis_api"))
})

test_that("empty responses give a 0-row tibble with the full schema", {
  x <- tidy_kineis_messages(list())
  expect_equal(nrow(x), 0)
  expect_equal(names(x), names(kineis_template()))
})

test_that("kineis_devices parses the device list", {
  d <- tidy_kineis_devices(
    jsonlite::fromJSON(
      fixture_json("kineis-devices.json"),
      simplifyVector = FALSE,
      bigint_as_char = TRUE
    )$contents
  )
  expect_equal(d$ptt, c("264702", "264709"))
  expect_equal(d$modems[[1]]$modem_type, "KIM")
  expect_equal(nrow(d$modems[[2]]), 0)
})

# ---- portal CSV and WC upload file -----------------------------------------

test_that("read_kineis_csv reads a Kineis portal export", {
  x <- read_kineis_csv(test_path("fixtures", "kineis-264702-export.csv"))
  expect_equal(nrow(x), 35)
  expect_true(all(x$ptt == "264702"))
  expect_equal(sum(!is.na(x$loc_date)), 24)
  expect_equal(
    range(x$msg_date),
    as.POSIXct(c("2026-12-07 22:19:15", "2026-12-07 23:03:33"), tz = "UTC")
  )
  expect_snapshot_value(df_signature(x), style = "json2")
})

test_that("WC upload file reproduces the Kineis portal export byte for byte", {
  src <- test_path("fixtures", "kineis-264702-export.csv")
  out <- withr::local_tempfile(fileext = ".csv")
  kineis_write_wc_upload(read_kineis_csv(src), out)
  expect_identical(unname(tools::md5sum(out)), unname(tools::md5sum(src)))
})

test_that("Sensors are derived from raw_data bytes when absent", {
  x <- read_kineis_csv(test_path("fixtures", "kineis-264702-export.csv"))
  expect_equal(raw_to_sensor_string(x$raw_data), x$sensors)
  x$sensors <- NA_character_
  x$bit_length <- NA_integer_
  out <- withr::local_tempfile(fileext = ".csv")
  kineis_write_wc_upload(x, out)
  back <- read_kineis_csv(out)
  expect_equal(
    back$sensors,
    raw_to_sensor_string(back$raw_data)
  )
  expect_false(anyNA(back$sensors))
  expect_true(all(back$bit_length == 4L * nchar(back$raw_data)))
})

test_that("rows that cannot be decoded are dropped with a warning", {
  x <- read_kineis_csv(test_path("fixtures", "kineis-264702-export.csv"))
  x$raw_data[1:2] <- NA
  out <- withr::local_tempfile(fileext = ".csv")
  expect_warning(kineis_write_wc_upload(x, out), "Dropped 2 rows")
  expect_equal(nrow(read_kineis_csv(out)), 33)
})

# ---- combine ----------------------------------------------------------------

test_that("messages without a location are kept with their sensor data", {
  x <- read_kineis_csv(test_path("fixtures", "kineis-264702-export.csv"))
  noloc <- x[is.na(x$loc_date), ]
  expect_equal(nrow(noloc), 11)
  expect_false(anyNA(noloc$sensors))
  expect_false(anyNA(noloc$raw_data))

  out <- withr::local_tempfile(fileext = ".csv")
  kineis_write_wc_upload(x, out)
  back <- read_kineis_csv(out)
  expect_equal(sum(is.na(back$loc_date)), 11)

  # 22:54:33 is only ever reported without a Doppler location
  cb <- suppressMessages(combine_argos_sources(NULL, x))
  r <- cb[cb$msg_date == as.POSIXct("2026-12-07 22:54:33", tz = "UTC"), ]
  expect_equal(nrow(r), 1)
  expect_true(is.na(r$loc_type))
  expect_equal(
    c(r$sensor_number_01, r$sensor_number_02, r$sensor_number_03),
    c(31L, 100L, 30L)
  )
})

wc_from_kineis <- function(k, shift = 1) {
  k <- k[!duplicated(paste(k$msg_date, k$raw_data)), ]
  bytes <- lapply(k$raw_data, function(h) {
    strtoi(substring(h, seq(1, nchar(h) - 1, 2), seq(2, nchar(h), 2)), 16L)
  })
  sens <- lapply(1:31, function(i) {
    vapply(
      bytes,
      function(b) if (length(b) >= i) b[i] else NA_integer_,
      integer(1)
    )
  })
  names(sens) <- sprintf("sensor_number_%02d", 1:31)
  tibble::tibble(
    deployid = "TEST_DEP",
    ptt = k$ptt,
    msg_date = k$msg_date + shift,
    sat = "O3",
    loc_type = "Argos",
    !!!sens,
    sensor_number_32 = NA_character_,
    satellite_system = satellite_system(rep("Argos", nrow(k)))
  )
}

test_that("combine_argos_sources de-duplicates by PTT, payload, and time", {
  k <- read_kineis_csv(test_path("fixtures", "kineis-264702-export.csv"))
  n_unique <- nrow(dplyr::distinct(k, ptt, msg_date, raw_data))
  w <- wc_from_kineis(k, shift = 1)[1:10, ]
  cb <- combine_argos_sources(w, k)
  expect_equal(sum(cb$source == "wc_portal"), 10)
  expect_true(all(cb$in_kineis[cb$source == "wc_portal"]))
  expect_equal(sum(cb$source == "kineis"), n_unique - 10)
  expect_equal(nrow(cb), n_unique)
  expect_true(all(cb$deployid == "TEST_DEP"))
  expect_true(all(
    as.character(cb$satellite_system[cb$source == "kineis"]) == "Kineis"
  ))
})

test_that("time tolerance boundary is respected", {
  k <- read_kineis_csv(test_path("fixtures", "kineis-264702-export.csv"))
  w <- wc_from_kineis(k, shift = 2)[1, ]
  expect_message(
    cb <- combine_argos_sources(w, k, tolerance = 1),
    "No Kineis messages matched"
  )
  expect_false(cb$in_kineis[cb$source == "wc_portal"])
  cb2 <- combine_argos_sources(w, k, tolerance = 2)
  expect_true(cb2$in_kineis[cb2$source == "wc_portal"])
})

test_that("added Kineis rows keep the Doppler location and payload bytes", {
  k <- read_kineis_csv(test_path("fixtures", "kineis-264702-export.csv"))
  cb <- suppressMessages(combine_argos_sources(NULL, k))
  r <- cb[
    cb$raw_data == "688a00" &
      cb$msg_date == as.POSIXct("2026-12-07 23:02:03", tz = "UTC"),
  ]
  expect_equal(nrow(r), 1)
  expect_equal(r$loc_quality, "1")
  expect_equal(r$loc_type, "Kineis")
  expect_equal(
    c(r$sensor_number_01, r$sensor_number_02, r$sensor_number_03),
    c(104L, 138L, 0L)
  )
  expect_true(is.na(r$sensor_number_04))
  expect_null(combine_argos_sources(NULL, NULL))
})

# ---- live (read-only) -------------------------------------------------------

test_that("live: device list and a short bulk pull", {
  skip_on_cran()
  skip_if_not(
    nzchar(Sys.getenv("KINEIS_USERNAME")) &&
      nzchar(Sys.getenv("KINEIS_PASSWORD"))
  )
  d <- kineis_devices()
  expect_s3_class(d, "tbl_df")
  skip_if(nrow(d) == 0)
  x <- kineis_messages(ptt = d$ptt[1], from = Sys.time() - 86400)
  expect_equal(names(x), names(kineis_template()))
})

# ---- real API response (264702, 2026-12-07 22:44-22:57 UTC) -----------------

real_api <- function() {
  jsonlite::fromJSON(
    fixture_json("kineis-264702-bulk.json"),
    simplifyVector = FALSE,
    bigint_as_char = TRUE
  )$contents
}

test_that("real API sensors string is converted to portal format", {
  x <- tidy_kineis_messages(real_api())
  expect_equal(nrow(x), 19)
  expect_false(anyNA(x$sensors))
  expect_equal(x$sensors, raw_to_sensor_string(x$raw_data))
  expect_equal(
    kineis_sensor_string('"SENSOR #1": "31","SENSOR #2": "100"'),
    "SENSOR #1=31,SENSOR #2=100"
  )
  expect_equal(kineis_sensor_string(""), NA_character_)
})

test_that("real API: ms times, ids, and Doppler fields parse", {
  x <- tidy_kineis_messages(real_api())
  expect_true(any(as.numeric(x$msg_date) %% 1 > 0))
  expect_true(all(nchar(x$device_msg_uid) >= 18))
  expect_true(all(x$loc_quality %in% c("0", "1", "2", "3", "A", "B", "Z")))
  expect_true(all(c("KIN3A", "MC") %in% x$sat))
})

test_that("receptions by several satellites are written once", {
  x <- tidy_kineis_messages(real_api())
  out <- withr::local_tempfile(fileext = ".csv")
  kineis_write_wc_upload(x, out)
  back <- read_kineis_csv(out)
  secs <- format(x$msg_date, "%Y-%m-%d %H:%M:%S", tz = "UTC")
  expect_equal(nrow(back), nrow(dplyr::distinct(
    tibble::tibble(secs, x$raw_data, x$loc_date)
  )))
  expect_false(anyDuplicated(readLines(out)) > 0)
})

test_that("real API rows match the portal export messages", {
  x <- tidy_kineis_messages(real_api())
  k <- read_kineis_csv(test_path("fixtures", "kineis-264702-export.csv"))
  sec <- function(d) format(d, "%Y-%m-%d %H:%M:%S", tz = "UTC")
  win <- k$msg_date >= min(x$msg_date) - 1 & k$msg_date <= max(x$msg_date)
  key_k <- unique(paste(sec(k$msg_date[win]), k$raw_data[win]))
  key_x <- unique(paste(sec(x$msg_date), x$raw_data))
  expect_true(all(key_k %in% key_x))
})

test_that("combine collapses multi-satellite receptions within tolerance", {
  x <- tidy_kineis_messages(real_api())
  cb <- suppressMessages(combine_argos_sources(NULL, x))
  n_tx <- nrow(dplyr::distinct(
    tibble::tibble(p = x$raw_data, s = round(as.numeric(x$msg_date)))
  ))
  expect_equal(nrow(cb), n_tx)
  expect_false(anyNA(cb$sensor_number_01))
})
