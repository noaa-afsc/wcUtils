fake_response <- function(status = 200, content = charToRaw("<data/>")) {
  structure(
    list(
      status_code = status,
      content = content,
      url = "https://example.org/services/",
      headers = list(`content-type` = "application/xml")
    ),
    class = "response"
  )
}

test_that("wc_keys treats empty env vars as missing", {
  withr::local_envvar(WCACCESSKEY = "", WCSECRETKEY = "")
  expect_error(wc_keys(), "keys not found")
})

test_that("wc_keys reads keyfile with correct field names", {
  kf <- withr::local_tempfile(fileext = ".json")
  jsonlite::write_json(
    list(WCACCESSKEY = "a", WCSECRETKEY = "s"),
    kf,
    auto_unbox = TRUE
  )
  expect_equal(wc_keys("", "", keyfile = kf), list(key = "a", secret = "s"))
  expect_error(wc_keys(keyfile = "nope.json"), "does not exist")
})

test_that("wc_get_zip default secret is WCSECRETKEY (not WCACCESSKEY)", {
  expect_equal(
    deparse(formals(wc_get_zip)$wc.secret),
    'Sys.getenv("WCSECRETKEY")'
  )
})

test_that("wc_request signs with HMAC and raises typed HTTP errors", {
  seen <- NULL
  local_mocked_bindings(wc_http_post = function(params, keys, ...) {
    seen <<- list(params = params, keys = keys)
    fake_response(401)
  })
  expect_error(
    wc_post("k", "s", params = "action=get_deployments"),
    class = "wcUtils_http_error"
  )
  expect_equal(seen$keys, list(key = "k", secret = "s"))
})

test_that("wc_get_collaborators parses collaborator XML", {
  xml <- '<?xml version="1.0"?><data version="1.0">
    <collaborator><id>a1</id><email_address>x@y.org</email_address></collaborator>
    <collaborator><id>b2</id><email_address>z@y.org</email_address></collaborator>
  </data>'
  local_mocked_bindings(wc_http_post = function(...) {
    fake_response(200, charToRaw(xml))
  })
  out <- wc_get_collaborators("k", "s")
  expect_equal(out$id, c("a1", "b2"))
  expect_equal(out$email_address, c("x@y.org", "z@y.org"))
})

make_zip <- function(dir) {
  src <- file.path(dir, "src")
  dir.create(src)
  file.copy(test_path("fixtures", "39489-Histos.csv"), src)
  file.copy(
    test_path("fixtures", "synthetic-HaulOut.csv"),
    file.path(src, "39489-HaulOut.csv")
  )
  zip <- file.path(dir, "good.zip")
  withr::with_dir(src, utils::zip(zip, list.files(), flags = "-q"))
  zip
}

test_that("wc_download_zip retries corrupt archives with a bound", {
  tmp <- withr::local_tempdir()
  good <- make_zip(tmp)
  calls <- 0
  local_mocked_bindings(
    wc_http_post = function(params, keys, path = NULL, ...) {
      calls <<- calls + 1
      if (calls == 1) {
        writeBin(charToRaw("not a zip"), path)
      } else {
        file.copy(good, path, overwrite = TRUE)
      }
      fake_response(200)
    }
  )
  local_mocked_bindings(Sys.sleep = function(...) NULL, .package = "base")
  dest <- file.path(tmp, "dl.zip")
  expect_message(
    wc_download_zip("x", list(key = "k", secret = "s"), dest),
    "Corrupt"
  )
  expect_equal(calls, 2)

  calls <- 0
  local_mocked_bindings(wc_http_post = function(
    params,
    keys,
    path = NULL,
    ...
  ) {
    calls <<- calls + 1
    writeBin(charToRaw("bad"), path)
    fake_response(200)
  })
  expect_error(
    suppressMessages(wc_download_zip(
      "x",
      list(key = "k", secret = "s"),
      dest,
      max_tries = 2
    )),
    class = "wcUtils_zip_error"
  )
  expect_equal(calls, 2)
})

test_that("wc_get_download parses archive, cleans up, leaves options intact", {
  tmp <- withr::local_tempdir()
  good <- make_zip(tmp)
  local_mocked_bindings(wc_http_post = function(
    params,
    keys,
    path = NULL,
    ...
  ) {
    file.copy(good, path, overwrite = TRUE)
    fake_response(200)
  })
  warn_before <- getOption("warn")
  out <- suppressWarnings(suppressMessages(wc_get_download("x", "k", "s")))
  expect_equal(getOption("warn"), warn_before)
  expect_true(all(c("histos", "haulout", "timelines") %in% names(out)))
  expect_equal(nrow(out$haulout), 2)
})
