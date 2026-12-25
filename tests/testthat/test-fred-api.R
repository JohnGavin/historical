testthat::local_edition(3)
# #1227: FRED macro fetch moved from fredgraph.csv (403 on Actions) to the
# documented API. No network here; the parser and redaction are pure.

source(here::here("R/fred_api.R"))

.fx_fred <- function(name) {
  paste(readLines(here::here("tests/testthat/fixtures/fred", name), warn = FALSE),
        collapse = "\n")
}

test_that("parser returns the parquet's columns and types, '.' becomes NA", {
  out <- fred_parse_observations(.fx_fred("observations_DGS10.json"), "DGS10")
  expect_named(out, c("date", "value", "series_id", "source"))
  expect_s3_class(out$date, "Date")
  expect_type(out$value, "double")
  expect_equal(out$date, as.Date(c("2026-12-16", "2026-12-17", "2026-12-18")))
  expect_equal(out$value, c(4.10, NA, 4.25))
  expect_equal(unique(out$series_id), "DGS10")
  expect_equal(unique(out$source), "fred")
})

test_that("an API error object aborts", {
  err <- '{"error_code":400,"error_message":"Bad Request. The value for variable api_key is not registered."}'
  expect_error(fred_parse_observations(err, "DGS10"), "FRED API error")
  expect_snapshot(fred_parse_observations(err, "DGS10"), error = TRUE)
})

test_that("a response without observations aborts", {
  expect_snapshot(fred_parse_observations('{"count":0}', "DGS10"), error = TRUE)
})

test_that("fred_redact removes a planted key, plain and URL-encoded", {
  key <- "FAKEKEY0123456789abcdef"
  msg <- paste0("request to https://x/y?api_key=", key, "&file_type=json failed")
  out <- fred_redact(msg, key)
  expect_false(grepl(key, out, fixed = TRUE))
  expect_match(out, "<redacted>", fixed = TRUE)
  enc <- "a b/c"
  out2 <- fred_redact(paste0("k=", utils::URLencode(enc, reserved = TRUE)), enc)
  expect_false(grepl(utils::URLencode(enc, reserved = TRUE), out2, fixed = TRUE))
})

test_that("fred_redact leaves the message alone when the key is empty", {
  expect_equal(fred_redact("hello", ""), "hello")
})

test_that("request builder sets series, file_type and key as query parameters", {
  req <- fred_obs_request("DGS10", "FAKEKEY")
  q <- httr2::url_parse(req$url)$query
  expect_equal(q$series_id, "DGS10")
  expect_equal(q$file_type, "json")
  expect_equal(q$api_key, "FAKEKEY")
  expect_equal(httr2::url_parse(req$url)$hostname, "api.stlouisfed.org")
})
