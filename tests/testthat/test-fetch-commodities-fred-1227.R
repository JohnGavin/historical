testthat::local_edition(3)

# scripts/fetch_commodities.R reads FRED through R/fred_api.R, the one home of the
# endpoint and of the key redaction (#1227). No network: the fetch is injected.

source(here::here("scripts", "fetch_commodities.R"))

.fx_obs <- function() {
  paste(readLines(here::here("tests/testthat/fixtures/fred", "observations_DGS10.json"),
                  warn = FALSE), collapse = "\n")
}

test_that("a FRED series keeps the old rows and types: source fred_imf, missing values dropped", {
  fetch <- function(series_id, api_key) fred_parse_observations(.fx_obs(), series_id)
  out <- fc_fetch_fred_series("PGOLDUSDM", "KEY", fetch = fetch)
  expected <- tibble::tibble(
    date = as.Date(c("2026-12-16", "2026-12-18")),
    value = c(4.10, 4.25),
    series_id = "PGOLDUSDM",
    source = "fred_imf"
  )
  expect_identical(out, expected)
  # what fred_api.R alone would have given: source "fred", and the "." row kept as NA
  raw <- fetch("PGOLDUSDM", "KEY")
  expect_identical(unique(raw$source), "fred")
  expect_identical(nrow(raw), 3L)
})

test_that("a failure warns with the key removed and leaves the series to the merge rule", {
  key <- "FAKEKEY0123456789abcdef"
  fetch <- function(series_id, api_key) {
    stop("request to https://api.stlouisfed.org/x?api_key=", api_key, "&file_type=json failed")
  }
  out <- NULL
  w <- testthat::capture_warnings(out <- fc_fetch_fred_series("PGOLDUSDM", key, fetch = fetch))
  expect_null(out)
  expect_length(w, 1L)
  expect_false(grepl(key, w, fixed = TRUE))
  expect_match(w, "<redacted>", fixed = TRUE)
  expect_match(w, "PGOLDUSDM", fixed = TRUE)
  expect_snapshot(cat(w))
})

test_that("an empty reply gives NULL, not an empty frame", {
  empty <- function(series_id, api_key) fred_parse_observations('{"observations":[]}', series_id)
  expect_null(fc_fetch_fred_series("PGOLDUSDM", "KEY", fetch = empty))
})

test_that("the endpoint has one home: the fetch script holds no FRED address of its own", {
  src <- readLines(here::here("scripts", "fetch_commodities.R"), warn = FALSE)
  expect_false(any(grepl("series/observations", src, fixed = TRUE)))
  expect_false(any(grepl("api_key=", src, fixed = TRUE)))
  expect_true(any(grepl("fred_api.R", src, fixed = TRUE)))
})
