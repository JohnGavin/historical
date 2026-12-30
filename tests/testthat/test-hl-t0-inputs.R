testthat::local_edition(3)
# B0 of the Hyperliquid plan (#1105): pure parsers for the Yahoo v8 chart
# response, the FRED DTB3 CSV, the discount-to-bond-equivalent conversion and
# the table validator. The fetch functions are NOT called here.

source(here::here("R/fred_api.R"))
source(here::here("R/hl_t0_inputs.R"))

.fx <- function(name) {
  paste(readLines(here::here("tests/testthat/fixtures/hl_t0", name), warn = FALSE),
        collapse = "\n")
}

# ── Yahoo chart ─────────────────────────────────────────────────────────────

test_that("Yahoo chart: dates, close, adjusted close, dividend and missing bar", {
  out <- hl_parse_yahoo_chart(.fx("yahoo_chart_synthetic.json"), "SYN")
  p <- out$prices
  expect_equal(p$date, as.Date("2024-12-02") + 0:4)
  expect_equal(p$close, c(100.5, 101.5, 102.5, NA, 104.5))
  expect_equal(p$adjusted_close, c(99, 100, 101, NA, 103))
  expect_true(all(p$symbol == "SYN"))
  # a null bar is NA, never 0
  expect_true(is.na(p$close[4]) && is.na(p$adjusted_close[4]))
  d <- out$dividends
  expect_equal(nrow(d), 1L)
  expect_equal(d$date, as.Date("2024-12-04"))
  expect_equal(d$dividend, 1.5)
})

test_that("Yahoo chart: a fund with no dividend events gets a typed empty table", {
  txt <- sub('"events":{"dividends":{"1733322600":{"amount":1.5,"date":1733322600}}},',
             "", .fx("yahoo_chart_synthetic.json"), fixed = TRUE)
  expect_false(grepl("dividends", txt))
  out <- hl_parse_yahoo_chart(txt, "SYN")
  expect_equal(nrow(out$dividends), 0L)
  expect_named(out$dividends, c("symbol", "date", "dividend"))
  expect_equal(nrow(out$prices), 5L)
})

test_that("Yahoo chart: the date is the New York date, not the UTC date", {
  # 2024-12-03 02:00 UTC is 2024-12-02 21:00 in New York
  txt <- paste0(
    '{"chart":{"result":[{"timestamp":[1733191200],"indicators":{"quote":[',
    '{"close":[10]}],"adjclose":[{"adjclose":[10]}]}}],"error":null}}'
  )
  out <- hl_parse_yahoo_chart(txt, "SYN")
  expect_equal(out$prices$date, as.Date("2024-12-02"))
})

test_that("Yahoo chart: an error reply, a malformed reply and bad arguments abort", {
  expect_error(hl_parse_yahoo_chart(.fx("yahoo_chart_error.json"), "XXX"), "Not Found")
  expect_error(hl_parse_yahoo_chart('{"chart":{"result":[],"error":null}}', "SYN"),
               "no single result")
  expect_error(hl_parse_yahoo_chart("", "SYN"), "non-empty")
  expect_error(hl_parse_yahoo_chart(.fx("yahoo_chart_synthetic.json"), NA_character_),
               "symbol")
  bad_len <- sub('"close":\\[100.5,101.5,102.5,null,104.5\\]', '"close":[100.5]',
                 .fx("yahoo_chart_synthetic.json"))
  expect_error(hl_parse_yahoo_chart(bad_len, "SYN"), "lengths disagree")
})

# ── FRED DTB3 ───────────────────────────────────────────────────────────────

test_that("FRED DTB3: rows parse and the empty observation is NA", {
  out <- hl_parse_fred_dtb3(.fx("fred_dtb3.csv"))
  expect_equal(nrow(out), 7L)
  expect_named(out, c("date", "dtb3_discount_pct"))
  expect_equal(out$date[1], as.Date("2024-12-19"))
  expect_equal(out$dtb3_discount_pct, c(4.23, 4.23, 4.24, 4.28, NA, 4.24, 4.19))
})

test_that("FRED DTB3: a '.' is NA too, and the classic DATE header is accepted", {
  out <- hl_parse_fred_dtb3("DATE,DTB3\n2020-01-02,1.54\n2020-01-03,.\n")
  expect_equal(out$dtb3_discount_pct, c(1.54, NA))
  expect_equal(out$date, as.Date(c("2020-01-02", "2020-01-03")))
})

test_that("FRED DTB3: a changed header, a bad date and a bad value abort", {
  expect_error(hl_parse_fred_dtb3("observation_date,DTB6\n2020-01-02,1.5\n"),
               "Unexpected FRED CSV header")
  expect_error(hl_parse_fred_dtb3("observation_date,DTB3\n2020-13-45,1.5\n"),
               "unreadable date")
  expect_error(hl_parse_fred_dtb3("observation_date,DTB3\n2020-01-02,abc\n"),
               "non-numeric")
  expect_error(hl_parse_fred_dtb3(""), "non-empty")
})

# ── FRED DTB3: one fetch function, two paths (#1227, F1/F4) ─────────────────

# The same observations as the fixture CSV, shaped as fred_fetch_series() returns them.
.api_table <- function() {
  d <- hl_parse_fred_dtb3(.fx("fred_dtb3.csv"))
  tibble::tibble(date = d$date, value = d$dtb3_discount_pct,
                 series_id = "DTB3", source = "fred")
}

test_that("hl_fetch_fred_dtb3 with a key uses the API only and returns the parser's columns", {
  seen <- NULL
  api <- function(series_id, api_key) { seen <<- list(series_id, api_key); .api_table() }
  csv <- function(from) stop("the keyless path must not run when a key is set")
  out <- hl_fetch_fred_dtb3(from = "2024-12-01", api_key = "FAKEKEY", fetch_api = api, fetch_csv = csv)
  expect_identical(seen, list("DTB3", "FAKEKEY"))
  expect_named(out, c("date", "dtb3_discount_pct"))
  expect_s3_class(out$date, "Date")
  expect_type(out$dtb3_discount_pct, "double")
  expect_equal(nrow(out), 7L)
  expect_true(anyNA(out$dtb3_discount_pct))   # the empty observation stays NA, never 0
})

test_that("hl_fetch_fred_dtb3 without a key keeps the keyless path and never calls the API", {
  got_from <- NULL
  csv <- function(from) { got_from <<- from; .fx("fred_dtb3.csv") }
  api <- function(series_id, api_key) stop("the API must not run without a key")
  out <- hl_fetch_fred_dtb3(from = "2024-12-01", api_key = "", fetch_api = api, fetch_csv = csv)
  expect_identical(got_from, as.Date("2024-12-01"))
  expect_identical(out, hl_parse_fred_dtb3(.fx("fred_dtb3.csv")))
})

test_that("both paths return identical columns and both honour `from`", {
  api <- function(series_id, api_key) .api_table()
  csv <- function(from) .fx("fred_dtb3.csv")
  for (from in c("2024-12-01", "2024-12-23", "2025-01-01")) {
    a <- hl_fetch_fred_dtb3(from, api_key = "K", fetch_api = api, fetch_csv = csv)
    b <- hl_fetch_fred_dtb3(from, api_key = "", fetch_api = api, fetch_csv = csv)
    expect_identical(a, b)
    expect_true(all(a$date >= as.Date(from)))
  }
  all_dates <- hl_parse_fred_dtb3(.fx("fred_dtb3.csv"))$date
  expect_gt(sum(all_dates < as.Date("2024-12-23")), 0L)      # the cut-off removes something
  expect_identical(nrow(hl_fetch_fred_dtb3("2024-12-23", api_key = "K", fetch_api = api)),
                   sum(all_dates >= as.Date("2024-12-23")))
  expect_identical(nrow(hl_fetch_fred_dtb3("2030-01-01", api_key = "K", fetch_api = api)), 0L)
})

test_that("a set key that fails aborts with the redacted reason and does not fall back", {
  key <- "FAKEKEY0123456789abcdef"
  api <- function(series_id, api_key) {
    stop("request to https://api.stlouisfed.org/x?api_key=", api_key, "&file_type=json failed")
  }
  csv <- function(from) stop("must not fall back to the keyless path")
  err <- expect_error(hl_fetch_fred_dtb3(api_key = key, fetch_api = api, fetch_csv = csv),
                      class = "hl_fred_api_failed")
  expect_false(grepl(key, paste(conditionMessage(err), collapse = " "), fixed = TRUE))
  expect_match(conditionMessage(err), "<redacted>", fixed = TRUE)
  expect_snapshot(error = TRUE,
                  hl_fetch_fred_dtb3(api_key = key, fetch_api = api, fetch_csv = csv))
})

test_that("a bad `from` or a non-text key aborts", {
  expect_error(hl_fetch_fred_dtb3(from = "not a date"))
  expect_error(hl_fetch_fred_dtb3(api_key = NA_character_), "api_key")
  expect_error(hl_fetch_fred_dtb3(api_key = 3), "api_key")
})

# ── discount basis -> bond-equivalent yield ─────────────────────────────────

test_that("an unfinished session's bar (today's live bar) is dropped; completed bars are unchanged", {
  txt <- .fx("yahoo_chart_synthetic.json")                      # bars 2024-12-02 .. 2024-12-06 (NY)
  ny <- function(x) as.POSIXct(x, tz = "America/New_York")
  all5 <- hl_parse_yahoo_chart(txt, "SYN", now = ny("2024-12-20 10:00:00"))$prices
  expect_equal(nrow(all5), 5L)
  # fetched mid-session on the last bar's day: that bar is live, so it is dropped
  live <- hl_parse_yahoo_chart(txt, "SYN", now = ny("2024-12-06 11:00:00"))$prices
  expect_equal(live$date, as.Date("2024-12-02") + 0:3)
  expect_equal(live, all5[1:4, ])                               # the earlier bars are unchanged
  # after the 16:00 close the same bar is complete
  closed <- hl_parse_yahoo_chart(txt, "SYN", now = ny("2024-12-06 16:30:00"))$prices
  expect_equal(nrow(closed), 5L)
  # dividends are events, not bars: untouched
  expect_equal(nrow(hl_parse_yahoo_chart(txt, "SYN", now = ny("2024-12-06 11:00:00"))$dividends), 1L)
})

test_that("BEY from a discount rate matches a hand computation", {
  # d = 4% a year discount, 91-day bill:
  #   365 * 0.04 / (360 - 91 * 0.04) = 14.6 / 356.36
  expect_equal(hl_discount_to_bey(0.04), 14.6 / 356.36)
  expect_equal(hl_discount_to_bey(0.04), 0.0409697, tolerance = 1e-5)
  # the BEY exceeds the discount rate and the gap widens with the rate
  expect_gt(hl_discount_to_bey(0.0438), 0.0438)
  expect_equal(hl_discount_to_bey(c(0.04, NA)), c(14.6 / 356.36, NA))
  # zero stays zero; another maturity changes the answer
  expect_equal(hl_discount_to_bey(0), 0)
  expect_false(isTRUE(all.equal(hl_discount_to_bey(0.04, days = 182),
                                hl_discount_to_bey(0.04))))
})

test_that("BEY refuses a percent passed as a decimal (planted unit fault)", {
  expect_error(hl_discount_to_bey(4.38), "decimal discount rate")
  # a percent BELOW the old denominator threshold (3.96) used to pass as a 7300% yield
  expect_error(hl_discount_to_bey(3.75), "decimal discount rate")
  expect_error(hl_discount_to_bey(c(0.04, 3.75)), "decimal discount rate")
  # the bound is the validator's 20 percent: 0.2 passes, just above it does not
  expect_no_error(hl_discount_to_bey(0.2))
  expect_error(hl_discount_to_bey(0.2001), "decimal discount rate")
  expect_error(hl_discount_to_bey("0.04"), "numeric")
  expect_error(hl_discount_to_bey(0.04, days = 0), "positive")
})

# ── validator: passes clean data, fails each planted fault ──────────────────

.good_prices <- function() {
  tibble::tibble(
    symbol = rep(c("SPY", "GLD"), each = 3),
    date = rep(as.Date("2024-12-02") + 0:2, 2),
    close = c(1, 2, 3, 4, 5, 6),
    adjusted_close = c(1, 2, 3, 4, 5, 6)
  )
}

test_that("validator accepts clean tables and returns them invisibly", {
  expect_invisible(hl_validate_t0_table(.good_prices(), "prices"))
  expect_equal(hl_validate_t0_table(.good_prices(), "prices"), .good_prices())
  div <- tibble::tibble(symbol = "SPY", date = as.Date("2024-12-20"), dividend = 1.7)
  expect_no_error(hl_validate_t0_table(div, "dividends"))
  dtb <- tibble::tibble(date = as.Date("2024-12-19") + 0:2,
                        dtb3_discount_pct = c(4.2, NA, 4.3))
  expect_no_error(hl_validate_t0_table(dtb, "dtb3"))
})

test_that("validator fails each planted fault", {
  expect_error(hl_validate_t0_table(.good_prices()[0, ], "prices"), "empty")

  dup <- .good_prices(); dup$date[2] <- dup$date[1]
  expect_error(hl_validate_t0_table(dup, "prices"), "duplicate dates")

  unsorted <- .good_prices(); unsorted$date[1:3] <- rev(unsorted$date[1:3])
  expect_error(hl_validate_t0_table(unsorted, "prices"), "not strictly increasing")

  neg <- .good_prices(); neg$close[2] <- 0
  expect_error(hl_validate_t0_table(neg, "prices"), "close")
  na_adj <- .good_prices(); na_adj$adjusted_close[5] <- NA_real_
  expect_error(hl_validate_t0_table(na_adj, "prices"), "adjusted_close")

  bad_div <- tibble::tibble(symbol = "SPY", date = as.Date("2024-12-20"), dividend = 0)
  expect_error(hl_validate_t0_table(bad_div, "dividends"), "dividend")

  hi  <- tibble::tibble(date = as.Date("2024-12-19") + 0:1, dtb3_discount_pct = c(4.2, 25))
  lo  <- tibble::tibble(date = as.Date("2024-12-19") + 0:1, dtb3_discount_pct = c(4.2, -0.1))
  all_na <- tibble::tibble(date = as.Date("2024-12-19") + 0:1,
                           dtb3_discount_pct = c(NA_real_, NA_real_))
  expect_error(hl_validate_t0_table(hi, "dtb3"), "outside")
  expect_error(hl_validate_t0_table(lo, "dtb3"), "outside")
  expect_error(hl_validate_t0_table(all_na, "dtb3"), "every value is NA")
})

test_that("validator checks dates within each symbol, not across them", {
  # SPY and GLD share the same dates: not a duplicate
  expect_no_error(hl_validate_t0_table(.good_prices(), "prices"))
})

# ── Output directory is required (#1121 item 5) ─────────────────────────────

test_that("the output directory argument is required: none is a usage error (exit 2)", {
  r <- hl_t0_resolve_out_dir(character())
  expect_equal(r$status, 2L)
  expect_null(r$out_dir)
  expect_match(r$usage, "Usage: Rscript scripts/fetch_t0_inputs.R OUT_DIR", fixed = TRUE)
  expect_equal(hl_t0_resolve_out_dir(c("a", "b"))$status, 2L)
  expect_equal(hl_t0_resolve_out_dir("--help")$status, 2L)
  expect_equal(hl_t0_resolve_out_dir("")$status, 2L)
})

test_that("with an argument the directory is created and returned", {
  base <- withr::local_tempdir()
  target <- file.path(base, "nested", "t0")
  r <- hl_t0_resolve_out_dir(target)
  expect_equal(r$status, 0L)
  expect_equal(r$out_dir, target)
  expect_true(dir.exists(target))
})

test_that("a run with no argument exits 2, prints the usage line and writes nothing", {
  tmp <- withr::local_tempdir()
  cwd <- withr::local_tempdir()
  out <- suppressWarnings(system2(
    file.path(R.home("bin"), "Rscript"),
    c(shQuote(here::here("scripts", "fetch_t0_inputs.R"))),
    stdout = TRUE, stderr = TRUE,
    env = c(paste0("TMPDIR=", tmp), paste0("R_USER=", cwd))))
  expect_equal(attr(out, "status"), 2L)
  expect_true(any(grepl("Usage: Rscript scripts/fetch_t0_inputs.R OUT_DIR", out, fixed = TRUE)))
  expect_false(any(grepl("^OK", out)))
  expect_length(list.files(tmp, recursive = TRUE, all.files = TRUE, include.dirs = TRUE), 0L)
  expect_length(list.files(cwd, recursive = TRUE, all.files = TRUE), 0L)
})
