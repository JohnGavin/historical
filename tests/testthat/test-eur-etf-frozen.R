testthat::local_edition(3)
# The European overlay reads five fund price series from one committed file
# instead of downloading them on every build (#1246). All data are synthetic.

source(here::here("R/eur_etf_frozen.R"))
source(here::here("R/plan_european_overlay.R"))

tickers <- c("AAA", "BBB")
labels <- c(AAA = "Fund A", BBB = "Fund B")

good_prices <- function() {
  d <- as.Date("2020-01-01") + 0:4
  tibble::tibble(
    date = rep(d, 2L),
    ticker = rep(tickers, each = 5L),
    adj_close = c(100, 101, 102, 101, 103, 50, 50.5, 51, 50, 52)
  )
}

# ---- parsing a Yahoo reply ----

chart <- function(ts, adj, close = NULL) {
  list(chart = list(result = list(list(
    timestamp = as.list(ts),
    indicators = list(
      adjclose = list(list(adjclose = as.list(adj))),
      quote = list(list(close = as.list(if (is.null(close)) adj else close)))
    )
  ))))
}
ts0 <- as.integer(as.POSIXct("2020-01-01", tz = "UTC")) + 86400L * 0:3

test_that("a chart reply parses to dates and adjusted closes", {
  out <- eur_parse_yahoo_chart(chart(ts0, c(10, 11, 12, 13)))
  expect_identical(names(out), c("date", "close"))
  expect_identical(out$date, as.Date("2020-01-01") + 0:3)
  expect_equal(out$close, c(10, 11, 12, 13))
})

test_that("a reply with no adjusted close falls back to the regular close, one with no result is NULL", {
  r <- chart(ts0, rep(NA_real_, 4L), close = c(5, 6, 7, 8))
  expect_equal(eur_parse_yahoo_chart(r)$close, c(5, 6, 7, 8))
  expect_null(eur_parse_yahoo_chart(list(chart = list(result = NULL))))
  expect_null(eur_parse_yahoo_chart(list()))
})

test_that("a reply of unequal lengths aborts instead of being cut to the shorter (#1291)", {
  expect_error(eur_parse_yahoo_chart(chart(ts0, c(1, 2, 3))),
               class = "eur_etf_length_mismatch")
  expect_snapshot(error = TRUE, eur_parse_yahoo_chart(chart(ts0, c(1, 2, 3))))
})

# A reply as Yahoo sends it: real JSON nulls, parsed the way fetch_eur_etf.R parses it.
json_reply <- function(ts, adj, close = adj) {
  txt <- sprintf(
    '{"chart":{"result":[{"timestamp":[%s],"indicators":{"adjclose":[{"adjclose":[%s]}],"quote":[{"close":[%s]}]}}]}}',
    paste(ts, collapse = ","), paste(adj, collapse = ","), paste(close, collapse = ",")
  )
  jsonlite::fromJSON(txt, simplifyVector = FALSE)
}

test_that("a null close is dropped WITH its date; later dates keep their own close (#1291)", {
  r <- json_reply(ts0, c(10, "null", 12, 13))
  # the fixture holds a real NULL, not an NA
  expect_null(r$chart$result[[1]]$indicators$adjclose[[1]]$adjclose[[2]])
  out <- eur_parse_yahoo_chart(r)
  expect_identical(out$date, as.Date("2020-01-01") + c(0L, 2L, 3L))
  expect_equal(out$close, c(10, 12, 13))
})

test_that("a null in the fallback regular close is also dropped with its date (#1291)", {
  r <- json_reply(ts0, rep("null", 4L), close = c(5, "null", 7, 8))
  out <- eur_parse_yahoo_chart(r)
  expect_identical(out$date, as.Date("2020-01-01") + c(0L, 2L, 3L))
  expect_equal(out$close, c(5, 7, 8))
})

test_that("a null in the last position does not shorten or shift the table (#1291)", {
  out <- eur_parse_yahoo_chart(json_reply(ts0, c(10, 11, 12, "null")))
  expect_identical(out$date, as.Date("2020-01-01") + 0:2)
  expect_equal(out$close, c(10, 11, 12))
})

# ---- an unfinished last bar (#1291, review 19477) ----

# A reply with the session length in its meta, as Yahoo sends it (US cash session
# 14:30-21:00 UTC = 23400 s). Bars are stamped with their session open.
session_s <- 23400L
chart_meta <- function(ts, adj, quote_time = NULL, session = session_s) {
  r <- chart(ts, adj)
  m <- list(currentTradingPeriod = list(regular = list(
    start = max(ts), end = max(ts) + session)))
  if (!is.null(quote_time)) m$regularMarketTime <- quote_time
  r$chart$result[[1]]$meta <- m
  r
}
ts_us <- 1798641000L + 86400L * 0:3  # four consecutive session opens

test_that("a bar whose session had not ended at as_of is dropped; a finished one is kept (#1291)", {
  r <- chart_meta(ts_us, c(10, 11, 12, 13))
  open <- eur_parse_yahoo_chart(r, as_of = max(ts_us) + 3600)
  expect_identical(nrow(open), 3L)
  expect_equal(open$close, c(10, 11, 12))
  expect_identical(attr(open, "dropped_unfinished"), as.Date(as.POSIXct(max(ts_us), tz = "UTC")))
  # exactly at the session end the bar is final
  done <- eur_parse_yahoo_chart(r, as_of = max(ts_us) + session_s)
  expect_identical(nrow(done), 4L)
  expect_length(attr(done, "dropped_unfinished"), 0L)
})

test_that("with no as_of, or no session in the reply, nothing is dropped (no information)", {
  r <- chart_meta(ts_us, c(10, 11, 12, 13))
  expect_identical(nrow(eur_parse_yahoo_chart(r)), 4L)
  expect_identical(nrow(eur_parse_yahoo_chart(chart(ts_us, c(10, 11, 12, 13)), as_of = max(ts_us) + 1)), 4L)
})

test_that("a bad as_of aborts, and the latest quote time is read from the replies", {
  r <- chart_meta(ts_us, c(10, 11, 12, 13), quote_time = 500)
  expect_error(eur_parse_yahoo_chart(r, as_of = "now"), class = "eur_etf_bad_as_of")
  expect_snapshot(error = TRUE, eur_parse_yahoo_chart(r, as_of = "now"))
  expect_identical(eur_latest_quote_time(list(r, chart_meta(ts_us, 1:4, quote_time = 900))), 900)
  expect_error(eur_latest_quote_time(list(chart(ts_us, 1:4))), class = "eur_etf_no_quote_time")
})

# ---- raw replies are never overwritten (#1291, review 19477) ----

test_that("an existing raw reply makes the fetch refuse before any request", {
  d <- withr::local_tempdir()
  expect_null(eur_refuse_existing_raw(d, c("AAA", "BBB")))
  writeLines("{}", file.path(d, "BBB.json"))
  expect_error(eur_refuse_existing_raw(d, c("AAA", "BBB")), class = "eur_etf_raw_exists")
  expect_snapshot(error = TRUE, eur_refuse_existing_raw(d, c("AAA", "BBB")),
                  transform = function(x) gsub(d, "<dir>", x, fixed = TRUE))
  # the file is untouched
  expect_identical(readLines(file.path(d, "BBB.json")), "{}")
})

# ---- the table check ----

test_that("a good table passes and comes back sorted", {
  p <- good_prices()[10:1, ]
  out <- eur_validate_etf_prices(p, tickers)
  expect_identical(out$ticker, rep(tickers, each = 5L))
  expect_false(is.unsorted(out$date[out$ticker == "AAA"]))
})

test_that("a missing fund aborts (it is never dropped silently)", {
  p <- good_prices()[good_prices()$ticker != "BBB", ]
  expect_error(eur_validate_etf_prices(p, tickers), class = "eur_etf_missing_ticker")
  expect_snapshot(error = TRUE, eur_validate_etf_prices(p, tickers))
})

test_that("an unexpected fund, a repeated date and a bad price each abort", {
  p <- good_prices()
  extra <- rbind(p, tibble::tibble(date = p$date[1], ticker = "ZZZ", adj_close = 1))
  expect_error(eur_validate_etf_prices(extra, tickers), class = "eur_etf_unexpected_ticker")
  dup <- rbind(p, p[1, ])
  expect_error(eur_validate_etf_prices(dup, tickers), class = "eur_etf_duplicate_date")
  expect_snapshot(error = TRUE, eur_validate_etf_prices(dup, tickers))
  for (bad in list(NA_real_, NaN, Inf, 0, -3)) {
    q <- p
    q$adj_close[3] <- bad
    expect_error(eur_validate_etf_prices(q, tickers), class = "eur_etf_bad_value")
  }
  q <- p
  q$adj_close[3] <- 0
  expect_snapshot(error = TRUE, eur_validate_etf_prices(q, tickers))
})

test_that("a wrong column set or a wrong type aborts", {
  p <- good_prices()
  expect_error(eur_validate_etf_prices(p[c("date", "ticker")], tickers),
               class = "eur_etf_bad_table")
  q <- p
  q$date <- format(q$date)
  expect_error(eur_validate_etf_prices(q, tickers), class = "eur_etf_bad_table")
  expect_snapshot(error = TRUE, eur_validate_etf_prices(p[c("date", "ticker")], tickers))
})

# ---- the file ----

test_that("the file is read and checked; a missing file aborts", {
  f <- tempfile(fileext = ".parquet")
  withr::defer(unlink(f))
  arrow::write_parquet(good_prices(), f)
  out <- eur_read_frozen_etf(f, tickers)
  expect_identical(nrow(out), 10L)
  expect_error(eur_read_frozen_etf(tempfile(fileext = ".parquet"), tickers),
               class = "eur_etf_no_file")
  arrow::write_parquet(good_prices()[good_prices()$ticker == "AAA", ], f)
  expect_error(eur_read_frozen_etf(f, tickers), class = "eur_etf_missing_ticker")
})

test_that("the committed file holds all five funds with the right types", {
  path <- here::here("data", "raw", "eur_etf.parquet")
  expect_true(file.exists(path))
  out <- eur_read_frozen_etf(path, EUR_ETF_TICKERS)
  expect_setequal(unique(out$ticker), EUR_ETF_TICKERS)
  expect_s3_class(out$date, "Date")
})

# ---- returns and the regime join ----

test_that("returns are day-over-day changes of the adjusted close, joined to the regime", {
  p <- eur_validate_etf_prices(good_prices(), tickers)
  d <- unique(p$date)
  regime <- tibble::tibble(date = d[-1L], regime = "calm", exposure = 1, rf_lag = 0)
  # both funds US-listed here: same-date pairing (the as-of join is in test-eur-asof-join.R)
  out <- eur_daily_from_prices(p, regime, tickers, labels, us_tickers = tickers)
  a <- out[out$ticker == "AAA", ]
  expect_equal(a$eu_ret, c(101 / 100 - 1, 102 / 101 - 1, 101 / 102 - 1, 103 / 101 - 1))
  expect_identical(unique(a$label), "Fund A")
  expect_identical(names(out), c("date", "ticker", "label", "eu_ret", "regime", "exposure", "rf_lag"))
  # a day before the first regime row is dropped and counted (the first return day here)
  regime2 <- regime[-1L, ]
  out2 <- eur_daily_from_prices(p, regime2, tickers, labels, us_tickers = tickers)
  expect_identical(nrow(out2[out2$ticker == "AAA", ]), 3L)
  expect_identical(attr(out2, "join_report")$n_dropped_before_start[1], 1L)
})

# ---- the target ----

test_that("the eur_daily target makes no network call and reads the frozen file", {
  tl <- plan_european_overlay()
  cmd <- deparse(tl[[which(vapply(tl, function(t) identical(t$settings$name, "eur_daily"),
                                  logical(1)))]]$command$expr[[1]])
  expect_false(any(grepl("fromJSON|yahoo|download|url", cmd, ignore.case = TRUE)))
  expect_true(any(grepl("eur_read_frozen_etf", cmd, fixed = TRUE)))
  nm <- vapply(tl, function(t) t$settings$name, character(1))
  expect_true("eur_etf_file" %in% nm)
})

test_that("the target body reproduces the pipeline result on synthetic inputs", {
  tl <- plan_european_overlay()
  cmd <- tl[[which(vapply(tl, function(t) identical(t$settings$name, "eur_daily"),
                          logical(1)))]]$command$expr[[1]]
  f <- tempfile(fileext = ".parquet")
  withr::defer(unlink(f))
  arrow::write_parquet(good_prices(), f)
  d <- unique(good_prices()$date)
  env <- list2env(list(
    eur_etf_file = f,
    eur_params = list(eu_tickers = tickers, eu_ticker_labels = labels, us_tickers = tickers,
                      regime_max_age_days = EUR_REGIME_MAX_AGE_DAYS),
    rsc_regime = tibble::tibble(date = d, regime = "calm", exposure = 1, rf_lag = 0)
  ), envir = new.env(parent = globalenv()))
  # the join report is announced, one line per fund
  expect_message(out <- eval(cmd, envir = env), "AAA \\(US-listed\\)")
  expect_identical(nrow(attr(out, "join_report")), 2L)
  expect_identical(sort(unique(out$ticker)), tickers)
  expect_identical(nrow(out), 8L)
})
