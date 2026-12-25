# Tests for the Kalshi release-distribution chain (#1215, Step 1).
# No live calls: replies are recorded fixtures (tests/testthat/fixtures/kalshi/, saved
# from the public API on 2026-12-20, long rule text removed) or built in the test.

skip_if_not_installed("jsonlite")

fx <- function(name) {
  jsonlite::fromJSON(testthat::test_path("fixtures", "kalshi", name), simplifyVector = FALSE)
}

utc <- function(x) as.POSIXct(x, tz = "UTC")

# ── Vocabulary and ticker prefixes ────────────────────────────────────

test_that("the series table names four series with both prefixes", {
  s <- hd_kalshi_series()
  expect_equal(s$series, c("KXFED", "KXCPI", "KXU3", "KXGDP"))
  expect_equal(s$type, c("fed", "cpi", "unemployment", "gdp"))
  expect_equal(s$prefix_legacy, c("FED-", "CPI-", "U3-", "GDP-"))
})

test_that("events parse and accept both ticker prefixes", {
  ev <- hd_kalshi_parse_events(fx("events_kxfed.json"), "KXFED")
  expect_equal(ev$event_ticker, c("KXFED-26DEC", "FED-24DEC", "FED-21JUL"))
  expect_equal(ev$strike_date[1], utc("2026-12-09 19:00:00"))
  expect_true(is.na(ev$strike_date[3]))
})

test_that("a ticker outside the allowed prefixes aborts, naming it", {
  body <- fx("events_kxfed.json")
  body$events[[2]]$event_ticker <- "KXCPI-26DEC"
  expect_error(hd_kalshi_parse_events(body, "KXFED"), class = "hd_kalshi_bad_ticker")
  expect_snapshot(error = TRUE, hd_kalshi_parse_events(body, "KXFED"))
  expect_snapshot(error = TRUE, hd_kalshi_parse_events(fx("events_kxfed.json"), "KXOIL"))
  body2 <- fx("events_kxfed.json")
  body2$events[[1]]$series_ticker <- "KXCPI"
  expect_snapshot(error = TRUE, hd_kalshi_parse_events(body2, "KXFED"))
  expect_snapshot(error = TRUE, hd_kalshi_parse_events(list(), "KXFED"))
})

# ── Markets ───────────────────────────────────────────────────────────

test_that("markets parse from the historical and the live fixtures", {
  hist <- hd_kalshi_parse_markets(fx("markets_fed_24dec_hist.json"), "KXFED")
  expect_equal(nrow(hist), 6L)
  expect_equal(hist$strike[1:2], c(5.5, 5.25))
  expect_equal(unique(hist$settled_value), 4.5)
  expect_equal(hist$result[6], "yes")
  live <- hd_kalshi_parse_markets(fx("markets_u3_26nov_live.json"), "KXU3")
  # "4.0%" is a recorded format of expiration_value: the percent sign is stripped
  expect_equal(unique(live$settled_value), 4)
  expect_equal(live$close_time[1], utc("2026-12-04 13:29:00"))
})

test_that("an old market without floor_strike takes its strike from the ticker", {
  old <- hd_kalshi_parse_markets(fx("markets_fed_22jun_legacy.json"), "KXFED")
  expect_equal(old$strike, c(1.75, 1.5, 1.25, 1))
  one <- hd_kalshi_parse_markets(fx("markets_fed_21jul_single.json"), "KXFED")
  expect_equal(one$strike, 0.25)
  expect_equal(one$settled_value, 0.25)
})

test_that("a floor_strike with float noise (4.099999 for a ticker strike of 4.1) takes the ticker's value", {
  b <- fx("markets_fed_24dec_hist.json")
  tk <- b$markets[[1]]$ticker
  b$markets[[1]]$floor_strike <- as.numeric(sub(".*-T", "", tk)) - 1e-6
  got <- hd_kalshi_parse_markets(b, "KXFED")
  expect_equal(got$strike[got$ticker == tk], as.numeric(sub(".*-T", "", tk)), tolerance = 0)
})

test_that("markets with an unsupported structure abort rather than coerce", {
  base <- fx("markets_fed_24dec_hist.json")

  b <- base; b$markets[[1]]$strike_type <- "between"
  expect_snapshot(error = TRUE, hd_kalshi_parse_markets(b, "KXFED"))

  b <- base; b$markets[[1]]$cap_strike <- 6
  expect_snapshot(error = TRUE, hd_kalshi_parse_markets(b, "KXFED"))

  b <- base; b$markets[[1]]$result <- ""
  expect_snapshot(error = TRUE, hd_kalshi_parse_markets(b, "KXFED"))

  b <- base; b$markets[[1]]$floor_strike <- 9
  expect_snapshot(error = TRUE, hd_kalshi_parse_markets(b, "KXFED"))

  b <- base; b$markets[[1]]$expiration_value <- "n/a"
  expect_snapshot(error = TRUE, hd_kalshi_parse_markets(b, "KXFED"))

  b <- base; b$markets[[1]]$close_time <- "yesterday"
  expect_snapshot(error = TRUE, hd_kalshi_parse_markets(b, "KXFED"))

  b <- base; b$markets[[1]]$ticker <- "KXCPI-24DEC-T5.50"
  expect_snapshot(error = TRUE, hd_kalshi_parse_markets(b, "KXFED"))

  b <- fx("markets_fed_22jun_legacy.json"); b$markets[[1]]$yes_sub_title <- "Below 1.75%"
  expect_snapshot(error = TRUE, hd_kalshi_parse_markets(b, "KXFED"))

  expect_snapshot(error = TRUE, hd_kalshi_parse_markets(list(), "KXFED"))
})

test_that("every recorded settled-value format parses, and an unknown one aborts", {
  val <- function(x, file = "markets_fed_24dec_hist.json", series = "KXFED") {
    b <- fx(file)
    b$markets[[1]]$expiration_value <- x
    hd_kalshi_parse_markets(b, series)$settled_value[1]
  }
  expect_equal(val("4.25"), 4.25)
  expect_equal(val("4.25%"), 4.25)
  expect_equal(val("-1.4"), -1.4)
  expect_equal(val("0-0.25"), 0.25)            # Fed range: the upper bound
  expect_true(is.na(val("Yes")))               # words that restate the result: no number recorded
  expect_true(is.na(val("Above 3.50")))
  expect_true(is.na(val("")))
  # the range form is recorded only for the Fed series
  expect_snapshot(error = TRUE, val("0-0.25", "markets_cpi_24oct_hist.json", "KXCPI"))
})

test_that("an empty markets reply is an empty tibble with the full schema", {
  e <- hd_kalshi_parse_markets(list(markets = list()), "KXFED")
  expect_equal(nrow(e), 0L)
  expect_true(all(c("ticker", "strike", "result", "close_time", "settled_value") %in% names(e)))
})

# ── Release dates come from Kalshi's close times, checked against the agencies ──

test_that("event dates match the agencies' own calendars", {
  # Independent oracle, typed here only to check the parsed dates: the Fed's FOMC calendar,
  # the BLS Consumer Price Index and Employment Situation schedules, the BEA GDP schedule.
  date_of <- function(file, series) {
    as.Date(min(hd_kalshi_parse_markets(fx(file), series)$close_time), tz = "UTC")
  }
  expect_equal(date_of("markets_fed_24dec_hist.json", "KXFED"), as.Date("2024-12-18"))
  expect_equal(date_of("markets_fed_22jun_legacy.json", "KXFED"), as.Date("2022-06-15"))
  expect_equal(date_of("markets_cpi_24oct_hist.json", "KXCPI"), as.Date("2024-11-13"))
  expect_equal(date_of("markets_u3_26nov_live.json", "KXU3"), as.Date("2026-12-04"))
  # The BEA moved the 2025 Q4 advance estimate to 20 Feb 2026; the market's close time follows it
  # while its (stale) expected expiration still says 30 Jan.
  expect_equal(date_of("markets_gdp_26jan30_hist.json", "KXGDP"), as.Date("2026-02-20"))
})

test_that("snapshot is 20:00 UTC the day before, and five weekdays before for the Fed", {
  expect_equal(hd_kalshi_snapshot_time(utc("2026-12-10 13:29:00"), "cpi"), utc("2026-12-09 20:00:00"))
  # a Monday release reads Sunday evening
  expect_equal(hd_kalshi_snapshot_time(utc("2026-12-07 13:29:00"), "unemployment"), utc("2026-12-06 20:00:00"))
  # Wednesday 2026-12-09 minus 5 weekdays is Wednesday 2026-12-02
  expect_equal(hd_kalshi_snapshot_time(utc("2026-12-09 18:55:00"), "fed"), utc("2026-12-02 20:00:00"))
  # Monday 2026-10-05 minus 5 weekdays crosses a weekend: Monday 2026-09-28
  expect_equal(hd_kalshi_snapshot_time(utc("2026-10-05 17:55:00"), "fed"), utc("2026-09-28 20:00:00"))
  expect_true(hd_kalshi_snapshot_time(utc("2026-12-10 13:29:00"), "gdp") < utc("2026-12-10 13:29:00"))
  expect_snapshot(error = TRUE, hd_kalshi_snapshot_time(utc("2026-12-10 13:29:00"), "oil"))
  expect_snapshot(error = TRUE, hd_kalshi_snapshot_time("2026-12-10", "cpi"))
})

# ── Candles and trades ────────────────────────────────────────────────

test_that("candles parse from both endpoint sets", {
  h <- hd_kalshi_parse_candles(fx("candles_hist.json"))
  expect_equal(nrow(h), 8L)
  expect_true(is.unsorted(h$end_ts) == FALSE)
  expect_true(all(c("end_ts", "close", "previous", "volume") %in% names(h)))
  l <- hd_kalshi_parse_candles(fx("candles_live.json"))
  expect_equal(nrow(l), 8L)
  # live names (previous_dollars, volume_fp) land in the same columns
  expect_equal(l$previous[1], 0.01)
  expect_true(all(is.na(l$close)))
  expect_snapshot(error = TRUE, hd_kalshi_parse_candles(list()))
  bad <- fx("candles_hist.json"); bad$candlesticks[[1]]$end_period_ts <- NULL
  expect_snapshot(error = TRUE, hd_kalshi_parse_candles(bad))
})

test_that("trades parse and are newest first", {
  t <- hd_kalshi_parse_trades(fx("trades_hist.json"))
  expect_equal(nrow(t), 6L)
  expect_true(all(t$yes_price >= 0 & t$yes_price <= 1))
  expect_true(all(diff(as.numeric(t$created_time)) <= 0))
  expect_equal(nrow(hd_kalshi_parse_trades(fx("trades_live.json"))), 4L)
  expect_snapshot(error = TRUE, hd_kalshi_parse_trades(list()))
})

# ── Distribution ──────────────────────────────────────────────────────

test_that("a clean ladder gives the hand-computed distribution", {
  d <- hd_kalshi_distribution(c(0.1, 0.2, 0.3, 0.4), c(0.95, 0.7, 0.2, 0.05))
  expect_equal(d$bin_prob, c(0.05, 0.25, 0.5, 0.15, 0.05))
  # edge masses sit one full adjacent width beyond their strike: 0.1 - 0.1 and 0.4 + 0.1
  expect_equal(d$bin_mid, c(0, 0.15, 0.25, 0.35, 0.5))
  expect_equal(d$mean, 0.24)
  expect_equal(d$s, sqrt(0.01015))
  expect_equal(d$modal_prob, 0.5)
  expect_equal(d$n_adjusted, 0L)
})

test_that("the edge rule is pinned: full width for s, half width for s_halfwidth", {
  # Hand-built ladder with unequal edge widths: strikes 1, 2, 4, 5 (w_lo = 1, w_hi = 1) would hide
  # a swapped width, so use 1, 2, 4, 7: w_lo = 1, w_hi = 3. Masses 0.1, 0.2, 0.4, 0.2, 0.1.
  d <- hd_kalshi_distribution(c(1, 2, 4, 7), c(0.9, 0.7, 0.3, 0.1))
  expect_equal(d$bin_prob, c(0.1, 0.2, 0.4, 0.2, 0.1))
  full_mid <- c(1 - 1, 1.5, 3, 5.5, 7 + 3)
  half_mid <- c(1 - 1 / 2, 1.5, 3, 5.5, 7 + 3 / 2)
  sd_of <- function(mid) {
    m <- sum(d$bin_prob * mid)
    sqrt(sum(d$bin_prob * (mid - m)^2))
  }
  expect_equal(d$bin_mid, full_mid)
  expect_equal(d$s, sd_of(full_mid))
  expect_equal(d$s_halfwidth, sd_of(half_mid))
  expect_gt(d$s, d$s_halfwidth)
  # the two differ, so a gate that read the wrong one would be caught
  expect_false(isTRUE(all.equal(d$s, d$s_halfwidth)))
})

test_that("the input order does not matter", {
  a <- hd_kalshi_distribution(c(0.1, 0.2, 0.3, 0.4), c(0.95, 0.7, 0.2, 0.05))
  b <- hd_kalshi_distribution(c(0.3, 0.1, 0.4, 0.2), c(0.2, 0.95, 0.05, 0.7))
  expect_equal(a$s, b$s)
  expect_equal(a$strike, b$strike)
})

test_that("a non-monotone ladder is repaired outward from the mode", {
  # raw CDF 0.05, 0.50, 0.40, 0.95: the third strike runs backwards. The mode bin is
  # between strikes 3 and 4 (0.55), so strikes 3 and 4 keep their values and strike 2 is
  # pulled down to 0.40.
  d <- hd_kalshi_distribution(c(1, 2, 3, 4), c(0.95, 0.5, 0.6, 0.05))
  expect_equal(d$mode_bin, 4L)
  expect_equal(d$cdf, c(0.05, 0.4, 0.4, 0.95))
  expect_equal(d$bin_prob, c(0.05, 0.35, 0, 0.55, 0.05))
  expect_equal(d$n_adjusted, 1L)
})

test_that("the repair runs rightwards when the mode is on the left", {
  # raw CDF 0.6, 0.5, 0.9, 0.95 -> mode bin 1 (0.6); the second strike would run backwards
  d <- hd_kalshi_distribution(c(1, 2, 3, 4), c(0.4, 0.5, 0.1, 0.05))
  expect_equal(d$mode_bin, 1L)
  expect_equal(d$cdf, c(0.6, 0.6, 0.9, 0.95))
})

test_that("the CDF is monotone and the bins sum to 1 for any prices", {
  set.seed(1215)
  for (i in 1:300) {
    n <- sample(2:12, 1)
    k <- sort(runif(n, -3, 8))
    p <- runif(n)
    d <- hd_kalshi_distribution(k, p)
    expect_false(is.unsorted(d$cdf))
    expect_true(all(d$bin_prob >= 0))
    expect_equal(sum(d$bin_prob), 1)
    expect_equal(length(d$bin_prob), n + 1L)
    expect_gte(d$s, 0)
  }
})

test_that("the Fed paper's point-mass case has near-zero s", {
  # about 97% on one bin, as the day-before Fed distribution (Fig. 6 of FEDS 2026-010)
  d <- hd_kalshi_distribution(c(4.00, 4.25, 4.50), c(0.99, 0.02, 0.01))
  expect_gt(d$modal_prob, 0.95)
  expect_lt(d$s, 0.1)
})

test_that("distribution inputs that cannot form a distribution abort", {
  expect_snapshot(error = TRUE, hd_kalshi_distribution(1, 0.5))
  expect_snapshot(error = TRUE, hd_kalshi_distribution(c(1, 2), c(0.5, NA)))
  expect_snapshot(error = TRUE, hd_kalshi_distribution(c(1, 1), c(0.5, 0.4)))
  expect_snapshot(error = TRUE, hd_kalshi_distribution(c(1, 2), c(0.5, 1.2)))
  expect_snapshot(error = TRUE, hd_kalshi_distribution(c(1, 2, 3), c(0.5, 0.2)))
  expect_snapshot(error = TRUE, hd_kalshi_distribution("a", 0.5))
})

# ── The per-event row ─────────────────────────────────────────────────

# A seven-strike CPI-like event with prices falling through 0.5 near strike 0.3.
mk_markets <- function(strikes, close = "2026-12-10 13:29:00", settled = 0.3,
                       series = "KXCPI", result = NULL) {
  tickers <- paste0(series, "-26NOV-T", strikes)
  tibble::tibble(
    ticker = tickers, event_ticker = paste0(series, "-26NOV"), strike = strikes,
    result = result %||% ifelse(strikes < settled, "yes", "no"),
    close_time = utc(close), expected_expiration_time = utc(close),
    settled_value = settled, volume = 100
  )
}
mk_strikes <- function(markets, price, n_trades, age = NULL) {
  tibble::tibble(ticker = markets$ticker, price = price, n_trades = n_trades,
                 last_trade_age_h = age %||% ifelse(n_trades > 0, 5, NA_real_))
}
good_strikes <- c(0, 0.1, 0.2, 0.3, 0.4, 0.5, 0.6)
good_prices <- c(0.99, 0.95, 0.80, 0.45, 0.12, 0.03, 0.01)
snap <- utc("2026-12-09 20:00:00")

test_that("a well-traded event is usable and carries its quality columns", {
  m <- mk_markets(good_strikes)
  r <- hd_kalshi_event_row("KXCPI", "KXCPI-26NOV", m, mk_strikes(m, good_prices, c(1, 3, 8, 20, 9, 4, 1)), snap)
  expect_equal(nrow(r), 1L)
  expect_true(r$usable)
  expect_equal(r$unusable_reason, "")
  expect_equal(r$type, "cpi")
  expect_equal(r$release_date, as.Date("2026-12-10"))
  expect_equal(r$hours_to_close, 17.48333, tolerance = 1e-5)
  expect_equal(r$n_trades_week, 46)
  expect_equal(r$focal_strike, 0.3)
  expect_equal(r$n_trades_focal_min, 8)
  expect_equal(r$settled_value, 0.3)
  # the strikes' results bound the settled value: above the highest "yes", at or below the lowest "no"
  expect_equal(c(r$settled_lo, r$settled_hi), c(0.2, 0.3))
  d <- hd_kalshi_distribution(good_strikes, good_prices)
  expect_equal(r$s, d$s)
  expect_equal(r$mean, d$mean)
  # 5-95 cent strikes only: the 0.99 and 0.01 prices are left out (0.95 stays, 0.03 does not)
  expect_equal(r$n_strikes_5_95, 4L)
  expect_equal(r$s_5_95, hd_kalshi_distribution(c(0.1, 0.2, 0.3, 0.4), c(0.95, 0.8, 0.45, 0.12))$s)
  expect_equal(r$age_median_h, 5)
})

test_that("calibration sums add up to the Brier score", {
  m <- mk_markets(good_strikes)
  r <- hd_kalshi_event_row("KXCPI", "KXCPI-26NOV", m, mk_strikes(m, good_prices, rep(5, 7)), snap)
  y <- as.numeric(good_strikes < 0.3)
  expect_equal(r$n_cal, 7)
  expect_equal(r$cal_sum_y, sum(y))
  expect_equal(r$cal_sum_sqerr, sum((good_prices - y)^2))
  expect_equal(r$cal_sum_py, sum(good_prices * y))
})

test_that("each usability failure is named and none is dropped silently", {
  m <- mk_markets(good_strikes)
  base_tr <- c(1, 3, 8, 20, 9, 4, 1)

  thin <- hd_kalshi_event_row("KXCPI", "KXCPI-26NOV", m, mk_strikes(m, good_prices, c(0, 1, 1, 2, 1, 1, 0)), snap)
  expect_false(thin$usable)
  expect_match(thin$unusable_reason, "fewer than 10 trades")

  gap <- hd_kalshi_event_row("KXCPI", "KXCPI-26NOV", m, mk_strikes(m, good_prices, c(5, 5, 5, 0, 5, 5, 5)), snap)
  expect_false(gap$usable)
  expect_match(gap$unusable_reason, "focal strike or a neighbour had no trade")

  edge <- hd_kalshi_event_row("KXCPI", "KXCPI-26NOV", m,
                              mk_strikes(m, c(0.49, 0.3, 0.2, 0.1, 0.05, 0.03, 0.01), base_tr), snap)
  expect_false(edge$usable)
  expect_match(edge$unusable_reason, "edge of the ladder")

  unpriced <- hd_kalshi_event_row("KXCPI", "KXCPI-26NOV", m,
                                  mk_strikes(m, c(NA, NA, NA, NA, NA, 0.1, 0.05), base_tr), snap)
  expect_false(unpriced$usable)
  expect_match(unpriced$unusable_reason, "fewer than 3 priced strikes")
  expect_equal(unpriced$n_priced, 2L)

  one <- mk_markets(0.25, series = "KXFED", settled = 0.25)
  single <- hd_kalshi_event_row("KXFED", "KXFED-26NOV", one, mk_strikes(one, 0.5, 40), snap)
  expect_false(single$usable)
  expect_true(is.na(single$s))
  expect_equal(single$n_priced, 1L)

  skewed <- m; skewed$close_time[7] <- utc("2026-12-12 13:29:00")
  late <- hd_kalshi_event_row("KXCPI", "KXCPI-26NOV", skewed, mk_strikes(skewed, good_prices, base_tr), snap)
  expect_false(late$usable)
  expect_match(late$unusable_reason, "close times differ")

  # a recorded settled value outside what the strikes' results allow
  off <- hd_kalshi_event_row("KXCPI", "KXCPI-26NOV", mk_markets(good_strikes, settled = 0.5, result = m$result),
                             mk_strikes(m, good_prices, base_tr), snap)
  expect_false(off$usable)
  expect_match(off$unusable_reason, "settled value disagrees")

  # results that contradict each other (a "yes" above a "no")
  flipped <- mk_markets(good_strikes, result = rev(m$result))
  odd <- hd_kalshi_event_row("KXCPI", "KXCPI-26NOV", flipped, mk_strikes(flipped, good_prices, base_tr), snap)
  expect_false(odd$usable)
  expect_match(odd$unusable_reason, "contradict")

  # no recorded number: usable on the strikes alone, the bounds still known
  words <- m; words$settled_value <- NA_real_
  nw <- hd_kalshi_event_row("KXCPI", "KXCPI-26NOV", words, mk_strikes(words, good_prices, base_tr), snap)
  expect_true(nw$usable)
  expect_true(is.na(nw$settled_value))
  expect_equal(c(nw$settled_lo, nw$settled_hi), c(0.2, 0.3))

  # several failures are all listed
  both <- hd_kalshi_event_row("KXCPI", "KXCPI-26NOV", m, mk_strikes(m, good_prices, c(0, 0, 0, 1, 0, 0, 0)), snap)
  expect_match(both$unusable_reason, "fewer than 10 trades")
  expect_match(both$unusable_reason, "neighbour had no trade")
})

test_that("event rows reject mismatched inputs", {
  m <- mk_markets(good_strikes)
  s <- mk_strikes(m, good_prices, rep(5, 7))
  expect_snapshot(error = TRUE, hd_kalshi_event_row("KXCPI", "KXFED-26NOV", m, s, snap))
  expect_snapshot(error = TRUE, hd_kalshi_event_row("KXCPI", "KXCPI-26NOV", m, s[-1, ], snap))
  expect_snapshot(error = TRUE, hd_kalshi_event_row("KXCPI", "KXCPI-26NOV", m, s["ticker"], snap))
})

# ── Fetching, with a fake API built from the fixtures ─────────────────

fake_api <- function(hist = list(markets = list(), cursor = ""), live = list(markets = list(), cursor = ""),
                     strike_price = function(k) 0.5, trades_per_market = 6) {
  calls <- new.env()
  calls$paths <- character()
  fn <- function(path, query) {
    calls$paths <- c(calls$paths, path)
    if (path == "/historical/markets") return(hist)
    if (path == "/markets") return(live)
    end <- query$end_ts %||% query$max_ts
    tk <- sub(".*/markets/([^/]+)/candlesticks$", "\\1", path)
    if (grepl("candlesticks$", path)) {
      k <- as.numeric(sub(".*-T", "", tk))
      px <- sprintf("%.4f", strike_price(k))
      return(list(candlesticks = list(
        list(end_period_ts = end - 3600, price = list(previous = px), volume = "0.00"),
        list(end_period_ts = end, price = list(close = px, previous = px), volume = "4.00"),
        # a candle after the snapshot must never be used
        list(end_period_ts = end + 3600, price = list(close = "0.9999", previous = "0.9999"), volume = "1.00")
      )))
    }
    list(trades = c(
      list(list(created_time = format(utc("1970-01-01") + end + 60, "%Y-%m-%dT%H:%M:%SZ"),
                count_fp = "1.00", yes_price_dollars = "0.9999")),
      lapply(seq_len(trades_per_market), function(i) {
        list(created_time = format(utc("1970-01-01") + end - 3600 * i, "%Y-%m-%dT%H:%M:%SZ"),
             count_fp = "5.00", yes_price_dollars = "0.5000")
      })
    ), cursor = "")
  }
  list(get = fn, calls = calls)
}

test_that("an event is built from the historical endpoint when it holds the markets", {
  api <- fake_api(hist = fx("markets_fed_24dec_hist.json"), strike_price = function(k) 1 / (1 + exp((k - 4.6) / 0.12)))
  r <- hd_kalshi_build_event("KXFED", "FED-24DEC", api$get)
  expect_equal(r$release_date, as.Date("2024-12-18"))
  # five weekdays before Wed 2024-12-18 is Wed 2024-12-11, 20:00 UTC
  expect_equal(r$snapshot_time, utc("2024-12-11 20:00:00"))
  expect_equal(r$n_priced, 6L)
  # the candle after the snapshot and the trade after it are ignored
  expect_equal(r$n_trades_week, 36)
  expect_equal(r$age_min_h, 1)
  expect_false(any(grepl("^/markets$", api$calls$paths)))
  expect_true(all(grepl("^/historical/", api$calls$paths)))
  expect_true(r$s > 0)
})

test_that("an event is built from the live endpoint when the historical set is empty", {
  api <- fake_api(live = fx("markets_u3_26nov_live.json"), strike_price = function(k) 1 / (1 + exp((k - 4.1) / 0.2)))
  r <- hd_kalshi_build_event("KXU3", "KXU3-26NOV", api$get)
  expect_equal(r$release_date, as.Date("2026-12-04"))
  expect_equal(r$snapshot_time, utc("2026-12-03 20:00:00"))
  expect_true(any(grepl("^/series/KXU3/markets/KXU3-26NOV-T[0-9.]+/candlesticks$", api$calls$paths)))
  expect_true(any(api$calls$paths == "/markets/trades"))
  expect_equal(r$settled_value, 4)
})

test_that("an event found on neither endpoint aborts", {
  api <- fake_api()
  expect_snapshot(error = TRUE, hd_kalshi_build_event("KXCPI", "KXCPI-26NOV", api$get))
  expect_snapshot(error = TRUE, hd_kalshi_fetch_candles("KXCPI-26NOV-T0.3", "KXCPI", "elsewhere", 0, 1, api$get))
})

test_that("paged replies are followed to the end", {
  pages <- list(
    list(events = fx("events_kxfed.json")$events[1], cursor = "p2"),
    list(events = fx("events_kxfed.json")$events[2], cursor = "p3"),
    list(events = fx("events_kxfed.json")$events[3], cursor = "")
  )
  seen <- character()
  get <- function(path, query) {
    seen <<- c(seen, query$cursor %||% "first")
    pages[[length(seen)]]
  }
  ev <- hd_kalshi_fetch_events("KXFED", get)
  expect_equal(nrow(ev), 3L)
  expect_equal(seen, c("first", "p2", "p3"))

  endless <- function(path, query) list(events = list(), cursor = "again")
  expect_snapshot(error = TRUE, .kalshi_paged(endless, "/events", list(), identity, "Test pages", max_pages = 3L))
})

# ── Reports ───────────────────────────────────────────────────────────

mk_events <- function(type, s, usable = TRUE, start = as.Date("2023-01-01"), by = 30) {
  n <- length(s)
  tibble::tibble(type = type, s = s, usable = usable, release_date = start + by * (seq_len(n) - 1L))
}

test_that("the prior median is the lower middle value, rounded, from strictly earlier dates", {
  # s in order 5,1,3,2,4,9 with prior_min 2. Priors: none, {5}, {1,5} -> 1, {1,3,5} -> 3,
  # {1,2,3,5} -> the LOWER middle value 2 (not 2.5), {1,2,3,4,5} -> 3.
  expect_equal(hd_kalshi_prior_median(c(5, 1, 3, 2, 4, 9), prior_min = 2L), c(NA, NA, 1, 3, 2, 3))
  # a median is always an observed value, so an event can tie it
  expect_true(hd_kalshi_prior_median(c(1, 2, 3, 4, 2), prior_min = 4L)[5] %in% c(1, 2, 3, 4))
  # input order does not matter, only the dates do
  d <- as.Date("2024-01-01") + c(4, 0, 2, 1, 3)
  expect_equal(hd_kalshi_prior_median(c(9, 1, 3, 2, 4), d, prior_min = 2L), c(2, NA, 1, NA, 2))
  # rounding to 0.01 comes first: 0.101 and 0.104 are the same value
  expect_equal(hd_kalshi_prior_median(c(0.101, 0.104, 0.5), prior_min = 2L)[3], 0.1)
  # the default needs 8 priors
  expect_true(all(is.na(hd_kalshi_prior_median(1:8 / 10)))) # event 8 has 7 priors
  expect_false(is.na(hd_kalshi_prior_median(1:9 / 10)[9]))
  # events on the same date are not priors of each other
  expect_equal(hd_kalshi_prior_median(c(1, 2, 3), rep(as.Date("2024-01-01"), 3), prior_min = 1L), rep(NA_real_, 3))
  expect_snapshot(error = TRUE, hd_kalshi_prior_median(c(1, NA)))
})

test_that("the gate reports the original and the revised result side by side", {
  ok <- mk_events("cpi", seq(0.1, 3, length.out = 40))
  stuck <- mk_events("fed", c(rep(0.05, 12), seq(0.1, 3, length.out = 28)))
  few <- mk_events("gdp", rep(c(0.5, 0.6, 0.7), length.out = 22))
  none <- mk_events("unemployment", c(0.1, 0.2), usable = FALSE)
  g <- hd_kalshi_gate(dplyr::bind_rows(ok, stuck, few, none))
  expect_equal(names(g), c("type", "n_usable", "n_distinct", "max_share", "orig_pass", "n_with_priors",
                           "median_tie_share", "pass", "reason"))
  expect_equal(g$type, c("cpi", "fed", "gdp", "unemployment"))
  expect_equal(g$orig_pass, c(TRUE, FALSE, FALSE, FALSE))
  expect_equal(g$pass, c(TRUE, FALSE, FALSE, FALSE))
  expect_match(g$reason[2], "one value holds 30%")
  expect_match(g$reason[3], "one value holds 36%")
  expect_equal(g$reason[4], "no usable events")
  expect_equal(g$n_distinct[1], 40L)
  expect_equal(g$n_with_priors[1], 32L)      # 40 events, the first 8 are only history
  expect_equal(g$median_tie_share[1], 0)     # strictly rising s never equals an earlier median
})

test_that("a type can fail the original gate on the distinct count and pass the revised one", {
  # 12 distinct values in a scrambled order: the count (12) is below 20, but no value is common
  # and few events tie the prior median. This is the shape of the real Step 1 result.
  set.seed(1217)
  s <- sample(rep(seq(0.1, 1.2, by = 0.1), length.out = 48))
  g <- hd_kalshi_gate(mk_events("cpi", s))
  expect_equal(g$n_distinct, 12L)
  expect_false(g$orig_pass)
  expect_true(g$max_share <= 0.25)
  expect_true(g$median_tie_share <= 0.25)
  expect_true(g$pass)
  expect_equal(g$reason, "")
})

test_that("a type can pass condition (a) and fail condition (b), the prior-median ties", {
  # 8 history events 0.1..0.8 (prior median 0.4), then nine events at exactly 0.4 (each ties the
  # median), then 23 distinct values above 0.8. Value 0.4 holds 10 of 40 events = 25%: (a) passes
  # (the limit is "more than 25%"). Of the 32 events with 8 priors, 9 tie the median = 28%: (b) fails.
  s <- c(1:8 / 10, rep(0.4, 9), 1 + 0.1 * (0:22))
  ev <- mk_events("cpi", s)
  g <- hd_kalshi_gate(ev)
  expect_equal(g$n_usable, 40L)
  expect_equal(g$max_share, 0.25)
  expect_equal(g$n_with_priors, 32L)
  expect_equal(g$median_tie_share, 9 / 32)
  expect_false(g$pass)
  expect_match(g$reason, "28% of events tie the prior median")
  expect_false(grepl("one value holds", g$reason))   # (a) did not fire
  # the same data without the nine ties passes both
  clean <- hd_kalshi_gate(mk_events("cpi", c(1:8 / 10, 1 + 0.1 * (0:31))))
  expect_true(clean$pass)
})

test_that("a type with 8 or fewer usable events cannot be tested on the prior median", {
  g <- hd_kalshi_gate(mk_events("gdp", seq(0.1, 0.8, by = 0.1)))
  expect_equal(g$n_with_priors, 0L)
  expect_true(is.na(g$median_tie_share))
  expect_false(g$pass)
  expect_match(g$reason, "no event has 8 prior usable events")
  # the GDP case of the real run: 17 usable events leave 9 with 8 priors
  expect_equal(hd_kalshi_gate(mk_events("gdp", seq(0.1, 1.7, by = 0.1)))$n_with_priors, 9L)
})

test_that("the gate rounds s to 0.01 before counting values", {
  s <- c(rep(c(0.101, 0.102, 0.103), 4), seq(1, 2, length.out = 30))
  g <- hd_kalshi_gate(mk_events("cpi", s))
  # the three near-equal values count as one: 1 + 30 distinct, 12 of 42 events at 0.10
  expect_equal(g$n_distinct, 31L)
  expect_equal(g$max_share, 12 / 42)
})

test_that("power matches the plan's figures", {
  gate <- tibble::tibble(type = c("a", "b"), pass = TRUE)
  mk <- function(n_a, n_b) {
    dplyr::bind_rows(
      mk_events("a", rep(1, n_a), start = as.Date("2020-01-01"), by = 7),
      mk_events("b", rep(1, n_b), start = as.Date("2020-01-02"), by = 7)
    )
  }
  p <- hd_kalshi_power(mk(86, 86), gate)
  expect_equal(p$n_event_days, c(172L, 156L))  # 8 prior events dropped per type
  expect_equal(p$detectable_r[2], tanh((qnorm(0.975) + qnorm(0.8)) / sqrt(156 - 3)))
  expect_true(all(p$meets_min))
  expect_equal(p$decisive, c(FALSE, TRUE))
  # the plan's reference values: n = 163 -> 0.22, n = 80 -> 0.31, n = 43 -> 0.42
  r <- function(n) hd_kalshi_power(mk_events("a", rep(1, n + 8L)), tibble::tibble(type = "a", pass = TRUE))$detectable_r[2]
  expect_equal(round(r(163), 2), 0.22)
  expect_equal(round(r(80), 2), 0.31)
  expect_equal(round(r(43), 2), 0.42)
})

test_that("power: below the minimum, or with a failed type, Step 2 does not run", {
  gate <- tibble::tibble(type = c("a", "b"), pass = c(TRUE, FALSE))
  ev <- dplyr::bind_rows(mk_events("a", rep(1, 60)), mk_events("b", rep(1, 200)))
  p <- hd_kalshi_power(ev, gate)
  expect_equal(p$n_event_days, c(60L, 52L))   # the failed type is not counted
  expect_false(p$meets_min[2])
  none <- hd_kalshi_power(ev, tibble::tibble(type = "a", pass = FALSE))
  expect_equal(none$n_event_days, c(0L, 0L))
  expect_true(all(is.na(none$detectable_r)))
})

# Calibration: build per-event sums from strike-level data and compare with a direct fit.
cal_events <- function(strikes) {
  by_event <- split(strikes, strikes$event)
  dplyr::bind_rows(lapply(names(by_event), function(e) {
    d <- by_event[[e]]
    tibble::tibble(type = d$type[1], usable = TRUE, n_cal = nrow(d), cal_sum_p = sum(d$p),
                   cal_sum_y = sum(d$y), cal_sum_pp = sum(d$p^2), cal_sum_py = sum(d$p * d$y),
                   cal_sum_sqerr = sum((d$p - d$y)^2))
  }))
}

test_that("calibration reproduces a direct strike-level fit and clustered interval", {
  set.seed(7)
  n_ev <- 60
  st <- dplyr::bind_rows(lapply(seq_len(n_ev), function(e) {
    p <- sort(runif(8), decreasing = TRUE)
    tibble::tibble(event = e, type = "cpi", p = p, y = rbinom(8, 1, pmin(pmax(0.1 + 0.8 * p, 0), 1)))
  }))
  cal <- hd_kalshi_calibration(cal_events(st))
  expect_equal(cal$n_events, n_ev)
  expect_equal(cal$n_strikes, nrow(st))
  expect_equal(cal$brier, mean((st$p - st$y)^2))
  fit <- lm(y ~ p, data = st)
  expect_equal(cal$slope, unname(coef(fit)[2]))
  expect_equal(cal$intercept, unname(coef(fit)[1]))
  # cluster-robust variance from the strike-level scores, CR1 factor G / (G - 1)
  X <- cbind(1, st$p)
  res <- st$y - drop(X %*% coef(fit))
  scores <- rowsum(X * res, st$event)
  v <- solve(crossprod(X)) %*% crossprod(scores) %*% solve(crossprod(X)) * n_ev / (n_ev - 1)
  expect_equal(cal$slope_se, sqrt(v[2, 2]))
  expect_equal(cal$slope_hi - cal$slope, qt(0.975, n_ev - 1) * sqrt(v[2, 2]))
  # the clustered error is not the naive one (strikes of an event are not independent)
  expect_false(isTRUE(all.equal(cal$slope_se, summary(fit)$coefficients[2, 2])))
})

test_that("calibration says why it has no interval", {
  one <- tibble::tibble(type = "gdp", usable = TRUE, n_cal = 5, cal_sum_p = 2.5, cal_sum_y = 2,
                        cal_sum_pp = 1.5, cal_sum_py = 1, cal_sum_sqerr = 1.2)
  cal <- hd_kalshi_calibration(one)
  expect_equal(cal$note, "fewer than 3 events: no interval")
  expect_true(is.na(cal$slope))
  expect_equal(cal$brier, 0.24)
  flat <- dplyr::bind_rows(rep(list(tibble::tibble(type = "cpi", usable = TRUE, n_cal = 4, cal_sum_p = 2,
                                                   cal_sum_y = 2, cal_sum_pp = 1, cal_sum_py = 1,
                                                   cal_sum_sqerr = 1)), 5))
  expect_equal(hd_kalshi_calibration(flat)$note, "prices do not vary: no slope")
  expect_snapshot(error = TRUE, hd_kalshi_calibration(tibble::tibble(type = "cpi")))
})

# ── Reading the stored table ──────────────────────────────────────────

test_that("the stored table reads back and a bad file aborts", {
  skip_if_not_installed("arrow")
  m <- mk_markets(good_strikes)
  row <- hd_kalshi_event_row("KXCPI", "KXCPI-26NOV", m, mk_strikes(m, good_prices, c(1, 3, 8, 20, 9, 4, 1)), snap)
  f <- withr::local_tempfile(fileext = ".parquet")
  arrow::write_parquet(row, f)
  back <- hd_kalshi_events_read(f)
  expect_equal(back$event_ticker, "KXCPI-26NOV")
  expect_equal(back$s, row$s)

  withr::local_envvar(HD_KALSHI_EVENTS_PATH = f)
  expect_equal(nrow(hd_kalshi_events_read()), 1L)

  g <- withr::local_tempfile(fileext = ".parquet")
  arrow::write_parquet(row[setdiff(names(row), "s")], g)
  expect_error(hd_kalshi_events_read(g), class = "hd_kalshi_bad_table")
  expect_snapshot(error = TRUE, hd_kalshi_events_read(g), transform = function(x) gsub(g, "<file>", x, fixed = TRUE))

  expect_error(hd_kalshi_events_read(file.path(tempdir(), "no-such.parquet")), class = "hd_kalshi_bad_table")

  h <- withr::local_tempfile(fileext = ".parquet")
  arrow::write_parquet(row[0, ], h)
  expect_snapshot(error = TRUE, hd_kalshi_events_read(h), transform = function(x) gsub(h, "<file>", x, fixed = TRUE))
})

test_that("a negative strike in a ticker (TN0.4) and a settled 'Above  X' text parse", {
  expect_equal(historicaldata:::.kalshi_strike_from_ticker("CPI-22AUG-TN0.4"), -0.4)
  expect_equal(historicaldata:::.kalshi_strike_from_ticker("CPI-22AUG-T0.4"), 0.4)
  expect_equal(historicaldata:::.kalshi_strike_from_ticker("KXCPI-26JAN-T-0.1"), -0.1)
  expect_true(is.na(historicaldata:::.kalshi_settled_value("Above 3.50%", "KXFED", "KXFED-26JAN-T5.25")))
  expect_true(is.na(historicaldata:::.kalshi_settled_value("Above   3.50", "KXFED", "KXFED-26JAN-T5.25")))
  expect_true(is.na(historicaldata:::.kalshi_settled_value("Below -0.4", "KXCPI", "CPI-22AUG-TN0.4")))
})

test_that("a ticker with a space is encoded in the request path", {
  skip_if_not_installed("httr2")
  seen <- NULL
  httr2::local_mocked_responses(function(req) {
    seen <<- req$url
    httr2::response_json(body = list(ok = TRUE))
  })
  hd_kalshi_get("/historical/markets/GDP-232022 Q4-T1.0/candlesticks", base = "https://example.invalid/v2")
  expect_equal(seen, "https://example.invalid/v2/historical/markets/GDP-232022%20Q4-T1.0/candlesticks")
})
