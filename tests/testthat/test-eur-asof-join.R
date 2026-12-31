testthat::local_edition(3)
# #1291: each fund's return day is paired with the regime row known when its
# position was set, instead of an inner join on the US trading calendar.
#
# The regime row dated d carries the VIX close of the US session BEFORE d (the
# previous row of the regime table). A European-listed fund (EXSA.DE) sets its
# position for return day t at the close of its previous trading day p(t), about
# 17:30 CET; a US session closes about 22:15 CET, so it may use only a regime
# row dated on or before p(t). A US-listed fund keeps the same-date pairing
# (the SPY overlay's). All data are synthetic.

source(here::here("R/eur_etf_frozen.R"))

d <- function(...) as.Date(c(...))
.regime <- function(dates) {
  dates <- as.Date(dates)
  tibble::tibble(date = dates, regime = format(dates), exposure = seq_along(dates) / 100,
                 rf_lag = 0)
}
.px <- function(ticker, dates) {
  dates <- as.Date(dates)
  tibble::tibble(date = dates, ticker = ticker, adj_close = 100 * 1.01^seq_along(dates))
}
labs <- c(EUR = "Europe fund", USF = "US fund")
run <- function(prices, regime, ...) {
  eur_daily_from_prices(prices, regime, c("EUR", "USF"), labs, us_tickers = "USF", ...)
}
# the regime row (its date) each kept return day was paired with
matched <- function(out, tkr) {
  o <- out[out$ticker == tkr, ]
  stats::setNames(o$regime, format(o$date))
}

# US sessions; 2020-01-06 is a US holiday here (no regime row).
us_days <- c("2020-01-02", "2020-01-03", "2020-01-07", "2020-01-08", "2020-01-09", "2020-01-10")

test_that("the venue home and the age cap are fixed in one place", {
  expect_identical(EUR_US_FUND_TICKERS, c("EWG", "EWQ", "FEZ", "VGK"))
  expect_false("EXSA.DE" %in% EUR_US_FUND_TICKERS)
  expect_true(all(EUR_US_FUND_TICKERS %in% EUR_ETF_TICKERS))
  expect_identical(EUR_REGIME_MAX_AGE_DAYS, 7L)
  # the signature carries both homes as defaults
  expect_snapshot(args(eur_daily_from_prices))
  # eur_params reads both homes instead of typing a second copy
  source(here::here("R/plan_european_overlay.R"), local = TRUE)
  tl <- plan_european_overlay()
  cmd <- deparse(tl[[which(vapply(tl, function(t) identical(t$settings$name, "eur_params"),
                                  logical(1)))]]$command$expr[[1]])
  expect_true(any(grepl("us_tickers = EUR_US_FUND_TICKERS", cmd, fixed = TRUE)))
  expect_true(any(grepl("regime_max_age_days = EUR_REGIME_MAX_AGE_DAYS", cmd, fixed = TRUE)))
})

test_that("a US-holiday Xetra day is kept and gets the previous US session's regime", {
  p <- .px("EUR", c("2020-01-02", "2020-01-03", "2020-01-06", "2020-01-07", "2020-01-08"))
  out <- run(p, .regime(us_days))
  m <- matched(out, "EUR")
  # all four return days kept (an inner join on the US calendar loses 2020-01-06)
  expect_identical(names(m), c("2020-01-03", "2020-01-06", "2020-01-07", "2020-01-08"))
  # position date = previous Xetra day: 01-03 -> row of 01-02; 01-06 -> row 01-03;
  # 01-07 (previous Xetra day 01-06 is a US holiday) -> latest row on or before it = 01-03
  expect_identical(unname(m), c("2020-01-02", "2020-01-03", "2020-01-03", "2020-01-07"))
})

test_that("after a Xetra-only holiday the in-between US session is not used", {
  # Xetra shut on 2020-01-06 (Mon) while the US trades on 01-07 and 01-08 ... here the
  # US is open on 01-06 too, so 01-06 is a US session Xetra never saw.
  us <- c("2020-01-02", "2020-01-03", "2020-01-06", "2020-01-07", "2020-01-08")
  p <- .px("EUR", c("2020-01-02", "2020-01-03", "2020-01-07", "2020-01-08"))
  out <- run(p, .regime(us))
  m <- matched(out, "EUR")
  # return day 01-07: previous Xetra day is 01-03, so the row of 01-03, NOT 01-06 or 01-07
  expect_identical(unname(m[["2020-01-07"]]), "2020-01-03")
  # planted fault: keying on the return day pairs it with its own date, a row whose VIX
  # (the US session 01-06) closed after Xetra's close of 01-03, when the position was set
  bad <- run(p, .regime(us), key_rule = "return_date")
  expect_identical(unname(matched(bad, "EUR")[["2020-01-07"]]), "2020-01-07")
  expect_false(identical(matched(bad, "EUR"), m))
})

test_that("a US-listed fund keeps the same-date pairing", {
  p <- .px("USF", c("2020-01-02", "2020-01-03", "2020-01-07", "2020-01-08"))
  out <- run(p, .regime(us_days))
  expect_identical(unname(matched(out, "USF")), c("2020-01-03", "2020-01-07", "2020-01-08"))
  # the key rule does not change a US-listed fund
  same <- run(p, .regime(us_days), key_rule = "return_date")
  expect_identical(matched(same, "USF"), matched(out, "USF"))
})

test_that("a return day whose key is after the last regime date is dropped and counted", {
  rg <- .regime(c("2020-01-08", "2020-01-09", "2020-01-10"))
  # Xetra days 01-09 .. 01-17: keys (previous Xetra day) 01-08 .. 01-16
  eu_days <- c("2020-01-08", "2020-01-09", "2020-01-10", "2020-01-13", "2020-01-14",
               "2020-01-15", "2020-01-16", "2020-01-17")
  out <- run(.px("EUR", eu_days), rg)
  rep <- attr(out, "join_report")
  e <- rep[rep$ticker == "EUR", ]
  # return days 01-09, 01-10, 01-13 have keys 01-08, 01-09, 01-10 (<= last regime date): kept
  expect_identical(format(out$date[out$ticker == "EUR"]), c("2020-01-09", "2020-01-10", "2020-01-13"))
  # 01-14 .. 01-17 have keys after 01-10: dropped, not carried on a stale regime
  expect_identical(e$n_dropped_end, 4L)
  expect_identical(e$n_kept, 3L)
  # the whole report, one row per fund, as a reviewer reads it
  expect_snapshot(as.data.frame(rep))
  # a US-listed fund: return day 01-13 has key 01-13 > 01-10, dropped
  u <- run(.px("USF", c("2020-01-09", "2020-01-10", "2020-01-13", "2020-01-14")), rg)
  expect_identical(format(u$date[u$ticker == "USF"]), "2020-01-10")
  expect_identical(attr(u, "join_report")$n_dropped_end[attr(u, "join_report")$ticker == "USF"], 2L)
})

test_that("a day whose key equals the last regime date is kept (EXSA.DE return day after the end)", {
  rg <- .regime(c("2020-01-08", "2020-01-09", "2020-01-10"))
  out <- run(.px("EUR", c("2020-01-10", "2020-01-13", "2020-01-14")), rg)
  # return day 01-13 has key 01-10 = last regime date: kept; 01-14 has key 01-13: dropped
  expect_identical(format(out$date[out$ticker == "EUR"]), "2020-01-13")
  expect_identical(unname(matched(out, "EUR")), "2020-01-10")
})

test_that("age equal to the cap is kept, one day more is dropped and counted", {
  # a hole in the regime table: rows on 01-01 and 01-30, a US fund pairs on the return day
  rg <- .regime(c("2020-01-01", "2020-01-30"))
  p <- .px("USF", c("2020-01-07", "2020-01-08", "2020-01-09", "2020-01-10"))
  out <- run(p, rg)
  # return days 01-08 (age 7), 01-09 (age 8), 01-10 (age 9)
  expect_identical(format(out$date), "2020-01-08")
  rep <- attr(out, "join_report")
  expect_identical(rep$n_dropped_stale[rep$ticker == "USF"], 2L)
  expect_identical(rep$n_kept[rep$ticker == "USF"], 1L)
  # the cap is a parameter: with 8 days allowed 01-09 is kept too
  out8 <- run(p, rg, max_age_days = 8L)
  expect_identical(format(out8$date), c("2020-01-08", "2020-01-09"))
})

test_that("the report adds up and counts days before the first regime row", {
  rg <- .regime(c("2020-01-03", "2020-01-06", "2020-01-07"))
  p <- .px("USF", c("2020-01-01", "2020-01-02", "2020-01-03", "2020-01-06", "2020-01-07", "2020-01-08"))
  out <- run(p, rg)
  rep <- attr(out, "join_report")
  u <- rep[rep$ticker == "USF", ]
  expect_identical(u$n_returns, 5L)
  expect_identical(u$n_dropped_before_start, 1L)  # return day 01-02
  expect_identical(u$n_dropped_end, 1L)           # return day 01-08
  expect_identical(u$n_kept, 3L)
  expect_identical(u$n_returns, u$n_kept + u$n_dropped_before_start + u$n_dropped_end + u$n_dropped_stale)
  expect_identical(u$listing, "US")
  expect_true(is.na(u$n_lookahead))
})

test_that("look-ahead days are counted for a European-listed fund: 0 on the position date, more on the return day", {
  us <- c("2020-01-02", "2020-01-03", "2020-01-06", "2020-01-07", "2020-01-08", "2020-01-09")
  p <- .px("EUR", c("2020-01-02", "2020-01-03", "2020-01-06", "2020-01-07", "2020-01-08", "2020-01-09"))
  ok <- attr(run(p, .regime(us)), "join_report")
  expect_identical(ok$n_lookahead[ok$ticker == "EUR"], 0L)
  # keyed on the return day, each row's VIX session (the previous row) is on or after p(t)
  bad <- attr(run(p, .regime(us), key_rule = "return_date"), "join_report")
  expect_gt(bad$n_lookahead[bad$ticker == "EUR"], 0L)
})

test_that("a regime table with a repeated date or no rows aborts", {
  p <- .px("USF", c("2020-01-02", "2020-01-03"))
  rg <- .regime(c("2020-01-02", "2020-01-02", "2020-01-03"))
  expect_error(run(p, rg), class = "eur_regime_bad_table")
  expect_snapshot(error = TRUE, run(p, rg))
  expect_error(run(p, .regime(character(0))), class = "eur_regime_bad_table")
})

test_that("the output keeps the columns the targets read", {
  out <- run(.px("USF", c("2020-01-02", "2020-01-03")), .regime(c("2020-01-02", "2020-01-03")))
  expect_identical(names(out), c("date", "ticker", "label", "eu_ret", "regime", "exposure", "rf_lag"))
  expect_s3_class(attr(out, "join_report"), "tbl_df")
})

test_that("the report line says what was dropped and why", {
  rep <- tibble::tibble(
    ticker = c("EXSA.DE", "FEZ"), listing = c("Europe", "US"),
    n_returns = c(100L, 90L), n_kept = c(80L, 85L), n_dropped_before_start = c(0L, 0L),
    n_dropped_end = c(18L, 5L), n_dropped_stale = c(2L, 0L), n_lookahead = c(0L, NA)
  )
  expect_snapshot(cat(eur_join_report_message(rep), sep = "\n"))
})
