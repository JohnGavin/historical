testthat::local_edition(3)
# R/hl_closed_market.R (#1080 step 1). SYNTHETIC fixtures only: no Hyperliquid
# premium or return value is read here. Each check was shown red on a planted
# fault (see the comments marked PLANTED) before it was left green.

source(here::here("R/utils_nyse_sessions.R"))
source(here::here("R/hl_closed_market.R"))

.utc <- function(x) as.POSIXct(x, tz = "UTC")

# ---- US-listing classifier --------------------------------------------------

test_that("hl_us_listing_class places each market from machine-readable fields", {
  ln <- c("Apple Inc. common stock (Nasdaq: AAPL)",
          "iShares MSCI Japan ETF (NYSE Arca: EWJ)",
          "SK hynix Inc. common share (KRX: 000660)",
          NA, NA, NA, NA, NA)
  ct <- c("stock", "etf", "stock", "commodity", "index", "index", "fx", NA)
  df <- c(NA, NA, NA, NA,
          "S&P500 references the S&P 500 Index of U.S. companies",
          "JP225 references the Japan 225",
          NA, NA)
  r <- hl_us_listing_class(ln, ct, df)
  expect_identical(r$us_class, c("us_stock_or_etf", "us_stock_or_etf", "non_us_listed",
                                 "not_equity", "us_index", "non_us_index",
                                 "not_equity", NA))
  expect_identical(r$in_scope, c(TRUE, TRUE, FALSE, FALSE, TRUE, FALSE, FALSE, NA))
  # an unclassifiable market is flagged MANUAL and is NOT silently in or out of scope
  expect_identical(r$source[8], "# MANUAL: no source")
  expect_false(any(r$source[1:7] == "# MANUAL: no source"))
})

test_that("hl_us_listing_class rejects ragged inputs", {
  expect_error(hl_us_listing_class("a", c("x", "y"), "z"), "equal length")
})

# ---- the signal / return convention ----------------------------------------

# One coin, hourly stamps; every premium, price and rate is a hand-typed value.
.hand <- function() {
  t0 <- .utc("2026-03-03 00:00:00")   # a Tuesday
  stamps <- t0 + 3600 * (0:40)
  funding <- data.frame(coin = "xyz:T", time = stamps,
                        premium = c(rep(0.0010, 30), 0.0050, rep(0.0010, 10)),
                        funding_rate = 0.0001, stringsAsFactors = FALSE)
  bars <- data.frame(coin = "xyz:T", time = stamps, open = 100,
                     close = 100 * exp(0.002), n_trades = 50, traded = TRUE,
                     stringsAsFactors = FALSE)
  list(funding = funding, bars = bars)
}

test_that("the panel row is hand-checkable: z, y and the funding hour", {
  h <- .hand()
  pn <- cm_build_panel(h$funding, h$bars, skip = 0L)
  # signal stamped t0+30h has premium 0.0050; its prior-24 mean is 0.0010
  row <- pn[pn$signal_time == .utc("2026-03-03 00:00:00") + 3600 * 30, ]
  expect_equal(nrow(row), 1L)
  expect_equal(row$z, 0.0050 - 0.0010)
  # the return bar opens AT the stamp; the funding paid is the row stamped one hour later
  expect_equal(row$bar_open, row$signal_time)
  expect_equal(row$y, 0.002 - 0.0001)
})

test_that("skip = 1 moves the return bar one hour after the signal stamp", {
  h <- .hand()
  pn <- cm_build_panel(h$funding, h$bars, skip = 1L)
  expect_true(all(as.numeric(pn$bar_open) - as.numeric(pn$signal_time) == 3600))
})

test_that("a signal never sees a return bar that opened before its stamp", {
  h <- .hand()
  for (s in 0:2) {
    pn <- cm_build_panel(h$funding, h$bars, skip = s)
    expect_true(all(pn$bar_open >= pn$signal_time))
  }
})

test_that("minimum trades and untraded bars are dropped", {
  h <- .hand()
  h$bars$n_trades[h$bars$time == .utc("2026-03-03 00:00:00") + 3600 * 30] <- 5
  h$bars$traded[h$bars$time == .utc("2026-03-03 00:00:00") + 3600 * 31] <- FALSE
  pn <- cm_build_panel(h$funding, h$bars, skip = 0L, min_trades = 20L)
  expect_false(any(pn$signal_time == .utc("2026-03-03 00:00:00") + 3600 * 30))
  expect_false(any(pn$signal_time == .utc("2026-03-03 00:00:00") + 3600 * 31))
})

test_that("the 09:30 New York bar is dropped on a trading day but not on a weekend", {
  # 2026-03-03 (Tue) is EST: 09:30 NY = 14:30 UTC, so the 14:00 UTC bar straddles it.
  # 2026-03-07 (Sat): the same clock hour has no open, so nothing is dropped.
  mk <- function(day) {
    stamps <- .utc(paste(day, "00:00:00")) + 3600 * (0:47)
    list(funding = data.frame(coin = "xyz:T", time = stamps, premium = 0.001,
                              funding_rate = 0, stringsAsFactors = FALSE),
         bars = data.frame(coin = "xyz:T", time = stamps, open = 100, close = 100,
                           n_trades = 50, traded = TRUE, stringsAsFactors = FALSE))
  }
  tue <- mk("2026-03-03"); sat <- mk("2026-03-07")
  p_tue <- cm_build_panel(tue$funding, tue$bars)
  p_sat <- cm_build_panel(sat$funding, sat$bars)
  expect_false(any(p_tue$bar_open == .utc("2026-03-03 14:00:00")))
  expect_true(any(p_sat$bar_open == .utc("2026-03-07 14:00:00")))
})

test_that("a funding stamp sits at the hour boundary in the committed fixtures", {
  skip_if_not_installed("jsonlite")
  fx <- here::here("tests/testthat/fixtures/hyperliquid")
  for (f in c("funding_sol.json", "funding_btc_offset.json")) {
    x <- jsonlite::fromJSON(file.path(fx, f))
    off_min <- (x$time %% 3600000) / 60000
    # rows within 5 minutes after the hour are the normal case (HL_FUNDING_OFFSET_MAX_MIN);
    # the btc_offset fixture is built to hold a late row, so only the sol fixture is all-normal
    if (f == "funding_sol.json") expect_true(all(off_min < 5))
    # rounding to the hour never moves a normal row by more than 5 minutes
    ok <- off_min < 5
    expect_equal(round(x$time[ok] / 3600000) * 3600000, x$time[ok] - (x$time[ok] %% 3600000))
  }
})

# ---- synthetic effect: planted, null, leak ---------------------------------

.sim <- function(effect, leak = FALSE, seed = 11L, ncoin = 8L, ndays = 28L) {
  set.seed(seed)
  hrs <- .utc("2026-03-02 00:00:00") + 3600 * (0:(24 * ndays + 1))
  sess <- as.character(nyse_session(hrs))
  closed <- sess != "regular"
  coins <- paste0("xyz:S", seq_len(ncoin))
  funding <- list(); bars <- list()
  for (cn in coins) {
    noise <- stats::rnorm(length(hrs), 0, 0.01)
    prem <- stats::rnorm(length(hrs))
    ret <- noise + effect * closed * prem          # the planted effect: premium at T moves bar T
    if (leak) prem <- -closed * ret / 0.01 + stats::rnorm(length(hrs), 0, 0.3)
    funding[[cn]] <- data.frame(coin = cn, time = hrs, premium = prem,
                                funding_rate = 0, stringsAsFactors = FALSE)
    bars[[cn]] <- data.frame(coin = cn, time = hrs, open = 100,
                             close = 100 * exp(ret), n_trades = 100, traded = TRUE,
                             stringsAsFactors = FALSE)
  }
  list(funding = do.call(rbind, funding), bars = do.call(rbind, bars))
}

test_that("a planted negative closed-hours effect is detected (t <= -3)", {
  s <- .sim(effect = -0.002)
  r <- cm_interaction(cm_build_panel(s$funding, s$bars, skip = 0L))
  expect_lt(r$estimate, 0)
  expect_lte(r$t, -3)
  expect_equal(r$estimate, -0.002, tolerance = 0.5)  # within 50% of the planted size
})

test_that("a null fixture is not detected (|t| < 3) [PLANTED: effect = 0]", {
  s <- .sim(effect = 0)
  r <- cm_interaction(cm_build_panel(s$funding, s$bars, skip = 0L))
  expect_lt(abs(r$t), 3)
})

test_that("the detector can go red: scrambling the closed flag removes the effect [PLANTED]", {
  s <- .sim(effect = -0.002)
  pn <- cm_build_panel(s$funding, s$bars, skip = 0L)
  expect_lte(cm_interaction(pn)$t, -3)   # red/green pair: detected before scrambling
  set.seed(5)
  pn$closed <- sample(pn$closed)
  expect_gt(cm_interaction(pn)$t, -3)
})

test_that("a same-hour leak shows at skip = 0 and vanishes at skip = 1 [PLANTED: leak]", {
  s <- .sim(effect = 0, leak = TRUE)
  r0 <- cm_interaction(cm_build_panel(s$funding, s$bars, skip = 0L))
  r1 <- cm_interaction(cm_build_panel(s$funding, s$bars, skip = 1L))
  expect_lte(r0$t, -3)       # contaminated: looks like a result
  expect_gt(r1$t, -3)        # the skip-one-bar variant does not
})

test_that("a planted effect on the OPEN session is not read as a closed-hours effect", {
  s <- .sim(effect = 0)
  # make the open session (not closed) carry the effect instead
  pn <- cm_build_panel(s$funding, s$bars, skip = 0L)
  pn$y <- pn$y + (-0.002) * pn$z * (!pn$closed)
  expect_gt(cm_interaction(pn)$estimate, 0)   # open-session slope is more negative, so the closed interaction is positive
})

# ---- the statistic against an independent computation ----------------------

test_that("cm_interaction equals lm() coefficients and a hand-built clustered SE", {
  set.seed(3)
  d <- data.frame(coin = rep(c("a", "b", "c"), each = 60),
                  bar_open = rep(.utc("2026-03-02 00:00:00") + 3600 * (0:59), 3),
                  stringsAsFactors = FALSE)
  d$closed <- rep(c(TRUE, FALSE), length.out = nrow(d)) | (as.numeric(d$bar_open) %% 7200 == 0)
  d$z <- stats::rnorm(nrow(d))
  d$y <- 0.3 * d$z - 0.5 * d$z * d$closed + stats::rnorm(nrow(d))
  got <- cm_interaction(d)
  fit <- stats::lm(y ~ z + z:closed + closed + factor(coin), data = d)
  expect_equal(got$estimate, unname(stats::coef(fit)["z:closedTRUE"]), tolerance = 1e-8)
  X <- stats::model.matrix(fit)
  e <- stats::resid(fit)
  g <- as.numeric(d$bar_open)
  meat <- crossprod(rowsum(X * e, g))
  bread <- solve(crossprod(X))
  V <- (length(unique(g)) / (length(unique(g)) - 1)) * bread %*% meat %*% bread
  expect_equal(got$se, unname(sqrt(V["z:closedTRUE", "z:closedTRUE"])), tolerance = 1e-8)
  expect_equal(got$n_clusters, 60L)
})

test_that("cm_interaction returns NA, not a number, when it cannot be estimated", {
  d <- data.frame(coin = "a", bar_open = .utc("2026-03-02 00:00:00") + 3600 * (0:19),
                  z = stats::rnorm(20), y = stats::rnorm(20), closed = TRUE)
  expect_true(is.na(cm_interaction(d)$estimate))      # no open-session bars at all
  expect_error(cm_interaction(d[c("coin", "z")]), "needs columns")
})

# ---- power: counts only -----------------------------------------------------

test_that("cm_min_detectable_effect matches the closed form and falls with n", {
  expect_equal(cm_min_detectable_effect(100), (3 + stats::qnorm(0.8)) / 10)
  expect_equal(cm_min_detectable_effect(c(100, 400)),
               c(0.38416212, 0.19208106), tolerance = 1e-6)
  expect_lt(cm_min_detectable_effect(4000), cm_min_detectable_effect(400))
  expect_error(cm_min_detectable_effect(0), "positive")
  expect_error(cm_min_detectable_effect(10, power = 0.4), "power")
})

test_that("cm_sample_counts cannot depend on any premium or price value", {
  s <- .sim(effect = -0.001, ndays = 14L)
  a <- cm_sample_counts(s$funding, s$bars)
  s2 <- s
  set.seed(9)
  s2$funding$premium <- stats::rnorm(nrow(s2$funding), 5, 50)
  s2$bars$close <- s2$bars$close * stats::runif(nrow(s2$bars), 0.5, 2)
  expect_identical(cm_sample_counts(s2$funding, s2$bars), a)
  # ... but it does respond to what it should: the trade-count filter [PLANTED]
  s3 <- s
  s3$bars$n_trades[seq(1, nrow(s3$bars), by = 2)] <- 1
  expect_lt(cm_sample_counts(s3$funding, s3$bars)$n_bars, a$n_bars)
})

test_that("cm_sample_counts counts distinct closed hours and runs of them", {
  s <- .sim(effect = 0, ndays = 14L, ncoin = 3L)
  n <- cm_sample_counts(s$funding, s$bars)
  expect_equal(n$n_markets, 3L)
  expect_gt(n$n_closed_bars, n$n_closed_hours)       # several markets share an hour
  expect_lte(n$n_closed_blocks, n$n_closed_hours)
  expect_gte(n$n_closed_blocks, 10L)                 # about one weeknight each + the weekends
  expect_equal(n$n_long_blocks + n$n_short_blocks, n$n_closed_blocks)
  expect_equal(n$n_long_blocks, 2L)                  # two weekends in 14 days
  expect_equal(n$n_closed_hours_half1 + n$n_closed_hours_half2, n$n_closed_hours)
  expect_gt(n$n_open_hours, 0L)
})

test_that("cm_n_eff_interaction is n * p * (1 - p) and rejects non-counts", {
  expect_equal(cm_n_eff_interaction(800, 200), 1000 * 0.8 * 0.2)
  expect_equal(cm_n_eff_interaction(500, 500), 250)
  expect_lt(cm_n_eff_interaction(990, 10), cm_n_eff_interaction(500, 500))
  expect_error(cm_n_eff_interaction(0, 10), "positive")
  expect_error(cm_n_eff_interaction(NA_real_, 10), "positive")
})

# ---- the pre-registered verdict --------------------------------------------

.res <- function(est, t) data.frame(estimate = est, t = t)
.verd <- function(main = .res(-1, -3.5), skip1 = .res(-1, -2.5), h1 = .res(-1, -2.2),
                  h2 = .res(-1, -2.4), liq = .res(-1, -2.1), nb = 5000, nh = 1000,
                  mde = 0.01, oracle = TRUE) {
  cm_verdict(main, skip1, h1, h2, liq, n_closed_bars = nb, n_closed_hours = nh,
             mde = mde, oracle_known = oracle)$verdict
}

test_that("PASS needs every pre-registered condition", {
  expect_identical(.verd(), "PASS")
  expect_identical(.verd(main = .res(-1, -2.9)), "FAIL")           # headline below the bar
  expect_identical(.verd(skip1 = .res(-1, -1.0)), "FAIL")          # does not survive the skip
  expect_identical(.verd(h1 = .res(1, 2.5)), "FAIL")               # sign flips in a half
  expect_identical(.verd(liq = .res(-1, -1.9)), "FAIL")            # fails in the liquid third
  expect_identical(.verd(main = .res(1, 4)), "FAIL")               # significant, wrong sign
})

test_that("INDETERMINATE is distinct from FAIL: unknown oracle, thin sample, low power, NA", {
  expect_identical(.verd(oracle = FALSE), "INDETERMINATE")
  expect_identical(.verd(oracle = NA), "INDETERMINATE")
  expect_identical(.verd(nb = 100), "INDETERMINATE")
  expect_identical(.verd(nh = 50), "INDETERMINATE")
  expect_identical(.verd(main = .res(-1, -1), mde = 0.2), "INDETERMINATE")  # a miss, but underpowered
  expect_identical(.verd(main = .res(-1, -1), mde = 0.015), "FAIL")         # same miss, adequately powered
  expect_identical(.verd(main = .res(-1, -1), mde = 0.025), "INDETERMINATE") # just above the 0.02 target
  expect_identical(.verd(main = .res(NA_real_, NA_real_)), "INDETERMINATE")
  # the unknown oracle outranks an otherwise clean pass
  expect_identical(.verd(oracle = FALSE, main = .res(-1, -9)), "INDETERMINATE")
})

test_that("the pre-registered constants are the ones the document states", {
  p <- cm_prereg()
  expect_identical(p$t_bar, 3)
  expect_identical(p$min_trades, 20L)
  expect_identical(p$min_closed_bars, 2000L)
  expect_identical(p$min_clusters, 200L)
  expect_identical(p$target_effect, 0.02)
})
