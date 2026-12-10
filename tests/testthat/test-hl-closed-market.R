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
.verd_full <- function(main = .res(-1, -3.5), skip1 = .res(-1, -2.5), h1 = .res(-1, -2.2),
                       h2 = .res(-1, -2.4), liq = .res(-1, -2.1), nb = 5000, nh = 1000,
                       mde = 0.01, oracle = TRUE, conv = "ending") {
  cm_verdict(main, skip1, h1, h2, liq, n_closed_bars = nb, n_closed_hours = nh,
             mde = mde, oracle_known = oracle, convention = conv)
}
.verd <- function(...) .verd_full(...)$verdict

test_that("PASS needs every pre-registered condition", {
  expect_identical(.verd(), "PASS")
  expect_identical(.verd(main = .res(-1, -2.9)), "FAIL")           # headline below the bar
  expect_identical(.verd(skip1 = .res(-1, -1.0)), "FAIL")          # does not survive the skip
  expect_identical(.verd(h1 = .res(1, 2.5)), "FAIL")               # sign flips in a half
  expect_identical(.verd(liq = .res(-1, -1.9)), "FAIL")            # fails in the liquid third
  expect_identical(.verd(main = .res(1, 4)), "FAIL")               # significant, wrong sign
})

test_that("a PASS always carries the survivor-only caveat; no other verdict claims one", {
  expect_identical(.verd_full()$caveats, "survivor_only_population")
  expect_identical(.verd_full(main = .res(-1, -2.9))$caveats, character())
  expect_identical(.verd_full(oracle = FALSE)$caveats, character())
})

test_that("a wrong-sign result at the bar is a FAIL whatever the power (refutation branch)", {
  # underpowered (mde 0.2 > target 0.02): a mere miss is INDETERMINATE ...
  expect_identical(.verd(main = .res(-1, -1), mde = 0.2), "INDETERMINATE")
  # ... but the wrong sign at or beyond the bar refutes regardless
  expect_identical(.verd(main = .res(1, 4), mde = 0.2), "FAIL")
  expect_identical(.verd(main = .res(1, 3), mde = 0.2), "FAIL")              # exactly at the bar
  expect_match(.verd_full(main = .res(1, 4), mde = 0.2)$reason, "wrong sign")
  # wrong sign but short of the bar is not a refutation: still underpowered
  expect_identical(.verd(main = .res(1, 2.9), mde = 0.2), "INDETERMINATE")
  # the refutation does not override the gates that make the data unusable
  expect_identical(.verd(main = .res(1, 4), mde = 0.2, oracle = FALSE), "INDETERMINATE")
  expect_identical(.verd(main = .res(1, 4), mde = 0.2, nb = 100), "INDETERMINATE")
  expect_identical(.verd(main = .res(1, 4), mde = 0.2, conv = "could_not_decide"), "INDETERMINATE")
})

test_that("the funding-hour convention must be decided before any verdict", {
  expect_identical(.verd(conv = "could_not_decide"), "INDETERMINATE")
  expect_identical(.verd(conv = NA_character_), "INDETERMINATE")
  expect_identical(.verd(conv = "starting"), "PASS")   # decided either way is enough
  expect_identical(.verd(oracle = FALSE, conv = "ending"), "INDETERMINATE")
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

test_that("every pre-registered constant is pinned (a change is a recorded deviation)", {
  expect_identical(cm_prereg(), list(
    t_bar = 3, t_bar_side = 2, power = 0.8, target_effect = 0.02,
    min_trades = 20L, min_closed_bars = 2000L, min_clusters = 200L,
    premium_window_h = 24L, premium_min_n = 12L,
    conv_min_rows = 500L, conv_min_slots = 9L, conv_margin = 0.9))
  expect_identical(cm_prereg_1090(), list(
    alpha = 0.01, n_signals = 2L, ic_closed_min = 0.03, ic_gap_min = 0.02,
    min_weeks = 8L, min_weekend_blocks = 8L, min_coverage = 0.9,
    n_shuffles = 2000L, tail = 0.005))
  expect_identical(cm_pct_label(1 - cm_prereg_1090()$tail), "99.5th")
  expect_identical(cm_pct_label(cm_prereg_1090()$tail), "0.5th")
})

# ---- halves, liquid third, block clustering (F8, F12) -----------------------

test_that("the time halves use ONE cut for open and closed bars", {
  h <- seq(.utc("2026-03-02 00:00:00"), by = 3600, length.out = 10)
  pn <- data.frame(coin = "a", bar_open = h, z = 0, y = 0,
                   closed = c(TRUE, TRUE, FALSE, TRUE, TRUE, FALSE, TRUE, TRUE, FALSE, TRUE))
  # distinct closed hours are h1 h2 h4 h5 h7 h8 h10: seven, median is h5
  expect_equal(cm_half_cut(pn), as.numeric(h[5]))
  s <- cm_subsets(pn, liquid = "a")
  expect_equal(sort(as.numeric(c(s$half1$bar_open, s$half2$bar_open))), as.numeric(h))
  expect_true(all(s$half1$bar_open <= h[5]) && all(s$half2$bar_open > h[5]))
  expect_equal(nrow(s$half1) + nrow(s$half2), nrow(pn))     # open hour 3 and 6 split by the same cut
  expect_true(h[3] %in% s$half1$bar_open && h[6] %in% s$half2$bar_open)
  # an even count of closed hours: the cut lies between two hours, halves are equal
  pn2 <- pn[pn$closed, ][1:6, ]
  expect_equal(sum(pn2$bar_open <= cm_half_cut(pn2)), 3L)
})

test_that("the most liquid third is a ceiling, uses all bars before any filter, ties by name", {
  mk <- function(coin, nt) data.frame(coin = coin, n_trades = nt, stringsAsFactors = FALSE)
  # 7 markets: ceiling(7/3) = 3
  bars <- rbind(mk("d", c(10, 10, 10)), mk("c", c(50, 50, 1)), mk("b", c(50, 50, 1)),
                mk("a", c(5, 5, 5)), mk("e", c(100, 100, 100)), mk("f", c(0, 0, 0)),
                mk("g", c(NA, NA, 7)))
  # medians: d10 c50 b50 a5 e100 f0 g7 (NA counts as 0 -> median 0 for g's (0,0,7) = 0)
  expect_identical(cm_liquid_markets(bars), c("e", "b", "c"))   # tie b/c broken by name
  # the filter order matters: untraded (0 trades) bars stay in the median, so a market
  # with many untraded hours ranks lower than one with the same busy hours only
  busy <- rbind(mk("x", c(100, 100, 0, 0, 0)), mk("y", c(60, 60, 60, 60, 60)), mk("z", c(1, 1, 1, 1, 1)))
  expect_identical(cm_liquid_markets(busy), "y")                 # ceiling(3/3) = 1; x median is 0
  # a ceiling, never a floor: 4 markets -> 2
  expect_length(cm_liquid_markets(rbind(mk("a", 1), mk("b", 2), mk("c", 3), mk("d", 4))), 2L)
})

test_that("block clustering equals an independent computation and responds to serial correlation", {
  set.seed(8)
  nh <- 80L
  hrs <- .utc("2026-03-02 00:00:00") + 3600 * (0:(nh - 1))
  pat <- rep(c(TRUE, TRUE, TRUE, FALSE, FALSE), length.out = nh)
  d <- data.frame(coin = rep(c("a", "b"), each = nh), bar_open = rep(hrs, 2),
                  closed = rep(pat, 2), stringsAsFactors = FALSE)
  d$z <- stats::rnorm(nrow(d)); d$y <- stats::rnorm(nrow(d)) - 0.3 * d$z * d$closed
  got <- cm_interaction(d, cluster = "block")
  r <- rle(pat)
  blk <- rep(rep(seq_along(r$lengths), r$lengths), 2)       # runs counted straight off the pattern
  fit <- stats::lm(y ~ z + z:closed + closed + factor(coin), data = d)
  X <- stats::model.matrix(fit); e <- stats::resid(fit)
  bread <- solve(crossprod(X)); g <- length(unique(blk))
  V <- (g / (g - 1)) * bread %*% crossprod(rowsum(X * e, blk)) %*% bread
  expect_equal(got$se, unname(sqrt(V["z:closedTRUE", "z:closedTRUE"])), tolerance = 1e-8)
  expect_equal(got$n_clusters, g)
  expect_equal(got$estimate, cm_interaction(d)$estimate)    # same point estimate, different SE only
  expect_false(isTRUE(all.equal(got$se, cm_interaction(d, cluster = "hour")$se)))

  # [PLANTED] persistent shocks in z and y shared by all markets: the hour-clustered SE
  # is too small and the block-clustered one is larger
  set.seed(4)
  ar <- function(n) as.numeric(stats::arima.sim(list(ar = 0.9), n))
  nh2 <- 600L
  hrs2 <- .utc("2026-03-02 00:00:00") + 3600 * (0:(nh2 - 1))
  cl2 <- rep(rep(c(TRUE, FALSE), each = 20), length.out = nh2)
  zz <- ar(nh2); ee <- ar(nh2)
  d2 <- data.frame(coin = rep(c("a", "b", "c"), each = nh2), bar_open = rep(hrs2, 3),
                   closed = rep(cl2, 3), z = rep(zz, 3), y = rep(ee, 3) + stats::rnorm(3 * nh2, 0, 0.1))
  expect_gt(cm_interaction(d2, cluster = "block")$se, cm_interaction(d2, cluster = "hour")$se)
})

# ---- the funding-hour convention check (F9) ---------------------------------

.conv_data <- function(mode, nh = 400L, ncoin = 3L, drop_slots = FALSE) {
  set.seed(2)
  t0 <- .utc("2026-12-01 00:00:00")
  slots <- t0 + 300 * (0:(12 * (nh + 2) - 1))
  coins <- paste0("xyz:C", seq_len(ncoin))
  five <- do.call(rbind, lapply(coins, function(cn)
    data.frame(coin = cn, time = slots, premium = stats::rnorm(length(slots)),
               stringsAsFactors = FALSE)))
  if (drop_slots) five <- five[(seq_len(nrow(five)) %% 12L) > 4L, ]   # 7 of 12 slots left per hour (< 9)
  stamps <- t0 + 3600 * seq_len(nh)
  w <- function(cn, lo, hi) {
    f <- five[five$coin == cn & five$time >= lo & five$time < hi, ]
    mean(f$premium)
  }
  hourly <- do.call(rbind, lapply(coins, function(cn) {
    pr <- vapply(stamps, function(s) switch(mode,
      ending   = w(cn, s - 3600, s),
      starting = w(cn, s, s + 3600),
      noise    = stats::rnorm(1)), numeric(1))
    data.frame(coin = cn, time = stamps, premium = pr, stringsAsFactors = FALSE)
  }))
  list(hourly = hourly, five = five)
}

test_that("the convention check recognises each convention and refuses to guess", {
  e <- .conv_data("ending");   expect_identical(cm_convention_check(e$hourly, e$five)$outcome, "ending")
  s <- .conv_data("starting"); expect_identical(cm_convention_check(s$hourly, s$five)$outcome, "starting")
  # [PLANTED] a premium unrelated to either window: the two differences tie -> could not decide
  n <- .conv_data("noise");    expect_identical(cm_convention_check(n$hourly, n$five)$outcome, "could_not_decide")
  # [PLANTED] a perfect match but fewer rows than the minimum
  few <- .conv_data("ending", nh = 100L, ncoin = 3L)       # 300 rows < 500
  r <- cm_convention_check(few$hourly, few$five)
  expect_identical(r$outcome, "could_not_decide"); expect_equal(r$n_rows, 300L)
  # [PLANTED] windows with too few 5-minute slots are unusable: no rows, no decision
  sp <- .conv_data("ending", drop_slots = TRUE)
  expect_identical(cm_convention_check(sp$hourly, sp$five)$outcome, "could_not_decide")
  # [PLANTED] a margin: a half-and-half mixture of the two windows is inside the 0.9 margin
  mix <- .conv_data("ending")
  alt <- .conv_data("starting")
  mix$hourly$premium <- 0.5 * mix$hourly$premium + 0.5 * alt$hourly$premium
  expect_identical(cm_convention_check(mix$hourly, mix$five)$outcome, "could_not_decide")
  expect_error(cm_convention_check(e$hourly[c("coin", "time")], e$five), "needs columns")
})

test_that("an undecided convention makes the verdict INDETERMINATE end to end", {
  n <- .conv_data("noise")
  conv <- cm_convention_check(n$hourly, n$five)$outcome
  expect_identical(.verd(conv = conv), "INDETERMINATE")
})
