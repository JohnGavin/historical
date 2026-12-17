testthat::local_edition(3)
source(here::here("R", "hl_quality.R"))

# Q1-Q7 and Q9 (JohnGavin/historical#1099). Each check has a CLEAN case (green)
# and a PLANTED-FAULT case (must go red): a check that cannot fail is not a check.
# No network, no files: bars are built here.

.t0 <- as.POSIXct("2026-01-01 00:00:00", tz = "UTC")

# n bars of `grain` for one coin; flat price `px`, volume `vol`.
.bars <- function(coin = "C", n = 10, grain = "1h", px = 1, vol = 10, start = .t0) {
  step <- HLQ_STEP_SECS[[grain]]
  tt <- start + (seq_len(n) - 1) * step
  d <- data.frame(coin = rep(coin, n), open = px, high = px, low = px, close = px,
                  volume_base = vol, stringsAsFactors = FALSE)
  if (grain == "1d") d$date <- as.Date(tt) else d$time <- tt
  d
}
.drop <- function(d, i) d[-i, , drop = FALSE]
.st <- function(r, m = NULL) {
  if (is.null(m)) r$status else r$per_market$status[r$per_market$market == m]
}

test_that("a malformed input is a usage error, not a FAIL or an INDETERMINATE", {
  expect_error(hl_q1_gaps(data.frame(coin = "C"), "1h"), class = "hl_quality_bad_input")
  expect_error(hl_q1_gaps(.bars(), "7h"), class = "hl_quality_bad_input")
  expect_error(hl_q1_gaps(list(), "1h"), class = "hl_quality_bad_input")
  d <- .bars(grain = "1d"); d$date <- as.character(d$date)
  expect_error(hl_q1_gaps(d, "1d"), class = "hl_quality_bad_input")
})

test_that("an empty table is INDETERMINATE, never PASS", {
  e <- .bars()[0, ]
  expect_equal(hl_q1_gaps(e, "1h")$status, "INDETERMINATE")
  expect_equal(hl_q3_bar_consistency(e, "1h")$status, "INDETERMINATE")
})

# ── Q1 gaps ────────────────────────────────────────────────────────

test_that("Q1: a complete grid passes; a missing bar fails and the gap is listed", {
  clean <- .bars(n = 10)
  expect_equal(hl_q1_gaps(clean, "1h")$status, "PASS")
  r <- hl_q1_gaps(.drop(clean, 5), "1h")                    # planted: bar 5 removed
  expect_equal(r$status, "FAIL")
  expect_equal(r$details$n_missing, 1L)
  expect_equal(r$details$gap_start, clean$time[5])
  r3 <- hl_q1_gaps(.drop(clean, 4:6), "1h")                 # a gap of 3
  expect_equal(r3$details$n_missing, 3L)
  expect_equal(r3$per_market$n_problem, 3L)
})

test_that("Q1: works on the daily grain; a single bar is INDETERMINATE; off-grid fails", {
  d <- .bars(n = 5, grain = "1d")
  expect_equal(hl_q1_gaps(d, "1d")$status, "PASS")
  expect_equal(hl_q1_gaps(.drop(d, 3), "1d")$status, "FAIL")
  expect_s3_class(hl_q1_gaps(.drop(d, 3), "1d")$details$gap_start, "Date")
  expect_equal(hl_q1_gaps(d[1, ], "1d")$status, "INDETERMINATE")
  h <- .bars(n = 4); h$time[3] <- h$time[3] + 60            # planted: off the hourly grid
  expect_equal(hl_q1_gaps(h, "1h")$status, "FAIL")
})

test_that("Q1: markets are judged separately", {
  a <- .bars("A", 6); b <- .drop(.bars("B", 6), 3)
  r <- hl_q1_gaps(rbind(a, b), "1h")
  expect_equal(.st(r, "A"), "PASS"); expect_equal(.st(r, "B"), "FAIL")
  expect_equal(r$status, "FAIL")
  expect_equal(unname(r$counts[c("n_markets", "n_pass", "n_fail")]), c(2L, 1L, 1L))
})

# ── Q2 duplicates ──────────────────────────────────────────────────

test_that("Q2: a duplicated bar fails; unique keys pass; a missing time is INDETERMINATE", {
  clean <- .bars(n = 5)
  expect_equal(hl_q2_duplicates(clean, "1h")$status, "PASS")
  r <- hl_q2_duplicates(rbind(clean, clean[2, ]), "1h")     # planted duplicate
  expect_equal(r$status, "FAIL")
  expect_equal(r$details$n_rows, 2L)
  expect_equal(r$details$time, clean$time[2])
  na <- clean; na$time[3] <- NA
  expect_equal(hl_q2_duplicates(na, "1h")$status, "INDETERMINATE")
})

# ── Q3 bar consistency ─────────────────────────────────────────────

test_that("Q3: each impossible-bar rule fails on its own planted bar", {
  clean <- .bars(n = 4)
  expect_equal(hl_q3_bar_consistency(clean, "1h")$status, "PASS")
  plant <- function(col, val) { d <- clean; d[[col]][2] <- val; d }
  cases <- list(
    low_above_open_or_close = plant("low", 1.5),
    high_below_open_or_close = plant("high", 0.5),
    low_not_positive = { d <- plant("low", 0); d },
    volume_negative = plant("volume_base", -1)
  )
  for (nm in names(cases)) {
    r <- hl_q3_bar_consistency(cases[[nm]], "1h")
    expect_equal(r$status, "FAIL", info = nm)
    expect_true(nm %in% r$details$rule, info = nm)
  }
  expect_equal(hl_q3_bar_consistency(plant("volume_base", 0), "1h")$status, "PASS")  # zero is fine
})

test_that("Q3: an NA price is undecided, but an impossible bar elsewhere still fails", {
  d <- .bars(n = 4); d$close[1] <- NA
  expect_equal(hl_q3_bar_consistency(d, "1h")$status, "INDETERMINATE")
  d$low[3] <- 5
  expect_equal(hl_q3_bar_consistency(d, "1h")$status, "FAIL")
})

test_that("Q3: exempt_untraded skips only the price-order rules on volume-0 bars, and counts them", {
  d <- .bars(n = 4); d$low[2] <- 1.5; d$high[2] <- 2; d$volume_base[2] <- 0
  expect_equal(hl_q3_bar_consistency(d, "1h")$status, "FAIL")          # default: unchanged
  x <- d; x$high[2] <- 1                                               # low > high is never exempt
  expect_equal(hl_q3_bar_consistency(x, "1h", exempt_untraded = TRUE)$details$rule, "low_above_high")
  r <- hl_q3_bar_consistency(d, "1h", exempt_untraded = TRUE)
  expect_equal(r$status, "PASS")
  expect_equal(r$per_market$n_exempted, 1L)
  d$low[3] <- 0; d$volume_base[3] <- 0                                 # low <= 0 is never exempt
  r <- hl_q3_bar_consistency(d, "1h", exempt_untraded = TRUE)
  expect_equal(r$details$rule, "low_not_positive")
  n <- .bars(n = 4); n$low[2] <- 1.5; n$volume_base[2] <- NA           # NA volume is not exempt
  expect_equal(hl_q3_bar_consistency(n, "1h", exempt_untraded = TRUE)$status, "FAIL")
})

# ── Q4 grains agree ────────────────────────────────────────────────

test_that("Q4: 15m volume sums to the hourly volume; a wrong hourly volume fails", {
  m15 <- .bars(n = 8, grain = "15m", vol = 1)
  h <- .bars(n = 2, grain = "1h", vol = 4)
  expect_equal(hl_q4_grains(bars_15m = m15, bars_1h = h)$status, "PASS")
  h$volume_base[2] <- 5                                      # planted
  r <- hl_q4_grains(bars_15m = m15, bars_1h = h)
  expect_equal(r$status, "FAIL")
  expect_equal(r$details$parent_value, 5); expect_equal(r$details$child_value, 4)
})

test_that("Q4: hourly volume and the daily high agree with the daily bar; a wrong daily high fails", {
  h <- .bars(n = 24, grain = "1h", vol = 1)
  h$high <- seq(1, 1.23, length.out = 24)
  h$close <- h$open <- h$low <- 1
  d <- .bars(n = 1, grain = "1d", vol = 24); d$high <- 1.23
  expect_equal(hl_q4_grains(bars_1h = h, bars_1d = d)$status, "PASS")
  d$high <- 1.5                                              # planted: not the max hourly high
  r <- hl_q4_grains(bars_1h = h, bars_1d = d)
  expect_equal(r$status, "FAIL")
  expect_equal(r$details$comparison, "daily high = max hourly high")
  d$high <- 1.23; d$volume_base <- 25                        # planted: wrong daily volume
  expect_equal(hl_q4_grains(bars_1h = h, bars_1d = d)$status, "FAIL")
})

# An untraded hourly bar (volume 0) carries a high no trade made; only traded hours count
# towards the daily high (#1099).
.day_hours <- function(untraded = integer(), untraded_high = 9, vol = 1) {
  h <- .bars(n = 24, grain = "1h", vol = vol)
  h$high <- seq(1, 1.23, length.out = 24)
  h$close <- h$open <- h$low <- 1
  h$volume_base[untraded] <- 0
  h$high[untraded] <- untraded_high
  h
}

test_that("Q4: an untraded hour's high above the day's high is not a disagreement (PASS)", {
  h <- .day_hours(untraded = 5L)                             # hour 5: no trade, high 9
  d <- .bars(n = 1, grain = "1d", vol = 23); d$high <- 1.23
  expect_equal(hl_q4_grains(bars_1h = h, bars_1d = d)$status, "PASS")
})

test_that("Q4: a TRADED hour's high above the day's high still fails", {
  h <- .day_hours()                                          # every hour traded
  h$high[5] <- 9
  d <- .bars(n = 1, grain = "1d", vol = 24); d$high <- 1.23
  r <- hl_q4_grains(bars_1h = h, bars_1d = d)
  expect_equal(r$status, "FAIL")
  expect_equal(r$details$comparison, "daily high = max hourly high")
})

test_that("Q4: an incomplete day with untraded hours is still excluded (all bars count towards completeness)", {
  h <- .day_hours(untraded = 5L)[-24, ]                      # 23 of 24 hours
  d <- .bars(n = 1, grain = "1d", vol = 99); d$high <- 5     # would disagree if compared
  expect_equal(hl_q4_grains(bars_1h = h, bars_1d = d)$status, "INDETERMINATE")
})

test_that("Q4: a day with no traded hour leaves the high comparison, undecided and counted", {
  h <- .day_hours(untraded = 1:24, vol = 0)
  d <- .bars(n = 1, grain = "1d", vol = 0); d$high <- 1.23
  r <- hl_q4_grains(bars_1h = h, bars_1d = d)
  expect_equal(r$status, "INDETERMINATE")
  hi <- r$per_market[r$per_market$comparison == "daily high = max hourly high", ]
  expect_equal(hi$status, "INDETERMINATE")
  expect_match(hi$reason, "no traded")
  expect_equal(r$untraded[["buckets"]], 1L)
  expect_equal(r$untraded[["markets"]], 1L)
  # volumes still compared (0 = 0) and a wrong daily volume still fails
  d$volume_base <- 3
  expect_equal(hl_q4_grains(bars_1h = h, bars_1d = d)$status, "FAIL")
})

test_that("Q4: an NA volume makes the day's high undecided, not passed", {
  h <- .day_hours(); h$volume_base[3] <- NA
  d <- .bars(n = 1, grain = "1d", vol = 24); d$high <- 1.23
  expect_false(hl_q4_grains(bars_1h = h, bars_1d = d)$status == "PASS")
})

test_that("Q4: an incomplete bucket is not compared (INDETERMINATE); one grain alone is INDETERMINATE", {
  h <- .bars(n = 23, grain = "1h", vol = 1)                  # 23 of 24 hours
  d <- .bars(n = 1, grain = "1d", vol = 99)                  # would disagree if compared
  r <- hl_q4_grains(bars_1h = h, bars_1d = d)
  expect_equal(r$status, "INDETERMINATE")
  expect_equal(hl_q4_grains(bars_1h = h)$status, "INDETERMINATE")
})

# ── Q5 stale prices ────────────────────────────────────────────────

.zigzag <- function(n, grain = "1d", vol = 10) {            # price changes every bar
  d <- .bars(n = n, grain = grain, vol = vol)
  d$close <- 1 + (seq_len(n) %% 2) * 0.01
  d
}

test_that("Q5: a run longer than the market's own burn-in limit fails; the same run inside burn-in is not judged", {
  d <- .zigzag(200)
  expect_equal(hl_q5_stale_prices(d, "1d")$status, "PASS")
  late <- d; late$close[150:156] <- 1.5                      # 7 identical closes after day 90
  r <- hl_q5_stale_prices(late, "1d")
  expect_equal(r$status, "FAIL")
  expect_true(any(r$details$exceeds)); expect_equal(max(r$details$n_bars), 7L)
  early <- d; early$close[10:16] <- 1.5                      # same run, inside burn-in
  expect_equal(hl_q5_stale_prices(early, "1d")$status, "PASS")
})

test_that("Q5: identical closes with zero volume are not a run; burn-in incomplete is INDETERMINATE", {
  d <- .zigzag(200)
  d$close[150:156] <- 1.5; d$volume_base[150:156] <- 0
  expect_equal(hl_q5_stale_prices(d, "1d")$status, "PASS")
  short <- .zigzag(50); short$close[30:40] <- 1.5
  r <- hl_q5_stale_prices(short, "1d")
  expect_equal(r$status, "INDETERMINATE")
  expect_match(r$per_market$reason, "burn-in incomplete")
})

test_that("Q5: a pegged market whose burn-in has long runs tolerates runs up to its own 99th percentile", {
  d <- .zigzag(200)
  d$close[20:29] <- 1.5                                      # a 10-bar run in burn-in sets the limit
  d$close[150:157] <- 1.5                                    # 8 bars later: within the limit
  expect_equal(hl_q5_stale_prices(d, "1d")$status, "PASS")
  d$close[160:175] <- 1.5                                    # 16 bars: beyond it
  expect_equal(hl_q5_stale_prices(d, "1d")$status, "FAIL")
})

# ── Q6 zero-volume bars ────────────────────────────────────────────

test_that("Q6: the zero-volume share is exact and shown, never failed; NA volume is INDETERMINATE", {
  d <- .bars(n = 8, vol = 5); d$volume_base[1:2] <- 0
  r <- hl_q6_zero_volume(d, "1h")
  expect_equal(r$status, "PASS")
  expect_equal(r$per_market$share_zero_volume, 0.25)
  expect_equal(r$per_market$n_zero, 2L)
  all0 <- d; all0$volume_base <- 0
  expect_equal(hl_q6_zero_volume(all0, "1h")$per_market$share_zero_volume, 1)
  expect_equal(hl_q6_zero_volume(all0, "1h")$status, "PASS")   # shown, not failed
  na <- d; na$volume_base[3] <- NA
  r2 <- hl_q6_zero_volume(na, "1h")
  expect_equal(r2$status, "INDETERMINATE")
  expect_true(is.na(r2$per_market$share_zero_volume))
})

# ── Q7 peg outliers ────────────────────────────────────────────────

.peg_set <- function() {
  list(`15m` = .bars("S", 4, "15m"), `1h` = .bars("S", 1, "1h"), `1d` = .bars("S", 1, "1d"))
}

test_that("Q7: a clean peg passes; an outlier at every grain is a real depeg (shown, not failed)", {
  g <- .peg_set()
  expect_equal(hl_q7_peg_outliers(g, "S")$status, "PASS")
  for (nm in names(g)) g[[nm]]$low <- 0.95                   # 500 bps at all grains
  r <- hl_q7_peg_outliers(g, "S")
  expect_equal(r$status, "PASS")
  expect_equal(r$details$class, "real_depeg")
  expect_equal(r$per_market$n_real_depeg_days, 1L)
})

test_that("Q7: an outlier at one grain only is a data error and fails", {
  g <- .peg_set()
  g[["1h"]]$high <- 1.05                                     # planted: hourly only
  r <- hl_q7_peg_outliers(g, "S")
  expect_equal(r$status, "FAIL")
  expect_equal(r$details$class, "data_error")
  expect_equal(r$details$grains_out, "1h")
})

test_that("Q7: an outlier with no second grain to check against is INDETERMINATE; unknown market too", {
  g <- list(`1d` = .bars("S", 1, "1d")); g[["1d"]]$high <- 1.05
  expect_equal(hl_q7_peg_outliers(g, "S")$status, "INDETERMINATE")
  expect_equal(hl_q7_peg_outliers(.peg_set(), c("S", "NOSUCH"))$per_market$status,
               c("PASS", "INDETERMINATE"))
  expect_error(hl_q7_peg_outliers(.bars(), "S"), class = "hl_quality_bad_input")
})

test_that("Q7: the limit is in basis points from the peg (49 bps inside, 51 outside)", {
  inside <- .peg_set(); outside <- .peg_set()
  for (nm in names(inside)) { inside[[nm]]$high <- 1.0049; outside[[nm]]$high <- 1.0051 }
  expect_equal(hl_q7_peg_outliers(inside, "S")$details, NULL)
  expect_equal(hl_q7_peg_outliers(outside, "S")$details$class, "real_depeg")
})

# ── Q9 freshness ───────────────────────────────────────────────────

test_that("Q9: a table that stopped updating fails; a current one passes", {
  d <- .bars(n = 10, grain = "1d")                           # last bar 2026-01-10
  expect_equal(hl_q9_freshness(d, "1d", as.Date("2026-01-10"))$status, "PASS")
  expect_equal(hl_q9_freshness(d, "1d", as.Date("2026-01-12"))$status, "PASS")   # 2 bars: tolerated
  r <- hl_q9_freshness(d, "1d", as.Date("2026-01-20"))       # planted: 10 days stale
  expect_equal(r$status, "FAIL")
  expect_match(r$reason, "10 bar")
  expect_equal(hl_q9_freshness(d, "1d", as.Date("2026-01-05"))$status, "FAIL")   # bar after the date
})

test_that("Q9: one stale market does not fail a table whose newest bar is current; hourly Date means end of day", {
  fresh <- .bars("F", 10, "1d"); old <- .bars("O", 3, "1d")
  r <- hl_q9_freshness(rbind(fresh, old), "1d", as.Date("2026-01-10"))
  expect_equal(r$status, "PASS")
  expect_equal(.st(r, "O"), "FAIL")
  h <- .bars(n = 48, grain = "1h")                           # last bar 2026-01-02 23:00
  expect_equal(hl_q9_freshness(h, "1h", as.Date("2026-01-02"))$status, "PASS")
  expect_equal(hl_q9_freshness(h, "1h", as.Date("2026-01-05"))$status, "FAIL")
})

test_that("Q9: an NA data_through is INDETERMINATE; a non-date is a usage error", {
  d <- .bars(n = 3, grain = "1d")
  expect_equal(hl_q9_freshness(d, "1d", as.Date(NA))$status, "INDETERMINATE")
  expect_error(hl_q9_freshness(d, "1d", "2026-01-03"), class = "hl_quality_bad_input")
})
