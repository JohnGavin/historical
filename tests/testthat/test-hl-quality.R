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

# ── Q5 speed and identity (A1) ─────────────────────────────────────

test_that("Q5: many markets are judged quickly; market order and a market with no bar time are kept", {
  n_m <- 300L; n_b <- 2000L
  big <- data.frame(coin = rep(sprintf("M%03d", seq_len(n_m)), each = n_b),
                    date = rep(as.Date("2020-01-01") + seq_len(n_b) - 1L, times = n_m),
                    close = rep(1 + (seq_len(n_b) %% 2) * 0.01, times = n_m),
                    volume_base = 10, stringsAsFactors = FALSE)
  hit <- which(big$coin == "M150")[1000:1011]                # a known 12-bar run, long after burn-in
  big$close[hit] <- 1.5
  secs <- system.time(r <- hl_q5_stale_prices(big, "1d"))[["elapsed"]]
  expect_lt(secs, 30)
  expect_equal(nrow(r$per_market), n_m)
  expect_equal(r$status, "FAIL")
  expect_equal(r$per_market$market[r$per_market$status == "FAIL"], "M150")
  expect_equal(r$details$n_bars[r$details$exceeds], 12L)
  expect_equal(r$details$run_start[r$details$exceeds], as.Date("2020-01-01") + 999L)
  odd <- rbind(.zigzag(100), .bars("A", 100, "1d"))
  odd$coin[seq_len(100)] <- "B"
  nobar <- odd[1, ]; nobar$coin <- "N"; nobar$date <- as.Date(NA)
  odd <- rbind(odd, nobar)
  r2 <- hl_q5_stale_prices(odd, "1d")
  expect_equal(r2$per_market$market, c("B", "A", "N"))
  expect_equal(r2$per_market$status[3], "INDETERMINATE")
  expect_match(r2$per_market$reason[3], "burn-in incomplete")
})

# ── First traded day (A2) ──────────────────────────────────────────

.dvol <- function(coin, vols) { d <- .bars(coin, length(vols), "1d", vol = 1); d$volume_base <- vols; d }

test_that("first traded day: the first daily bar with volume; none or an earlier NA gives NA", {
  d <- rbind(.dvol("A", c(0, 0, 5, 5)), .dvol("B", c(0, 0, 0)), .dvol("C", c(NA, 0, 5)),
             .dvol("D", c(0, NA, 5)), .dvol("E", c(0, 5, NA)))
  ft <- hl_q_first_traded_day(d)
  expect_equal(names(ft), c("market", "first_traded_day"))
  expect_equal(ft$market, c("A", "B", "C", "D", "E"))
  expect_equal(ft$first_traded_day,
               as.Date(c("2026-01-03", NA, NA, NA, "2026-01-02")))
  expect_error(hl_q_first_traded_day(.bars(n = 3, grain = "1h")), class = "hl_quality_bad_input")
})

# ── Q10 pre-listing bars (A3) ──────────────────────────────────────

test_that("Q10 daily: leading zero-volume days are pre-listing; idle days after the first trade are not", {
  d <- .dvol("C", c(0, 0, 0, 5, 0, 5))
  r <- hl_q10_prelisting(d, "1d", hl_q_first_traded_day(d))
  expect_equal(r$status, "PASS")
  expect_equal(r$per_market$n_prelisting, 3L)
  expect_equal(r$details$n_prelisting, 3L)
  expect_equal(r$details$first_traded_day, as.Date("2026-01-04"))
  clean <- .dvol("C", c(5, 0, 5))
  r0 <- hl_q10_prelisting(clean, "1d", hl_q_first_traded_day(clean))
  expect_equal(r0$status, "PASS"); expect_equal(r0$per_market$n_prelisting, 0L)
  expect_null(r0$details)
})

test_that("Q10: a market with no known first traded day, or an NA volume before it, is INDETERMINATE", {
  d <- rbind(.dvol("A", c(0, 5)), .dvol("Z", c(0, 5)))
  ft <- hl_q_first_traded_day(d[d$coin == "A", ])           # Z absent
  expect_equal(.st(hl_q10_prelisting(d, "1d", ft), "Z"), "INDETERMINATE")
  nv <- .dvol("N", c(0, 0, 5))
  ft2 <- data.frame(market = "N", first_traded_day = as.Date(NA))
  expect_equal(hl_q10_prelisting(nv, "1d", ft2)$status, "INDETERMINATE")
  hr <- .bars("H", 48, "1h", vol = 5); hr$volume_base[1:24] <- 0; hr$volume_base[3] <- NA
  ft3 <- data.frame(market = "H", first_traded_day = as.Date("2026-01-02"))
  r <- hl_q10_prelisting(hr, "1h", ft3)
  expect_equal(r$status, "INDETERMINATE")
  expect_equal(nrow(hl_q_drop_prelisting(hr, "1h", ft3)), 48L)
})

test_that("Q10: bad input is a usage error", {
  d <- .dvol("C", c(0, 5))
  expect_error(hl_q10_prelisting(d, "1d", "x"), class = "hl_quality_bad_input")
  expect_error(hl_q10_prelisting(d, "1d", data.frame(market = "C")), class = "hl_quality_bad_input")
  expect_error(hl_q10_prelisting(d[c("coin", "date")], "1d", hl_q_first_traded_day(d)),
               class = "hl_quality_bad_input")
})

test_that("Q10 intraday: idle bars after the daily first traded day are NOT pre-listing", {
  ft <- data.frame(market = "H", first_traded_day = as.Date("2026-01-02"))
  h <- .bars("H", 30, "1h", vol = 5, start = as.POSIXct("2026-01-02 00:00:00", tz = "UTC"))
  h$volume_base[1:5] <- 0                                    # idle opening hours of the first day
  r <- hl_q10_prelisting(h, "1h", ft)
  expect_equal(r$status, "PASS"); expect_equal(r$per_market$n_prelisting, 0L)
  expect_equal(nrow(hl_q_drop_prelisting(h, "1h", ft)), 30L)
  early <- .bars("H", 48, "1h", vol = 5)                     # starts 2026-01-01
  early$volume_base[1:24] <- 0
  r2 <- hl_q10_prelisting(early, "1h", ft)
  expect_equal(r2$per_market$n_prelisting, 24L)
})

test_that("Q10 boundary: a zero bar at 00:00 UTC of the first traded day is not pre-listing; 23:00 the day before is", {
  ft <- data.frame(market = "H", first_traded_day = as.Date("2026-01-02"))
  h <- .bars("H", 3, "1h", vol = 0, start = as.POSIXct("2026-01-01 23:00:00", tz = "UTC"))
  h$volume_base[3] <- 5
  r <- hl_q10_prelisting(h, "1h", ft)
  expect_equal(r$per_market$n_prelisting, 1L)
  kept <- hl_q_drop_prelisting(h, "1h", ft)
  expect_equal(format(kept$time[1], "%H:%M", tz = "UTC"), "00:00")
  expect_equal(nrow(kept), 2L)
})

test_that("Q10: a traded bar before the daily table's first traded day is a contradiction (FAIL)", {
  ft <- data.frame(market = "H", first_traded_day = as.Date("2026-01-02"))
  h <- .bars("H", 48, "1h", vol = 0)
  h$volume_base[10] <- 3
  r <- hl_q10_prelisting(h, "1h", ft)
  expect_equal(r$status, "FAIL")
  expect_equal(r$per_market$n_problem, 1L)
  expect_match(r$per_market$reason, "traded before the daily table's first traded day")
  expect_equal(nrow(hl_q_drop_prelisting(h, "1h", ft)), 48L)  # not PASS: returned whole
})

test_that("drop helper removes exactly the Q10 rows and leaves other markets whole", {
  d <- rbind(.dvol("A", c(0, 0, 5, 5)), .dvol("B", c(5, 5, 5)))
  ft <- hl_q_first_traded_day(d)
  kept <- hl_q_drop_prelisting(d, "1d", ft)
  expect_equal(nrow(kept), 5L)
  expect_equal(sum(kept$coin == "A"), 2L)
  expect_equal(sum(kept$coin == "B"), 3L)
  expect_equal(names(kept), names(d))
})

test_that("Q5 effect: pre-listing bars eat the burn-in window; judged once they are dropped", {
  d <- .zigzag(200)                                          # 100 idle days then 100 traded days
  d$volume_base[1:100] <- 0
  expect_equal(hl_q5_stale_prices(d, "1d")$per_market$reason, "no runs in the burn-in window")
  kept <- hl_q_drop_prelisting(d, "1d", hl_q_first_traded_day(d))
  expect_equal(nrow(kept), 100L)
  expect_equal(hl_q5_stale_prices(kept, "1d")$status, "PASS")
})

# ── Q7 on traded bars, 1:1 pairs only (A4) ─────────────────────────

test_that("Q7 traded_only: an untraded bar's wild high is ignored; without it the day fails", {
  g <- .peg_set()
  g[["15m"]]$volume_base[2] <- 0; g[["15m"]]$high[2] <- 1.5
  expect_equal(hl_q7_peg_outliers(g, "S")$status, "FAIL")
  expect_equal(hl_q7_peg_outliers(g, "S", traded_only = TRUE)$status, "PASS")
})

test_that("Q7 traded_only: an NA volume leaves the day undecided, never silently dropped", {
  g <- .peg_set(); g[["1h"]]$volume_base <- NA_real_
  expect_equal(hl_q7_peg_outliers(g, "S")$status, "PASS")
  expect_equal(hl_q7_peg_outliers(g, "S", traded_only = TRUE)$status, "INDETERMINATE")
})

test_that("Q7 max_median_dev: a pair whose median close is far from the peg is not judged", {
  g <- .peg_set()
  for (nm in names(g)) { g[[nm]]$close <- 0.0034; g[[nm]]$high <- 0.0034; g[[nm]]$low <- 0.0034 }
  expect_equal(hl_q7_peg_outliers(g, "S")$status, "PASS")    # a depeg at every grain
  r <- hl_q7_peg_outliers(g, "S", max_median_dev = 0.02)
  expect_equal(r$status, "INDETERMINATE")
  expect_match(r$per_market$reason, "not a 1:1 pair")
  expect_equal(r$per_market$kind, "not_1to1")
  ok <- hl_q7_peg_outliers(.peg_set(), c("S", "NOSUCH"), max_median_dev = 0.02)
  expect_equal(ok$per_market$kind, c("judged", "absent"))
})

# ── Review fixes: empty and NA coin names, duplicate rows, Q5 known run ─

test_that("Q5: a market named \"\" is judged like any other (not read as having no bars)", {
  d <- .zigzag(200); d$coin <- ""
  d$close[150:156] <- 1.5
  r <- hl_q5_stale_prices(d, "1d")
  expect_equal(r$status, "FAIL")
  expect_equal(r$per_market$market, "")
  expect_equal(max(r$details$n_bars), 7L)
})

test_that("Q5: an NA coin does not abort the check; that market is INDETERMINATE and others are judged", {
  a <- .zigzag(200); a$coin <- "A"
  n <- .zigzag(200); n$coin <- NA_character_
  r <- hl_q5_stale_prices(rbind(a, n), "1d")
  expect_equal(r$per_market$market, c("A", NA))
  expect_equal(r$per_market$status, c("PASS", "INDETERMINATE"))
  expect_match(r$per_market$reason[2], "NA")
})

test_that("Q10: a market named \"\" has its pre-listing bars found; first traded day too", {
  d <- .dvol("", c(0, 0, 5))
  ft <- hl_q_first_traded_day(d)
  expect_equal(ft$first_traded_day, as.Date("2026-01-03"))
  r <- hl_q10_prelisting(d, "1d", ft)
  expect_equal(r$status, "PASS")
  expect_equal(r$per_market$n_prelisting, 2L)
  expect_equal(nrow(hl_q_drop_prelisting(d, "1d", ft)), 1L)
})

test_that("Q10: an NA coin does not abort the check; that market is INDETERMINATE and others are judged", {
  d <- rbind(.dvol("A", c(0, 0, 5)), .dvol(NA_character_, c(0, 5)))
  ft <- hl_q_first_traded_day(d)
  expect_equal(ft$first_traded_day[1], as.Date("2026-01-03"))
  r <- hl_q10_prelisting(d, "1d", ft)
  expect_equal(r$per_market$market, c("A", NA))
  expect_equal(r$per_market$status[1], "PASS")
  expect_equal(r$per_market$n_prelisting[1], 2L)
  expect_equal(r$per_market$status[2], "INDETERMINATE")
  expect_equal(nrow(hl_q_drop_prelisting(d, "1d", ft)), 3L)   # A's two pre-listing bars go, none else
})

test_that("Q10: a repeated row counts once; the drop helper removes every copy", {
  d <- .dvol("C", c(0, 0, 5))
  d <- rbind(d[1, ], d)                                      # day 1 appears twice
  ft <- hl_q_first_traded_day(d)
  r <- hl_q10_prelisting(d, "1d", ft)
  expect_equal(r$per_market$n_prelisting, 2L)
  expect_equal(r$details$n_prelisting, 2L)
  expect_equal(nrow(hl_q_drop_prelisting(d, "1d", ft)), 1L)
})

test_that("Q5: a known run in one market is found with its length and status among many markets", {
  n_m <- 40L; n_b <- 200L
  big <- data.frame(coin = rep(sprintf("M%03d", seq_len(n_m)), each = n_b),
                    date = rep(as.Date("2020-01-01") + seq_len(n_b) - 1L, times = n_m),
                    close = rep(1 + (seq_len(n_b) %% 2) * 0.01, times = n_m),
                    volume_base = 10, stringsAsFactors = FALSE)
  hit <- which(big$coin == "M007")[150:159]                  # 10 identical closes after burn-in
  big$close[hit] <- 1.5
  r <- hl_q5_stale_prices(big, "1d")
  expect_equal(r$per_market$status[r$per_market$market == "M007"], "FAIL")
  expect_equal(sum(r$per_market$status == "FAIL"), 1L)
  expect_equal(r$details$n_bars[r$details$market == "M007" & r$details$exceeds], 10L)
  expect_equal(r$details$run_start[r$details$market == "M007" & r$details$exceeds],
               as.Date("2020-01-01") + 149L)
})

# ── Q8 trades against bars (#1099) ───────────────────────────────────
# A window of eight 15-minute bars, one pair "P1". Every bar holds two trades of size 5 at price 1,
# so the bar says n_trades 2, volume 10, low 0.999, high 1.001. The ledger has a good run in
# every 5-minute slot from the one before the window to the one after it (run times are 48 s
# into the slot, as the collector writes them).

.q8_t0 <- as.POSIXct("2026-01-02 00:00:00", tz = "UTC")
.q8_nb <- 8L
.q8_win <- list(start = .q8_t0, end = .q8_t0 + .q8_nb * 900)

.q8_ledger <- function(coins = "P1") {
  rt <- seq(.q8_t0 - 300, .q8_t0 + .q8_nb * 900, by = 300) + 48
  data.frame(run_time = rt, final = TRUE, dropped = 0, connected_s = 329, coins = coins,
             reason = "", stringsAsFactors = FALSE)
}
.q8_bars <- function(coin = "P1", n_trades = 2) {
  data.frame(coin = coin, time = .q8_t0 + (seq_len(.q8_nb) - 1L) * 900, high = 1.001, low = 0.999,
             volume_base = 5 * n_trades, n_trades = n_trades, stringsAsFactors = FALSE)
}
# `per_bar` trades in every bar, `offset` seconds after its open (the k-th adds 10 s).
.q8_trades <- function(coin = "P1", per_bar = 2L, offset = 100, bars = seq_len(.q8_nb)) {
  g <- expand.grid(k = seq_len(per_bar), b = bars)
  data.frame(coin = coin,
             time = (as.numeric(.q8_t0) + (g$b - 1L) * 900 + offset + (g$k - 1L) * 10) * 1000,
             tid = as.numeric(g$b * 1000L + g$k), px = 1, sz = 5, stringsAsFactors = FALSE)
}
.q8 <- function(bars = .q8_bars(), trades = .q8_trades(), ledger = .q8_ledger(), window = .q8_win) {
  hl_q8_trades_vs_bars(bars, trades, ledger, window)
}
.q8_pm <- function(r) as.list(r$per_market[1, ])

test_that("Q8: a consistent day passes, and the counts say what was compared", {
  r <- .q8()
  expect_equal(r$status, "PASS")
  expect_equal(r$check, "Q8 trades vs bars")
  pm <- .q8_pm(r)
  expect_equal(c(pm$judged, pm$failed, pm$shortfall, pm$excess, pm$no_trades, pm$not_collected),
               c(8L, 0L, 0L, 0L, 0L, 0L))
  expect_null(r$details)
})

test_that("Q8 falsified: one changed size fails, naming the bar and the kind", {
  tr <- .q8_trades()
  tr$sz[3] <- 5.5                                   # bar 2 now sums to 10.5, not 10
  r <- .q8(trades = tr)
  expect_equal(r$status, "FAIL")
  expect_equal(.q8_pm(r)$failed, 1L)
  expect_equal(r$details$kind, "volume")
  expect_equal(r$details$time, .q8_t0 + 900)
})

test_that("Q8 falsified: one price outside the bar's high and low fails", {
  tr <- .q8_trades()
  tr$px[10] <- 1.002                                # above the high of 1.001
  r <- .q8(trades = tr)
  expect_equal(r$status, "FAIL")
  expect_equal(r$details$kind, "price")
  tr$px[10] <- 0.998                                # and below the low
  expect_equal(.q8(trades = tr)$status, "FAIL")
})

test_that("Q8: a price exactly on the high or the low is inside the bar", {
  tr <- .q8_trades()
  tr$px[1] <- 1.001; tr$px[2] <- 0.999
  expect_equal(.q8(trades = tr)$status, "PASS")
})

test_that("Q8: a shortfall and an excess are each INDETERMINATE, with different reasons", {
  short <- .q8(trades = .q8_trades()[-1, ])
  expect_equal(short$status, "INDETERMINATE")
  expect_match(short$per_market$reason, "shortfall (may include collector gaps)", fixed = TRUE)
  expect_equal(short$per_market$shortfall, 1L)
  more <- .q8(trades = rbind(.q8_trades(), transform(.q8_trades()[1, ], tid = 9999, time = time + 1000)))
  expect_equal(more$status, "INDETERMINATE")
  expect_match(more$per_market$reason, "excess")
  expect_match(more$per_market$reason, "units differ")
  expect_equal(more$per_market$excess, 1L)
  expect_false(identical(short$per_market$reason, more$per_market$reason))
})

test_that("Q8: a pair that never traded is not a PASS", {
  r <- .q8(bars = .q8_bars(n_trades = 0), trades = .q8_trades()[0, ])
  expect_equal(r$status, "INDETERMINATE")
  expect_match(r$per_market$reason, "no trades in the judged bars")
  expect_equal(.q8_pm(r)$no_trades, 8L)
  expect_equal(.q8_pm(r)$judged, 0L)
})

test_that("Q8: a ledgered day with no trade file is a shortfall where bars traded", {
  empty <- .q8_trades()[0, ]
  r <- .q8(trades = empty)
  expect_equal(r$status, "INDETERMINATE")
  expect_equal(.q8_pm(r)$shortfall, 8L)
})

test_that("Q8: a slot missing mid-ledger leaves the bars that need it not collected", {
  led <- .q8_ledger()
  gone <- led$run_time == .q8_t0 + 3600 + 48       # the slot that opens the fifth bar's hour
  r <- .q8(ledger = led[!gone, ])
  pm <- .q8_pm(r)
  expect_equal(r$status, "PASS")                    # what was covered still agrees
  expect_gt(pm$not_collected, 0L)
  expect_equal(pm$judged + pm$not_collected, 8L)
})

test_that("Q8: a trade at the close of a bar belongs to the next bar", {
  tr <- .q8_trades()
  at_close <- data.frame(coin = "P1", time = (as.numeric(.q8_t0) + 900) * 1000, tid = 777, px = 1, sz = 5)
  bars <- .q8_bars()
  bars$n_trades[2] <- 3; bars$volume_base[2] <- 15   # the second bar opens at that instant
  r <- .q8(bars = bars, trades = rbind(tr, at_close))
  expect_equal(r$status, "PASS")
  expect_equal(.q8_pm(r)$judged, 8L)
})

test_that("Q8: a duplicate (coin, time, tid) is a usage error, not a result", {
  tr <- .q8_trades()
  expect_error(.q8(trades = rbind(tr, tr[1, ])), class = "hl_quality_bad_input")
  expect_snapshot(error = TRUE, .q8(trades = rbind(tr, tr[1, ])))
  b <- .q8_bars()
  expect_error(.q8(bars = rbind(b, b[1, ])), class = "hl_quality_bad_input")
  expect_snapshot(error = TRUE, .q8(bars = rbind(b, b[1, ])))
})

test_that("Q8: a bar with NA n_trades is INDETERMINATE for that bar only", {
  b <- .q8_bars(); b$n_trades[4] <- NA
  r <- .q8(bars = b)
  expect_equal(r$status, "INDETERMINATE")
  expect_equal(.q8_pm(r)$judged, 7L)
  expect_match(r$per_market$reason, "n_trades")
})

test_that("Q8: a trade in a covered bar slot that has no bar row is INDETERMINATE", {
  r <- .q8(bars = .q8_bars()[-5, ])
  expect_equal(r$status, "INDETERMINATE")
  expect_match(r$per_market$reason, "without a bar")
})

test_that("Q8: a listed pair with no bars is INDETERMINATE, and the other pair is still judged", {
  r <- .q8(ledger = .q8_ledger("P1;P2"))
  expect_equal(r$per_market$status[r$per_market$market == "P2"], "INDETERMINATE")
  expect_match(r$per_market$reason[r$per_market$market == "P2"], "no bars")
  expect_equal(r$per_market$status[r$per_market$market == "P1"], "PASS")
  expect_equal(r$status, "INDETERMINATE")
})

test_that("Q8: trades after the pair's last published bar are not collected, never judged", {
  b <- .q8_bars()[1:6, ]                             # the table stops after the sixth bar
  r <- .q8(bars = b)                                 # trades of bars 7 and 8 are still in the file
  expect_equal(r$status, "PASS")
  pm <- .q8_pm(r)
  expect_equal(pm$judged, 6L)
  expect_equal(pm$not_collected, 2L)
})

test_that("Q8: a slot that is not final, or that dropped messages, covers nothing", {
  for (edit in list(function(l) { l$final[l$run_time == .q8_t0 + 48] <- FALSE; l },
                    function(l) { l$dropped[l$run_time == .q8_t0 + 48] <- 3; l })) {
    r <- .q8(ledger = edit(.q8_ledger()))
    expect_gt(.q8_pm(r)$not_collected, 0L)
    expect_lt(.q8_pm(r)$judged, 8L)
  }
})

test_that("Q8: a short connection alone does not uncover a slot (#1167: connected_s is unexplained)", {
  led <- .q8_ledger(); led$connected_s <- 10
  r <- .q8(ledger = led)
  expect_equal(r$status, "PASS")
  expect_equal(.q8_pm(r)$not_collected, 0L)
})

test_that("Q8: a corrupt ledger row (no coins) covers nothing and lists no pair", {
  led <- .q8_ledger(""); led$reason <- "corrupt"; led$final <- FALSE
  expect_equal(nrow(hl_q8_good_slots(led)), 0L)
  r <- .q8(ledger = led)
  expect_equal(r$status, "INDETERMINATE")
  expect_equal(nrow(r$per_market), 0L)
})

test_that("Q8 slot rule: a pair is good in a slot only when a final, undropped row lists it", {
  led <- rbind(.q8_ledger("P1;P2")[1:2, ], transform(.q8_ledger("P3")[1, ], run_time = run_time + 3000))
  led$final[2] <- FALSE
  g <- hl_q8_good_slots(led)
  expect_setequal(paste(g$pair, g$slot), c(
    paste("P1", floor(as.numeric(led$run_time[1]) / 300)),
    paste("P2", floor(as.numeric(led$run_time[1]) / 300)),
    paste("P3", floor(as.numeric(led$run_time[3]) / 300))))
  led$final[1] <- NA
  expect_equal(nrow(hl_q8_good_slots(led[1, ])), 0L)  # an NA flag is not a yes
})

test_that("Q8: a malformed input is a usage error", {
  expect_error(.q8(bars = .q8_bars()[names(.q8_bars()) != "n_trades"]), class = "hl_quality_bad_input")
  expect_error(.q8(trades = .q8_trades()[c("coin", "time")]), class = "hl_quality_bad_input")
  expect_error(.q8(ledger = .q8_ledger()["coins"]), class = "hl_quality_bad_input")
  expect_error(.q8(window = list(start = .q8_win$end, end = .q8_win$start)), class = "hl_quality_bad_input")
  expect_snapshot(error = TRUE, .q8(bars = .q8_bars()[names(.q8_bars()) != "n_trades"]))
  expect_snapshot(error = TRUE, .q8(trades = .q8_trades()[c("coin", "time")]))
  expect_snapshot(error = TRUE, .q8(ledger = .q8_ledger()["coins"]))
  expect_snapshot(error = TRUE, .q8(window = list(start = .q8_win$end, end = .q8_win$start)))
  tr <- .q8_trades(); tr$sz <- as.character(tr$sz)
  expect_snapshot(error = TRUE, .q8(trades = tr))
})

test_that("Q8: a trade with a missing size makes its bar INDETERMINATE, not a pass", {
  tr <- .q8_trades(); tr$sz[1] <- NA
  r <- .q8(trades = tr)
  expect_equal(r$status, "INDETERMINATE")
  expect_equal(.q8_pm(r)$judged, 7L)
})
