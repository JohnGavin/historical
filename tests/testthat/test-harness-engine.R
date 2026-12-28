testthat::local_edition(3)
hx_load_harness()

mk <- function(close, funding, weights, cols = "X") {
  n <- length(close)
  dn <- list(format(as.Date("2025-01-01") + seq_len(n) - 1L), cols)
  list(
    w = matrix(weights, n, length(cols), dimnames = dn),
    p = list(close = matrix(close, n, length(cols), dimnames = dn),
             funding = matrix(funding, n, length(cols), dimnames = dn))
  )
}

test_that("C6: a hand-computed 6-bar example (fill bar, cost, funding sign, drift)", {
  m <- mk(close = c(100, 110, 121, 108.9, 108.9, 108.9), funding = rep(0.01, 6),
          weights = c(1, NA, NA, 0, NA, NA))
  r <- hx_run(m$w, m$p, c(X = 0.001), delay = 1, capital = 10000)$daily
  c0 <- 0.001; f <- 0.01
  # bar 2: decision at bar 1 filled at the close of bar 2: cost only, no return yet
  expect_equal(r$net[1], 0)
  expect_equal(r$net[2], -c0)
  # bar 3: weight 1 earns 121/110 - 1 = 0.1 and pays funding 0.01 (positive rate: long pays)
  expect_equal(r$price_return[3], 0.1)
  expect_equal(r$funding_cost[3], f)
  expect_equal(r$net[3], 0.1 - f)
  # weights drift: w3 = 1.1 / (1 + 0.1 - 0.01)
  w3 <- 1.1 / (1 + 0.1 - f)
  expect_equal(r$price_return[4], w3 * (108.9 / 121 - 1))
  expect_equal(r$funding_cost[4], w3 * f)
  w4 <- w3 * (108.9 / 121) / (1 + w3 * (108.9 / 121 - 1) - w3 * f)
  # bar 5: the exit decided at bar 4 is filled at bar 5; the drifted weight is sold, with cost
  w5 <- w4 / (1 - w4 * f)
  expect_equal(r$funding_cost[5], w4 * f)
  expect_equal(r$trade_cost[5], w5 * c0)
  expect_equal(r$turnover[5], w5)
  expect_equal(r$net[6], 0)
})

test_that("C6: a longer delay fills later; delay 0 aborts; a paid funding sign is negative", {
  m <- mk(close = c(100, 110, 121, 133.1, 133.1, 133.1), funding = rep(0, 6),
          weights = c(1, NA, NA, NA, NA, NA))
  r1 <- hx_run(m$w, m$p, c(X = 0), 1, 10000)$daily
  r2 <- hx_run(m$w, m$p, c(X = 0), 2, 10000)$daily
  expect_equal(r1$price_return[3], 0.1)   # filled at bar 2, earns bar 2 -> 3
  expect_equal(r2$price_return[3], 0)     # filled at bar 3, earns from bar 4
  expect_equal(r2$price_return[4], 0.1)
  expect_error(hx_run(m$w, m$p, c(X = 0), 0, 10000), "at least 1")
  short <- mk(close = c(100, 100, 100), funding = rep(0.01, 3), weights = c(-1, NA, NA))
  rs <- hx_run(short$w, short$p, c(X = 0), 1, 10000)$daily
  expect_equal(rs$funding_cost[3], -0.01)   # a short receives it
})

test_that("C6: a held position with missing funding or return aborts; never zero-filled", {
  m <- mk(close = c(100, 110, 121, 121), funding = c(0.01, 0.01, NA, 0.01), weights = c(1, NA, NA, NA))
  expect_error(hx_run(m$w, m$p, c(X = 0), 1, 10000), "missing funding")
  m2 <- mk(close = c(100, 110, NA, 121), funding = rep(0, 4), weights = c(1, NA, NA, NA))
  expect_error(hx_run(m2$w, m2$p, c(X = 0), 1, 10000), "missing return")
  # not held: a missing funding row costs nothing and does not abort
  m3 <- mk(close = c(100, 110, 121, 121), funding = rep(NA_real_, 4), weights = c(0, NA, NA, NA))
  expect_no_error(hx_run(m3$w, m3$p, c(X = 0), 1, 10000))
})

test_that("trades under the venue minimum are skipped and counted; a delisting exits with cost", {
  m <- mk(close = c(100, 110, 121, 121), funding = rep(0, 4), weights = c(1, NA, NA, NA))
  r <- hx_run(m$w, m$p, c(X = 0.01), 1, capital = 5)
  expect_equal(sum(r$daily$trade_cost), 0)
  expect_equal(sum(r$daily$n_skipped), 1)
  expect_equal(sum(abs(r$daily$price_return)), 0)
  # market Y stops trading at bar 3 while held
  dn <- list(format(as.Date("2025-01-01") + 0:5), c("X", "Y"))
  cl <- cbind(X = 100 + 0:5, Y = c(50, 51, 52, NA, NA, NA)); dimnames(cl) <- dn
  fu <- matrix(0, 6, 2, dimnames = dn)
  w <- matrix(NA_real_, 6, 2, dimnames = dn); w[1, ] <- c(0, 1)
  r2 <- hx_run(w, list(close = cl, funding = fu), c(X = 0.001, Y = 0.001), 1, 10000)
  expect_equal(nrow(r2$exits), 1L)
  expect_equal(r2$exits$market, "Y")
  expect_equal(r2$exits$date, as.Date("2025-01-03"))
  expect_equal(unname(r2$weights_end["Y"]), 0)
})

test_that("C2: weights up to a date do not change when later prices or volumes change", {
  tabs <- hx_synth_tables(seed = 6)
  st <- hx_test_study(from = "2025-02-01", to = "2025-12-31", lookbacks = c(20, 60))
  rule <- hx_test_rule()
  pa <- hx_build_panel(tabs, st, rule)
  d0 <- as.Date("2025-08-15")
  t2 <- tabs
  late <- t2$daily$date > d0
  t2$daily$close[late] <- t2$daily$close[late] * 3
  t2$daily$volume_base[late] <- 1e-9
  t2$funding$funding_sum[t2$funding$date > d0] <- 0.5
  pb <- hx_build_panel(t2, st, rule)
  for (L in c(20, 60)) for (h in c(1, 5)) {
    wa <- hx_trend_weights(pa, st, L, h); wb <- hx_trend_weights(pb, st, L, h)
    k <- which(pa$dates <= d0)
    expect_identical(wa[k, ], wb[k, ])
  }
})

test_that("C1: a random walk earns no net Sharpe on average; a planted trend is found", {
  rule <- hx_test_rule(); fee <- 0.00045
  sharpes <- vapply(1:50, function(s) {
    tabs <- hx_synth_tables(seed = 100 + s, coins = LETTERS[1:5], drift = -0.03^2 / 2, funding = 1e-4)
    st <- hx_test_study(from = "2025-02-01", to = "2025-12-31")
    pan <- hx_build_panel(tabs, st, rule)
    win <- pan$dates >= st$from & pan$dates <= st$to
    W <- hx_trend_weights(pan, st, 40, 1)[win, ]
    px <- list(close = pan$close[win, ], funding = pan$funding[win, ])
    r <- hx_run(W, px, hx_costs(pan, st, fee, 1), 1, 10000)$daily$net
    mean(r) / stats::sd(r) * sqrt(365)
  }, numeric(1))
  expect_lte(mean(sharpes), 2 * stats::sd(sharpes) / sqrt(50))
  tabs <- hx_synth_tables(seed = 7, coins = "A", drift = 0, vol = 0.01, trend_coin = "A")
  st <- hx_test_study(from = "2025-02-01", to = "2025-12-31")
  st$markets <- "A"
  pan <- hx_build_panel(tabs, st, rule)
  win <- pan$dates >= st$from & pan$dates <= st$to
  W <- hx_trend_weights(pan, st, 20, 1)[win, , drop = FALSE]
  r <- hx_run(W, list(close = pan$close[win, , drop = FALSE], funding = pan$funding[win, , drop = FALSE]),
              hx_costs(pan, st, fee, 1), 1, 10000)$daily$net
  expect_gt(mean(r) / stats::sd(r) * sqrt(365), 0.5)
})

# ── Preflight (fix 1) ─────────────────────────────────────────────────────────────────────

# Six coins; F is the most traded until its volume collapses on 2025-01-01, so it is eligible
# at the February month start and not at March's; F has no funding row for 2025-03-01..03,
# the days it is still held (until the next rebalance and fill) but no longer eligible.
spill_tables <- function(missing_funding = TRUE) {
  tabs <- hx_synth_tables(seed = 31, coins = LETTERS[1:6])
  tabs$daily$volume_base[tabs$daily$coin == "F" & tabs$daily$date >= as.Date("2025-01-01")] <- 1e-9
  if (missing_funding) {
    gap <- as.Date("2025-03-01") + 0:2
    tabs$funding <- tabs$funding[!(tabs$funding$coin == "F" & tabs$funding$date %in% gap), ]
  }
  tabs
}

test_that("C8: the preflight finds a coin held after it left the eligible set; the old eligible-days count found none", {
  st <- hx_test_study(lookbacks = c(20, 60)); tr <- hx_expand(st); rule <- hx_test_rule()
  pan <- hx_build_panel(spill_tables(), st, rule)
  expect_true(pan$eligible["2025-02-01", "F"])
  expect_false(pan$eligible["2025-03-01", "F"])
  # the old dry-run count: days a coin is eligible and has no funding row
  win <- pan$dates >= st$from & pan$dates <= st$to
  old <- sum(pan$eligible[format(pan$dates[win], "%Y-%m-01"), ] & is.na(pan$funding[win, ]))
  expect_equal(old, 0)
  pf <- hx_preflight(st, tr, pan)
  expect_false(pf$ok)
  expect_gt(pf$n_cells, 0L)
  expect_true(all(pf$cells$market == "F"))
  expect_true(all(pf$cells$what == "no funding while held"))
  expect_setequal(format(unique(pf$cells$date)), c("2025-03-01", "2025-03-02", "2025-03-03"))
  expect_true(any(grepl("FAILED", hx_preflight_lines(pf))))
  # the claim is real: once the study is logged the engine aborts on exactly this
  d <- withr::local_tempdir()
  suppressMessages(hx_log_study(st, tr, d, HX_TEST_SHA))
  expect_error(hx_run_study(st, tr, pan, d), "missing funding")
  # positive control: the same data with the funding rows present is clean
  pf_ok <- hx_preflight(st, tr, hx_build_panel(spill_tables(FALSE), st, rule))
  expect_true(pf_ok$ok)
  expect_equal(pf_ok$n_cells, 0L)
})

test_that("C8: a gap in the middle of a series is found by the preflight and aborts the run", {
  st <- hx_test_study(lookbacks = c(20, 60)); tr <- hx_expand(st); rule <- hx_test_rule()
  tabs <- hx_synth_tables(seed = 33, coins = LETTERS[1:6])
  tabs$daily <- tabs$daily[!(tabs$daily$coin == "E" & tabs$daily$date == as.Date("2025-04-10")), ]
  pan <- hx_build_panel(tabs, st, rule)
  pf <- hx_preflight(st, tr, pan)
  expect_false(pf$ok)
  expect_true("no close while held" %in% pf$cells$what)
  expect_true("no close for the signal" %in% pf$cells$what)
  expect_true(all(pf$cells$market == "E"))
  d <- withr::local_tempdir()
  suppressMessages(hx_log_study(st, tr, d, HX_TEST_SHA))
  expect_error(hx_run_study(st, tr, pan, d), "missing return|no close|has no close")
})

test_that("C8: the benchmark's held cells cover the strategy's and match the engine's own held days", {
  rule <- hx_test_rule(); fee <- 0.00045
  tabs <- hx_synth_tables(seed = 32, coins = LETTERS[1:6])
  # F stops trading mid-month, so exits are part of the replay
  tabs$daily <- tabs$daily[!(tabs$daily$coin == "F" & tabs$daily$date > as.Date("2025-06-15")), ]
  st <- hx_test_study(lookbacks = c(20, 60))
  pan <- hx_build_panel(tabs, st, rule)
  win <- pan$dates >= st$from & pan$dates <= st$to
  px <- list(close = pan$close[win, ], funding = pan$funding[win, ])
  for (h in c(1, 5)) for (dl in c(1, 2)) {
    Wb <- hx_trend_weights(pan, st, 20, h, signal = FALSE)[win, ]
    Ws <- hx_trend_weights(pan, st, 20, h, signal = TRUE)[win, ]
    hb <- attr(hx_exposure_problems(Wb, px$close, px$funding, dl), "held")
    hs <- attr(hx_exposure_problems(Ws, px$close, px$funding, dl), "held")
    expect_true(all(hb[hs]), info = paste("horizon", h, "delay", dl))
    cost <- hx_costs(pan, st, fee, 1)
    rb <- hx_run(Wb, px, cost, dl, 10000)$daily
    rs <- hx_run(Ws, px, cost, dl, 10000)$daily
    expect_equal(rb$price_return != 0, unname(rowSums(hb) > 0), info = paste("benchmark", h, dl))
    expect_true(all(rs$price_return == 0 | rowSums(hs) > 0), info = paste("strategy", h, dl))
  }
})

# ── A market that stops trading (fix 4) ───────────────────────────────────────────────────

delist_tables <- function(last_bar = "2025-06-15") {
  tabs <- hx_synth_tables(seed = 41, coins = c("A", "F"), vol = 0.01)
  ix <- tabs$daily$coin == "F"
  cl <- 100 * exp(0.004 * seq_len(sum(ix)))     # F rises every day, so the trend rule holds it
  tabs$daily$close[ix] <- cl; tabs$daily$open[ix] <- cl
  tabs$daily$high[ix] <- cl * 1.01; tabs$daily$low[ix] <- cl * 0.99
  tabs$daily$volume_base[ix] <- 6e6 / cl
  tabs$daily <- tabs$daily[!(tabs$daily$coin == "F" & tabs$daily$date > as.Date(last_bar)), ]
  tabs
}
delist_study <- function() {
  st <- hx_test_study(lookbacks = c(20, 40), horizons = 1, costs = 1, delay = 1,
                      primary = list(lookback = 20, horizon = 1, cost = 1, delay = 1))
  st$markets <- c("A", "F"); st$market_rule <- NULL
  st
}

test_that("C9: a coin whose bars end mid-month completes the run with one exit, in both arms", {
  st <- delist_study(); tr <- hx_expand(st)
  pan <- hx_build_panel(delist_tables(), st, hx_test_rule())
  expect_equal(pan$n_slots, 2L)
  d <- withr::local_tempdir()
  suppressMessages(hx_log_study(st, tr, d, HX_TEST_SHA))
  expect_no_error(run <- hx_run_study(st, tr, pan, d))
  s <- run$strategy[[1]]; b <- run$benchmark[[1]]
  expect_equal(nrow(s$exits), 1L); expect_equal(s$exits$market, "F")
  expect_equal(s$exits$date, as.Date("2025-06-15"))
  expect_equal(nrow(b$exits), 1L)
  # the weight decided on the last bar (filled the day after it) is not filled, and counted
  expect_equal(sum(s$daily$n_unfilled), 1)
  expect_equal(sum(b$daily$n_unfilled), 1)
  expect_equal(unname(s$weights_end["F"]), 0)
  # the preflight agrees that the run can finish
  expect_true(hx_preflight(st, tr, pan)$ok)
  expect_equal(hx_preflight(st, tr, pan)$ending$market, "F")
  # and the report counts it
  rep <- hx_report(st, tr, run, pan, code_version = HX_TEST_SHA)
  expect_equal(rep$facts$n_exits, nrow(tr))        # one per trial
  expect_equal(rep$facts$n_unfilled, nrow(tr))
  # the primary trial's own counts come from that trial's run, not from the sums over all trials
  p <- run$strategy[[hx_primary_id(st, tr)]]
  expect_equal(rep$facts$primary_exits, nrow(p$exits)); expect_equal(rep$facts$primary_exits, 1L)
  expect_equal(rep$facts$primary_unfilled, sum(p$daily$n_unfilled))
  expect_equal(rep$facts$primary_unfilled, 1)
  expect_equal(rep$facts$primary_skipped, sum(p$daily$n_skipped))
  expect_lt(rep$facts$primary_exits, rep$facts$n_exits)
  expect_lt(rep$facts$primary_unfilled, rep$facts$n_unfilled)
})

test_that("C9: a dataset whose bars all end before the window does fails the preflight, naming both dates", {
  st <- delist_study(); tr <- hx_expand(st)
  tabs <- delist_tables()
  tabs$daily <- tabs$daily[tabs$daily$date <= as.Date("2025-06-15"), ]
  pan <- hx_build_panel(tabs, st, hx_test_rule())
  pf <- hx_preflight(st, tr, pan)
  expect_false(pf$ok)
  expect_true(pf$stops_early)
  expect_equal(pf$data_end, as.Date("2025-06-15"))
  txt <- paste(hx_preflight_lines(pf), collapse = "\n")
  expect_match(txt, "2025-06-15", fixed = TRUE)
  expect_match(txt, "2025-12-31", fixed = TRUE)
  expect_match(txt, "FAILED", fixed = TRUE)
  # when this is the only failure the closing line says so, not only "abort or faulty data"
  expect_true(pf$n_cells == 0L && nrow(pf$faults) == 0L && length(pf$cost_problems) == 0L)
  expect_match(txt, "cover days the data does not reach", fixed = TRUE)
  # one market stopping while another reaches the end of the window stays allowed
  ok <- hx_preflight(st, tr, hx_build_panel(delist_tables(), st, hx_test_rule()))
  expect_true(ok$ok); expect_false(ok$stops_early)
})

test_that("C9: decisions up to a date do not change when the bars after it are removed", {
  st <- delist_study()
  full <- hx_build_panel(delist_tables("2025-06-15"), st, hx_test_rule())
  cut <- hx_build_panel(delist_tables("2025-05-01"), st, hx_test_rule())
  k <- which(full$dates <= as.Date("2025-05-01"))
  for (h in c(1, 5)) {
    expect_identical(hx_trend_weights(full, st, 20, h)[k, ], hx_trend_weights(cut, st, 20, h)[k, ])
    expect_identical(hx_trend_weights(full, st, 20, h, FALSE)[k, ],
                     hx_trend_weights(cut, st, 20, h, FALSE)[k, ])
  }
  # after the last bar the weight is 0 (cash), not an abort
  w <- hx_trend_weights(cut, st, 20, 1, FALSE)
  after <- which(cut$dates > as.Date("2025-05-01") & cut$dates <= st$to)
  expect_true(all(w[after, "F"] == 0)); expect_true(all(w[after, "A"] == 0.5))
})

test_that("C9: hx_run does not fill a stopped market, still aborts on a gap, and the window end is no delisting", {
  dn <- list(format(as.Date("2025-01-01") + 0:5), c("X", "Y"))
  fu <- matrix(0, 6, 2, dimnames = dn)
  px <- function(y) list(close = cbind(X = 100 + 0:5, Y = y) |> `dimnames<-`(dn), funding = fu)
  w <- matrix(NA_real_, 6, 2, dimnames = dn); w[1, ] <- c(0, 1); w[3, ] <- c(0, 1)
  # Y's last bar is bar 3; the weight decided on it would be filled at bar 4
  r <- hx_run(w, px(c(50, 51, 52, NA, NA, NA)), c(X = 0.001, Y = 0.001), 1, 10000)
  expect_equal(sum(r$daily$n_unfilled), 1)
  expect_equal(nrow(r$exits), 1L)
  # Y has a later bar: the missing close at bar 4 is a gap, not an end
  w2 <- matrix(NA_real_, 6, 2, dimnames = dn); w2[1, ] <- c(0, 0); w2[3, ] <- c(0, 1)
  expect_error(hx_run(w2, px(c(50, 51, 52, NA, 53, 54)), c(X = 0, Y = 0), 1, 10000),
               "no price at its fill date")
  # a market with a close on the last window day never exits
  r3 <- hx_run(w, px(c(50, 51, 52, 53, 54, 55)), c(X = 0, Y = 0), 1, 10000)
  expect_equal(nrow(r3$exits), 0L); expect_equal(sum(r3$daily$n_unfilled), 0)
})

# ── Counts for the window only (fix 5) ────────────────────────────────────────────────────

test_that("C10: missing funding and gaps are counted over the study window, not the warm-up", {
  st <- hx_test_study(lookbacks = c(20, 60)); rule <- hx_test_rule()
  tabs <- hx_synth_tables(seed = 51, coins = LETTERS[1:6])
  # 2024-12-10 and 2024-12-12 lie before the window (2025-02-01) but inside the 60-day warm-up
  tabs$funding <- tabs$funding[!(tabs$funding$coin == "B" & tabs$funding$date == as.Date("2024-12-10")), ]
  tabs$daily <- tabs$daily[!(tabs$daily$coin == "B" & tabs$daily$date == as.Date("2024-12-12")), ]
  pan <- hx_build_panel(tabs, st, rule)
  expect_equal(sum(pan$missing_funding), 0)
  expect_equal(sum(pan$gaps), 0)
  # a missing funding row and a gap inside the window are counted, and agree with the dry run
  tabs2 <- tabs
  tabs2$funding <- tabs2$funding[!(tabs2$funding$coin == "B" & tabs2$funding$date == as.Date("2025-04-10")), ]
  tabs2$daily <- tabs2$daily[!(tabs2$daily$coin == "C" & tabs2$daily$date == as.Date("2025-04-12")), ]
  pan2 <- hx_build_panel(tabs2, st, rule)
  expect_equal(sum(pan2$missing_funding), 1)
  expect_equal(sum(pan2$gaps), 1)
  comp <- hx_data_completeness(tabs2, pan2$coins, st$from, st$to)
  expect_equal(unname(pan2$missing_funding), comp$n_missing_funding)
  expect_equal(unname(pan2$gaps), comp$n_gaps)
})

# ── What the main aborts say (fix 9) ──────────────────────────────────────────────────────

test_that("the main aborts of the engine read well", {
  m <- mk(close = c(100, 110, 121, 133.1), funding = rep(0, 4), weights = c(1, NA, NA, NA))
  expect_snapshot(error = TRUE, hx_run(m$w, m$p, c(X = 0), 0, 10000))
  expect_snapshot(error = TRUE, hx_run(m$w, m$p, c(X = 0), 1.5, 10000))
  mf <- mk(close = c(100, 110, 121, 121), funding = c(0.01, 0.01, NA, 0.01), weights = c(1, NA, NA, NA))
  expect_snapshot(error = TRUE, hx_run(mf$w, mf$p, c(X = 0), 1, 10000))
  mr <- mk(close = c(100, 110, NA, 121), funding = rep(0, 4), weights = c(1, NA, NA, NA))
  expect_snapshot(error = TRUE, hx_run(mr$w, mr$p, c(X = 0), 1, 10000))
  mg <- mk(close = c(100, 110, NA, 121), funding = rep(0, 4), weights = c(0, 1, NA, NA))
  expect_snapshot(error = TRUE, hx_run(mg$w, mg$p, c(X = 0), 1, 10000))
})
