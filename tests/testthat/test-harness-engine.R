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
