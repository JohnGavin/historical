testthat::local_edition(3)

# Refs #1230: the crypto rescue test gives PASS / FAIL / INDETERMINATE from the
# uncertainty of the Sharpe ratio, not from its sign.

suppressMessages(pkgload::load_all(
  here::here("packages/historicaldata"), quiet = TRUE
))
source(here::here("R/crypto_momentum_helpers.R"), local = TRUE)

PPY <- 365L
N <- 3000L
SD_DAILY <- 0.01  # daily standard deviation of the synthetic log returns

# Series whose sample arithmetic annual Sharpe is exactly `sharpe` (the sample
# is standardised, so the tests do not depend on a lucky draw).
make_ret <- function(sharpe, seed, n = N) {
  set.seed(seed)
  z <- stats::rnorm(n)
  z <- (z - mean(z)) / stats::sd(z)
  mu <- sharpe * SD_DAILY / sqrt(PPY)
  mu + SD_DAILY * z
}

verdict_of <- function(r, k = 1L, smin = 0.5, seed = 1230L) {
  crypto_sharpe_verdict(r, periods_per_year = PPY, k_trials = k,
                        sharpe_min = smin, seed = seed)
}

test_that("strong positive series is PASS", {
  expect_equal(verdict_of(make_ret(3, 1))$verdict, "PASS")
})

test_that("weak positive series is INDETERMINATE, not PASS (sign alone is not enough)", {
  r <- make_ret(0.2, 2)
  expect_gt(mean(r) / stats::sd(r), 0)  # the old rule (sharpe > 0) would pass this
  out <- verdict_of(r)
  expect_equal(out$verdict, "INDETERMINATE")
  expect_lt(out$boot_lo, 0)
})

test_that("strong negative series is FAIL", {
  expect_equal(verdict_of(make_ret(-3, 3))$verdict, "FAIL")
})

test_that("PASS wins over FAIL when both conditions hold (order)", {
  r <- make_ret(3, 1)
  out <- verdict_of(r, smin = 10)
  expect_gt(out$boot_lo, 0)
  expect_lt(out$boot_hi, 10)
  expect_equal(out$verdict, "PASS")
})

test_that("K matters: PASS at K = 1, not PASS at K = 1000", {
  r <- make_ret(1, 4)
  expect_equal(verdict_of(r, k = 1L)$verdict, "PASS")
  expect_false(identical(verdict_of(r, k = 1000L)$verdict, "PASS"))
  expect_equal(verdict_of(r, k = 1000L)$k_trials, 1000L)
})

test_that("package defaults are not used: 365 and the 95% interval are explicit", {
  r <- make_ret(1, 5)
  out <- verdict_of(r)
  direct <- hd_block_boot_sharpe_ci(
    ret = r, n_draws = 2000L, block_size = 21L, ci_lo = 0.025, ci_hi = 0.975,
    seed = 1230L, periods_per_year = 365L
  )
  expect_equal(out$boot_lo, direct$sharpe_lo)
  expect_equal(out$boot_hi, direct$sharpe_hi)
  monthly <- hd_block_boot_sharpe_ci(
    ret = r, n_draws = 2000L, block_size = 21L, ci_lo = 0.025, ci_hi = 0.975,
    seed = 1230L, periods_per_year = 12L
  )
  expect_false(isTRUE(all.equal(out$boot_hi, monthly$sharpe_hi)))
  ninety <- hd_block_boot_sharpe_ci(
    ret = r, n_draws = 2000L, block_size = 21L, ci_lo = 0.05, ci_hi = 0.95,
    seed = 1230L, periods_per_year = 365L
  )
  expect_false(isTRUE(all.equal(out$boot_hi, ninety$sharpe_hi)))
})

test_that("same seed gives an identical row", {
  r <- make_ret(1, 6)
  expect_identical(verdict_of(r), verdict_of(r))
})

test_that("missing inference never yields PASS or FAIL", {
  out <- verdict_of(rep(0, 100))
  expect_equal(out$verdict, "INDETERMINATE")
})
