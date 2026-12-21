testthat::local_edition(3)

# Refs #1196 (findings 1 and 2). Both backtest functions share
# apply_rebalance_costs().
#   1. A rebalance date with no row in the returns calendar used to lose its
#      trading cost silently (the conservation check compared against the same
#      filtered set). It must abort instead.
#   2. A rebalance on the final calendar date opens positions that are never
#      held, so its cost must not be charged.

suppressPackageStartupMessages(library(dplyr))
source(here::here("R/crypto_momentum.R"), local = TRUE)
source(here::here("R/crypto_momentum_helpers.R"), local = TRUE)

tk <- LETTERS[1:6]
n_long <- 2L
n_short <- 2L
cost_bps <- 30

# Distinct signals per date (j + 2k mod 6 is a permutation), so the book rotates
# and every rebalance has turnover > 0.
mk_signals <- function(sig_dates) {
  dplyr::bind_rows(lapply(seq_along(sig_dates), function(k) {
    tibble::tibble(date = sig_dates[k], ticker = tk,
                   signal = ((seq_along(tk) + 2 * k) %% 6) / 10)
  }))
}

mk_returns <- function(cal) {
  out <- tidyr::expand_grid(date = cal, ticker = tk)
  out$ret <- 0.002 * sin(match(out$date, cal) * 3 + match(out$ticker, tk))
  out
}

ref_book <- function(signals, d) {
  s <- signals[signals$date == d, ]
  s <- s[order(-s$signal), ]
  n <- nrow(s)
  w <- ifelse(seq_len(n) <= n_long, 1 / n_long,
              ifelse(seq_len(n) > n - n_short, -1 / n_short, 0))
  stats::setNames(w, s$ticker)
}

ref_turnover <- function(signals, rebs) {
  prev <- stats::setNames(rep(0, length(tk)), tk)
  vapply(rebs, function(d) {
    b <- ref_book(signals, d)
    cur <- stats::setNames(rep(0, length(tk)), tk)
    cur[names(b)] <- b
    t <- sum(abs(cur - prev)) / 2
    prev <<- cur
    t
  }, numeric(1))
}

cases <- list(
  monthly = list(
    fn = backtest_crypto_momentum,
    cal = seq(as.Date("2024-01-01"), as.Date("2024-03-31"), by = "day"),
    sig = as.Date(c("2024-01-31", "2024-02-29", "2024-03-31")),
    drop = as.Date("2024-02-29")
  ),
  weekly = list(
    fn = backtest_weekly_momentum,
    cal = seq(as.Date("2024-01-01"), as.Date("2024-02-11"), by = "day"),
    sig = as.Date(c("2024-01-07", "2024-01-14", "2024-01-21",
                    "2024-01-28", "2024-02-04", "2024-02-11")),
    drop = as.Date("2024-01-14")
  )
)

for (nm in names(cases)) {
  case <- cases[[nm]]
  signals <- mk_signals(case$sig)
  returns <- mk_returns(case$cal)
  run <- function(sig, ret) {
    case$fn(sig, ret, cost_bps = cost_bps, n_long = n_long, n_short = n_short)
  }

  test_that(paste0(nm, ": a rebalance date missing from the calendar aborts (#1196 f1)"), {
    ret_gap <- returns[returns$date != case$drop, ]
    expect_error(run(signals, ret_gap), class = "rebalance_date_not_in_calendar")
  })

  test_that(paste0(nm, ": the final-date rebalance cost is not charged (#1196 f2)"), {
    perf <- run(signals, returns)$performance
    last <- max(case$cal)
    expect_equal(max(perf$date), last)
    expect_equal(perf$cost[perf$date == last], 0)
    expect_equal(perf$net_ret[perf$date == last], perf$port_ret[perf$date == last])
    turn <- ref_turnover(signals, case$sig)
    expect_equal(sum(perf$cost),
                 sum(turn[case$sig < last]) * cost_bps / 10000,
                 tolerance = 1e-9)
    # Earlier rebalances keep their cost on their own date.
    for (k in which(case$sig < last)) {
      expect_equal(perf$cost[perf$date == case$sig[k]], turn[k] * cost_bps / 10000)
    }
  })

  test_that(paste0(nm, ": annualises with 365 calendar days, not 252 (#1196 f3)"), {
    res <- run(signals, returns)
    perf <- res$performance
    s <- res$summary
    expect_equal(CRYPTO_PERIODS_PER_YEAR, 365L)
    expect_equal(s$n_years, nrow(perf) / 365)
    expect_equal(s$gross_sharpe,
                 mean(perf$port_ret) / sd(perf$port_ret) * sqrt(365))
    expect_equal(s$net_sharpe,
                 mean(perf$net_ret) / sd(perf$net_ret) * sqrt(365))
    # The annual return compounds over n_years = n_days / 365.
    expect_equal(s$net_annual_ret,
                 tail(perf$cum_ret_net, 1)^(365 / nrow(perf)) - 1)
    # The argument overrides the default.
    s252 <- case$fn(signals, returns, cost_bps = cost_bps, n_long = n_long,
                    n_short = n_short, periods_per_year = 252)$summary
    expect_equal(s252$n_years, nrow(perf) / 252)
  })
}
