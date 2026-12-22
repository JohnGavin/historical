testthat::local_edition(3)

# Refs #1233. docs/_targets.R attaches duckplyr, which takes over
# dplyr::left_join() for data frames. A duckplyr join does not keep the left
# table's row order, so apply_rebalance_costs() used to hand back a scrambled
# `performance` table and the cumprod()/cummax() drawdown block ran on rows out
# of date order (max_drawdown -0.2101 under duckplyr vs -0.2166 sorted on the
# fixture below).
#
# duckplyr is attached ONLY inside each test_that() block via
# withr::local_package(), so it cannot leak into later test files that run in
# the same process (verify.sh). The last test checks that.

suppressPackageStartupMessages(library(dplyr))
source(here::here("R/crypto_momentum.R"), local = TRUE)
source(here::here("R/crypto_momentum_helpers.R"), local = TRUE)

tk <- LETTERS[1:6]
n_long <- 2L
n_short <- 2L
cost_bps <- 30

left_join_ns <- function() {
  environmentName(environment(getS3method("left_join", "data.frame")))
}

mk_returns <- function(cal) {
  set.seed(1233)
  out <- tidyr::expand_grid(date = cal, ticker = tk)
  out$ret <- stats::rnorm(nrow(out), mean = 0, sd = 0.03)
  out
}

mk_signals <- function(sig_dates) {
  set.seed(4321)
  dplyr::bind_rows(lapply(sig_dates, function(d) {
    tibble::tibble(date = d, ticker = tk, signal = stats::rnorm(length(tk)))
  }))
}

cases <- list(
  monthly = list(
    fn = backtest_crypto_momentum,
    cal = seq(as.Date("2024-01-01"), as.Date("2024-04-09"), by = "day"),
    sig = as.Date(c("2024-01-31", "2024-02-29", "2024-03-31"))
  ),
  weekly = list(
    fn = backtest_weekly_momentum,
    cal = seq(as.Date("2024-01-01"), as.Date("2024-04-09"), by = "day"),
    sig = as.Date(c("2024-01-07", "2024-01-14", "2024-01-21", "2024-01-28",
                    "2024-02-04", "2024-02-11", "2024-02-18", "2024-02-25",
                    "2024-03-03", "2024-03-10", "2024-03-17", "2024-03-24"))
  )
)

for (nm in names(cases)) {
  case <- cases[[nm]]

  test_that(paste0(nm, ": performance stays in date order under duckplyr (#1233)"), {
    skip_if_not_installed("duckplyr")
    withr::local_package("duckplyr")
    # Not vacuous: the duckplyr join method must actually be the one in force.
    expect_identical(left_join_ns(), "duckplyr")

    res <- case$fn(mk_signals(case$sig), mk_returns(case$cal),
                   cost_bps = cost_bps, n_long = n_long, n_short = n_short)
    perf <- res$performance

    expect_false(is.unsorted(perf$date, strictly = TRUE))
    # One row per calendar day over the holding span, no gaps, no duplicates.
    span <- as.numeric(max(perf$date) - min(perf$date)) + 1
    expect_identical(nrow(perf), as.integer(span))
    expect_true(all(diff(as.numeric(perf$date)) == 1))

    # max_drawdown equals an independent recomputation from date-sorted net_ret.
    net <- perf$net_ret[order(perf$date)]
    cum <- cumprod(1 + net)
    expect_equal(res$summary$max_drawdown, min(cum / cummax(cum) - 1))
  })
}

test_that("apply_rebalance_costs() itself returns date-sorted rows under duckplyr (#1233)", {
  skip_if_not_installed("duckplyr")
  withr::local_package("duckplyr")
  expect_identical(left_join_ns(), "duckplyr")

  cal <- seq(as.Date("2024-01-01"), as.Date("2024-04-09"), by = "day")
  set.seed(7)
  portfolio_rets <- tibble::tibble(
    date = cal[-1], port_ret = stats::rnorm(length(cal) - 1L, sd = 0.01)
  )
  rebs <- as.Date(c("2024-01-31", "2024-02-29", "2024-03-31"))
  turnover_calc <- tibble::tibble(rebalance_date = rebs, turnover = c(1, 0.6, 0.4))

  out <- apply_rebalance_costs(portfolio_rets, turnover_calc,
                               calendar_dates = cal, cost_bps = cost_bps,
                               fn_name = "test")
  expect_false(is.unsorted(out$date, strictly = TRUE))
  expect_identical(out$turnover[match(rebs, out$date)], turnover_calc$turnover)
})

test_that("a duplicated date raises the classed duplicate-date error (#1233)", {
  pr <- tibble::tibble(
    date = as.Date(c("2024-01-01", "2024-01-02", "2024-01-02")),
    port_ret = 0, net_ret = 0
  )
  expect_error(sort_and_check_dates(pr, "test"),
               class = "backtest_dates_not_increasing")
  expect_snapshot(error = TRUE, sort_and_check_dates(pr, "test"))
  ok <- sort_and_check_dates(pr[c(2, 1), ][1:2, ], "test")
  expect_identical(ok$date, as.Date(c("2024-01-01", "2024-01-02")))
})

test_that("duckplyr scoping did not leak: left_join is dplyr's again (#1233)", {
  expect_identical(left_join_ns(), "dplyr")
  expect_false("package:duckplyr" %in% search())
})
