# Crypto Momentum Helper Functions
#
# Used by plan_solana_momentum.R for the Solana-only momentum decomposition PoC.
# Holds only the weekly-rebalance backtest. The returns, beta, signal and monthly
# backtest functions live in R/crypto_momentum.R (one definition each).

# Return rows per year for the crypto and Solana backtests. The data has one row
# per calendar day (crypto trades every day, 28.6% of dates are weekends), so
# annualise with 365, not the 252 trading days of equities (#1196 finding 3).
# One home: both backtests and the rolling Sharpe in plan_crypto_momentum.R use
# it. This file is sourced before R/crypto_momentum.R (docs/_targets.R).
CRYPTO_PERIODS_PER_YEAR <- 365L

#' Backtest Crypto Momentum (Weekly Rebalance)
#'
#' Like backtest_crypto_momentum() but rebalances on a weekly cadence (last
#' trading day of each ISO week) instead of month-end. All other logic —
#' position assignment, forward-fill, P&L, turnover — is identical.
#'
#' @param signals Tibble with columns: date, ticker, signal
#' @param returns Tibble with columns: date, ticker, ret (daily returns)
#' @param cost_bps Numeric. Transaction cost in basis points (default 30 = 0.3%)
#' @param n_long Integer. Number of coins to long
#' @param n_short Integer. Number of coins to short
#' @param periods_per_year Integer. Return rows per year, used to annualise the
#'   Sharpe ratio and `n_years` (default `CRYPTO_PERIODS_PER_YEAR` = 365: the
#'   data has one row per calendar day, #1196).
#' @return List with elements: performance (tibble), summary (list)
#'
#' @examples
#' \dontrun{
#' wk_bt <- backtest_weekly_momentum(
#'   signals |> select(date, ticker, signal = mom_total),
#'   returns, cost_bps = 30, n_long = 2, n_short = 2
#' )
#' }
backtest_weekly_momentum <- function(signals, returns, cost_bps = 30,
                                     n_long = 5, n_short = 5,
                                     periods_per_year = CRYPTO_PERIODS_PER_YEAR) {
  if (!requireNamespace("dplyr", quietly = TRUE)) {
    stop("Package 'dplyr' is required")
  }
  if (!requireNamespace("tidyr", quietly = TRUE)) {
    stop("Package 'tidyr' is required")
  }

  # Ensure signal column exists
  if (!"signal" %in% names(signals)) {
    stop("signals must have a 'signal' column")
  }

  # Weekly rebalancing dates: last trading day of each ISO week
  # ISO week: Monday=1 ... Sunday=7; last trading day = max(date) within each (year, isoweek)
  rebalance_dates <- signals |>
    dplyr::mutate(
      iso_year = as.integer(format(date, "%G")),   # ISO year (matches ISO week)
      iso_week = as.integer(format(date, "%V"))    # ISO week number
    ) |>
    dplyr::group_by(iso_year, iso_week) |>
    dplyr::filter(date == max(date)) |>
    dplyr::ungroup() |>
    dplyr::pull(date) |>
    unique() |>
    sort()

  # For each rebalance date, rank by signal and assign positions
  positions <- lapply(rebalance_dates, function(reb_date) {
    signals |>
      dplyr::filter(date == reb_date) |>
      dplyr::arrange(dplyr::desc(signal)) |>
      dplyr::mutate(
        rank = dplyr::row_number(),
        position = dplyr::case_when(
          rank <= n_long ~ 1 / n_long,
          rank > dplyr::n() - n_short ~ -1 / n_short,
          TRUE ~ 0
        ),
        rebalance_date = reb_date
      ) |>
      dplyr::select(ticker, rebalance_date, position, rank)
  }) |>
    dplyr::bind_rows()

  # Expand positions to daily (forward-fill until next rebalance)
  daily_positions <- returns |>
    dplyr::select(date, ticker) |>
    dplyr::left_join(positions, by = "ticker") |>
    # Positions chosen with information up to and including the rebalance day
    # earn returns from the next return date on (no t+0 execution, #1192).
    dplyr::filter(rebalance_date < date) |>
    dplyr::group_by(ticker, date) |>
    dplyr::filter(rebalance_date == max(rebalance_date)) |>
    dplyr::ungroup()

  # Calculate daily portfolio returns
  portfolio_rets <- daily_positions |>
    dplyr::left_join(returns, by = c("date", "ticker")) |>
    dplyr::group_by(date) |>
    dplyr::summarise(
      port_ret = sum(position * ret, na.rm = TRUE),
      .groups = "drop"
    ) |>
    dplyr::arrange(date)

  # Calculate turnover
  turnover_calc <- positions |>
    dplyr::arrange(ticker, rebalance_date) |>
    dplyr::group_by(ticker) |>
    dplyr::mutate(
      prev_position = dplyr::lag(position, default = 0),
      turnover_contrib = abs(position - prev_position)
    ) |>
    dplyr::ungroup() |>
    dplyr::group_by(rebalance_date) |>
    dplyr::summarise(
      turnover = sum(turnover_contrib) / 2,
      .groups = "drop"
    )

  avg_turnover <- mean(turnover_calc$turnover, na.rm = TRUE)

  # Apply transaction costs at each rebalance, on the rebalance date itself
  # (apply_rebalance_costs() lives in R/crypto_momentum.R)
  portfolio_rets <- apply_rebalance_costs(
    portfolio_rets, turnover_calc,
    calendar_dates = unique(returns$date),
    cost_bps = cost_bps,
    fn_name = "backtest_weekly_momentum"
  )

  # Compute cumulative returns
  portfolio_rets <- portfolio_rets |>
    dplyr::mutate(
      cum_ret_gross = cumprod(1 + port_ret),
      cum_ret_net = cumprod(1 + net_ret)
    )

  # Compute drawdown
  portfolio_rets <- portfolio_rets |>
    dplyr::mutate(
      running_max = cummax(cum_ret_net),
      drawdown = (cum_ret_net / running_max) - 1
    )

  # Summary statistics
  n_days <- nrow(portfolio_rets)
  n_years <- n_days / periods_per_year

  gross_sharpe <- if (n_days > 1) {
    mean(portfolio_rets$port_ret, na.rm = TRUE) /
      sd(portfolio_rets$port_ret, na.rm = TRUE) * sqrt(periods_per_year)
  } else { NA_real_ }

  net_sharpe <- if (n_days > 1) {
    mean(portfolio_rets$net_ret, na.rm = TRUE) /
      sd(portfolio_rets$net_ret, na.rm = TRUE) * sqrt(periods_per_year)
  } else { NA_real_ }

  gross_annual_ret <- if (n_years > 0) {
    (tail(portfolio_rets$cum_ret_gross, 1) ^ (1 / n_years)) - 1
  } else { NA_real_ }

  net_annual_ret <- if (n_years > 0) {
    (tail(portfolio_rets$cum_ret_net, 1) ^ (1 / n_years)) - 1
  } else { NA_real_ }

  max_dd <- min(portfolio_rets$drawdown, na.rm = TRUE)

  list(
    performance = portfolio_rets,
    summary = list(
      gross_sharpe = gross_sharpe,
      net_sharpe = net_sharpe,
      gross_annual_ret = gross_annual_ret,
      net_annual_ret = net_annual_ret,
      max_drawdown = max_dd,
      avg_turnover = avg_turnover,
      n_days = n_days,
      n_years = n_years
    )
  )
}


#' Three-outcome Sharpe verdict for a crypto momentum net-return series
#'
#' Replaces the single-number "net Sharpe > 0" rescue test (#1230). The verdict
#' comes from the uncertainty of the Sharpe ratio, not from its sign.
#'
#' Estimand: the geometric Sharpe, CAGR / annualised volatility of the compounded
#' net wealth path. `net_ret` is passed UNCHANGED (never exponentiated) to
#' [hd_block_boot_sharpe_ci()], which compounds it as `prod(1 + x)`. `net_ret` is
#' a weighted sum of coin log returns across a long-short book, not a portfolio
#' log return, and the backtest already compounds it as simple
#' (`cumprod(1 + net_ret)`); the interval therefore matches the wealth path the
#' backtest reports. Computing true simple portfolio returns is a later step.
#'
#' The two deciding legs differ in estimand: the interval is geometric, the
#' deflated-Sharpe p-value tests the arithmetic mean of `net_ret`. PASS needs both.
#'
#' Order (mutually exclusive): PASS if the lower interval bound is above 0 and the
#' deflated-Sharpe p-value is at most 0.05; else FAIL if the upper bound is below
#' `sharpe_min`; else INDETERMINATE. A missing bound or p-value never gives PASS
#' or FAIL.
#'
#' @param net_ret Numeric vector of net daily returns (decimals), calendar-contiguous.
#' @param periods_per_year Integer. Return rows per year (365 for crypto).
#' @param k_trials Integer. Number of trials for the deflated Sharpe.
#' @param sharpe_min Numeric. Geometric Sharpe below which a strategy is
#'   rejected (owner decision, #1230).
#' @param block_size Integer. Bootstrap block length in rows.
#' @param n_draws Integer. Bootstrap draws.
#' @param seed Integer. Bootstrap seed.
#' @return One-row tibble: `net_sharpe_arith`, `sharpe_geo`, `boot_lo`,
#'   `boot_hi`, `hac_t`, `dsr`, `dsr_pvalue`, `k_trials`, `verdict`.
crypto_sharpe_verdict <- function(net_ret, periods_per_year, k_trials,
                                  sharpe_min, block_size = 21L,
                                  n_draws = 2000L, seed) {
  r <- as.numeric(net_ret)
  r <- r[!is.na(r)]
  ppy <- as.integer(periods_per_year)

  boot <- historicaldata::hd_block_boot_sharpe_ci(
    ret = r, n_draws = n_draws, block_size = block_size,
    ci_lo = 0.025, ci_hi = 0.975, seed = seed,
    periods_per_year = ppy
  )
  dsr <- historicaldata::hd_deflated_sharpe(
    r = r, K_trials = k_trials, ann_factor = ppy
  )
  hac <- historicaldata::hd_hac_sharpe(r = r, ann_factor = ppy)

  vol <- stats::sd(r) * sqrt(ppy)
  sharpe_geo <- if (is.finite(vol) && vol > 0) {
    (prod(1 + r)^(ppy / length(r)) - 1) / vol
  } else {
    NA_real_
  }

  boot_lo <- boot$sharpe_lo
  boot_hi <- boot$sharpe_hi
  dsr_p <- dsr$dsr_pvalue

  verdict <- if (isTRUE(boot_lo > 0) && isTRUE(dsr_p <= 0.05)) {
    "PASS"
  } else if (isTRUE(boot_hi < sharpe_min)) {
    "FAIL"
  } else {
    "INDETERMINATE"
  }

  tibble::tibble(
    net_sharpe_arith = hac$naive_sharpe,
    sharpe_geo = sharpe_geo,
    boot_lo = boot_lo,
    boot_hi = boot_hi,
    hac_t = hac$hac_tstat,
    dsr = dsr$dsr,
    dsr_pvalue = dsr_p,
    k_trials = as.integer(k_trials),
    verdict = verdict
  )
}
