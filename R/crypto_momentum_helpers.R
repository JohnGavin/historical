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

  # Compute cumulative returns (sorted explicitly: order-dependent, #1233)
  portfolio_rets <- portfolio_rets |>
    sort_and_check_dates("backtest_weekly_momentum") |>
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
