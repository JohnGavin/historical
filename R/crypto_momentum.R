# Crypto Momentum Decomposition Functions
#
# Issue #135: Test momentum decomposition in the SIMPLEST case — crypto with NO
# industries, NO style factors, just BTC beta. If decomposition fails here, the
# equity failure (Issue #121) is not due to over-complication.
#
# Hypothesis: Total momentum underperforms because it mixes systematic (BTC beta)
# and idiosyncratic (coin-specific) components. Separating them may rescue the
# strategy.
#
# Two Signal Variants:
#   1. Baseline: Total 12m return (long top 5, short bottom 5)
#   2. BTC-adjusted: Momentum AFTER removing BTC beta component
# (A third "residual-only" variant was removed: it was an alias of the
# BTC-adjusted signal, not a separate measurement. Refs #1105.)
#
# Success criterion (#1230): the decomposed variant's verdict is PASS (Sharpe
# interval above zero, deflated-Sharpe p-value at most alpha, not clearly worse
# than the Baseline); see crypto_sharpe_verdict().

#' Calculate Crypto Returns
#'
#' Compute log returns from close prices.
#'
#' @param crypto_data Tibble with columns: date, ticker, close
#' @return Tibble with columns: date, ticker, ret (daily log return)
#'
#' @examples
#' \dontrun{
#' returns <- calculate_crypto_returns(crypto_data)
#' }
calculate_crypto_returns <- function(crypto_data) {
  if (!requireNamespace("dplyr", quietly = TRUE)) {
    stop("Package 'dplyr' is required")
  }

  crypto_data |>
    dplyr::group_by(ticker) |>
    dplyr::arrange(date) |>
    dplyr::mutate(
      ret = log(close / dplyr::lag(close))
    ) |>
    dplyr::filter(!is.na(ret)) |>
    dplyr::ungroup()
}


#' Calculate BTC Beta
#'
#' Regress each coin's returns on BTC returns to estimate beta (systematic risk).
#' Uses rolling windows of `lookback` rows (one row per calendar day).
#'
#' @param returns Tibble with columns: date, ticker, ret
#' @param btc_returns Tibble with columns: date, ret (BTC returns)
#' @param lookback Integer. Rolling window size in rows (default
#'   `CRYPTO_PERIODS_PER_YEAR` = 365)
#' @return Tibble with columns: date, ticker, btc_beta
#'
#' @examples
#' \dontrun{
#' btc_rets <- returns |> filter(ticker == "BTC") |> select(date, ret)
#' betas <- calculate_btc_beta(returns, btc_rets, lookback = 365)
#' }
calculate_btc_beta <- function(returns, btc_returns,
                               lookback = CRYPTO_PERIODS_PER_YEAR) {
  if (!requireNamespace("dplyr", quietly = TRUE)) {
    stop("Package 'dplyr' is required")
  }
  if (!requireNamespace("RcppRoll", quietly = TRUE)) {
    stop("Package 'RcppRoll' is required")
  }

  # Rename BTC returns for clarity
  btc_rets <- btc_returns |>
    dplyr::select(date, btc_ret = ret)

  # Join and compute rolling betas
  returns |>
    dplyr::left_join(btc_rets, by = "date") |>
    dplyr::group_by(ticker) |>
    dplyr::arrange(date) |>
    dplyr::mutate(
      # Rolling covariance: E[XY] - E[X]E[Y]
      mean_ret = RcppRoll::roll_mean(ret, n = lookback, fill = NA, align = "right"),
      mean_btc = RcppRoll::roll_mean(btc_ret, n = lookback, fill = NA, align = "right"),
      mean_product = RcppRoll::roll_mean(ret * btc_ret, n = lookback, fill = NA, align = "right"),
      cov_btc = mean_product - (mean_ret * mean_btc),
      # Rolling variance
      var_btc = RcppRoll::roll_var(btc_ret, n = lookback, fill = NA, align = "right"),
      btc_beta = cov_btc / var_btc
    ) |>
    dplyr::select(date, ticker, btc_beta) |>
    dplyr::filter(!is.na(btc_beta)) |>
    dplyr::ungroup()
}


#' Build Crypto Signals
#'
#' Construct two momentum signal variants: baseline (total return) and
#' BTC-adjusted.
#'
#' @param returns Tibble with columns: date, ticker, ret
#' @param btc_betas Tibble with columns: date, ticker, btc_beta
#' @param lookback Integer. Momentum lookback window in rows, one row per
#'   calendar day (default `CRYPTO_PERIODS_PER_YEAR` = 365)
#' @return Tibble with columns: date, ticker, mom_total, mom_btc_adj
#'
#' @details
#' - mom_total: Raw cumulative return over the last `lookback` rows
#' - mom_btc_adj: that return minus (beta * BTC return over the same `lookback` rows)
#'
#' @examples
#' \dontrun{
#' signals <- build_crypto_signals(returns, btc_betas, lookback = 365)
#' }
build_crypto_signals <- function(returns, btc_betas,
                                 lookback = CRYPTO_PERIODS_PER_YEAR) {
  if (!requireNamespace("dplyr", quietly = TRUE)) {
    stop("Package 'dplyr' is required")
  }
  if (!requireNamespace("RcppRoll", quietly = TRUE)) {
    stop("Package 'RcppRoll' is required")
  }

  # Compute total momentum (raw cumulative return)
  mom_total <- returns |>
    dplyr::group_by(ticker) |>
    dplyr::arrange(date) |>
    dplyr::mutate(
      mom_total = RcppRoll::roll_sum(ret, n = lookback, fill = NA, align = "right")
    ) |>
    dplyr::select(date, ticker, mom_total) |>
    dplyr::filter(!is.na(mom_total)) |>
    dplyr::ungroup()

  # Compute BTC momentum
  btc_mom <- returns |>
    dplyr::filter(ticker == "BTC") |>
    dplyr::group_by(ticker) |>
    dplyr::arrange(date) |>
    dplyr::mutate(
      btc_mom = RcppRoll::roll_sum(ret, n = lookback, fill = NA, align = "right")
    ) |>
    dplyr::filter(!is.na(btc_mom)) |>
    dplyr::ungroup() |>
    dplyr::select(date, btc_mom)

  # Join everything and compute adjusted signals
  mom_total |>
    dplyr::left_join(btc_betas, by = c("date", "ticker")) |>
    dplyr::left_join(btc_mom, by = "date") |>
    dplyr::ungroup() |>  # Ensure ungrouped before select
    dplyr::mutate(
      # BTC-adjusted momentum: total - (beta * BTC momentum)
      mom_btc_adj = mom_total - (btc_beta * btc_mom)
    ) |>
    dplyr::select(date, ticker, mom_total, mom_btc_adj) |>
    dplyr::filter(!is.na(mom_btc_adj))
}


#' Charge each rebalance's cost on its own rebalance date (internal)
#'
#' Shared by backtest_crypto_momentum() and backtest_weekly_momentum(). Positions
#' chosen on a rebalance date earn returns from the NEXT return date on, so the
#' first rebalance date (and any later one on which no held ticker has a return
#' row) has no portfolio row. Each such date inside the returns calendar gets a
#' zero-return row (no positions were held) so that its cost is not dropped.
#' Then the cost is joined on the rebalance date and the total is checked
#' against `sum(turnover) * cost_bps / 10000` over all charged rebalances.
#' A rebalance on or after the final calendar date is not charged (its
#' positions are never held). A charged rebalance date missing from the
#' calendar aborts with class `rebalance_date_not_in_calendar`.
#'
#' @param portfolio_rets Tibble with columns date, port_ret.
#' @param turnover_calc Tibble with columns rebalance_date, turnover.
#' @param calendar_dates Dates of the returns calendar (`unique(returns$date)`).
#' @param cost_bps Numeric. Transaction cost in basis points.
#' @param fn_name Character. Calling function name, for the error message.
#' @return `portfolio_rets` plus the zero-return rows and columns turnover,
#'   cost, net_ret.
#' @noRd
apply_rebalance_costs <- function(portfolio_rets, turnover_calc, calendar_dates,
                                  cost_bps, fn_name) {
  # A rebalance on (or after) the final calendar date opens positions that are
  # never held, so it is not charged (#1196). Every other rebalance is charged.
  charged <- turnover_calc |>
    dplyr::filter(rebalance_date < max(calendar_dates))

  # A charged rebalance date with no row in the returns calendar would lose its
  # cost silently; abort rather than carry it (#1196).
  absent_dates <- charged$rebalance_date[!charged$rebalance_date %in% calendar_dates]
  if (length(absent_dates) > 0L) {
    cli::cli_abort(
      c(
        "x" = "{fn_name}(): {length(absent_dates)} rebalance date{?s} missing from the returns calendar; the trading cost would be lost.",
        "i" = "First missing: {format(min(absent_dates))}.",
        "i" = "Signals must only use dates present in `returns`."
      ),
      class = "rebalance_date_not_in_calendar"
    )
  }
  in_calendar <- charged

  missing_dates <- in_calendar$rebalance_date[
    !in_calendar$rebalance_date %in% portfolio_rets$date
  ]
  if (length(missing_dates) > 0L) {
    portfolio_rets <- dplyr::bind_rows(
      portfolio_rets,
      tibble::tibble(date = missing_dates, port_ret = 0)
    ) |>
      dplyr::arrange(date)
  }

  # Order-preserving lookup, not left_join(): under duckplyr a left_join does not
  # keep the left table's row order, which scrambled the cumprod/cummax below
  # (#1233). `match()` keeps `portfolio_rets` row for row.
  portfolio_rets <- portfolio_rets |>
    dplyr::mutate(
      turnover = charged$turnover[match(date, charged$rebalance_date)],
      cost = dplyr::if_else(is.na(turnover), 0, turnover * cost_bps / 10000),
      net_ret = port_ret - cost
    )

  # Compared against ALL charged rebalance costs (not a calendar-filtered set).
  expected_cost <- sum(charged$turnover) * cost_bps / 10000
  if (!isTRUE(all.equal(sum(portfolio_rets$cost), expected_cost, tolerance = 1e-9))) {
    cli::cli_abort(c(
      "x" = "{fn_name}(): rebalance costs are not conserved.",
      "i" = "Charged {sum(portfolio_rets$cost)}, expected {expected_cost} (sum(turnover) * cost_bps / 10000 over rebalance dates in the returns calendar)."
    ))
  }

  portfolio_rets
}


#' Sort a backtest return table by date and reject duplicate dates (internal)
#'
#' Run immediately before the order-dependent cumprod/cummax block. The arrange
#' makes the order explicit; the check is a duplicate-date guard (after sorting,
#' "strictly increasing" can only fail on a repeated date or an NA date). The
#' ordering of the input itself is tested separately (#1233).
#'
#' @param portfolio_rets Tibble with a `date` column.
#' @param fn_name Character. Calling function name, for the error message.
#' @return `portfolio_rets` sorted by date.
#' @noRd
sort_and_check_dates <- function(portfolio_rets, fn_name) {
  portfolio_rets <- dplyr::arrange(portfolio_rets, date)
  d <- portfolio_rets$date
  if (anyNA(d) || (length(d) > 1L && any(diff(as.numeric(d)) <= 0))) {
    cli::cli_abort(
      c(
        "x" = "{fn_name}(): portfolio dates are not strictly increasing after sorting.",
        "i" = "A duplicated or missing date would make cumprod()/cummax() meaningless."
      ),
      class = "backtest_dates_not_increasing"
    )
  }
  portfolio_rets
}


#' Backtest Crypto Momentum
#'
#' Long-short portfolio: long top 5, short bottom 5 by signal. Monthly rebalancing.
#' Transaction costs of 30bps per trade (crypto spreads wider than equities).
#'
#' @param signals Tibble with columns: date, ticker, signal (one of mom_total,
#'   mom_btc_adj)
#' @param returns Tibble with columns: date, ticker, ret (daily returns)
#' @param cost_bps Numeric. Transaction cost in basis points (default 30 = 0.3%)
#' @param n_long Integer. Number of coins to long (default 5)
#' @param n_short Integer. Number of coins to short (default 5)
#' @param periods_per_year Integer. Return rows per year, used to annualise the
#'   Sharpe ratio and `n_years` (default `CRYPTO_PERIODS_PER_YEAR` = 365: the
#'   data has one row per calendar day, #1196).
#' @return List with elements: performance (tibble), cumulative (tibble), summary (list)
#'
#' @details
#' Performance metrics computed:
#' - Sharpe ratio (annualized)
#' - Annual return
#' - Max drawdown
#' - Turnover (fraction rebalanced per month)
#'
#' @examples
#' \dontrun{
#' baseline <- backtest_crypto_momentum(signals |> select(date, ticker, signal = mom_total),
#'                                       returns, cost_bps = 30)
#' }
backtest_crypto_momentum <- function(signals, returns, cost_bps = 30,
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

  # Monthly rebalancing dates (use month-end)
  rebalance_dates <- signals |>
    dplyr::mutate(ym = format(date, "%Y-%m")) |>
    dplyr::group_by(ym) |>
    dplyr::filter(date == max(date)) |>
    dplyr::ungroup() |>
    dplyr::pull(date) |>
    unique() |>
    sort()

  # Guard: empty signals / rebalance_dates means an empty universe upstream
  # (e.g. Date-vs-POSIXct filter mismatch in crypto_universe that returns 0 rows).
  # Fail loudly here rather than producing a column-less tibble whose join later
  # throws a cryptic "ticker not present in y" error.
  if (nrow(signals) == 0L || length(rebalance_dates) == 0L) {
    cli::cli_abort(c(
      "x" = "backtest_crypto_momentum(): no signals / rebalance dates.",
      "i" = "nrow(signals) = {nrow(signals)}, length(rebalance_dates) = {length(rebalance_dates)}.",
      "i" = "An empty universe upstream (e.g. Date-vs-POSIXct filter mismatch) is the most common cause."
    ))
  }

  # For each rebalance date, rank by signal and assign positions
  positions <- lapply(rebalance_dates, function(reb_date) {
    signals |>
      dplyr::filter(date == reb_date) |>
      dplyr::arrange(dplyr::desc(signal)) |>
      dplyr::mutate(
        rank = dplyr::row_number(),
        position = dplyr::case_when(
          rank <= n_long ~ 1 / n_long,           # Long top N
          rank > dplyr::n() - n_short ~ -1 / n_short,  # Short bottom N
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

  # Calculate turnover (fraction of portfolio changed at each rebalance)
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
      turnover = sum(turnover_contrib) / 2,  # Divide by 2 (long+short both counted)
      .groups = "drop"
    )

  avg_turnover <- mean(turnover_calc$turnover, na.rm = TRUE)

  # Apply transaction costs at each rebalance, on the rebalance date itself
  portfolio_rets <- apply_rebalance_costs(
    portfolio_rets, turnover_calc,
    calendar_dates = unique(returns$date),
    cost_bps = cost_bps,
    fn_name = "backtest_crypto_momentum"
  )

  # Compute cumulative returns (sorted explicitly: order-dependent, #1233)
  portfolio_rets <- portfolio_rets |>
    sort_and_check_dates("backtest_crypto_momentum") |>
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
