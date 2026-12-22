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




# Columns describing the paired comparison with the alternative, in one place so
# the verdict row has the same shape with and without an alternative.
.CRYPTO_GAP_COLS <- c(
  "alternative", "gap_sharpe", "gap_lo", "gap_hi", "gap_p_mean_diff",
  "n_paired", "gap_reason"
)

#' Paired Sharpe gap between a strategy and the alternative held instead
#'
#' The strategy's Sharpe minus the alternative's, computed day by day on the
#' dates both series share, with a paired block bootstrap
#' ([hd_paired_sharpe_diff()]). The gap is an ARITHMETIC Sharpe (mean over
#' standard deviation), whereas the interval in [crypto_sharpe_verdict()] is
#' geometric (compound growth over volatility), so the two are not directly
#' comparable (paired_sharpe.R documents the difference).
#'
#' Both series must hold the same kind of return. `net_ret` of the backtests is
#' a weighted sum of per-coin log returns minus cost; a buy-and-hold leg is
#' passed as the per-coin return of the asset (log, or simple `exp(ret) - 1`),
#' with zero cost.
#'
#' @param strategy,alternative Data frames with `date` and `ret` (decimals).
#' @param alternative_label Character. Name of the alternative, reported.
#' @param periods_per_year,ci_level,n_draws,block_size,min_n,seed Passed to
#'   [hd_paired_sharpe_diff()] (`ci_level` as `conf`). No defaults: every value
#'   comes from the parameter home (`inference_params`, `crypto_mom_params`).
#' @return One-row tibble: `alternative`, `gap_sharpe`, `gap_lo`, `gap_hi`,
#'   `gap_p_mean_diff` (sign-flip test on the mean of strategy minus
#'   alternative, not on the Sharpe gap), `n_paired` (days paired by date),
#'   `gap_reason` (why the bounds are `NA`, else `NA`).
crypto_paired_gap <- function(strategy, alternative, alternative_label,
                              periods_per_year, ci_level, n_draws, block_size,
                              min_n, seed) {
  joined <- dplyr::inner_join(
    dplyr::transmute(strategy, date = date, a = ret),
    dplyr::transmute(alternative, date = date, b = ret),
    by = "date"
  )
  joined <- joined[is.finite(joined$a) & is.finite(joined$b), , drop = FALSE]
  joined <- joined[order(joined$date), , drop = FALSE]

  res <- hd_paired_sharpe_diff(
    a = joined$a, b = joined$b,
    periods_per_year = as.integer(periods_per_year),
    block_size = as.integer(block_size), n_draws = as.integer(n_draws),
    min_n = as.integer(min_n), seed = seed, conf = ci_level
  )

  tibble::tibble(
    alternative = alternative_label,
    gap_sharpe = res$diff,
    gap_lo = res$ci_lo,
    gap_hi = res$ci_hi,
    gap_p_mean_diff = res$p_signflip,
    n_paired = res$n,
    gap_reason = res$reason
  )
}

#' Three-outcome Sharpe verdict for a crypto momentum net-return series
#'
#' Replaces the single-number "net Sharpe > 0" rescue test (#1230). The verdict
#' comes from the uncertainty of the Sharpe ratio and from the comparison with
#' the alternative the owner would hold instead, not from the sign of the
#' Sharpe. No threshold is typed here: the significance level, the interval
#' level, the power, the bootstrap settings and the seed are arguments, and the
#' pipeline passes them from `inference_params` (R/plan_inference_params.R).
#'
#' Estimand: the geometric Sharpe, CAGR / annualised volatility of the compounded
#' net wealth path. `net_ret` is passed UNCHANGED (never exponentiated) to
#' [hd_block_boot_sharpe_ci()], which compounds it as `prod(1 + x)`. `net_ret` is
#' a weighted sum of coin log returns across a long-short book, not a portfolio
#' log return, and the backtest already compounds it as simple
#' (`cumprod(1 + net_ret)`); the interval therefore matches the wealth path the
#' backtest reports. Computing true simple portfolio returns is a later step.
#'
#' The deciding legs differ in estimand: the interval is geometric, the
#' deflated-Sharpe p-value tests the arithmetic mean of `net_ret`, and the gap
#' (see [crypto_paired_gap()]) is an arithmetic Sharpe difference. PASS needs the
#' first two and a gap that is not clearly negative.
#'
#' Rule, mutually exclusive:
#' * PASS: the lower interval bound is above 0, the deflated-Sharpe p-value is at
#'   most `alpha`, and the strategy is not clearly worse than its alternative
#'   (the upper gap bound is not below 0). With no alternative supplied the gap
#'   condition is dropped.
#' * FAIL: the upper interval bound is below 0, or the upper gap bound is below 0.
#' * INDETERMINATE: everything else. A missing interval bound or p-value never
#'   gives PASS or FAIL. When an alternative WAS supplied but its gap bound is
#'   missing, the verdict is never PASS and never FAIL through the gap path
#'   (`gap_reason` says why); an interval wholly below zero still gives FAIL.
#'
#' `mde_sharpe` is the smallest detectable Sharpe: the smallest geometric Sharpe
#' this history could tell apart from zero at `ci_level`, with probability
#' `target_power`. It is APPROXIMATE and assumes a roughly symmetric interval:
#' with `z = qnorm(1 - (1 - ci_level) / 2)` and
#' `se_hat = (boot_hi - boot_lo) / (2 * z)`, then
#' `mde_sharpe = se_hat * (z + qnorm(target_power))`. `boot_half_width` is
#' reported so the symmetry can be checked. PASS also needs the deflated-Sharpe
#' leg, which `mde_sharpe` does not cover. A long INDETERMINATE run may only mean
#' too little history.
#'
#' The interval level (two-sided, so `boot_lo > 0` is a one-sided test at half
#' of `1 - ci_level`) and `alpha` are two different tests at different
#' strictness; they are not reconciled here.
#'
#' @param net_ret Numeric vector of net daily returns (decimals), calendar-contiguous.
#' @param periods_per_year Integer. Return rows per year (365 for crypto).
#' @param k_trials Integer. Number of trials for the deflated Sharpe.
#' @param alpha Numeric in (0, 1). Significance level of the deflated-Sharpe leg.
#' @param ci_level Numeric in (0, 1). Two-sided interval level.
#' @param target_power Numeric in (0, 1). Power used to size `mde_sharpe`.
#' @param block_size Integer. Bootstrap block length in rows.
#' @param n_draws Integer. Bootstrap draws.
#' @param seed Integer. Bootstrap seed.
#' @param gap `NULL` (no alternative) or the one-row result of
#'   [crypto_paired_gap()].
#' @return One-row tibble: `net_sharpe_arith`, `sharpe_geo`, `boot_lo`,
#'   `boot_hi`, `boot_half_width`, `mde_sharpe`, `hac_t`, `dsr`, `dsr_pvalue`,
#'   `k_trials`, the gap columns (`alternative`, `gap_sharpe`, `gap_lo`,
#'   `gap_hi`, `gap_p_mean_diff`, `n_paired`, `gap_reason`; all `NA` without an
#'   alternative) and `verdict`.
crypto_sharpe_verdict <- function(net_ret, periods_per_year, k_trials, alpha,
                                  ci_level, target_power, block_size, n_draws,
                                  seed, gap = NULL) {
  for (nm in c("alpha", "ci_level", "target_power")) {
    v <- get(nm)
    if (!is.numeric(v) || length(v) != 1L || is.na(v) || v <= 0 || v >= 1) {
      cli::cli_abort(c(
        "x" = "{.arg {nm}} must be a single number strictly between 0 and 1.",
        "i" = "Got {.val {v}}. Pass it from {.code inference_params} (#1230)."
      ))
    }
  }
  r <- as.numeric(net_ret)
  r <- r[!is.na(r)]
  ppy <- as.integer(periods_per_year)

  tail_prob <- (1 - ci_level) / 2
  boot <- hd_block_boot_sharpe_ci(
    ret = r, n_draws = n_draws, block_size = block_size,
    ci_lo = tail_prob, ci_hi = 1 - tail_prob, seed = seed,
    periods_per_year = ppy
  )
  dsr <- hd_deflated_sharpe(
    r = r, K_trials = k_trials, ann_factor = ppy
  )
  hac <- hd_hac_sharpe(r = r, ann_factor = ppy)

  vol <- stats::sd(r) * sqrt(ppy)
  sharpe_geo <- if (is.finite(vol) && vol > 0) {
    (prod(1 + r)^(ppy / length(r)) - 1) / vol
  } else {
    NA_real_
  }

  boot_lo <- boot$sharpe_lo
  boot_hi <- boot$sharpe_hi
  dsr_p <- dsr$dsr_pvalue

  # Smallest detectable Sharpe (approximate, symmetric interval assumed).
  z_ci <- stats::qnorm(1 - tail_prob)
  half_width <- (boot_hi - boot_lo) / 2
  mde <- (half_width / z_ci) * (z_ci + stats::qnorm(target_power))

  alt_supplied <- !is.null(gap)
  if (alt_supplied) {
    missing_cols <- setdiff(.CRYPTO_GAP_COLS, names(gap))
    if (length(missing_cols) > 0L || nrow(gap) != 1L) {
      cli::cli_abort(c(
        "x" = "{.arg gap} must be the one-row result of {.fn crypto_paired_gap}.",
        "i" = "Missing columns: {.val {missing_cols}}; rows: {nrow(gap)}."
      ))
    }
    gap_cols <- gap[, .CRYPTO_GAP_COLS]
  } else {
    gap_cols <- tibble::tibble(
      alternative = NA_character_, gap_sharpe = NA_real_, gap_lo = NA_real_,
      gap_hi = NA_real_, gap_p_mean_diff = NA_real_, n_paired = NA_integer_,
      gap_reason = NA_character_
    )
  }
  gap_hi <- gap_cols$gap_hi

  # Not clearly worse than the alternative; with an alternative supplied but no
  # usable bound this is not established, so PASS is not allowed.
  gap_not_worse <- !alt_supplied || isTRUE(gap_hi >= 0)
  clearly_worse <- alt_supplied && isTRUE(gap_hi < 0)

  # A missing interval bound is unknown: it can never give PASS or FAIL through
  # the interval path.
  interval_known <- !anyNA(c(boot_lo, boot_hi))
  verdict <- if (interval_known && isTRUE(boot_lo > 0) && isTRUE(dsr_p <= alpha) &&
    gap_not_worse) {
    "PASS"
  } else if ((interval_known && isTRUE(boot_hi < 0)) || clearly_worse) {
    "FAIL"
  } else {
    "INDETERMINATE"
  }

  dplyr::bind_cols(
    tibble::tibble(
      net_sharpe_arith = hac$naive_sharpe,
      sharpe_geo = sharpe_geo,
      boot_lo = boot_lo,
      boot_hi = boot_hi,
      boot_half_width = half_width,
      mde_sharpe = mde,
      hac_t = hac$hac_tstat,
      dsr = dsr$dsr,
      dsr_pvalue = dsr_p,
      k_trials = as.integer(k_trials)
    ),
    gap_cols,
    tibble::tibble(verdict = verdict)
  )
}

#' Plain-English reason a verdict row is INDETERMINATE
#'
#' Names each condition that actually blocked PASS, in the order interval,
#' deflated Sharpe, comparison. Every value is read from the verdict row (the
#' one-row result of [crypto_sharpe_verdict()]) or from `alpha`; none is typed.
#'
#' @param row One-row result of [crypto_sharpe_verdict()].
#' @param alpha Numeric. Significance level of the deflated-Sharpe leg
#'   (`inference_params$alpha`).
#' @return Character scalar starting with `INDETERMINATE:`.
crypto_indeterminate_text <- function(row, alpha) {
  alpha_txt <- sprintf("%.2f", alpha)
  interval_known <- !anyNA(c(row$boot_lo, row$boot_hi))
  interval_ok <- interval_known && isTRUE(row$boot_lo > 0)
  parts <- character(0)

  if (!interval_known) {
    parts <- c(parts, "the Sharpe interval could not be computed")
  } else if (!interval_ok) {
    parts <- c(parts, sprintf(
      paste0(
        "not distinguishable from zero at this history (smallest ",
        "detectable Sharpe %.2f)"
      ),
      row$mde_sharpe
    ))
  }
  if (!isTRUE(row$dsr_pvalue <= alpha)) {
    parts <- c(parts, if (is.na(row$dsr_pvalue)) {
      "the deflated-Sharpe p-value could not be computed"
    } else {
      sprintf(
        "%snot significant after allowing for %d trials (deflated p %.3f > %s)",
        if (interval_ok) "positive interval, but " else "",
        as.integer(row$k_trials), row$dsr_pvalue, alpha_txt
      )
    })
  }
  if (!is.na(row$alternative) && !isTRUE(row$gap_hi >= 0)) {
    parts <- c(parts, sprintf(
      "comparison with %s could not be computed (%s)",
      row$alternative, if (is.na(row$gap_reason)) "no reason given" else row$gap_reason
    ))
  }
  if (length(parts) == 0L) {
    parts <- "the evidence did not meet the PASS rule"
  }

  paste0(
    "INDETERMINATE: ", paste(parts, collapse = "; "), ". This may mean too ",
    "little history, not that the strategy is worthless. Do not proceed on ",
    "this evidence."
  )
}

#' Net returns of a backtest in calendar order
#'
#' The `performance` table of the backtests is not guaranteed to be sorted by
#' date, and a block bootstrap or HAC estimate on an unsorted series pairs days
#' that are not neighbours. The cause is #1233: the pipeline attaches duckplyr,
#' whose `left_join()` inside `apply_rebalance_costs()` does not keep row order
#' (fixed separately in the PR for #1233). Keep this sort even after that fix:
#' it makes the inference independent of the order of the input. Sort by date
#' before any time-series inference.
#'
#' @param bt Backtest result: a list with `performance` holding `date` and `net_ret`.
#' @return Numeric vector of `net_ret`, ordered by `date`.
crypto_ordered_net_ret <- function(bt) {
  perf <- bt$performance
  perf$net_ret[order(perf$date)]
}
