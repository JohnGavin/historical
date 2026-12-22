# Crypto Momentum Decomposition Pipeline (Issue #135)
#
# Tests momentum decomposition in the SIMPLEST case: crypto with NO industries,
# NO style factors, just BTC beta. If decomposition fails here, equity failure
# (Issue #121) is not due to over-complication — the method itself is broken.
#
# Phase 1: Spot data only (2017-2026, liquid era post-ICO bubble)
# Phase 2 (if Sharpe > 0): Add perps + funding rates
#
# Success criterion: Net Sharpe > 0 for at least one decomposed variant.

plan_crypto_momentum <- function() {
  list(

    # ── Parameters ────────────────────────────────────────────────────
    targets::tar_target(crypto_mom_params, {
      list(
        lookback = CRYPTO_PERIODS_PER_YEAR,  # 1 year of calendar-day rows
        sharpe_window = 3L * CRYPTO_PERIODS_PER_YEAR,  # 3 years of calendar-day rows
        beta_window = CRYPTO_PERIODS_PER_YEAR,  # 1 year of calendar-day rows, same as lookback
        cost_bps = 30,            # 0.3% per trade (crypto spreads wider)
        n_long = 5,               # Top 5 coins
        n_short = 5,              # Bottom 5 coins
        sample_start = as.Date("2017-01-01"),  # Post-ICO bubble
        sample_end = as.Date("2026-12-31"),    # Through present
        # Bootstrap block length in calendar-day rows (about one month), #1230.
        # Levels, draws and seed live in `inference_params`, not here.
        boot_block_days = 21L
      )
    }),


    # ── Universe: All crypto tickers from local parquet ──────────────────────
    targets::tar_target(crypto_universe, {
      library(dplyr)
      library(arrow)

      # Read crypto data from local parquet file.
      # NOTE: arrow parquet TIMESTAMP columns load as POSIXct; sample_start/sample_end
      # are Date objects. A POSIXct-vs-Date comparison silently returns 0 rows
      # (see data-validation-timeseries rule §9). Coerce to Date first so the
      # filter is Date-vs-Date and produces the expected ~35k-row universe.
      crypto_data <- arrow::read_parquet(here::here("data/raw/crypto_all.parquet")) |>
        dplyr::mutate(date = as.Date(date)) |>
        filter(
          date >= crypto_mom_params$sample_start,
          date <= crypto_mom_params$sample_end
        ) |>
        select(date, ticker, close, volume) |>
        arrange(ticker, date)

      # Filter to tickers with sufficient history (at least lookback + beta_window days)
      min_days <- crypto_mom_params$lookback + crypto_mom_params$beta_window
      ticker_counts <- crypto_data |>
        group_by(ticker) |>
        summarise(n_days = n(), .groups = "drop") |>
        filter(n_days >= min_days)

      cli::cli_inform(c(
        "i" = "Crypto universe: {nrow(ticker_counts)} tickers with >= {min_days} days"
      ))

      crypto_data |>
        filter(ticker %in% ticker_counts$ticker)
    }),


    # ── Returns: Daily log returns ────────────────────────────────────
    targets::tar_target(crypto_returns, {
      library(dplyr)
      source(here::here("R/crypto_momentum.R"))
      calculate_crypto_returns(crypto_universe)
    }),


    # ── BTC Beta: Rolling beta_window-row regression ──────────────────────────
    targets::tar_target(crypto_btc_beta, {
      library(dplyr)
      source(here::here("R/crypto_momentum.R"))

      # Extract BTC returns
      btc_returns <- crypto_returns |>
        filter(ticker == "BTC") |>
        select(date, ret)

      # Compute betas for all coins
      calculate_btc_beta(crypto_returns, btc_returns, lookback = crypto_mom_params$beta_window)
    }),


    # ── Signals: Two momentum variants ───────────────────────────────
    targets::tar_target(crypto_signals, {
      library(dplyr)
      source(here::here("R/crypto_momentum.R"))

      build_crypto_signals(crypto_returns, crypto_btc_beta, lookback = crypto_mom_params$lookback)
    }),


    # ── Backtest: Baseline (total momentum) ───────────────────────────
    targets::tar_target(crypto_bt_baseline, {
      library(dplyr)
      source(here::here("R/crypto_momentum.R"))

      signals_baseline <- crypto_signals |>
        select(date, ticker, signal = mom_total)

      backtest_crypto_momentum(
        signals_baseline,
        crypto_returns,
        cost_bps = crypto_mom_params$cost_bps,
        n_long = crypto_mom_params$n_long,
        n_short = crypto_mom_params$n_short
      )
    }),


    # ── Backtest: BTC-adjusted momentum ───────────────────────────────
    targets::tar_target(crypto_bt_btc_adj, {
      library(dplyr)
      source(here::here("R/crypto_momentum.R"))

      signals_btc_adj <- crypto_signals |>
        select(date, ticker, signal = mom_btc_adj)

      backtest_crypto_momentum(
        signals_btc_adj,
        crypto_returns,
        cost_bps = crypto_mom_params$cost_bps,
        n_long = crypto_mom_params$n_long,
        n_short = crypto_mom_params$n_short
      )
    }),


    # ── Summary Table: Performance by strategy ────────────────────────
    targets::tar_target(crypto_performance_summary, {
      library(dplyr)

      tibble::tibble(
        strategy = c("Baseline (Total Mom)", "BTC-Adjusted"),
        gross_sharpe = c(
          crypto_bt_baseline$summary$gross_sharpe,
          crypto_bt_btc_adj$summary$gross_sharpe
        ),
        net_sharpe = c(
          crypto_bt_baseline$summary$net_sharpe,
          crypto_bt_btc_adj$summary$net_sharpe
        ),
        gross_annual_ret = c(
          crypto_bt_baseline$summary$gross_annual_ret,
          crypto_bt_btc_adj$summary$gross_annual_ret
        ),
        net_annual_ret = c(
          crypto_bt_baseline$summary$net_annual_ret,
          crypto_bt_btc_adj$summary$net_annual_ret
        ),
        max_drawdown = c(
          crypto_bt_baseline$summary$max_drawdown,
          crypto_bt_btc_adj$summary$max_drawdown
        ),
        avg_turnover = c(
          crypto_bt_baseline$summary$avg_turnover,
          crypto_bt_btc_adj$summary$avg_turnover
        )
      ) |>
        mutate(across(where(is.numeric), ~ round(.x, 3)))
    }),


    # ── Plot: Cumulative Returns ──────────────────────────────────────
    targets::tar_target(crypto_cumulative_plot, {
      library(dplyr)
      library(ggplot2)
      library(scales)

      # Combine both backtests
      combined <- bind_rows(
        crypto_bt_baseline$performance |>
          mutate(strategy = "Baseline (Total Mom)"),
        crypto_bt_btc_adj$performance |>
          mutate(strategy = "BTC-Adjusted")
      ) |>
        select(date, strategy, cum_ret_net)


      ggplot(combined, aes(date, cum_ret_net, color = strategy)) +
        geom_line(linewidth = 0.7) +
        geom_hline(yintercept = 1, color = "grey50", linetype = "dashed") +
        scale_y_continuous(labels = scales::comma) +
        scale_color_manual(values = hd_palette(2)) +
        labs(
          x = NULL,
          y = "Cumulative return (net of costs)",
          color = NULL,
          title = "Crypto Momentum Decomposition: Cumulative Returns",
          subtitle = paste0(
            "Long top 5, short bottom 5 by 12m momentum | ",
            "30bps costs | 2017-2026"
          )
        ) +
        hd_theme() +
        theme(legend.position = "bottom")
    }),


    # ── Plot: Rolling Sharpe (36-month windows) ───────────────────────
    targets::tar_target(crypto_rolling_sharpe_plot, {
      library(dplyr)
      library(ggplot2)
      library(scales)

      # Function to compute rolling Sharpe
      rolling_sharpe <- function(df, window_days) {
        df |>
          arrange(date) |>
          mutate(
            roll_mean = RcppRoll::roll_mean(net_ret, n = window_days, fill = NA, align = "right"),
            roll_sd = RcppRoll::roll_sd(net_ret, n = window_days, fill = NA, align = "right"),
            roll_sharpe = roll_mean / roll_sd * sqrt(CRYPTO_PERIODS_PER_YEAR)
          ) |>
          filter(!is.na(roll_sharpe))
      }

      # Compute for both strategies
      combined <- bind_rows(
        rolling_sharpe(crypto_bt_baseline$performance,
                       window_days = crypto_mom_params$sharpe_window) |>
          mutate(strategy = "Baseline (Total Mom)"),
        rolling_sharpe(crypto_bt_btc_adj$performance,
                       window_days = crypto_mom_params$sharpe_window) |>
          mutate(strategy = "BTC-Adjusted")
      ) |>
        select(date, strategy, roll_sharpe)


      ggplot(combined, aes(date, roll_sharpe, color = strategy)) +
        geom_line(linewidth = 0.7) +
        geom_hline(yintercept = 0, color = "grey50", linetype = "dashed") +
        scale_color_manual(values = hd_palette(2)) +
        labs(
          x = NULL,
          y = "Rolling Sharpe ratio (36-month windows)",
          color = NULL,
          title = "Crypto Momentum Decomposition: Rolling Sharpe Ratios",
          subtitle = "Positive Sharpe indicates strategy adds value over random"
        ) +
        hd_theme() +
        theme(legend.position = "bottom")
    }),





    # ── Sharpe inference: three-outcome verdict per variant (#1230) ────
    # Every level, draw count and seed comes from `inference_params`, the block
    # length from `crypto_mom_params`: nothing is typed here, and changing a
    # value rebuilds this target and `crypto_rescue_test` only.
    #
    # Alternative each variant is compared with (paired by date, same units):
    #   Baseline      vs BTC buy-and-hold (zero cost), the asset you would hold
    #   BTC-Adjusted  vs Baseline, the variant it is meant to rescue
    # `net_ret` is a weighted sum of per-coin LOG returns minus cost. The BTC leg
    # is the per-coin return of BTC: as a simple return (exp(ret) - 1, what a
    # holder earns, DECIDES the verdict) and as a log return (`*_btc_log`
    # columns, reported alongside; it understates buy-and-hold by the volatility
    # drag).
    targets::tar_target(crypto_sharpe_inference, {
      library(dplyr)

      perf_ret <- function(bt) {
        tibble::tibble(
          date = as.Date(bt$performance$date), ret = bt$performance$net_ret
        )
      }
      btc_log <- crypto_returns |>
        filter(ticker == "BTC") |>
        transmute(date = as.Date(date), ret = ret)
      btc_simple <- btc_log |> mutate(ret = exp(ret) - 1)

      gap_for <- function(strategy, alternative, label) {
        crypto_paired_gap(
          strategy, alternative, label,
          periods_per_year = CRYPTO_PERIODS_PER_YEAR,
          ci_level = inference_params$ci_level,
          n_draws = inference_params$n_draws,
          block_size = crypto_mom_params$boot_block_days,
          min_n = inference_params$min_n,
          seed = inference_params$seed
        )
      }
      verdict_for <- function(bt, gap) {
        crypto_sharpe_verdict(
          net_ret = crypto_ordered_net_ret(bt),
          periods_per_year = CRYPTO_PERIODS_PER_YEAR,
          k_trials = strat_k_trials_logged,
          alpha = inference_params$alpha,
          ci_level = inference_params$ci_level,
          target_power = inference_params$target_power,
          block_size = crypto_mom_params$boot_block_days,
          n_draws = inference_params$n_draws,
          seed = inference_params$seed,
          gap = gap
        )
      }

      base_ret <- perf_ret(crypto_bt_baseline)
      adj_ret <- perf_ret(crypto_bt_btc_adj)

      base_gap <- gap_for(base_ret, btc_simple, "BTC buy-and-hold")
      base_gap_log <- gap_for(base_ret, btc_log, "BTC buy-and-hold (log)")
      adj_gap <- gap_for(adj_ret, base_ret, "Baseline")

      dplyr::bind_rows(
        dplyr::bind_cols(
          tibble::tibble(variant = "Baseline"),
          verdict_for(crypto_bt_baseline, base_gap),
          tibble::tibble(
            gap_sharpe_btc_log = base_gap_log$gap_sharpe,
            gap_lo_btc_log = base_gap_log$gap_lo,
            gap_hi_btc_log = base_gap_log$gap_hi
          )
        ),
        dplyr::bind_cols(
          tibble::tibble(variant = "BTC-Adjusted"),
          verdict_for(crypto_bt_btc_adj, adj_gap),
          tibble::tibble(
            gap_sharpe_btc_log = NA_real_,
            gap_lo_btc_log = NA_real_,
            gap_hi_btc_log = NA_real_
          )
        )
      )
    }),


    # ── Key Finding: Rescue Test ──────────────────────────────────────
    # The interpretation text is built from the verdict and the target values,
    # with every level read from `inference_params` (no typed numbers).
    targets::tar_target(crypto_rescue_test, {
      library(dplyr)

      # Rescue succeeds only on a PASS verdict for the decomposed (BTC-adjusted)
      # variant: interval above zero, deflated-Sharpe p-value <= alpha, and not
      # clearly worse than the Baseline it is meant to rescue (#1230).
      row <- crypto_sharpe_inference[
        crypto_sharpe_inference$variant == "BTC-Adjusted", ,
        drop = FALSE
      ]
      verdict <- row$verdict

      best_sharpe <- max(c(
        crypto_bt_baseline$summary$net_sharpe,
        crypto_bt_btc_adj$summary$net_sharpe
      ), na.rm = TRUE)

      best_strategy <- c("Baseline (Total Mom)", "BTC-Adjusted")[
        which.max(c(
          crypto_bt_baseline$summary$net_sharpe,
          crypto_bt_btc_adj$summary$net_sharpe
        ))
      ]

      level_txt <- sprintf("%.2f", inference_params$ci_level)
      alpha_txt <- sprintf("%.2f", inference_params$alpha)

      interpretation <- switch(verdict,
        PASS = sprintf(
          paste0(
            "PASS: the decomposed variant's Sharpe interval (level %s) has lower ",
            "bound %.2f above zero, its deflated-Sharpe p-value %.3f is at most ",
            "alpha %s, and it is not clearly worse than %s (gap upper bound %.2f). ",
            "Recommend Phase 2 (perps + funding rates)."
          ),
          level_txt, row$boot_lo, row$dsr_pvalue, alpha_txt,
          row$alternative, row$gap_hi
        ),
        FAIL = if (isTRUE(row$boot_hi < 0)) {
          sprintf(
            paste0(
              "FAIL: the decomposed variant's whole Sharpe interval (level %s) ",
              "lies below zero (upper bound %.2f). Do not pursue."
            ),
            level_txt, row$boot_hi
          )
        } else {
          sprintf(
            paste0(
              "FAIL: the decomposed variant is clearly worse than %s: the upper ",
              "bound of its Sharpe gap (level %s) is %.2f, below zero. Do not pursue."
            ),
            row$alternative, level_txt, row$gap_hi
          )
        },
        sprintf(
          paste0(
            "INDETERMINATE: not distinguishable at this history; smallest ",
            "detectable Sharpe %.2f. This may mean too little history, not ",
            "that the strategy is worthless.%s Do not proceed on this evidence."
          ),
          row$mde_sharpe,
          if (is.na(row$gap_reason)) "" else paste0(" Gap not computed: ", row$gap_reason, ".")
        )
      )

      list(
        rescue_success = identical(verdict, "PASS"),
        verdict = verdict,
        best_strategy = best_strategy,
        best_sharpe = best_sharpe,
        interpretation = interpretation
      )
    })

  )
}
