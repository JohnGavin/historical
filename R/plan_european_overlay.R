# Plan: European Equity RSC Overlay (#58)
#
# Test whether US VIX-based Risk State Classification (RSC) regime signals
# work better for European equity ETFs than for SPY.
#
# Approach A (pragmatic): apply EXISTING US VIX regime directly to EU ETFs.
# Approach B (native): use ECB CISS equity stress sub-index as European
#   vol proxy for regime classification (r=0.75 with VIX, #88).
#
# Upstream dependencies:
#   - rsc_regime, rsc_thresholds, rsc_params (plan_risk_state.R)
#   - ecb_raw (plan_ecb.R) — for CISS-based regime
#
# The page that showed these results is retired (it now redirects to
# docs/failures.qmd, tab "Retired experiments"). The targets stay because the
# QA gates read eur_results / eur_comparison / eur_ciss_results and the retired
# entry quotes eur_ciss_sensitivity.
#
# Corrections (2026-12): the CISS overlay used to trade on the same day's
# reading with cut-offs taken from the whole sample. Neither was possible in
# practice. The signal is now delayed by eur_params$signal_delay_days, the
# cut-offs use only readings before the test window, and both overlays pay the
# US overlay's switching cost.
#
# Naming convention: eur_*
# Total targets: 7

# Cut-offs (33rd and 67th percentile of CISS equity) from readings dated BEFORE
# the test window opens. Whole-sample cut-offs would use test-year data to
# decide the test-year positions.
eur_ciss_cutoffs <- function(ciss_eq, oos_start) {
  train <- ciss_eq$ciss_equity[ciss_eq$date < oos_start & !is.na(ciss_eq$ciss_equity)]
  if (length(train) < 100L) {
    cli::cli_abort(c(
      "x" = "Only {length(train)} CISS readings before {oos_start}; need at least 100 for cut-offs.",
      "i" = "Cut-offs must come from data before the test window."
    ))
  }
  stats::quantile(train, c(0.33, 0.67), names = FALSE)
}

# Equity exposure from the reading `delay_days` observations earlier. A delay
# below 1 would trade on a value that was not yet published, which is the
# defect this function exists to prevent.
eur_ciss_exposure <- function(ciss_eq, cutoffs, params, delay_days) {
  if (!is.numeric(delay_days) || length(delay_days) != 1L || is.na(delay_days) ||
      delay_days < 1 || delay_days != round(delay_days)) {
    cli::cli_abort(c(
      "x" = "{.arg delay_days} must be a whole number of at least 1.",
      "i" = "A same-day signal trades on a value that was not yet published."
    ))
  }
  x <- ciss_eq$ciss_equity
  same_day <- dplyr::case_when(
    is.na(x)          ~ NA_real_,
    x <= cutoffs[1]   ~ params$exposure_benign,
    x <= cutoffs[2]   ~ params$exposure_cautious,
    TRUE              ~ params$exposure_hostile
  )
  tibble::tibble(date = ciss_eq$date, ciss_exposure = dplyr::lag(same_day, delay_days))
}

# One fund's overlay and buy-and-hold returns over the test window, with the US
# overlay's switching cost: cost_per_trade * |change in exposure| * 2 (see
# rsc_portfolio in plan_risk_state.R). `daily` has date, eu_ret, rf_lag.
eur_ciss_net_returns <- function(daily, ciss_exposure, params) {
  daily |>
    dplyr::select(date, eu_ret, rf_lag) |>
    dplyr::inner_join(ciss_exposure |> dplyr::select(date, ciss_exposure), by = "date") |>
    dplyr::filter(!is.na(ciss_exposure)) |>
    dplyr::arrange(date) |>
    dplyr::mutate(
      rf_use      = ifelse(is.na(rf_lag), 0, rf_lag),
      trade_cost  = params$switch_cost *
        abs(ciss_exposure - dplyr::lag(ciss_exposure, default = ciss_exposure[1L])) * 2,
      ret_ciss_overlay = ciss_exposure * eu_ret + (1 - ciss_exposure) * rf_use - trade_cost,
      ret_buyhold = eu_ret
    ) |>
    dplyr::filter(date >= params$oos_start, date <= params$test_end)
}

plan_european_overlay <- function() {
  list(

    # ── Parameters ──────────────────────────────────────────────────────
    # #667: test_end wired from bt_partitions$macro (same partition class as
    # the parent RSC target this overlay reuses -- the timing driver is the
    # shared VIX-based macro regime signal, not the EU-equity instrument) so
    # eur_results/eur_comparison/eur_ciss_results can bound their OOS window.
    # oos_start unchanged (already equals bt_partitions$macro$test_start).
    targets::tar_target(eur_params, {
      p <- bt_partitions$macro
      list(
        # CISS publication delay, in trading days: the overlay may only act on
        # a reading this many trading days after its date. Basis: on 26 Dec
        # 2026 the newest published CISS value was dated 18 Dec, about a week
        # earlier. That is one observation, not the ECB's release schedule
        # (not verified), so 6 is an assumption; the sensitivity target shows
        # the result at other delays.
        signal_delay_days = 6L,
        signal_delay_note = paste0(
          "The delay is an assumption. On 26 December 2026 the newest published ",
          "CISS value was dated 18 December, about a week earlier. ",
          "The ECB's release schedule itself was not verified."
        ),
        # Delays tried in the sensitivity table (must include signal_delay_days).
        sensitivity_delays = c(1L, 2L, 5L, 6L, 7L, 10L, 15L),
        # Same switching cost as the US overlay (rsc_portfolio): one home.
        switch_cost = rsc_params$cost_per_trade,
        eu_tickers      = c("EXSA.DE", "FEZ", "VGK", "EWG", "EWQ"),
        eu_ticker_labels = c(
          EXSA.DE = "STOXX Europe 600",
          FEZ = "Euro Stoxx 50",
          VGK = "FTSE Europe",
          EWG = "Germany",
          EWQ = "France"
        ),
        # Same RSC exposure scaling as plan_risk_state.R
        exposure_benign   = 1.00,
        exposure_cautious = 0.50,
        exposure_hostile  = 0.10,
        oos_start         = p$test_start,
        test_end          = p$test_end   # #667: bounds the OOS window
      )
    }),


    # ── Data: fetch European ETF returns + join RSC regime ───────────────
    targets::tar_target(eur_daily, {
      library(dplyr)

      # rsc_regime already has: date, regime, exposure, rf_lag, spy_ret etc.
      # We only need date, regime, exposure, rf_lag from it.
      regime_daily <- rsc_regime |>
        mutate(date = as.Date(date)) |>
        select(date, regime, exposure, rf_lag) |>
        arrange(date)

      # Fetch each European ETF via Yahoo Finance chart API
      # (Not in HuggingFace equity dataset; quantmod not in nix shell;
      #  v7/download endpoint returns 401)
      fetch_yahoo_chart <- function(tkr, from = "2000-01-01") {
        from_ts <- as.integer(as.POSIXct(from, tz = "UTC"))
        to_ts   <- as.integer(Sys.time())
        url <- sprintf(
          "https://query1.finance.yahoo.com/v8/finance/chart/%s?period1=%d&period2=%d&interval=1d",
          utils::URLencode(tkr), from_ts, to_ts
        )
        resp <- tryCatch(
          jsonlite::fromJSON(url, simplifyVector = FALSE),
          error = function(e) NULL
        )
        if (is.null(resp)) return(NULL)
        result <- resp$chart$result[[1]]
        if (is.null(result)) return(NULL)
        ts_data <- unlist(result$timestamp)
        adj     <- result$indicators$adjclose[[1]]$adjclose
        adj_close <- as.numeric(unlist(adj))
        if (is.null(adj_close) || all(is.na(adj_close))) {
          # Fallback to regular close
          adj_close <- as.numeric(unlist(result$indicators$quote[[1]]$close))
          if (is.null(adj_close)) return(NULL)
        }
        # Yahoo may return mismatched lengths — truncate to shorter
        n <- min(length(ts_data), length(adj_close))
        tibble::tibble(
          date  = as.Date(as.POSIXct(ts_data[seq_len(n)], origin = "1970-01-01", tz = "UTC")),
          close = as.numeric(adj_close[seq_len(n)])
        ) |> dplyr::filter(!is.na(close))
      }

      purrr::map_dfr(eur_params$eu_tickers, function(tkr) {
        tryCatch({
          Sys.sleep(1)  # rate limit
          raw <- fetch_yahoo_chart(tkr)
          if (is.null(raw) || nrow(raw) < 20) {
            cli::cli_warn("No data for {tkr}")
            return(NULL)
          }
          raw |>
            dplyr::arrange(date) |>
            dplyr::mutate(
              eu_ret = close / dplyr::lag(close) - 1,
              ticker = tkr,
              label  = eur_params$eu_ticker_labels[tkr]
            ) |>
            dplyr::filter(!is.na(eu_ret)) |>
            dplyr::select(date, ticker, label, eu_ret) |>
            dplyr::inner_join(regime_daily, by = "date")
        }, error = function(e) {
          cli::cli_warn("Failed to fetch {tkr}: {conditionMessage(e)}")
          NULL
        })
      })
    }),


    # ── Results: overlay metrics per EU ticker ───────────────────────────
    # #667: OOS is bounded at eur_params$test_end so it no longer silently
    # extends past the sealed Validation partition on every tar_make().
    # window_start/window_end columns added so gate S11
    # (check_metric_window_bounds()) can assert the bound.
    targets::tar_target(eur_results, {
      library(dplyr)

      # #937 (refs #919): buy-and-hold (adjusted-close return) and the RSC
      # overlay (exposure * ETF + (1 - exposure) * rf) are both TOTAL returns,
      # registered as "Research: ETF buy and hold" / "Research: ETF/cash
      # overlay" in hd_return_basis(). hac_sharpe / hac_tstat are therefore
      # computed on the EXCESS series (rf deducted through the registry); cagr,
      # vol and max_dd stay total-return statistics. rf_vec is the SAME rf_use
      # the overlay's cash leg earned, so the cash leg cancels exactly.
      calc_metrics <- function(ret_vec, rf_vec, date_vec, label, strategy_name,
                               ticker, basis_label) {
        keep     <- !is.na(ret_vec) & !is.na(rf_vec)
        ret_vec  <- ret_vec[keep]
        rf_vec   <- rf_vec[keep]
        date_vec <- date_vec[keep]
        if (length(ret_vec) < 20) return(NULL)
        years  <- length(ret_vec) / 252
        cum    <- prod(1 + ret_vec)
        cum_dd <- cumprod(1 + ret_vec)
        hac    <- hd_hac_sharpe(hd_excess_returns(ret_vec, rf_vec, basis_label))
        tibble::tibble(
          ticker       = ticker,
          asset        = eur_params$eu_ticker_labels[ticker],
          strategy     = strategy_name,
          period       = label,
          cagr         = round((cum^(1 / years) - 1) * 100, 2),
          vol          = round(sd(ret_vec) * sqrt(252) * 100, 2),
          max_dd       = round(min((cum_dd - cummax(cum_dd)) /
                                     cummax(cum_dd)) * 100, 2),
          hac_tstat    = round(hac$hac_tstat, 3),
          hac_sharpe   = round(hac$naive_sharpe, 3),
          window_start = min(date_vec),
          window_end   = max(date_vec)
        )
      }

      oos      <- eur_params$oos_start
      test_end <- eur_params$test_end

      purrr::map_dfr(eur_params$eu_tickers, function(tkr) {
        d <- eur_daily |>
          filter(ticker == tkr, !is.na(eu_ret), !is.na(exposure)) |>
          arrange(date) |>
          mutate(
            rf_use     = ifelse(is.na(rf_lag), 0, rf_lag),
            # Switching cost as in rsc_portfolio: cost_per_trade * |change in
            # exposure| * 2 on days the regime changes.
            trade_cost = eur_params$switch_cost *
              abs(exposure - dplyr::lag(exposure, default = exposure[1L])) * 2,
            ret_overlay = exposure * eu_ret + (1 - exposure) * rf_use - trade_cost,
            ret_buyhold = eu_ret
          )

        if (nrow(d) < 20) return(NULL)

        is_train <- d$date < oos
        is_test  <- d$date >= oos & d$date <= test_end

        bh <- "Research: ETF buy and hold"
        ov <- "Research: ETF/cash overlay"
        rf <- d$rf_use

        bind_rows(
          calc_metrics(d$ret_buyhold, rf, d$date,                   "Full",     "Buy & Hold", tkr, bh),
          calc_metrics(d$ret_overlay, rf, d$date,                   "Full",     "RSC Overlay", tkr, ov),
          calc_metrics(d$ret_buyhold[is_train], rf[is_train], d$date[is_train], "Training", "Buy & Hold", tkr, bh),
          calc_metrics(d$ret_overlay[is_train], rf[is_train], d$date[is_train], "Training", "RSC Overlay", tkr, ov),
          calc_metrics(d$ret_buyhold[is_test],  rf[is_test],  d$date[is_test],  "OOS",      "Buy & Hold", tkr, bh),
          calc_metrics(d$ret_overlay[is_test],  rf[is_test],  d$date[is_test],  "OOS",      "RSC Overlay", tkr, ov)
        )
      })
    }),


    # ── Comparison: US (SPY) vs European overlays ────────────────────────
    # #667: OOS is bounded at eur_params$test_end so it no longer silently
    # extends past the sealed Validation partition on every tar_make().
    targets::tar_target(eur_comparison, {
      library(dplyr)

      # SPY overlay OOS metrics from rsc_portfolio (Full period)
      spy_oos <- rsc_portfolio |>
        mutate(date = as.Date(date)) |>
        filter(date >= eur_params$oos_start,
               date <= eur_params$test_end,
               !is.na(ret_strategy), !is.na(ret_buyhold)) |>
        (function(d) {
          years <- nrow(d) / 252
          # #937: both SPY series are TOTAL returns (registry labels below);
          # the HAC Sharpe/t-stat are on the excess series, rf = rsc_portfolio's
          # own rf_daily (the cash leg the overlay earned).
          ex_bh <- hd_excess_returns(d$ret_buyhold,  d$rf_daily, "Research: ETF buy and hold")
          ex_ov <- hd_excess_returns(d$ret_strategy, d$rf_daily, "Research: ETF/cash overlay")
          bind_rows(
            tibble::tibble(
              ticker = "SPY", asset = "S&P 500 (US)", strategy = "Buy & Hold",
              period = "OOS",
              cagr   = round((prod(1 + d$ret_buyhold)^(1 / years) - 1) * 100, 2),
              vol    = round(sd(d$ret_buyhold) * sqrt(252) * 100, 2),
              max_dd = round(min((cumprod(1 + d$ret_buyhold) - cummax(cumprod(1 + d$ret_buyhold))) /
                                   cummax(cumprod(1 + d$ret_buyhold))) * 100, 2),
              hac_tstat  = round(hd_hac_sharpe(ex_bh)$hac_tstat, 3),
              hac_sharpe = round(hd_hac_sharpe(ex_bh)$naive_sharpe, 3),
              window_start = min(d$date),
              window_end   = max(d$date)
            ),
            tibble::tibble(
              ticker = "SPY", asset = "S&P 500 (US)", strategy = "RSC Overlay",
              period = "OOS",
              cagr   = round((prod(1 + d$ret_strategy)^(1 / years) - 1) * 100, 2),
              vol    = round(sd(d$ret_strategy) * sqrt(252) * 100, 2),
              max_dd = round(min((cumprod(1 + d$ret_strategy) - cummax(cumprod(1 + d$ret_strategy))) /
                                   cummax(cumprod(1 + d$ret_strategy))) * 100, 2),
              hac_tstat  = round(hd_hac_sharpe(ex_ov)$hac_tstat, 3),
              hac_sharpe = round(hd_hac_sharpe(ex_ov)$naive_sharpe, 3),
              window_start = min(d$date),
              window_end   = max(d$date)
            )
          )
        })()

      eur_oos <- eur_results |>
        filter(period == "OOS") |>
        select(ticker, asset, strategy, period, cagr, vol, max_dd, hac_tstat, hac_sharpe,
               window_start, window_end)

      bind_rows(spy_oos, eur_oos) |>
        arrange(ticker, strategy)
    }),


    # ── CISS-based European regime (native vol proxy) ─────────────────
    # ciss_regime / ciss_equity are the reading's own date. ciss_exposure is
    # the exposure the overlay may hold on that date: it comes from the
    # reading eur_params$signal_delay_days observations earlier, because the
    # ECB publishes CISS with a delay. Cut-offs use readings before the test
    # window only (eur_ciss_cutoffs).
    targets::tar_target(eur_ciss_regime, {
      library(dplyr)

      # CISS equity stress sub-index — r=0.75 with VIX (#88)
      ciss_eq <- ecb_raw |>
        filter(series_name == "ciss_equity") |>
        select(date, ciss_equity = value) |>
        arrange(date)

      if (nrow(ciss_eq) < 100) {
        cli::cli_warn("CISS equity has only {nrow(ciss_eq)} obs — skipping")
        return(NULL)
      }

      cutoffs <- eur_ciss_cutoffs(ciss_eq, eur_params$oos_start)
      delayed <- eur_ciss_exposure(ciss_eq, cutoffs, eur_params,
                                   eur_params$signal_delay_days)

      ciss_eq |>
        mutate(
          ciss_regime = case_when(
            ciss_equity <= cutoffs[1] ~ "benign",
            ciss_equity <= cutoffs[2] ~ "cautious",
            TRUE ~ "hostile"
          ),
          ciss_exposure = delayed$ciss_exposure
        )
    }),

    # ── CISS overlay results ───────────────────────────────────────────
    # #667: OOS is bounded at eur_params$test_end so it no longer silently
    # extends past the sealed Validation partition on every tar_make().
    # window_start/window_end columns added so gate S11
    # (check_metric_window_bounds()) can assert the bound.
    targets::tar_target(eur_ciss_results, {
      library(dplyr)

      if (is.null(eur_ciss_regime)) return(NULL)

      purrr::map_dfr(eur_params$eu_tickers, function(tkr) {
        d <- eur_daily |>
          filter(ticker == tkr, !is.na(eu_ret)) |>
          eur_ciss_net_returns(eur_ciss_regime, eur_params)

        if (nrow(d) < 20) return(NULL)

        years <- nrow(d) / 252
        bh_cum <- cumprod(1 + d$ret_buyhold)
        co_cum <- cumprod(1 + d$ret_ciss_overlay)

        tibble::tibble(
          ticker = tkr,
          asset = eur_params$eu_ticker_labels[tkr],
          strategy = c("Buy & Hold", "CISS Overlay"),
          period = "OOS",
          cagr = round(c(
            (prod(1 + d$ret_buyhold)^(1/years) - 1) * 100,
            (prod(1 + d$ret_ciss_overlay)^(1/years) - 1) * 100
          ), 2),
          vol = round(c(
            sd(d$ret_buyhold) * sqrt(252) * 100,
            sd(d$ret_ciss_overlay) * sqrt(252) * 100
          ), 2),
          max_dd = round(c(
            min((bh_cum - cummax(bh_cum)) / cummax(bh_cum)) * 100,
            min((co_cum - cummax(co_cum)) / cummax(co_cum)) * 100
          ), 2),
          # #937: both are TOTAL returns -> Sharpe on the excess series
          # (registry labels; rf_use is the rf the overlay's cash leg earned).
          hac_sharpe = round(c(
            hd_hac_sharpe(hd_excess_returns(d$ret_buyhold, d$rf_use, "Research: ETF buy and hold"))$naive_sharpe,
            hd_hac_sharpe(hd_excess_returns(d$ret_ciss_overlay, d$rf_use, "Research: ETF/cash overlay"))$naive_sharpe
          ), 3),
          window_start = min(d$date),
          window_end   = max(d$date)
        )
      })
    }),

    # ── CISS overlay: result at other publication delays ───────────────
    # Same cut-offs, cost and window as eur_ciss_results, one row per fund and
    # delay in eur_params$sensitivity_delays. Backs the retired-experiments
    # entry: "below buy and hold at every delay tried" is derived from
    # below_buyhold, not typed.
    targets::tar_target(eur_ciss_sensitivity, {
      library(dplyr)

      if (is.null(eur_ciss_regime)) return(NULL)

      ciss_eq <- eur_ciss_regime |> select(date, ciss_equity)
      cutoffs <- eur_ciss_cutoffs(ciss_eq, eur_params$oos_start)

      purrr::map_dfr(eur_params$eu_tickers, function(tkr) {
        daily <- eur_daily |> filter(ticker == tkr, !is.na(eu_ret))
        purrr::map_dfr(eur_params$sensitivity_delays, function(k) {
          d <- eur_ciss_net_returns(
            daily, eur_ciss_exposure(ciss_eq, cutoffs, eur_params, k), eur_params
          )
          if (nrow(d) < 20) return(NULL)
          sh_ov <- hd_hac_sharpe(hd_excess_returns(
            d$ret_ciss_overlay, d$rf_use, "Research: ETF/cash overlay"))$naive_sharpe
          sh_bh <- hd_hac_sharpe(hd_excess_returns(
            d$ret_buyhold, d$rf_use, "Research: ETF buy and hold"))$naive_sharpe
          tibble::tibble(
            ticker         = tkr,
            asset          = eur_params$eu_ticker_labels[tkr],
            delay_days     = k,
            sharpe_overlay = round(sh_ov, 3),
            sharpe_buyhold = round(sh_bh, 3),
            below_buyhold  = sh_ov < sh_bh,
            window_start   = min(d$date),
            window_end     = max(d$date)
          )
        })
      })
    })

  )
}
