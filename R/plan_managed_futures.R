# Plan: Cross-Asset Time-Series Momentum (Managed Futures) — v0 (#427)
#
# Issue #427 (high-priority): add a managed-futures / cross-asset TS-momentum
# sleeve to diversify away from the leaderboard's VIX-and-equity-only coverage.
#
# Strategy (Moskowitz-Ooi-Pedersen 2012, "Time Series Momentum"):
#   For each of 4 asset classes, compute the trailing 12-month return.
#   If positive → long; if negative → short (or zero for long-only).
#   Scale positions to a target annualized volatility (vol-targeting).
#   Combine equal-weight across assets.
#
# v0 data: ETF proxies via existing asset_monthly_returns_wide target
#   SPY  — US equity (plan_returns.R, hd_ohlcv)
#   TLT  — US long-duration bonds
#   GLD  — Gold / alternative currency
#   DBC  — Broad commodity basket
# RF from hd_factors("FF5", "monthly")
#
# Applicable rules:
#   cross-geography-pervasiveness — MOP 2012 documents TS-mom across 58
#     instruments in 4 asset classes back to 1900s; ETF proxies are v0.
#   backtest-robustness   — lookback (12m) and vol_target (10%) are the main
#     sensitivity levers; sweep deferred to v1.
#   backtesting-assumptions — 10 bps/month cost for ETF proxies documented;
#     real futures would incur roll costs (deferred to v1).
#   priced-in-prohibition — MOP premium is widely known; crowding risk exists
#     (2013-2019 trend-following drought). See ev_underperformance_periods
#     analogue: mf_underperformance_periods shows the drought period.
#   underperformance-prior — managed futures had a major 7-year underperformance
#     2013-2019 (trend-following drought); this is documented below and MUST be
#     shown before evaluating recent results.
#
# Signal lag: trailing 12m return is computed through month t-1 and applied to
#   month t, avoiding look-ahead bias. Vol estimate also lagged by 1 month.
#
# Naming: mf_*
# Total targets: 7

plan_managed_futures <- function() {
  list(

    # ── Parameters ─────────────────────────────────────────────────────────────
    targets::tar_target(mf_params, {
      list(
        lookback     = 12L,           # 12-month TS-momentum lookback (MOP canonical)
        vol_target   = 0.10,          # 10% annualised vol target per asset (MOP canonical)
        max_leverage = 3,             # cap position scale (prevent extreme leverage)
        cost_monthly = 0.001,         # 10 bps/month: ETF proxy (real futures ~20bps)
        oos_start    = as.Date("2010-01-01"),   # post-GFC; DBC live since 2006
        # Document proxy choice per backtesting-assumptions rule
        proxy_note   = paste0(
          "v0 uses ETF proxies: SPY (equity), TLT (bonds), GLD (gold), ",
          "DBC (commodities). Real managed futures use futures contracts with ",
          "roll costs and 1256 tax treatment. ETF proxies understate real-world ",
          "capacity and overstate tradability for institutions."
        )
      )
    }),


    # ── Data: join asset returns with RF ────────────────────────────────────────
    # asset_monthly_returns_wide (from plan_returns.R) provides SPY, TLT, GLD, DBC.
    # FF5 provides RF. Align by year-month to handle last-trading-day vs month-end.
    targets::tar_target(mf_data, {
      library(dplyr)

      ff5 <- hd_factors(dataset = "FF5", frequency = "monthly") |>
        dplyr::mutate(date = as.Date(date)) |>
        tidyr::pivot_wider(
          id_cols     = "date",
          names_from  = "factor_name",
          values_from = "value"
        ) |>
        dplyr::mutate(
          RF = RF / 100,
          ym = format(date, "%Y-%m")
        ) |>
        dplyr::select(ym, RF)

      assets <- asset_monthly_returns_wide |>
        dplyr::mutate(ym = format(date, "%Y-%m")) |>
        dplyr::select(-date)

      dplyr::inner_join(assets, ff5, by = "ym") |>
        dplyr::mutate(date = as.Date(paste0(ym, "-01"))) |>
        dplyr::select(date, SPY, TLT, GLD, DBC, RF) |>
        dplyr::arrange(date)
    }),


    # ── Signals: 12m trailing return + vol per asset ────────────────────────────
    # Per look-ahead-bias-prevention rule: signal for month t uses returns through
    # month t-1 only. Implemented via lag(sign(cum12)) and lag(vol12).
    # Vol-targeting: scale each position to vol_target / trailing_vol, cap at max_leverage.
    targets::tar_target(mf_signals, {
      library(dplyr)

      lb <- mf_params$lookback
      vt <- mf_params$vol_target
      ml <- mf_params$max_leverage

      df <- mf_data

      # The per-leg signal / vol / position arithmetic lives in
      # .mf_leg_signals() (one home; also used by the two-leg variant, #1105).
      for (asset in c("SPY", "TLT", "GLD", "DBC")) {
        s <- .mf_leg_signals(df[[asset]], lookback = lb, vol_target = vt,
                             max_leverage = ml)
        df[[paste0("sig_",  asset)]] <- s$sig
        df[[paste0("vol_",  asset)]] <- s$vol
        df[[paste0("pos_",  asset)]] <- s$pos
      }

      df
    }),


    # ── Portfolios: 3 strategy variants ────────────────────────────────────────
    targets::tar_target(mf_portfolios, {
      library(dplyr)

      cost <- mf_params$cost_monthly

      mf_signals |>
        dplyr::mutate(
          # Excess returns per asset (total return minus risk-free)
          exc_SPY = SPY - RF,
          exc_TLT = TLT - RF,
          exc_GLD = GLD - RF,
          exc_DBC = DBC - RF,

          # 1. Long-only TS-mom: go long at 1× if signal positive, else RF.
          #    Equal-weight across 4 assets (0.25 each when all signals positive).
          ret_lo = RF + (
            pmax(sig_SPY, 0) * exc_SPY +
            pmax(sig_TLT, 0) * exc_TLT +
            pmax(sig_GLD, 0) * exc_GLD +
            pmax(sig_DBC, 0) * exc_DBC
          ) / 4 - cost,

          # 2. Long-short vol-targeted TS-mom (MOP 2012 canonical).
          #    pos_* ∈ [-max_leverage, max_leverage]; equal-weight combination.
          ret_ls = RF + (
            pos_SPY * exc_SPY +
            pos_TLT * exc_TLT +
            pos_GLD * exc_GLD +
            pos_DBC * exc_DBC
          ) / 4 - cost,

          # 3. Equal-weight buy-and-hold benchmark (no cost — passive)
          ret_ew = (SPY + TLT + GLD + DBC) / 4,

          # Cumulative wealth indices
          cum_lo = cumprod(1 + ret_lo),
          cum_ls = cumprod(1 + ret_ls),
          cum_ew = cumprod(1 + ret_ew)
        ) |>
        dplyr::filter(!is.na(ret_lo))
    }),


    # ── Metrics: performance table (Full / Training / OOS) ─────────────────────
    # #645: OOS is bounded at bt_partitions$macro$test_end (R/plan_partitions.R)
    # so it no longer silently swallows the sealed Validation partition on
    # every tar_make(). Managed futures uses SPY+TLT+GLD+DBC -- the macro
    # asset class -- so bt_partitions$macro is the matching partition set.
    # Training keeps its original pre-2010 definition (narrower than
    # canonical Training, a comparability wart but not a seal breach --
    # see #645) and is unaffected by this bound.
    targets::tar_target(mf_metrics, {
      library(dplyr)

      oos      <- mf_params$oos_start
      test_end <- bt_partitions$macro$test_end

      # #677 slice 2: sharpe now uses the canonical risk-free-adjusted
      # helper (R/utils_metrics.R::sharpe_ratio_rf()) instead of bare
      # cagr/vol -- this file was one of the "no rf deducted" family
      # (implied rf of exactly 0.00%, a formula signature -- see #677).
      # mf_portfolios$RF is already joined onto every row (mf_data's
      # inner_join with FF5's RF), so no new join is needed here.
      calc_metrics <- function(ret_vec, rf_vec, date_vec, strategy_name, period_name) {
        keep     <- !is.na(ret_vec)
        ret_vec  <- ret_vec[keep]
        rf_vec   <- rf_vec[keep]
        date_vec <- date_vec[keep]
        if (length(ret_vec) < 12L) return(NULL)
        years   <- length(ret_vec) / 12
        cum_ret <- prod(1 + ret_vec)
        cagr    <- (cum_ret^(1 / years) - 1) * 100
        vol     <- stats::sd(ret_vec) * sqrt(12) * 100
        sr      <- sharpe_ratio_rf(ret_vec, rf_vec, periods_per_year = 12L)  # basis: total (Managed Futures)
        sharpe  <- sr$sharpe
        cum_w   <- cumprod(1 + ret_vec)
        dd      <- (cum_w - cummax(cum_w)) / cummax(cum_w)
        max_dd  <- min(dd) * 100
        calmar  <- ifelse(abs(max_dd) > 0, cagr / abs(max_dd), NA_real_)
        tibble::tibble(
          strategy     = strategy_name,
          period       = period_name,
          n_months     = length(ret_vec),
          cagr         = round(cagr, 2),
          vol          = round(vol, 2),
          sharpe       = round(sharpe, 3),
          # ann_rf published alongside sharpe (#677 slice 4), same PERCENT
          # convention as cagr/vol above -- QA gate S17
          # (check_leaderboard_sharpe_coherence(), R/plan_qa_gates.R) asserts
          # sharpe == (cagr - ann_rf) / vol for every leaderboard row.
          ann_rf       = round(sr$ann_rf * 100, 2),
          max_dd       = round(max_dd, 2),
          calmar       = round(calmar, 3),
          window_start = min(date_vec),
          window_end   = max(date_vec)
        )
      }

      strategies <- list(
        lo = mf_portfolios$ret_lo,
        ls = mf_portfolios$ret_ls,
        ew = mf_portfolios$ret_ew
      )
      labels <- c(
        lo = "Long-Only TS-Mom (12m signal, equal-weight)",
        ls = "Long-Short TS-Mom (MOP 2012, vol-targeted)",
        ew = "Equal-Weight Benchmark (SPY+TLT+GLD+DBC)"
      )
      dates  <- mf_portfolios$date
      rf_all <- mf_portfolios$RF

      is_pre_oos <- dates < oos
      is_oos     <- dates >= oos & dates <= test_end

      rows <- list()
      for (nm in names(strategies)) {
        rows <- c(rows,
          list(calc_metrics(strategies[[nm]],            rf_all,            dates,             labels[nm], "Full")),
          list(calc_metrics(strategies[[nm]][is_pre_oos], rf_all[is_pre_oos], dates[is_pre_oos], labels[nm], "Training")),
          list(calc_metrics(strategies[[nm]][is_oos],     rf_all[is_oos],     dates[is_oos],     labels[nm], "OOS"))
        )
      }
      dplyr::bind_rows(Filter(Negate(is.null), rows))
    }),


    # ── Underperformance periods: trend-following drought + prior context ───────
    # Per underperformance-prior rule: managed futures had a severe 7-year
    # underperformance period 2013-2019 (the "trend-following drought") during
    # the low-vol, central-bank-suppressed-dispersion era. MOP 2012 also
    # documents drawdowns across the longer 1900-2011 history. This target
    # shows period-by-period results so the reader interprets OOS results
    # IN CONTEXT of historically documented drawdowns before evaluating them.
    targets::tar_target(mf_underperformance_periods, {
      library(dplyr)

      dates <- mf_portfolios$date
      rls   <- mf_portfolios$ret_ls   # canonical long-short MOP strategy
      rew   <- mf_portfolios$ret_ew   # benchmark
      rf    <- mf_portfolios$RF       # #677 slice 2: rf-adjusted sharpe below

      # Trend-following era breakpoints (based on documented performance regimes)
      p_pre2010  <- dates < as.Date("2010-01-01")
      p_drought  <- dates >= as.Date("2010-01-01") & dates <= as.Date("2019-12-31")
      p_covid    <- dates >= as.Date("2020-01-01") & dates <= as.Date("2022-12-31")
      p_recent   <- dates >= as.Date("2023-01-01")

      # #677 slice 2: sharpe now uses sharpe_ratio_rf() (R/utils_metrics.R)
      # instead of bare cagr/vol -- see calc_metrics() above for the same fix
      # applied to mf_metrics.
      calc_row <- function(ret_vec, rf_vec, period_label, strategy_name) {
        keep    <- !is.na(ret_vec)
        ret_vec <- ret_vec[keep]
        rf_vec  <- rf_vec[keep]
        if (length(ret_vec) < 6L) return(NULL)
        years  <- length(ret_vec) / 12
        cagr   <- (prod(1 + ret_vec)^(1 / years) - 1) * 100
        vol    <- stats::sd(ret_vec) * sqrt(12) * 100
        sr     <- sharpe_ratio_rf(ret_vec, rf_vec, periods_per_year = 12L)  # basis: total (Managed Futures)
        tibble::tibble(
          strategy = strategy_name,
          period   = period_label,
          n_months = length(ret_vec),
          cagr     = round(cagr, 2),
          vol      = round(vol, 2),
          sharpe   = round(sr$sharpe, 3)
        )
      }

      dplyr::bind_rows(
        calc_row(rls[p_pre2010], rf[p_pre2010], "Pre-2010 (GFC, high dispersion)",       "TS-Mom L/S"),
        calc_row(rew[p_pre2010], rf[p_pre2010], "Pre-2010 (GFC, high dispersion)",       "EW Benchmark"),
        calc_row(rls[p_drought], rf[p_drought], "2010-2019 (trend-following drought)",    "TS-Mom L/S"),
        calc_row(rew[p_drought], rf[p_drought], "2010-2019 (trend-following drought)",    "EW Benchmark"),
        calc_row(rls[p_covid],   rf[p_covid],   "2020-2022 (COVID + rates surge)",        "TS-Mom L/S"),
        calc_row(rew[p_covid],   rf[p_covid],   "2020-2022 (COVID + rates surge)",        "EW Benchmark"),
        calc_row(rls[p_recent],  rf[p_recent],  "2023+ (recent period)",                  "TS-Mom L/S"),
        calc_row(rew[p_recent],  rf[p_recent],  "2023+ (recent period)",                  "EW Benchmark")
      )
    }),


    # ── Caption: dynamic summary ──────────────────────────────────────────────
    targets::tar_target(mf_caption, {
      library(dplyr)

      oos    <- mf_params$oos_start
      oos_yr <- format(oos, "%Y")

      ls_oos  <- mf_metrics |>
        dplyr::filter(strategy == "Long-Short TS-Mom (MOP 2012, vol-targeted)",
                      period == "OOS")
      ls_full <- mf_metrics |>
        dplyr::filter(strategy == "Long-Short TS-Mom (MOP 2012, vol-targeted)",
                      period == "Full")
      ew_oos  <- mf_metrics |>
        dplyr::filter(strategy == "Equal-Weight Benchmark (SPY+TLT+GLD+DBC)",
                      period == "OOS")

      ls_oos_sharpe  <- if (nrow(ls_oos) > 0)  round(ls_oos$sharpe[1], 3)  else NA
      ew_oos_sharpe  <- if (nrow(ew_oos) > 0)  round(ew_oos$sharpe[1], 3)  else NA
      ls_full_cagr   <- if (nrow(ls_full) > 0)  round(ls_full$cagr[1], 2)   else NA
      ls_full_sharpe <- if (nrow(ls_full) > 0)  round(ls_full$sharpe[1], 3) else NA

      drought_ls  <- mf_underperformance_periods |>
        dplyr::filter(period == "2010-2019 (trend-following drought)",
                      strategy == "TS-Mom L/S")
      drought_str <- if (nrow(drought_ls) > 0) {
        paste0("Drought period (2010-2019): Sharpe ", round(drought_ls$sharpe[1], 3), ". ")
      } else ""

      n_assets <- length(mf_params$vol_target)

      paste0(
        "**Cross-Asset Time-Series Momentum — Managed Futures v0 (#427).** ",
        "MOP 2012 strategy across 4 ETF proxies: SPY (equity), TLT (bonds), ",
        "GLD (gold), DBC (commodities). ",
        "Signal: sign of trailing 12-month return, lagged 1 month (no look-ahead). ",
        "Vol-targeting: each position scaled to 10% annualized vol, capped at 3×. ",
        "Full-period: CAGR ", ls_full_cagr, "%, Sharpe ", ls_full_sharpe, ". ",
        "OOS (", oos_yr, "+): TS-Mom L/S Sharpe ", ls_oos_sharpe,
        " vs equal-weight ", ew_oos_sharpe, ". ",
        drought_str,
        "Underperformance-prior context (Swedroe): managed futures had a documented ",
        "7-year drought 2010-2019 driven by central-bank vol suppression; ",
        "this is within the historically documented range for trend-following strategies. ",
        "10 bps/month cost for ETF proxies (real futures ~20 bps including roll). ",
        "Cross-geography pervasiveness: MOP 2012 documents TS-mom across 58 instruments ",
        "in 4 asset classes back to 1900s (passes the bar). ",
        "v0 proxy note: ", mf_params$proxy_note
      )
    }),

    # ── Signal null (#718) ───────────────────────────────────────
    # The canonical leaderboard row ("Managed Futures" -> ret_ls, MOP 2012
    # long-short, R/plan_leaderboard.R .norm_mf()) is a trend-following
    # strategy: sig_<asset> = sign(trailing-12m return), lagged 1 month,
    # then vol-targeted. The edge-carrying component is the SIGN -- vol
    # targeting and costs are machinery, not signal. .mf_signal_null_ls()
    # replaces sig_<asset> with an independent random +/-1 draw wherever the
    # real signal is non-NA (preserving the identical warm-up/NA shape),
    # keeping the SAME lagged vol series, leverage cap, and cost per month,
    # so only trend DIRECTION is corrupted.
    #
    # CAVEAT (detection-power-required.md, #726): the "Managed Futures"
    # leaderboard row is currently detection_underpowered (naive Sharpe
    # ~0.48 on ~19 years needs ~27 years to clear hd_detection_power()'s
    # bar) -- unlike OLMAR-1 (olmar_signal_null_test, R/plan_olmar.R), which
    # clears the bar. A signal-null test on an underpowered sample has
    # little power to reject even on the REAL signal, so a low n_beat here
    # should not be read as strong evidence of a real trend-following edge
    # -- only as evidence this specific corruption does not obviously
    # dominate. Included for coverage (2nd of 2-3 strategies extended
    # beyond mom_prepeak per #718) with this limitation stated explicitly,
    # per detection-power-required.md's guidance for exactly this case.
    targets::tar_target(mf_signal_null_params, {
      list(n_reps = 20L, seed_base = 42L)
    }),

    targets::tar_target(mf_signal_null_sharpes, {
      params <- mf_signal_null_params
      vapply(seq_len(params$n_reps), function(i) {
        seed_i   <- params$seed_base + i
        ret_null <- .mf_signal_null_ls(mf_portfolios, mf_params, seed = seed_i)
        keep     <- !is.na(ret_null)
        if (sum(keep) < 12L) return(NA_real_)
        sr <- sharpe_ratio_rf(  # basis: total (Managed Futures)
          ret_null[keep], mf_portfolios$RF[keep],
          periods_per_year = 12L, na.rm = TRUE
        )
        sr$sharpe
      }, numeric(1L))
    }),

    targets::tar_target(mf_signal_null_test, {
      actual_sharpe <- mf_metrics |>
        dplyr::filter(
          .data$strategy == "Long-Short TS-Mom (MOP 2012, vol-targeted)",
          .data$period == "Full"
        ) |>
        dplyr::pull(.data$sharpe)

      rank <- hd_signal_null_rank(
        actual_metric = actual_sharpe,
        null_metrics  = mf_signal_null_sharpes
      )

      tibble::tibble(
        strategy       = "Managed Futures",
        actual_sharpe  = actual_sharpe,
        null_sharpes   = list(mf_signal_null_sharpes),
        n_beat         = rank$n_beat,
        n_valid        = rank$n_valid,
        n_total        = rank$n_total,
        rank_pct       = rank$rank_pct,
        null_dominates = rank$null_dominates,
        # #726: this strategy's own sample is detection_underpowered, so a
        # low n_beat here is weaker evidence than the same result would be
        # on a detection-power-cleared strategy (e.g. OLMAR-1).
        detection_caveat = "sample is detection_underpowered per #726 -- see comment above target"
      )
    }),

    # ── Two-leg variant (SPY + GLD), T0 of the Hyperliquid plan (#1105) ─────
    # mf_tsm's parameters UNCHANGED (mf_params: 12m sign, 1m lag, 10% vol
    # target, 3x cap, 10 bps/month), only the leg set differs. This is NOT the
    # strategy that earned Watch; it is a new trial (registered in the
    # research log by scripts/seed_hl_t0_trial.R) and gets its own
    # pre-registered drop rule (.hl_t0_verdict()).
    targets::tar_target(mf_tsm_2leg, {
      .mf_variant_portfolio(mf_data, .HL_T0_LEGS, mf_params)
    }),

    targets::tar_target(mf_tsm_2leg_t0, {
      .hl_t0_two_leg(mf_tsm_2leg, .HL_T0_LEGS, k_trials = strat_k_trials_logged,
                     mf_params = mf_params, strategy_names_tbl = strategy_names)
    }),

    # ── Registry sentinel (#587 Phase 1) ────────────────────────────────────
    # Upserts bt.strategy row for "mf_tsm", records one bt.run + bt.metric
    # rows (full-period slice of mf_metrics, "Long-Short TS-Mom (MOP 2012,
    # vol-targeted)" -- the same row R/plan_leaderboard.R's .norm_mf()
    # selects as the canonical leaderboard row for "Managed Futures").
    # Guard: returns empty tibble if DBI / duckdb are unavailable.
    #
    # #587: this strategy sat in the strategy_names single-source-of-truth
    # tibble (#427) but never got a registration sentinel, so bt.strategy
    # never carried a row for it -- one of the 3 gaps issue #587's comment
    # (Flaw 1) identified (ev_ebit, mf_tsm, olmar; olmar itself already
    # fixed by #629, this is the remaining 2 of 3).
    targets::tar_target(mf_register_runs, {
      .mf_register_runs(
        strategy_names = strategy_names,
        mf_metrics     = mf_metrics,
        mf_portfolios  = mf_portfolios
      )
    })

  )
}


# ── Internal helper ────────────────────────────────────────────────────────────
# Prefixed .mf_* (private; not exported from the package).

#' Signal, lagged vol and vol-targeted position for ONE leg
#'
#' The single home of mf_tsm's per-leg arithmetic (used by the `mf_signals`
#' target and by the two-leg variant). Signal for month t is the sign of the
#' compound return over the `lookback` months ending `lag` months before t;
#' the trailing-`lookback` volatility is lagged by the same `lag`. With the
#' default `lag = 1L` month t's position uses returns through t-1 only.
#' `lag = 0L` is a deliberate look-ahead, kept as an argument ONLY so tests can
#' prove the lag is applied; never pass it in a pipeline target.
#'
#' @param ret Numeric vector of monthly total returns for one leg.
#' @param lookback Integer months in the signal window.
#' @param vol_target Annualised volatility target per leg.
#' @param max_leverage Cap on the absolute position scale.
#' @param lag Integer months the signal and vol are lagged (default 1).
#' @return List: `sig` (sign of trailing return, NA in warm-up), `vol`
#'   (lagged annualised vol), `pos` (position; NA mapped to 0 = flat).
#' @noRd
.mf_leg_signals <- function(ret, lookback, vol_target, max_leverage, lag = 1L) {
  # Trailing compound return via cumprod: cum[t-lag] / cum[t-lag-lookback] - 1
  cum_ret <- cumprod(1 + ifelse(is.na(ret), 0, ret))
  cum12   <- dplyr::lag(cum_ret, lag) / dplyr::lag(cum_ret, lookback + lag) - 1

  # Trailing vol (annualised), lagged for implementation
  vol_now <- roll_sd_safe(ret, n = lookback, min_frac = 0.7) * sqrt(12)
  lag_vol <- dplyr::lag(vol_now, lag)

  sig <- sign(cum12)
  # Vol-scaled position, NA -> 0 (flat during warm-up)
  pos <- sig * pmin(vol_target / lag_vol, max_leverage)
  pos <- ifelse(is.na(pos), 0, pos)

  list(sig = sig, vol = lag_vol, pos = pos)
}

# The two legs of the Hyperliquid T0 variant (#1105). Chosen by venue
# availability (SP500 and GOLD perps), not by return.
.HL_T0_LEGS <- c("SPY", "GLD")

# Pre-registered drop rule (#1105): drop if net annual excess return <= 0 OR
# deflated Sharpe p > 0.5. Home of both thresholds and of the record text.
.HL_T0_E_MIN       <- 0
.HL_T0_DSR_P_MAX   <- 0.5
.HL_T0_DROP_RECORD <- paste0(
  "the two-leg mf_tsm variant is dropped; ",
  "CMR and crypto momentum not yet assessed"
)
.HL_T0_NOTE <- paste0(
  "legs chosen by venue availability; ",
  "both legs' full-sample ETF returns were known when chosen"
)

#' mf_tsm's gross monthly return: its own internal cost added back
#'
#' Single home of "gross = ret_ls + cost_monthly", used by
#' `build_strat_returns_gross_wide()` (the leaderboard's cost pass) and by the
#' T0 leaderboard-basis evaluation (#1105), so both start from the same series.
#'
#' @param ret_ls Numeric vector of net (own-cost) monthly returns.
#' @param mf_params List from the `mf_params` target (`cost_monthly`).
#' @return Numeric vector, gross of mf_tsm's own cost.
#' @noRd
.mf_gross_ret <- function(ret_ls, mf_params) {
  ret_ls + mf_params$cost_monthly
}

#' Long-short TS-momentum portfolio for any subset of mf_tsm's legs
#'
#' Same arithmetic as `mf_signals` + `mf_portfolios$ret_ls`, but over `legs`
#' with equal weight `1 / length(legs)`. Rows where RF or any leg return is NA
#' are dropped first, so each leg's warm-up starts at the variant's own first
#' common month.
#'
#' @param mf_data Tibble from the `mf_data` target (date, leg returns, RF).
#' @param legs Character vector of leg columns in `mf_data`.
#' @param mf_params List from the `mf_params` target.
#' @param lag Signal lag in months (see `.mf_leg_signals()`).
#' @return Tibble: date, RF, per leg `<leg>`, `sig_`, `vol_`, `pos_`, `exc_`,
#'   `ctr_` (the leg's return contribution) and `ret_ls` (total monthly return).
#' @noRd
.mf_variant_portfolio <- function(mf_data, legs, mf_params, lag = 1L) {
  need    <- c("date", "RF", legs)
  missing <- setdiff(need, names(mf_data))
  if (length(legs) < 1L || length(missing) > 0L) {
    cli::cli_abort(c(
      "x" = "{.arg mf_data} lacks required column{?s}: {.val {missing}}.",
      "i" = "Needs {.val {need}} and at least one leg."
    ))
  }
  keep <- stats::complete.cases(mf_data[, c("RF", legs), drop = FALSE])
  df   <- mf_data[keep, need, drop = FALSE]
  df   <- df[order(df$date), , drop = FALSE]

  ctr_sum <- rep(0, nrow(df))
  for (leg in legs) {
    s   <- .mf_leg_signals(df[[leg]], lookback = mf_params$lookback,
                           vol_target = mf_params$vol_target,
                           max_leverage = mf_params$max_leverage, lag = lag)
    exc <- df[[leg]] - df$RF
    ctr <- s$pos * exc / length(legs)
    df[[paste0("sig_", leg)]] <- s$sig
    df[[paste0("vol_", leg)]] <- s$vol
    df[[paste0("pos_", leg)]] <- s$pos
    df[[paste0("exc_", leg)]] <- exc
    df[[paste0("ctr_", leg)]] <- ctr
    ctr_sum <- ctr_sum + ctr
  }
  df$ret_ls <- df$RF + ctr_sum - mf_params$cost_monthly
  tibble::as_tibble(df)
}

#' Pre-registered T0 verdict (#1105)
#'
#' DROP if `E <= 0` OR `dsr_p > 0.5`, else CONTINUE. A missing input that
#' cannot change the answer is not an error; one that could is INDETERMINATE
#' (never folded into CONTINUE).
#'
#' @param E Net annual excess return, % a year.
#' @param dsr_p Deflated-Sharpe one-sided p-value.
#' @return One of "DROP", "CONTINUE", "INDETERMINATE".
#' @noRd
.hl_t0_verdict <- function(E, dsr_p) {
  if (!is.na(E) && E <= .HL_T0_E_MIN) return("DROP")
  if (!is.na(dsr_p) && dsr_p > .HL_T0_DSR_P_MAX) return("DROP")
  if (is.na(E) || is.na(dsr_p)) return("INDETERMINATE")
  "CONTINUE"
}

#' Leaderboard-basis cost for a variant of mf_tsm (#1105)
#'
#' The leaderboard REPLACES a strategy's own internal cost with its own
#' turnover-based cost (R/plan_leaderboard.R, #567). This applies that same
#' machinery to a variant: turnover is MEASURED from the variant's own
#' positions with `.rt_entry_managed_futures()` + `build_strategy_realised_turnover()`
#' (as for mf_tsm), then costed with `.strategy_turnover_cost_basis()` (which
#' calls `.choose_cost_turnover()` and `.period_cost()`), on the gross series
#' `.mf_gross_ret()`. Nothing of the formula is re-implemented here. Run on
#' mf_tsm's own four legs it must reproduce the leaderboard's Managed Futures
#' `net_cagr` and `cost_monthly` (the calibration check).
#'
#' @param sc Scored months of `.mf_variant_portfolio()` (every leg's signal
#'   present): date, RF, leg columns, `pos_<leg>`, `ret_ls`.
#' @param legs Character vector of the variant's legs.
#' @param mf_params List from the `mf_params` target.
#' @param strategy_names_tbl The `strategy_names` target; its `mf_tsm` row
#'   supplies directionality and frequency, as for the leaderboard row.
#' @return List: `net_ret` (monthly total return on the leaderboard cost
#'   basis), `net_cagr`, `cost_monthly`, `cost_turnover`, `turnover_basis`,
#'   `cost_basis`.
#' @noRd
.hl_t0_cost_basis <- function(sc, legs, mf_params, strategy_names_tbl) {
  sn <- strategy_names_tbl[strategy_names_tbl$code_name == "mf_tsm", , drop = FALSE]
  if (nrow(sn) != 1L) {
    cli::cli_abort(c(
      "x" = "{.arg strategy_names_tbl} needs exactly one {.val mf_tsm} row; found {nrow(sn)}.",
      "i" = "The leaderboard cost basis is defined by that row (directionality)."
    ))
  }
  entry <- .rt_entry_managed_futures(
    sc, legs = legs,
    source = paste0("weights: variant positions (pos_* / ", length(legs), " + CASH)")
  )
  realised <- build_strategy_realised_turnover(list(mf_tsm = entry), sn)
  basis <- .strategy_turnover_cost_basis(sn, realised, internal_only = character(0))
  if (!identical(basis$cost_basis, "leaderboard") ||
      !identical(basis$turnover_basis, "measured")) {
    cli::cli_abort(c(
      "x" = "Leaderboard cost basis is not a measured-turnover cost for the variant.",
      "i" = "cost_basis {.val {basis$cost_basis}}, turnover_basis {.val {basis$turnover_basis}}.",
      "i" = "T0 must not fall back to a hand-typed turnover."
    ))
  }
  gross <- .mf_gross_ret(sc$ret_ls, mf_params)
  list(
    net_ret        = gross - basis$monthly_cost,
    net_cagr       = .calc_cost_metrics(gross, cost_per_month = basis$monthly_cost)$net_cagr,
    cost_monthly   = basis$monthly_cost,
    cost_turnover  = basis$turnover,
    turnover_basis = basis$turnover_basis,
    cost_basis     = basis$cost_basis
  )
}

#' T0: the two-leg variant's net result, per-leg position profile and verdict
#'
#' Evaluates only months in which every leg has a signal (after warm-up), so
#' flat warm-up months do not dilute the result. Two cost bases (#1105):
#' the variant's OWN cost (10 bps/month, `mf_params$cost_monthly`; verdict
#' reported only) and the LEADERBOARD cost (`.hl_t0_cost_basis()`), which is the
#' basis of the plan's reference figure and so gives the BINDING verdict. The
#' same drop rule is applied to both; the basis was fixed by the reference
#' figure, not by either result.
#'
#' @param port Tibble from `.mf_variant_portfolio()`.
#' @param legs Character vector of the variant's legs.
#' @param k_trials Trial count for the deflated Sharpe (logged specification
#'   count, including this variant's own registered trial).
#' @param mf_params List from the `mf_params` target.
#' @param strategy_names_tbl The `strategy_names` target.
#' @return List: `summary` (one row), `legs` (one row per leg), `verdict`
#'   (the binding, leaderboard-basis verdict), `verdict_own_cost`, `record`
#'   (set when the binding verdict is DROP), `note`.
#' @noRd
.hl_t0_two_leg <- function(port, legs, k_trials, mf_params, strategy_names_tbl) {
  if (!is.numeric(k_trials) || length(k_trials) != 1L || is.na(k_trials) ||
      k_trials < 1) {
    cli::cli_abort(c(
      "x" = "{.arg k_trials} must be a single positive number.",
      "i" = "Got {.val {k_trials}}."
    ))
  }
  sig_cols <- paste0("sig_", legs)
  sc <- port[stats::complete.cases(port[, sig_cols, drop = FALSE]), , drop = FALSE]
  n  <- nrow(sc)
  if (n < 24L) {
    cli::cli_abort(c(
      "x" = "Only {n} scored month{?s}; T0 needs at least 24.",
      "i" = "Legs: {.val {legs}}."
    ))
  }

  sr     <- sharpe_ratio_rf(sc$ret_ls, sc$RF, periods_per_year = 12L)  # basis: total (Managed Futures)
  excess <- sc$ret_ls - sc$RF
  E      <- (sr$ann_ret - sr$ann_rf) * 100
  d      <- hd_deflated_sharpe(excess, K_trials = k_trials, ann_factor = 12L)
  verdict_own <- .hl_t0_verdict(E, d$dsr_pvalue)

  # Leaderboard cost basis (binding): same statistic, same rule.
  cb     <- .hl_t0_cost_basis(sc, legs, mf_params, strategy_names_tbl)
  sr_lb  <- sharpe_ratio_rf(cb$net_ret, sc$RF, periods_per_year = 12L)  # basis: total (Managed Futures)
  E_lb   <- (sr_lb$ann_ret - sr_lb$ann_rf) * 100
  d_lb   <- hd_deflated_sharpe(cb$net_ret - sc$RF, K_trials = k_trials, ann_factor = 12L)
  verdict <- .hl_t0_verdict(E_lb, d_lb$dsr_pvalue)

  ctr <- as.matrix(sc[, paste0("ctr_", legs), drop = FALSE])
  cv  <- stats::cov(ctr)
  r_leg <- rowSums(cv) / sum(cv)

  leg_row <- function(i) {
    leg <- legs[i]
    pos <- sc[[paste0("pos_", leg)]]
    sig <- sc[[paste0("sig_", leg)]]
    long  <- sig > 0
    short <- sig < 0
    tibble::tibble(
      leg                = leg,
      n_months           = n,
      share_long         = mean(long),
      share_short        = mean(short),
      mean_abs_pos_long  = if (any(long))  mean(abs(pos[long]))  else NA_real_,
      mean_abs_pos_short = if (any(short)) mean(abs(pos[short])) else NA_real_,
      max_leverage       = max(abs(pos)),
      r_leg              = r_leg[[i]]
    )
  }
  leg_tbl <- dplyr::bind_rows(lapply(seq_along(legs), leg_row))

  summary <- tibble::tibble(
    variant      = paste0("mf_tsm_2leg (", paste(legs, collapse = "+"), ")"),
    n_months     = n,
    window_start = min(sc$date),
    window_end   = max(sc$date),
    # own-cost basis (mf_params$cost_monthly); verdict reported only
    E_own_cost_pct     = E,
    E_arith_pct        = mean(excess) * 12 * 100,
    net_sharpe         = sr$sharpe,
    ann_vol_pct        = sr$ann_vol * 100,
    naive_sharpe_arith = d$naive_sharpe,
    dsr_pvalue_own_cost = d$dsr_pvalue,
    verdict_own_cost   = verdict_own,
    # leaderboard-cost basis; verdict_binding is the pre-registered decision
    E_leaderboard_pct        = E_lb,
    net_cagr_leaderboard     = cb$net_cagr,
    cost_monthly_leaderboard = cb$cost_monthly,
    cost_turnover            = cb$cost_turnover,
    turnover_basis           = cb$turnover_basis,
    net_sharpe_leaderboard   = sr_lb$sharpe,
    dsr_pvalue_leaderboard   = d_lb$dsr_pvalue,
    k_trials           = as.numeric(k_trials),
    verdict_binding    = verdict
  )

  list(
    summary = summary,
    legs    = leg_tbl,
    verdict = verdict,
    verdict_own_cost = verdict_own,
    record  = if (identical(verdict, "DROP")) .HL_T0_DROP_RECORD else NA_character_,
    note    = .HL_T0_NOTE
  )
}

#' Random-sign trend-following null for the managed-futures L/S strategy (#718)
#'
#' Recomputes the canonical long-short TS-momentum return series
#' (`mf_portfolios$ret_ls`) with each asset's trailing-12m trend SIGN
#' replaced by an independent random +/-1 draw, wherever the real signal is
#' non-`NA`. Vol-targeting (the same lagged trailing vol per asset),
#' leverage cap, risk-free rate, and monthly cost are all held identical to
#' the real strategy -- only trend direction is corrupted.
#'
#' @param mf_portfolios Tibble from the `mf_portfolios` target -- must carry
#'   `sig_<asset>`, `vol_<asset>`, `exc_<asset>`, and `RF` for
#'   `asset in c("SPY", "TLT", "GLD", "DBC")`.
#' @param mf_params List from the `mf_params` target (`vol_target`,
#'   `max_leverage`, `cost_monthly`).
#' @param seed Integer random seed for the sign draw.
#'
#' @return Numeric vector, same length as `nrow(mf_portfolios)`: the
#'   signal-null long-short monthly return series.
#' @noRd
.mf_signal_null_ls <- function(mf_portfolios, mf_params, seed) {
  set.seed(seed)
  vt   <- mf_params$vol_target
  ml   <- mf_params$max_leverage
  cost <- mf_params$cost_monthly
  df   <- mf_portfolios
  n    <- nrow(df)

  assets   <- c("SPY", "TLT", "GLD", "DBC")
  pos_null <- vector("list", length(assets))
  names(pos_null) <- assets

  for (asset in assets) {
    orig_sig <- df[[paste0("sig_", asset)]]
    lag_vol  <- df[[paste0("vol_", asset)]]

    rand_sig <- sample(c(-1, 1), size = n, replace = TRUE)
    rand_sig[is.na(orig_sig)] <- NA_real_

    p <- rand_sig * pmin(vt / lag_vol, ml)
    pos_null[[asset]] <- ifelse(is.na(p), 0, p)
  }

  df$RF + (
    pos_null$SPY * df$exc_SPY +
    pos_null$TLT * df$exc_TLT +
    pos_null$GLD * df$exc_GLD +
    pos_null$DBC * df$exc_DBC
  ) / 4 - cost
}

#' Register the Managed Futures ("mf_tsm") backtest run in the strategy registry
#'
#' Mirrors `.ev_register_runs()` from plan_ev_ebit.R.
#'
#' @param strategy_names Tibble from the `strategy_names` target.
#' @param mf_metrics Tibble from the `mf_metrics` target; the "Long-Short
#'   TS-Mom (MOP 2012, vol-targeted)" / "Full" row is registered -- the same
#'   row R/plan_leaderboard.R's `.norm_mf()` selects as the canonical
#'   leaderboard row for "Managed Futures".
#' @param mf_portfolios Tibble from the `mf_portfolios` target; used to
#'   extract returns for SSR/top5pct stability metrics.
#'
#' @return Tibble with columns: strategy_id, run_uuid.
#' @noRd
.mf_register_runs <- function(strategy_names, mf_metrics, mf_portfolios) {
  if (!requireNamespace("DBI", quietly = TRUE) ||
      !requireNamespace("duckdb", quietly = TRUE)) {
    return(tibble::tibble(
      strategy_id = character(),
      run_uuid    = character()
    ))
  }

  path <- hd_registry_path()
  hd_registry_init(path)
  con <- hd_registry_open(path, read_only = FALSE)
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)

  strat_row <- strategy_names |>
    dplyr::filter(.data$code_name == "mf_tsm") |>
    dplyr::transmute(
      strategy_id        = .data$code_name,
      short_name         = .data$short_name,
      long_name          = .data$long_name,
      asset_class        = .data$asset_class,
      frequency          = .data$frequency,
      ann_factor         = as.integer(.data$ann_factor),
      directionality     = as.character(.data$directionality),
      liquidity_tier     = as.character(.data$liquidity_tier),
      time_horizon_days  = as.integer(.data$time_horizon_days_avg),
      trades_per_year    = as.numeric(.data$trades_per_year_avg),
      turnover_pct       = as.numeric(.data$turnover_pct_per_period_avg),
      tags               = .data$tags,
      research_paper_doi = .data$research_paper_doi
    )

  hd_strategy_upsert(con, strat_row)

  uu <- hd_run_upsert(
    con,
    strategy_id      = "mf_tsm",
    partition        = "phase1",
    pipeline_version = "phase1"
  )

  # Record full-period metrics row for the canonical MOP 2012 long-short leg.
  # Units (fail-loud-not-null.md): cagr/vol/max_dd/ann_rf are PERCENT
  # (R/plan_managed_futures.R's calc_metrics() stores x*100), sharpe/calmar
  # are scale-free ratios, n_months is a count. window_start/window_end are
  # Date columns and are auto-skipped by hd_metric_record()'s wide-form
  # numeric-only filter (is.numeric(Date) is FALSE).
  full_row <- mf_metrics[
    mf_metrics$strategy == "Long-Short TS-Mom (MOP 2012, vol-targeted)" &
      mf_metrics$period == "Full",
    , drop = FALSE
  ]
  if (nrow(full_row) == 1L) {
    metric_cols <- setdiff(names(full_row), c("strategy", "period"))
    mf_units <- c(
      n_months = "count", cagr = "percent", vol = "percent",
      sharpe = "ratio", ann_rf = "percent", max_dd = "percent",
      calmar = "ratio"
    )
    hd_metric_record(
      con, uu, full_row[, metric_cols, drop = FALSE], units = mf_units
    )
  }

  # Record SSR + top5pct stability metrics (#400). Monthly: w=36, ann_factor=12.
  # #937: Managed Futures is a TOTAL-basis series (RF + spread), so SSR is
  # computed on the EXCESS series (registry basis; rf = the portfolio's own RF).
  rets <- .ssr_excess_returns(
    mf_portfolios$ret_ls, mf_portfolios$RF, "Managed Futures", ".mf_register_runs"
  )
  rets <- rets[!is.na(rets)]
  if (length(rets) > 0L) {
    hd_record_stability_metrics(
      con        = con,
      run_uuid   = uu,
      returns    = rets,
      w          = 36L,
      ann_factor = 12L
    )
  }

  tibble::tibble(strategy_id = "mf_tsm", run_uuid = uu)
}
