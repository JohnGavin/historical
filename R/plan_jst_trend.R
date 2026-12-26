# Plan: Long-Run Trend-Following Backtest with JST Data (#431, #1268)
#
# Replicates Alpha Architect's "World's Longest Trend-Following Backtest"
# using the Jordà-Schularick-Taylor (JST) macrohistory dataset.
# Advanced economies, annual data, 1870-2020; the countries and years actually
# tested are computed in the caption (the database has gaps).
#
# Units: JST returns and rates are FRACTIONS (0.06 = 6%). Nothing here divides
# them by 100; jst_check_units() stops the build if they look like percent.
#
# Strategy (12-year moving-average cross, annual frequency):
#   Signal at year-end t: if eq_idx_t > MA(12) → long equity in year t+1
#                         if eq_idx_t < MA(12) → long short-term bills in t+1
#   At annual granularity, 12 years mirrors the canonical Faber (2007) GTAA
#   12-month MA convention. Signal is lagged 1 year (no look-ahead).
#   A gap of missing years starts a new run: the index, the average and the
#   lag are computed inside a run, so no signal is carried across a gap.
#
# Three outputs: per-country metrics, pooled equal-weight, MA-sweep sensitivity.
#
# Applicable rules:
#   underperformance-prior           — 150-year history reveals max-drawdown norms
#   cross-geography-pervasiveness    — every economy with enough data
#   backtest-robustness              — MA window is the main sensitivity lever
#   resulting-prohibition            — underperformance != evidence against strategy
#
# Data source: jst_raw target from plan_jst.R
# RcppRoll provides rolling means (already in tar_option_set packages)
#
# Naming: jt_* (avoids collision with existing jst_* in plan_jst.R)
# Total targets: 7

# Index, moving average and lagged trend signal for every country-year with
# both an equity return and a bill rate. Years that are not consecutive start a
# new run, so nothing is computed across a gap. Rows are returned unfiltered
# (the first `lookback` years of each run have no signal) and grouped by
# country: each target applies its own minimum number of years per COUNTRY.
jst_trend_years <- function(jst_raw, lookback) {
  jst_check_units(jst_raw)
  jst_raw |>
    dplyr::filter(!is.na(.data$eq_tr), !is.na(.data$bill_rate)) |>
    dplyr::arrange(.data$iso, .data$year) |>
    dplyr::group_by(.data$iso) |>
    dplyr::mutate(run = cumsum(c(TRUE, diff(.data$year) != 1L))) |>
    dplyr::group_by(.data$iso, .data$run) |>
    dplyr::mutate(
      # Cumulative equity total-return index (rebased at the run's first year)
      eq_idx = cumprod(1 + .data$eq_tr),
      eq_ma  = RcppRoll::roll_mean(
        .data$eq_idx, n = lookback, fill = NA, align = "right"
      ),
      # 1 = above the average (long equity), 0 = below (long bills), lagged one
      # year so the signal at the end of year t is used in year t + 1.
      trend_sig = dplyr::lag(as.integer(.data$eq_idx > .data$eq_ma), n = 1L),
      tf_ret = dplyr::if_else(
        !is.na(.data$trend_sig) & .data$trend_sig == 1L,
        .data$eq_tr,
        .data$bill_rate
      )
    ) |>
    dplyr::group_by(.data$iso)
}

# Period label of the pooled rows computed without Germany's hyperinflation
# year(s), e.g. "Full, without Germany 1922". Its own value, never "Full".
jt_period_without_germany <- function(years) {
  paste0("Full, without Germany ", jst_year_list(years))
}

plan_jst_trend <- function() {
  list(

    # -- Parameters -------------------------------------------------------------
    targets::tar_target(jt_params, {
      list(
        # Moving-average lookback in annual periods.
        # 12 = canonical Faber (2007) GTAA translated to annual frequency.
        ma_years    = 12L,

        # Minimum years of continuous eq_tr + bill_rate for a country to enter.
        min_years   = 50L,

        # Transaction cost per annual rebalance (~1 bp realistic, immaterial
        # vs annual returns). Set 0 for comparability with AA replication.
        cost_annual = 0,

        # OOS start: 1950 (post-WWII; most economies have continuous data).
        oos_start   = 1950L,

        # Sensitivity sweep: additional MA lookback windows.
        ma_sweep    = c(6L, 12L, 24L)
      )
    }),


    # -- Clean data: one row per (iso, year) ------------------------------------
    # Computes equity total-return index, trailing moving average, and trend signal
    # through jst_trend_years() (no signal is carried across a gap of years).
    # trend_sig is lagged 1 year so execution is at t+1 (no look-ahead).
    # The minimum number of years applies per country, not per run of years.
    targets::tar_target(jt_data, {
      library(dplyr)

      min_yr <- jt_params$min_years

      jst_trend_years(jst_raw, jt_params$ma_years) |>
        dplyr::filter(!is.na(.data$trend_sig)) |>
        dplyr::filter(dplyr::n() >= min_yr) |>
        dplyr::ungroup() |>
        dplyr::select(
          "iso", "year", "eq_tr", "bond_tr", "bill_rate",
          "eq_idx", "eq_ma", "trend_sig", "tf_ret"
        )
    }),


    # -- Per-country performance metrics ----------------------------------------
    # Full period / Training (pre-OOS) / OOS for Buy-and-Hold and Trend.
    targets::tar_target(jt_country_metrics, {
      library(dplyr)

      oos <- jt_params$oos_start

      # #937 (refs #919): buy-and-hold (equity total return) and the trend
      # strategy (equity or the bill rate) are both TOTAL returns, registered
      # in hd_return_basis(). The Sharpe is (CAGR - mean(bill rate)) / vol on
      # the ANNUAL series, i.e. on the excess basis; the bill rate deducted is
      # the same country-year bill_rate the trend strategy earns in cash.
      calc_perf <- function(ret, rf, period_label, basis_label) {
        keep <- !is.na(ret) & !is.na(rf)
        ret  <- ret[keep]
        rf   <- rf[keep]
        if (length(ret) < 5L) return(NULL)
        n    <- length(ret)
        cagr <- (prod(1 + ret)^(1 / n) - 1) * 100
        vol  <- stats::sd(ret) * 100
        sh   <- sharpe_ratio_rf(ret, hd_rf_for_basis(rf, basis_label),
                                periods_per_year = 1L)$sharpe
        cum  <- cumprod(1 + ret)
        dd   <- (cum - cummax(cum)) / cummax(cum)
        mdd  <- min(dd) * 100
        tibble::tibble(
          period  = period_label, n_years = n,
          cagr    = round(cagr, 2), vol = round(vol, 2),
          sharpe  = round(sh, 3),   max_dd = round(mdd, 2)
        )
      }

      bh_lab <- "Research: JST equity total return"
      tf_lab <- "Research: JST equity/bills trend"

      dplyr::bind_rows(lapply(unique(jt_data$iso), function(cc) {
        df     <- dplyr::filter(jt_data, .data$iso == cc)
        is_df  <- dplyr::filter(df, .data$year <  oos)
        oos_df <- dplyr::filter(df, .data$year >= oos)

        dplyr::bind_rows(
          dplyr::bind_cols(
            tibble::tibble(iso = cc, strategy = "Buy-and-Hold"),
            calc_perf(df$eq_tr,      df$bill_rate,      "Full",     bh_lab)),
          dplyr::bind_cols(
            tibble::tibble(iso = cc, strategy = "Buy-and-Hold"),
            calc_perf(is_df$eq_tr,   is_df$bill_rate,   "Training", bh_lab)),
          dplyr::bind_cols(
            tibble::tibble(iso = cc, strategy = "Buy-and-Hold"),
            calc_perf(oos_df$eq_tr,  oos_df$bill_rate,  "OOS",      bh_lab)),
          dplyr::bind_cols(
            tibble::tibble(iso = cc, strategy = "Trend (MA-12y)"),
            calc_perf(df$tf_ret,     df$bill_rate,     "Full",     tf_lab)),
          dplyr::bind_cols(
            tibble::tibble(iso = cc, strategy = "Trend (MA-12y)"),
            calc_perf(is_df$tf_ret,  is_df$bill_rate,  "Training", tf_lab)),
          dplyr::bind_cols(
            tibble::tibble(iso = cc, strategy = "Trend (MA-12y)"),
            calc_perf(oos_df$tf_ret, oos_df$bill_rate, "OOS",      tf_lab))
        )
      }))
    }),


    # -- Pooled equal-weight across all countries --------------------------------
    # Average return across countries with data in each year (min 5 countries).
    targets::tar_target(jt_pooled, {
      library(dplyr)

      oos <- jt_params$oos_start

      pool_years <- function(d) {
        d |>
          dplyr::group_by(.data$year) |>
          dplyr::summarise(
            n_countries = sum(!is.na(.data$eq_tr)),
            bh_ret      = mean(.data$eq_tr,       na.rm = TRUE),
            tf_ret      = mean(.data$tf_ret,      na.rm = TRUE),
            # #937: the pooled series is the cross-country mean of TOTAL
            # returns, so the matching rf is the cross-country mean bill rate
            # (mean of excess returns == mean return - mean rf).
            rf_ret      = mean(.data$bill_rate,   na.rm = TRUE),
            .groups = "drop"
          ) |>
          dplyr::filter(.data$n_countries >= 5L)
      }
      pooled <- pool_years(jt_data)

      # Sharpe on the EXCESS basis through the return-basis registry (both
      # pooled series are TOTAL returns; see jt_country_metrics).
      calc_perf <- function(ret, rf, period_label, basis_label) {
        keep <- !is.na(ret) & !is.na(rf)
        ret  <- ret[keep]
        rf   <- rf[keep]
        if (length(ret) < 5L) return(NULL)
        n    <- length(ret)
        cagr <- (prod(1 + ret)^(1 / n) - 1) * 100
        vol  <- stats::sd(ret) * 100
        sh   <- sharpe_ratio_rf(ret, hd_rf_for_basis(rf, basis_label),
                                periods_per_year = 1L)$sharpe
        cum  <- cumprod(1 + ret)
        dd   <- (cum - cummax(cum)) / cummax(cum)
        mdd  <- min(dd) * 100
        tibble::tibble(
          period = period_label, n_years = n,
          cagr   = round(cagr, 2), vol    = round(vol, 2),
          sharpe = round(sh, 3),   max_dd = round(mdd, 2)
        )
      }

      is_pool  <- dplyr::filter(pooled, .data$year <  oos)
      oos_pool <- dplyr::filter(pooled, .data$year >= oos)

      bh_lab <- "Research: JST equity total return"
      tf_lab <- "Research: JST equity/bills trend"

      main_rows <- dplyr::bind_rows(
        dplyr::bind_cols(
          tibble::tibble(strategy = "Pooled Buy-and-Hold"),
          calc_perf(pooled$bh_ret,   pooled$rf_ret,   "Full",     bh_lab)),
        dplyr::bind_cols(
          tibble::tibble(strategy = "Pooled Buy-and-Hold"),
          calc_perf(is_pool$bh_ret,  is_pool$rf_ret,  "Training", bh_lab)),
        dplyr::bind_cols(
          tibble::tibble(strategy = "Pooled Buy-and-Hold"),
          calc_perf(oos_pool$bh_ret, oos_pool$rf_ret, "OOS",      bh_lab)),
        dplyr::bind_cols(
          tibble::tibble(strategy = "Pooled Trend (MA-12y)"),
          calc_perf(pooled$tf_ret,   pooled$rf_ret,   "Full",     tf_lab)),
        dplyr::bind_cols(
          tibble::tibble(strategy = "Pooled Trend (MA-12y)"),
          calc_perf(is_pool$tf_ret,  is_pool$rf_ret,  "Training", tf_lab)),
        dplyr::bind_cols(
          tibble::tibble(strategy = "Pooled Trend (MA-12y)"),
          calc_perf(oos_pool$tf_ret, oos_pool$rf_ret, "OOS",      tf_lab))
      )

      # Germany's hyperinflation year (1922) is one extreme return. The same
      # full-period comparison without it, as its own labelled rows (own
      # `period` value, never "Full"). Present only when such a year is in the
      # data.
      removed <- sort(intersect(
        JST_HYPERINFLATION_YEARS, jt_data$year[jt_data$iso == "DEU"]
      ))
      if (length(removed) == 0L) {
        main_rows
      } else {
        no_deu <- dplyr::filter(
          jt_data, !(.data$iso == "DEU" & .data$year %in% removed)
        )
        pooled_ex <- pool_years(no_deu)
        ex_lab    <- jt_period_without_germany(removed)
        dplyr::bind_rows(
          main_rows,
          dplyr::bind_cols(
            tibble::tibble(strategy = "Pooled Buy-and-Hold"),
            calc_perf(pooled_ex$bh_ret, pooled_ex$rf_ret, ex_lab, bh_lab)),
          dplyr::bind_cols(
            tibble::tibble(strategy = "Pooled Trend (MA-12y)"),
            calc_perf(pooled_ex$tf_ret, pooled_ex$rf_ret, ex_lab, tf_lab))
        )
      }
    }),


    # -- MA-lookback sensitivity sweep ------------------------------------------
    # Per backtest-robustness rule: sweep the main parameter to confirm results
    # are not specific to the 12-year window.
    targets::tar_target(jt_sensitivity, {
      library(dplyr)

      ma_windows <- jt_params$ma_sweep

      dplyr::bind_rows(lapply(ma_windows, function(lb) {
        # Same index, average, lag and gap rule as jt_data (jst_trend_years).
        # The 30-year minimum applies per COUNTRY (the rows kept by the
        # signal filter in one pass with the count, as before), not per run.
        per_country <- jst_trend_years(jst_raw, lb) |>
          dplyr::filter(!is.na(.data$trend_sig), dplyr::n() >= 30L) |>
          dplyr::ungroup()

        pooled <- per_country |>
          dplyr::group_by(.data$year) |>
          dplyr::summarise(
            n_c    = dplyr::n_distinct(.data$iso),
            tf_ret = mean(.data$tf_ret, na.rm = TRUE),
            bh_ret = mean(.data$eq_tr, na.rm = TRUE),
            # #937: cross-country mean bill rate = the rf matching the pooled
            # (mean of TOTAL returns) series.
            rf_ret = mean(.data$bill_rate, na.rm = TRUE),
            .groups = "drop"
          ) |>
          dplyr::filter(.data$n_c >= 5L)

        ok_tf <- !is.na(pooled$tf_ret) & !is.na(pooled$rf_ret)
        ok_bh <- !is.na(pooled$bh_ret) & !is.na(pooled$rf_ret)
        tf <- pooled$tf_ret[ok_tf]
        bh <- pooled$bh_ret[ok_bh]

        # Sharpe on the EXCESS basis (annual): (CAGR - mean rf) / sd, through
        # the return-basis registry (both series are TOTAL returns).
        tf_sh <- sharpe_ratio_rf(
          tf, hd_rf_for_basis(pooled$rf_ret[ok_tf], "Research: JST equity/bills trend"),
          periods_per_year = 1L)$sharpe
        bh_sh <- sharpe_ratio_rf(
          bh, hd_rf_for_basis(pooled$rf_ret[ok_bh], "Research: JST equity total return"),
          periods_per_year = 1L)$sharpe

        tibble::tibble(
          ma_years     = lb,
          tf_cagr      = round((prod(1 + tf)^(1 / length(tf)) - 1) * 100, 2),
          tf_sharpe    = round(tf_sh, 3),
          bh_cagr      = round((prod(1 + bh)^(1 / length(bh)) - 1) * 100, 2),
          bh_sharpe    = round(bh_sh, 3),
          n_years_pool = length(tf)
        )
      }))
    }),


    # -- Pervasiveness: fraction of countries where trend beats buy-and-hold ----
    # Per cross-geography-pervasiveness rule: document evidence across independent
    # geographies: every economy with enough years of data is tested.
    targets::tar_target(jt_pervasiveness, {
      library(dplyr)

      bh_sh <- jt_country_metrics |>
        dplyr::filter(.data$period == "Full", .data$strategy == "Buy-and-Hold") |>
        dplyr::select("iso", sh_bh = "sharpe")

      tf_sh <- jt_country_metrics |>
        dplyr::filter(.data$period == "Full", .data$strategy == "Trend (MA-12y)") |>
        dplyr::select("iso", sh_tf = "sharpe")

      full <- dplyr::inner_join(bh_sh, tf_sh, by = "iso") |>
        dplyr::filter(!is.na(.data$sh_bh), !is.na(.data$sh_tf)) |>
        dplyr::mutate(
          tf_wins     = .data$sh_tf > .data$sh_bh,
          sharpe_lift = round(.data$sh_tf - .data$sh_bh, 3)
        )

      n_tot  <- nrow(full)
      n_wins <- sum(full$tf_wins, na.rm = TRUE)

      list(
        per_country     = full,
        n_countries     = n_tot,
        n_tf_wins       = n_wins,
        pct_tf_wins     = round(n_wins / n_tot * 100, 1),
        avg_sharpe_lift = round(mean(full$sharpe_lift, na.rm = TRUE), 3)
      )
    }),


    # -- Dynamic caption --------------------------------------------------------
    # States results only: counts, pooled Sharpe ratios and which one is higher.
    # No pass or fail word and no typed threshold (#1268). Pooled rows are
    # picked by exact strategy and period, never by pattern.
    targets::tar_target(jt_caption, {
      library(dplyr)

      n_c   <- jt_pervasiveness$n_countries
      n_w   <- jt_pervasiveness$n_tf_wins
      pct_w <- jt_pervasiveness$pct_tf_wins
      lift  <- jt_pervasiveness$avg_sharpe_lift
      oos   <- jt_params$oos_start
      ma    <- jt_params$ma_years

      pick <- function(strategy, period) {
        r <- jt_pooled[jt_pooled$strategy == strategy & jt_pooled$period == period, ]
        if (nrow(r) > 0L) r[1L, ] else NULL
      }
      val <- function(r, col) if (is.null(r)) NA else r[[col]]

      tf_full <- pick("Pooled Trend (MA-12y)",  "Full")
      bh_full <- pick("Pooled Buy-and-Hold",    "Full")
      tf_oos  <- pick("Pooled Trend (MA-12y)",  "OOS")
      bh_oos  <- pick("Pooled Buy-and-Hold",    "OOS")

      compare <- function(tf, bh) {
        if (is.na(tf) || is.na(bh)) {
          "trend and buy and hold cannot be compared (no pooled result)"
        } else if (tf < bh) {
          "trend is below buy and hold"
        } else if (tf > bh) {
          "trend is above buy and hold"
        } else {
          "trend is level with buy and hold"
        }
      }

      # Rows computed without Germany's hyperinflation year carry their own
      # period value; take that value from the table and match it exactly.
      ex_period <- setdiff(unique(jt_pooled$period), c("Full", "Training", "OOS"))
      ex_text <- ""
      if (length(ex_period) == 1L) {
        tf_ex <- pick("Pooled Trend (MA-12y)", ex_period)
        bh_ex <- pick("Pooled Buy-and-Hold",   ex_period)
        ex_text <- paste0(
          " Same comparison (", ex_period, "): trend Sharpe ", val(tf_ex, "sharpe"),
          " vs buy-and-hold ", val(bh_ex, "sharpe"), "; ",
          compare(val(tf_ex, "sharpe"), val(bh_ex, "sharpe")), "."
        )
      }

      yr_range <- paste0(min(jt_data$year), "-", max(jt_data$year))

      paste0(
        "Long-run trend-following backtest with JST data (#431). ",
        "MA-cross trend strategy (", ma, "-year lookback) applied annually ",
        "to equity total returns in ", n_c, " advanced economies (JST dataset, ",
        yr_range, "). Signal: long equity when price > MA(", ma, "y), else ",
        "short-term bills; 1-year signal lag (no look-ahead); no signal is ",
        "carried across a gap of missing years. Cost = 0 (annual rebalance), ",
        "which favours trend. ",
        "Pooled equal-weight, full period: trend CAGR ", val(tf_full, "cagr"),
        "% vs buy-and-hold ", val(bh_full, "cagr"), "%; Sharpe ",
        val(tf_full, "sharpe"), " vs ", val(bh_full, "sharpe"), ", so ",
        compare(val(tf_full, "sharpe"), val(bh_full, "sharpe")), ". ",
        "OOS (", oos, "+) Sharpe: trend ", val(tf_oos, "sharpe"),
        " vs buy-and-hold ", val(bh_oos, "sharpe"), ". ",
        "Trend beats buy-and-hold in ", n_w, "/", n_c,
        " countries (", pct_w, "%), avg Sharpe lift = ", lift, ".",
        ex_text, " ",
        "Sensitivity: MA lookback swept at 6/12/24 years (jt_sensitivity target). ",
        "Rules applied: underperformance-prior (long history documents drawdown norms), ",
        "cross-geography-pervasiveness (", n_c, " economies), ",
        "backtest-robustness (MA window is the main lever), ",
        "resulting-prohibition (underperformance within historical range != evidence against)."
      )
    })

  )
}
