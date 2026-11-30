# Plan: Strategy Correlation Matrix, Redundancy Flag, and Incremental Sharpe
#
# Pillar 7 of issue #143 — addressed by #268.
#
# CONTRACT for downstream consumers (especially issue #160 K_eff / deflated Sharpe):
#   strat_corr_matrix: base R matrix
#     - Square, symmetric, diag = 1
#     - Dimensions: N x N where N = number of strategies with ≥12 observations of
#       monthly returns in the common (inner-joined) date window
#     - rownames and colnames: strategy code_names from strategy_names tibble
#       (e.g. "stk_max", "stk_drif", "fac_max", "fac_drif")
#     - Element [i, j]: Pearson correlation of monthly return series aligned on
#       common dates (inner join on date column, rows with any NA dropped)
#     - Computed over the "Full Period" common to all strategies (no partition filter)
#
# Three outputs consumed by plan_leaderboard (joined to leaderboard target):
#   strat_corr_augment: tibble with columns (strategy, correlation_max, redundant, incremental_sharpe)
#     - strategy      : character matching leaderboard$strategy labels
#     - correlation_max: max |r| with any other strategy (Pearson, Full Period)
#     - redundant     : TRUE if |r| >= REDUNDANCY_THRESH with ANY strategy that has
#                       a higher Sharpe (Full Period) — i.e. this strategy is the
#                       "redundant" / dominated one in a highly-correlated pair
#     - incremental_sharpe: Sharpe(equal-weight all N) − Sharpe(equal-weight N−1
#                       excluding this strategy). Positive = this strategy adds
#                       diversification value; negative = portfolio improves without it.

# ── Parameters ────────────────────────────────────────────────────────────────
# Minimum observations required before including a series in the correlation.
CORR_MIN_OBS  <- 12L
# Redundancy threshold: |r| >= this with a better-Sharpe peer → flag as redundant
#
# Single home for this value is historicaldata::HD_REDUNDANCY_THRESH
# (packages/historicaldata/R/strategy_value_gate.R) -- hd_strategy_value_gate()'s
# corr_threshold default reads the SAME constant, so the two similarity
# thresholds (leaderboard redundancy flag vs. new-strategy admission gate,
# #496) can never silently drift apart. See #496 review, 2026-09-26.
REDUNDANCY_THRESH <- HD_REDUNDANCY_THRESH

# ── Leaderboard-wide return alignment (#728 items 1+2, widened by #733) ─────
#
# strat_corr_matrix above (and the K_eff it feeds, strat_keff_vertox) is
# scoped to a 5-strategy FAMILY: stk_max, stk_drif, fac_max, fac_drif, ltr.
# #728 found that this family scope is what the leaderboard's
# `deflated_sharpe`/`dsr_pvalue`/k_eff columns actually correct for -- not
# the 17-strategy leaderboard itself -- which understates the true
# multiple-testing multiplicity for every strategy on the board.
#
# STRAT_RETURNS_WIDE_CODES names every strategy this widened alignment
# covers, using the same code_name vocabulary as port_returns/strat_cols
# above. #728 items 1+2 widened this from the 5-strategy family to 11 of 17
# by adding every OTHER monthly-frequency strategy. #733 widens it further
# to 16 of 17 by folding in the five DAILY-frequency strategies (CMR,
# OLMAR-1, TOM, Risk State, Avoid Worst; ann_factor = 252 in
# STRATEGY_OBS_ANN_FACTOR, R/plan_leaderboard.R) via monthly resampling --
# see strat_returns_daily_native and .resample_daily_to_monthly() below.
#
# Chosen mixed-frequency-spine design (#733, over the alternative of a
# separate daily spine combined post hoc): a single K_eff computed across
# every strategy the leaderboard actually ranks is a more faithful
# multiple-testing count than two K_effs that would need combining after
# the fact, and #728's own complaint was precisely that a narrower scope
# understates the true multiplicity. The five daily series are compounded
# to monthly (prod(1 + daily_ret) - 1 within each calendar month) and
# joined onto the SAME `ym` spine as the 11 already-monthly strategies --
# see .resample_daily_to_monthly()'s roxygen for why this does NOT
# reintroduce the #215 look-ahead-bias risk the pre-#733 comment here used
# to cite as the reason for excluding daily strategies outright: compounding
# ALREADY-REALISED daily returns into a monthly total is accounting, not a
# new signal-timing decision, so no future information crosses into an
# earlier trade.
#
# Only ONE genuine, documented exclusion remains after #733:
#
#   PSO Optimal is excluded: it is not an independent data source. It is
#   port_optimal_weights %*% c(stk_max, stk_drif, fac_max, fac_drif) (see
#   the "PSO Optimal" block in plan_leaderboard.R's `leaderboard`
#   target) -- a linear combination of four series already in this
#   matrix. Including a near-collinear combination alongside its own
#   components adds no independent information and risks a near-singular
#   correlation matrix in hd_strat_keff_vertox()'s Cholesky step.
#
# That leaves 16 of 17 strategies covered here (up from 11 after #728, and
# 4-5 in the original family).
#
# #751 (owner decision 2026-09-24) adds a 18th leaderboard strategy, "CMR
# Conditioned" (regime-conditioning exposure overlay on CMR -- a TIME-mode
# combination per .claude/rules/strategy-combination-modes.md, not a new
# independent signal). It is folded into this widened scope the same way
# CMR itself was by #733 -- see strat_returns_daily_native's cmr_conditioned
# entry below -- so it is 17 of 18 strategies covered as of #751, still
# excluding only PSO Optimal.
#' Code names of the six DAILY-native strategies inside
#' STRAT_RETURNS_WIDE_CODES below (#733, widened by #751)
#'
#' Split out to a named constant, rather than left inline inside
#' STRAT_RETURNS_WIDE_CODES, because this is also the exact vocabulary
#' `strat_returns_daily_native`'s own `list()` (below) is keyed by, and the
#' set `PERIODICITY_RECONCILIATION_CODE_TO_STRATEGY` (R/plan_qa_gates.R,
#' S28) must map completely. #901 added "cmr_conditioned" to
#' STRAT_RETURNS_WIDE_CODES and to `strat_returns_daily_native`'s list()
#' but NOT to PERIODICITY_RECONCILIATION_CODE_TO_STRATEGY -- a hand-typed
#' literal duplicated a third time (inside a test file) had silently gone
#' stale and did not catch it; `scripts/build.sh` did, 40 minutes into a
#' real run. Naming this list once here lets
#' tests/testthat/test-strategy-periodicity-reconciliation.R assert
#' PERIODICITY_RECONCILIATION_CODE_TO_STRATEGY's coverage against this
#' constant directly, instead of a second hand-typed copy, so the next
#' omission fails in `scripts/verify.sh` instead.
#' @noRd
STRAT_RETURNS_DAILY_NATIVE_CODES <- c(
  "cmr", "olmar_1", "tom", "risk_state", "avoid_worst",
  # ── #751: CMR conditioning overlay, same daily-resampled convention ──
  "cmr_conditioned"
)

STRAT_RETURNS_WIDE_CODES <- c(
  "stk_max", "stk_drif", "fac_max", "fac_drif", "ltr", "xgb_drif",
  "mom_prepeak", "mom_postpeak", "mom_combined", "value_hml",
  "managed_futures",
  # ── #733/#751: daily strategies, monthly-resampled ──
  STRAT_RETURNS_DAILY_NATIVE_CODES
)

# code_name -> leaderboard label (the hd_return_basis() registry key) for every
# column strat_returns_wide can carry (PSO Optimal is deliberately absent). ONE home: both
# strat_corr_augment and strat_returns_wide_excess read it (#937). It is the
# same code_name -> label vocabulary as col_map_monthly/col_map_daily in
# R/plan_leaderboard.R's strat_deflated_sharpe target.
STRAT_CODE_LABELS <- c(
  stk_max = "Stock MAX", stk_drif = "Stock DRIF", fac_max = "Factor MAX",
  fac_drif = "Factor DRIF", ltr = "LTR", xgb_drif = "XGB DRIF",
  mom_prepeak = "Mom Pre-Peak", mom_postpeak = "Mom Post-Peak",
  mom_combined = "Mom 12-2", value_hml = "Value (HML)",
  managed_futures = "Managed Futures", cmr = "CMR",
  cmr_conditioned = "CMR Conditioned", olmar_1 = "OLMAR-1", tom = "TOM",
  risk_state = "Risk State", avoid_worst = "Avoid Worst"
)

#' Full-join a list of per-strategy return tables onto a common `ym` spine
#' (#728 items 1+2)
#'
#' Split out as a plain, unit-testable function for the same reason as
#' \code{.build_wide_corr_matrix()} below: it is the exact mechanism that
#' fixes the fail-loud-not-null.md "inner_join across strategy series"
#' defect for strat_returns_wide -- each element of \code{parts} is joined
#' with \code{dplyr::full_join(by = "ym")}, so a `ym` present in one part but
#' absent from another produces an NA cell for the missing part, never a
#' dropped row for the parts that DO have data that month.
#'
#' @param parts List of tibbles, each with a `ym` column plus exactly one
#'   strategy return column.
#' @return A single tibble with one `ym` column (the union of every part's
#'   `ym` values) plus one column per part.
#' @noRd
.full_join_return_spine <- function(parts) {
  Reduce(function(x, y) dplyr::full_join(x, y, by = "ym"), parts)
}


#' Gross-of-internal-cost monthly return table for the leaderboard cost pass (#567)
#'
#' One cost per strategy: the leaderboard charges its own measured-turnover
#' cost, so it must start from the series BEFORE the strategy's own internal
#' cost. This returns, on the same `ym` spine and with the same column names
#' as `strat_returns_wide`, the gross series for every strategy that exposes
#' one. Strategies with no gross series (`pso_optimal` is not in the wide table
#' at all) and Avoid Worst (no
#' internal cost: its net series IS gross) are absent on purpose.
#'
#' Gross definitions (each the strategy's own code, internal cost added back):
#' LTR `ls_ret_gross`; Mom pre/post/12-2 `ret_long - ret_short`; Value (HML)
#' `RF + HML`; Managed Futures `ret_ls + cost_monthly` (the cost the source
#' deducts each month); CMR / OLMAR-1 / TOM / Risk State the daily gross column
#' (`gross_ret`, `gross_ret`, `ret_gross`, `gross_ret_strategy`) compounded to
#' months by [.resample_daily_to_monthly()] exactly as `strat_returns_wide`.
#'
#' @param ltr_portfolio `ltr_portfolio` (date, ls_ret_gross, port_ret).
#' @param mom_returns Named list `mom_prepeak`, `mom_postpeak`, `mom_combined`
#'   of the `mom_*_returns` tables (exec_date, ret_long, ret_short, ret_ls).
#' @param ev_portfolios `ev_portfolios` (date, RF, HML, ret_value_hml).
#' @param mf_portfolios `mf_portfolios` (date, ret_ls).
#' @param mf_params `mf_params` (`cost_monthly`).
#' @param cmr_port The CMR portfolio for the pre-OOS chosen lookback (date, gross_ret).
#' @param cmr_conditioned_port The conditioned CMR portfolio for the pre-OOS
#'   chosen conditioned lookback (date, gross_ret_conditioned): the exposure
#'   overlay before the CMR book's own rebalance cost, switch cost kept (#567).
#' @param olmar_portfolio,tom_portfolio,rsc_portfolio The daily portfolios.
#' @return Tibble: `ym` plus one gross column per strategy, ascending.
#' @noRd
build_strat_returns_gross_wide <- function(ltr_portfolio, mom_returns,
                                           ev_portfolios,
                                           mf_portfolios, mf_params,
                                           cmr_port, cmr_conditioned_port, olmar_portfolio,
                                           tom_portfolio, rsc_portfolio) {
  ym_of <- function(d) format(as.Date(d), "%Y-%m")
  need <- function(df, cols, label) {
    miss <- setdiff(cols, names(df))
    if (length(miss) > 0L) {
      cli::cli_abort(c(
        "x" = "build_strat_returns_gross_wide(): {.val {label}} lacks column(s) {.field {miss}}.",
        "i" = "The gross series is read from the strategy's own table; check its plan file (#567)."
      ))
    }
  }
  monthly <- function(df, date_col, ret_expr_cols, fn, name) {
    need(df, c(date_col, ret_expr_cols), name)
    r <- fn(df)
    keep <- !is.na(r)
    out <- tibble::tibble(ym = ym_of(df[[date_col]][keep]), x = r[keep])
    names(out)[2L] <- name
    out
  }
  daily <- function(df, col, name) {
    need(df, c("date", col), name)
    out <- .resample_daily_to_monthly(df$date, df[[col]], min_days = 15L, label = paste0(name, " (gross)"))
    names(out)[names(out) == "ret"] <- name
    out
  }

  parts <- list(
    monthly(ltr_portfolio, "date", "ls_ret_gross", function(d) d$ls_ret_gross, "ltr"),
    monthly(mom_returns$mom_prepeak,  "exec_date", c("ret_long", "ret_short"),
            function(d) d$ret_long - d$ret_short, "mom_prepeak"),
    monthly(mom_returns$mom_postpeak, "exec_date", c("ret_long", "ret_short"),
            function(d) d$ret_long - d$ret_short, "mom_postpeak"),
    monthly(mom_returns$mom_combined, "exec_date", c("ret_long", "ret_short"),
            function(d) d$ret_long - d$ret_short, "mom_combined"),
    monthly(ev_portfolios, "date", c("RF", "HML"), function(d) d$RF + d$HML, "value_hml"),
    monthly(mf_portfolios, "date", "ret_ls", function(d) .mf_gross_ret(d$ret_ls, mf_params),
            "managed_futures"),
    daily(cmr_port, "gross_ret", "cmr"),
    daily(cmr_conditioned_port, "gross_ret_conditioned", "cmr_conditioned"),
    daily(olmar_portfolio, "gross_ret", "olmar_1"),
    daily(tom_portfolio, "ret_gross", "tom"),
    daily(rsc_portfolio, "gross_ret_strategy", "risk_state")
  )
  .full_join_return_spine(parts) |>
    dplyr::arrange(ym)
}

#' Resample a daily return series to monthly by compounding within each
#' calendar month (#733 mixed-frequency spine)
#'
#' Extends the leaderboard-wide correlation spine (STRAT_RETURNS_WIDE_CODES)
#' to the five daily-frequency strategies (CMR, OLMAR-1, TOM, Risk State,
#' Avoid Worst) by converting each one's daily return series to a monthly
#' return series that can join the existing `ym` spine alongside the
#' already-monthly strategies. The conversion is plain compounding of
#' ALREADY-REALISED returns (\code{prod(1 + r) - 1} within each calendar
#' month) -- not a new signal or trading decision -- so it does not
#' reintroduce the #215 look-ahead-bias risk the pre-#733 STRAT_RETURNS_WIDE
#' comment cited as the reason daily strategies were excluded outright: no
#' information from later in the month is used to inform an earlier trade,
#' the month's return is simply re-stated at monthly granularity.
#'
#' Partial months (fewer than \code{min_days} trading-day observations) are
#' EXCLUDED from the output rather than silently compounded with whatever
#' days happen to be present. This is the fail-loud-not-null.md discipline
#' applied to a periodicity transformation (see that rule's "unexpected
#' value silently coerced" defect class, #637/#640/#641/#643, and its
#' explicit warning against exactly this kind of resampling going wrong): an
#' incomplete month's compounded return LOOKS like a normal monthly
#' observation but is actually built from a fraction of the month's trading
#' days, understating (or overstating) the true monthly move. Exclusions are
#' never silent -- \code{cli::cli_inform()} names every excluded month and
#' its day count so a reviewer can see exactly what was dropped and why,
#' satisfying the rule's "the drop must be observable" requirement.
#'
#' @param dates Date vector (or coercible via \code{as.Date()}), one entry
#'   per daily observation.
#' @param rets Numeric return vector, same length as \code{dates}, one entry
#'   per trading day. Entries where either `dates` or `rets` is `NA` are
#'   treated as no-observation days: excluded from both the compounding and
#'   the day count for that calendar month (never silently coerced into a
#'   0% contribution, which would understate the month's volatility).
#' @param min_days Minimum non-NA trading-day observations required in a
#'   calendar month for it to be included in the output (default `15L` --
#'   roughly 3/4 of a typical ~19-23 trading-day month; catches partial
#'   first/last months of a series without over-trimming genuinely short-
#'   but-complete months, e.g. a December with several holiday closures).
#' @param label Strategy label used only in the \code{cli_inform()} message,
#'   so a reviewer can tell which strategy's exclusions they are reading.
#' @return Tibble with columns \code{ym} (character, `"YYYY-MM"`) and
#'   \code{ret} (compounded monthly return), one row per COMPLETE month,
#'   sorted by \code{ym}. Zero rows (not an error) if every month is
#'   partial or no data was supplied -- the caller's downstream
#'   \code{.build_wide_corr_matrix()} / `CORR_MIN_OBS` check is what turns
#'   "too little data" into a loud failure, not this function.
#' @noRd
.resample_daily_to_monthly <- function(dates, rets, min_days = 15L, label = "strategy") {
  dates <- as.Date(dates)
  keep  <- !is.na(dates) & !is.na(rets)
  dates <- dates[keep]
  rets  <- rets[keep]

  if (length(dates) == 0L) {
    return(tibble::tibble(ym = character(0L), ret = numeric(0L)))
  }

  ym       <- format(dates, "%Y-%m")
  by_month <- split(rets, ym)
  n_days   <- vapply(by_month, length, integer(1L))

  complete <- names(by_month)[n_days >= min_days]
  excluded <- names(by_month)[n_days < min_days]

  if (length(excluded) > 0L) {
    excl_desc <- sprintf(
      "%s (%d day%s)", excluded, n_days[excluded],
      ifelse(n_days[excluded] == 1L, "", "s")
    )
    cli::cli_inform(c(
      "i" = paste0(
        "{label}: excluded {length(excluded)} partial month{?s} from the ",
        "monthly-resampled spine ({paste(excl_desc, collapse = ', ')}) -- ",
        "fewer than {min_days} trading days."
      )
    ))
  }

  if (length(complete) == 0L) {
    return(tibble::tibble(ym = character(0L), ret = numeric(0L)))
  }

  monthly_ret <- vapply(complete, function(m) prod(1 + by_month[[m]]) - 1, numeric(1L))

  tibble::tibble(ym = complete, ret = unname(monthly_ret)) |>
    dplyr::arrange(ym)
}


#' Correlation-aware effective-count matrix builder (#728 item 2)
#'
#' Shared by strat_corr_matrix_leaderboard below. Split out as a plain
#' function (rather than left inline in the tar_target()) so it is directly
#' unit-testable on synthetic data -- the embedded-in-tar_target() logic
#' elsewhere in this file has no test coverage today (grep confirms no
#' test file references strat_returns_aligned/strat_corr_matrix), and #728
#' item 2's leaderboard-wide correlation matrix is exactly the kind of
#' silent-NA-propagation risk fail-loud-not-null.md warns about.
#'
#' Uses `use = "pairwise.complete.obs"`, NOT a complete-case pre-filter,
#' because the caller's return table (strat_returns_wide) legitimately
#' contains NA where a strategy has no history for that month -- a
#' complete-case filter here would silently shrink the sample to the
#' shortest-history strategy's overlap window, the exact
#' fail-loud-not-null.md "inner_join across strategy series" defect shape,
#' just expressed as a filter instead of a join.
#'
#' @param ret_tbl Tibble with one column per strategy code_name (may contain
#'   NA) plus any other columns (e.g. `ym`); non-code_name columns are
#'   ignored.
#' @param cols Character vector of code_names (columns of `ret_tbl`) to
#'   include, subject to `min_obs` below.
#' @param min_obs Minimum non-NA observations required for a column to be
#'   included; columns below this are dropped rather than propagating NA
#'   into the correlation matrix.
#' @return A square, symmetric, unit-diagonal correlation matrix. Aborts
#'   (does not silently return NA cells) if a *pairwise* overlap between two
#'   included columns is too sparse for `stats::cor()` to compute a finite
#'   value -- see the fail-loud-not-null.md `cli_abort` requirement.
#' @noRd
.build_wide_corr_matrix <- function(ret_tbl, cols, min_obs = CORR_MIN_OBS) {
  enough_obs <- vapply(
    cols,
    function(col) sum(!is.na(ret_tbl[[col]])) >= min_obs,
    logical(1L)
  )
  cols <- cols[enough_obs]

  if (length(cols) < 2L) {
    cli::cli_abort(c(
      "x" = "Need at least 2 strategies with >= {min_obs} observations to compute the leaderboard-wide correlation matrix.",
      "i" = "Got {length(cols)} qualifying strategy/strategies: {paste(cols, collapse = ', ')}."
    ))
  }

  ret_mat <- as.matrix(ret_tbl[, cols, drop = FALSE])
  cor_mat <- stats::cor(ret_mat, use = "pairwise.complete.obs")
  rownames(cor_mat) <- cols
  colnames(cor_mat) <- cols

  if (anyNA(cor_mat)) {
    bad <- which(is.na(cor_mat), arr.ind = TRUE)
    bad_pairs <- unique(apply(bad, 1L, function(r) {
      paste(sort(cols[r]), collapse = " / ")
    }))
    cli::cli_abort(c(
      "x" = "Leaderboard-wide correlation matrix has {length(bad_pairs)} NA pairwise cell(s).",
      "i" = "Pair(s) with insufficient pairwise overlap: {paste(bad_pairs, collapse = '; ')}.",
      "i" = "stats::cor(use = 'pairwise.complete.obs') returns NA when two columns share fewer than 2 non-NA rows in common -- fix by widening the shared history or excluding the offending strategy (with a documented reason, per fail-loud-not-null.md), not by dropping the NA silently."
    ))
  }

  cor_mat
}

#' Warn (never silently drop) when strat_returns_aligned's inner_join would
#' truncate the 4-strategy family's own window (#657, fail-loud-not-null.md
#' Pattern 4).
#'
#' Split out as a plain function (same rationale as .build_wide_corr_matrix()
#' above) so the check is directly unit-testable -- the audit in
#' audits/inner_join_audit_2026-09-24.md classified strat_returns_aligned's
#' `inner_join(ltr_col, by = "ym")` as LATENT: as of that audit ltr_portfolio
#' fully covers the family's window (0 months dropped), but a FUTURE gap in
#' ltr_portfolio within that window would silently shrink strat_corr_matrix /
#' strat_keff_vertox / the published k_eff_family column on leaderboard.qmd
#' with no trace. This makes that shrinkage observable instead.
#'
#' @param base_ym Character vector of `ym` values in the 4-strategy family's
#'   own (already complete-case) window.
#' @param ltr_ym Character vector of `ym` values ltr_portfolio has a non-NA
#'   return for.
#' @return Invisibly, the character vector of dropped `ym` values (empty if
#'   none). Called for its `cli::cli_warn()` side effect when non-empty.
#' @noRd
.warn_ltr_join_gap <- function(base_ym, ltr_ym) {
  dropped_ym <- setdiff(base_ym, ltr_ym)
  if (length(dropped_ym) > 0) {
    cli::cli_warn(c(
      "!" = "strat_returns_aligned: {length(dropped_ym)} month{?s} in the 4-strategy family (port_returns) with no matching ltr_portfolio return -- dropped by inner_join.",
      "i" = "Dropped ym: {paste(sort(dropped_ym), collapse = ', ')}.",
      "i" = "This silently shrinks the window behind strat_corr_matrix / strat_keff_vertox / the published k_eff_family column on leaderboard.qmd."
    ))
  }
  invisible(dropped_ym)
}

#' Report the months the 4-strategy family's complete-case filter removes (#657)
#'
#' `strat_returns_aligned` keeps only months where all four family strategies
#' (`stk_max`, `stk_drif`, `fac_max`, `fac_drif`) have a return, so
#' `strat_corr_matrix` is a common-month estimate. That is an argued choice
#' (a correlation across strategies needs the same months), not an accident,
#' but the count was never reported: on the 2026-11-09 build `stk_*` ran to
#' 2026-04 while `fac_*` stopped at 2026-02, so 2026-03 and 2026-04 were
#' removed for every pair, including the two stock strategies. Reporting
#' only -- the estimand is unchanged.
#'
#' @param ym_all Character `ym` of every `port_returns` row.
#' @param ym_kept Character `ym` of the rows that survive the filter.
#' @return Invisibly, the character vector of removed `ym` (empty if none).
#' @noRd
.inform_family_na_drop <- function(ym_all, ym_kept) {
  dropped_ym <- sort(setdiff(ym_all, ym_kept))
  if (length(dropped_ym) > 0L) {
    cli::cli_inform(c(
      "!" = "strat_returns_aligned: {length(dropped_ym)} of {length(ym_all)} port_returns month{?s} removed because a 4-strategy-family return is NA (common-month correlation window).",
      "i" = "Removed ym: {paste(dropped_ym, collapse = ', ')}."
    ))
  }
  invisible(dropped_ym)
}

#' rf sources for the TOTAL- and BLEND-basis columns of strat_returns_wide (#937)
#'
#' Mirrors the rf series strat_deflated_sharpe (R/plan_leaderboard.R) uses
#' for the SAME columns -- the same target columns, so both Sharpe paths
#' deduct the same rf. Monthly-native columns are keyed by `"YYYY-MM"`;
#' daily-native columns by `Date`. Excess-basis columns need none.
#'
#' @return `list(monthly = <named list of tibble(key, rf)>, daily = <same>)`
#'   keyed by strat_returns_wide code_name.
#' @noRd
.strat_rf_sources <- function(ev_portfolios, mf_portfolios, olmar_portfolio,
                              tom_portfolio, rsc_portfolio, aw_daily_rf,
                              daily_native) {
  list(
    monthly = list(
      value_hml = tibble::tibble(
        key = format(as.Date(ev_portfolios$date), "%Y-%m"), rf = ev_portfolios$RF
      ),
      managed_futures = tibble::tibble(
        key = format(as.Date(mf_portfolios$date), "%Y-%m"), rf = mf_portfolios$RF
      )
    ),
    daily = list(
      olmar_1     = tibble::tibble(key = as.Date(olmar_portfolio$date), rf = olmar_portfolio$rf_ret),
      tom         = tibble::tibble(key = as.Date(tom_portfolio$date), rf = tom_portfolio$rf_ret),
      risk_state  = tibble::tibble(key = as.Date(rsc_portfolio$date), rf = rsc_portfolio$rf_daily),
      avoid_worst = tibble::tibble(key = as.Date(aw_daily_rf$date), rf = aw_daily_rf$rf_ret),
      cmr_conditioned = tibble::tibble(
        key = as.Date(daily_native[["cmr_conditioned"]][["date"]]),
        rf  = daily_native[["cmr_conditioned"]][["rf_ret"]]
      )
    )
  )
}

#' Excess-return series for one column, via the return-basis registry (#937)
#'
#' Returns a vector the same length as `r`. A "total"/"blend" observation with
#' no matching rf (or cash weight) is set to NA and COUNTED in a warning --
#' never 0-filled (fail-loud-not-null.md).
#' @noRd
.strat_excess_one <- function(r, key, rf_tbl, label, cash_weight = NULL) {
  basis <- hd_return_basis_of(label)
  n <- length(r)
  if (identical(basis, "total") || identical(basis, "blend")) {
    if (is.null(rf_tbl) || (identical(basis, "blend") && is.null(cash_weight))) {
      cli::cli_abort(c(
        "x" = "{.val {label}} is {basis}-basis but no rf series{if (identical(basis, 'blend')) ' / cash weight' else ''} was supplied to strat_corr_augment.",
        "i" = "Add it to {.fn .strat_rf_sources} (R/plan_strategy_correlation.R)."
      ))
    }
    rf   <- rf_tbl$rf[match(key, rf_tbl$key)]
    cw_na <- if (identical(basis, "blend")) is.na(cash_weight) else FALSE
    miss <- is.na(rf) | cw_na
    drop <- !is.na(r) & miss
    if (any(drop)) {
      cli::cli_warn(c("!" = "{label}: dropped {sum(drop)} of {sum(!is.na(r))} observation{?s} with no matching rf / cash weight in strat_corr_augment."))
    }
    keep <- !is.na(r) & !miss
    out  <- rep(NA_real_, n)
    out[keep] <- hd_excess_returns(
      r[keep], rf[keep], label,
      cash_weight = if (identical(basis, "blend")) cash_weight[keep] else NULL
    )
    return(out)
  }
  hd_excess_returns(r, rep(0, n), label)
}

#' Put every strat_returns_wide column on the EXCESS basis (#937, refs #919)
#'
#' The Sharpe panel in strat_corr_augment must compare like with like: rf is
#' deducted iff a series is a TOTAL return, only on the cash weight for a
#' BLEND, and not at all for a dollar-neutral EXCESS spread -- all decided by
#' \code{historicaldata::hd_return_basis()}, the single home of that
#' classification. Daily-native columns (the five daily strategies and CMR
#' Conditioned) have rf deducted at their native DAILY frequency and are THEN
#' compounded to monthly by \code{.resample_daily_to_monthly()} (same
#' min_days rule as strat_returns_wide), so the monthly excess is the
#' compounded daily excess; monthly-native columns are adjusted per `ym`.
#'
#' @param wide strat_returns_wide (a `ym` column plus one column per code_name).
#' @param cols code_names to convert.
#' @param label_map Named character vector code_name -> leaderboard label
#'   (the registry key). A column absent from it aborts.
#' @param daily_native strat_returns_daily_native (list of tibbles `date`,
#'   `ret`, optional `cash_weight`).
#' @param rf_src Output of \code{.strat_rf_sources()}.
#' @return `wide` with the `cols` columns replaced by excess returns (NA where
#'   rf was unavailable for a total/blend observation).
#' @noRd
.strat_excess_wide <- function(wide, cols, label_map, daily_native, rf_src,
                               min_days = 15L) {
  unmapped <- setdiff(cols, names(label_map))
  if (length(unmapped) > 0L) {
    cli::cli_abort(c(
      "x" = "{length(unmapped)} strategy code_name{?s} ha{?s/ve} no label for the return-basis registry: {.val {unmapped}}.",
      "i" = "Add the code_name -> leaderboard label mapping to name_map in strat_corr_augment; the label must be registered in {.fn hd_return_basis}."
    ))
  }
  for (col in cols) {
    label <- unname(label_map[[col]])
    if (col %in% names(daily_native)) {
      d  <- daily_native[[col]]
      ex <- .strat_excess_one(d$ret, as.Date(d$date), rf_src$daily[[col]], label,
                              cash_weight = d[["cash_weight"]])
      mo <- .resample_daily_to_monthly(d$date, ex, min_days = min_days, label = col)
      wide[[col]] <- mo$ret[match(wide$ym, mo$ym)]
    } else {
      wide[[col]] <- .strat_excess_one(wide[[col]], wide$ym, rf_src$monthly[[col]], label)
    }
  }
  wide
}

plan_strategy_correlation <- function() {
  list(

    # ── Return series registry ─────────────────────────────────────────────────
    # Collects all per-strategy monthly return vectors into one tibble aligned on
    # date. Uses inner_join so only common dates are kept.
    # Each strategy contributes a column named by code_name.
    #
    # NOTE: port_returns already inner-joins the four core monthly strategies
    # (stk_max, stk_drif, fac_max, fac_drif); we start from there and augment with
    # any additional monthly strategies (ltr_portfolio). Daily-frequency strategies
    # (avoid_worst, risk_state) are deliberately excluded — mixing daily and monthly
    # series into a single monthly correlation matrix would require aggregation that
    # introduces the look-ahead bias described in #215. Daily-only strategies can be
    # included in a future target that aligns at daily frequency.
    targets::tar_target(strat_returns_aligned, {
      library(dplyr)

      # Core four strategies already aligned in port_returns.
      # Columns: ym, stk_max, stk_drif, fac_max, fac_drif, rf_ret, date
      # NOTE: port_returns\ is a synthetic ym-15 anchor (paste0(ym, "-15")),
      # while ltr_portfolio\ is the actual trading date from the parquet.
      # Joining on raw date produces an empty or near-empty result (#147/#215).
      # Fix: derive ym from both sides and join on ym; use port_returns\ as
      # the canonical date column.
      base_all <- port_returns |>
        select(ym, date, stk_max, stk_drif, fac_max, fac_drif)
      base <- base_all |>
        filter(!is.na(stk_max), !is.na(stk_drif),
               !is.na(fac_max), !is.na(fac_drif))

      # #657: report (not change) the months the complete-case filter removes.
      .inform_family_na_drop(base_all$ym, base$ym)

      # LTR momentum: derive ym for stable join key
      ltr_col <- ltr_portfolio |>
        filter(!is.na(port_ret)) |>
        mutate(ym = format(as.Date(date), "%Y-%m")) |>
        select(ym, ltr = port_ret)

      # #657 fail-loud-not-null.md Pattern 4: make a future truncation of
      # this inner_join observable. See .warn_ltr_join_gap()'s roxygen above
      # for why (LATENT per audits/inner_join_audit_2026-09-24.md -- 0 months
      # dropped today, but this feeds the published k_eff_family column).
      .warn_ltr_join_gap(base$ym, ltr_col$ym)

      # Inner-join on ym (stable month key, not date) then drop ym
      aligned <- base |>
        inner_join(ltr_col, by = "ym") |>
        select(-ym) |>
        arrange(date)

      aligned
    }),

    # ── Correlation matrix (the strat_corr_matrix CONTRACT) ───────────────────
    # Square base R matrix. See CONTRACT comment at top of file.
    targets::tar_target(strat_corr_matrix, {

      ret_tbl <- strat_returns_aligned
      strat_cols <- c("stk_max", "stk_drif", "fac_max", "fac_drif", "ltr")

      # Drop any strategy with fewer than CORR_MIN_OBS non-NA observations
      enough_obs <- vapply(
        strat_cols,
        function(col) sum(!is.na(ret_tbl[[col]])) >= CORR_MIN_OBS,
        logical(1L)
      )
      strat_cols <- strat_cols[enough_obs]

      if (length(strat_cols) < 2L) {
        cli::cli_abort(c(
          "x" = "Need at least 2 strategies with >= {CORR_MIN_OBS} observations to compute correlation.",
          "i" = "Got {length(strat_cols)} qualifying strategies."
        ))
      }

      ret_mat <- ret_tbl |>
        select(all_of(strat_cols)) |>
        filter(if_all(everything(), ~ !is.na(.x))) |>
        as.matrix()

      cor_mat <- cor(ret_mat, use = "pairwise.complete.obs")

      # Ensure names are code_names (already set via column names)
      rownames(cor_mat) <- strat_cols
      colnames(cor_mat) <- strat_cols

      cor_mat
    }),

    # ── Augmentation: correlation_max, redundant flag, incremental Sharpe ─────
    # Returns a tibble keyed by the leaderboard strategy label (short_name) so
    # plan_leaderboard can left_join by "strategy" (which uses short/display names).
    #
    # Widened from the original 5-strategy family (stk_max/stk_drif/fac_max/
    # fac_drif/ltr, via strat_corr_matrix/strat_returns_aligned) to the same
    # 16-strategy STRAT_RETURNS_WIDE_CODES scope as strat_corr_matrix_leaderboard
    # (#728 items 1+2, #733) -- see docs/leaderboard.qmd's Rankings table,
    # Redundant/Incremental Sharpe columns. Before this widening, 12 of 17
    # leaderboard strategies showed "not computed" for both columns purely
    # because plan_strategy_correlation.R had not yet been pointed at the
    # wider matrix, even though that matrix (and the k_eff_leaderboard/
    # deflated_sharpe it feeds via strat_keff_vertox_leaderboard,
    # R/plan_leaderboard.R's strat_deflated_sharpe) already covers 16 of 17.
    #
    # Verified suitable before widening (not assumed): strat_returns_wide is
    # entirely a MONTHLY `ym` spine (the five daily-frequency strategies are
    # already resampled onto it by .resample_daily_to_monthly() -- see that
    # target's own comment), so periods_per_year = 12L below is correct for
    # every one of the 16 columns, unlike a naive mix of native frequencies.
    # A live-store check (2026, docs/_targets) found 193 rows with non-NA
    # data across all 16 STRAT_RETURNS_WIDE_CODES columns simultaneously,
    # when Factor MAX/Factor DRIF were still cut to port_returns' stock
    # window. Since #937 those columns carry their own full history, so the
    # complete-case window is bounded by the shortest-history strategy that
    # remains (Stock DRIF / XGB DRIF / OLMAR-1, ~195 months), which is applied
    # HERE, visibly, by the full_rets filter below -- not by truncating the
    # source columns. A shared common window (not
    # each strategy's own full individual history, unlike
    # strat_deflated_sharpe's naive_sharpe) is deliberate here: comparing two
    # strategies' Sharpe to decide which is "better" for the redundancy flag
    # is only valid if both are measured over the SAME dates.
    targets::tar_target(strat_corr_augment, {
      library(dplyr)

      # Map from code_name to the leaderboard display label. Matches the
      # SAME code_name -> label vocabulary as col_map_monthly/col_map_daily
      # in R/plan_leaderboard.R's strat_deflated_sharpe target, so a
      # strategy's Redundant/Incremental Sharpe badge and its Rigour badge
      # never disagree about which strategy a code_name refers to. (Not
      # reused from plan_strategy_names.R's strategy_names target: that
      # table's code_name vocabulary -- "drif", "rsc", "ev_ebit", "mf_tsm",
      # "olmar" -- is a DIFFERENT, pre-existing convention from
      # STRAT_RETURNS_WIDE_CODES's, an inconsistency out of scope to unify
      # here.)
      # (#937: now read from the shared STRAT_CODE_LABELS constant -- the same
      # map strat_returns_wide_excess uses -- instead of a second typed copy.)
      name_map <- tibble::tibble(
        code_name      = names(STRAT_CODE_LABELS),
        strategy_label = unname(STRAT_CODE_LABELS)
      )

      strat_cols <- rownames(strat_corr_matrix_leaderboard)
      n_strat <- length(strat_cols)

      # ── EXCESS basis (#937, refs #919) ─────────────────────────────────────
      # strat_returns_wide mixes TOTAL (Value HML, Managed Futures, OLMAR-1,
      # TOM, Risk State, Avoid Worst), EXCESS and BLEND (CMR Conditioned)
      # columns; annualise_returns() below applies no rf, so a total column
      # would carry its cash component into its Sharpe and flatter the
      # incremental-Sharpe / redundant flag. Every column goes through
      # hd_excess_returns() (via .strat_excess_wide()) using its registered
      # label -- name_map above is the code_name -> label mapping (same
      # vocabulary as col_map_monthly/col_map_daily in R/plan_leaderboard.R);
      # an unmapped column aborts. Correlations (strat_corr_matrix_leaderboard)
      # are unchanged. Sharpe CONVENTION is unchanged: annualise_returns() =
      # geometric CAGR / vol on a shared complete-case monthly window; rows
      # with no rf for a total/blend column are dropped and counted (warning),
      # never 0-filled.
      excess_wide <- .strat_excess_wide(
        strat_returns_wide, strat_cols,
        label_map    = stats::setNames(name_map$strategy_label, name_map$code_name),
        daily_native = strat_returns_daily_native,
        rf_src       = .strat_rf_sources(
          ev_portfolios, mf_portfolios, olmar_portfolio, tom_portfolio,
          rsc_portfolio, aw_daily_rf, strat_returns_daily_native
        )
      )

      # ── Full-period Sharpe per strategy, on a SHARED complete-case window ──
      full_rets <- excess_wide |>
        select(all_of(strat_cols)) |>
        filter(if_all(everything(), ~ !is.na(.x)))

      # fail-loud-not-null.md: a row that cannot be checked must abort, not
      # silently produce all-NA sharpe_full/incremental_sharpe values.
      if (nrow(full_rets) < 2L) {
        cli::cli_abort(c(
          "x" = paste0(
            "Only ", nrow(full_rets), " row(s) of strat_returns_wide have ",
            "non-NA data for all ", n_strat, " widened correlation strategies."
          ),
          "i" = paste0(
            "strat_corr_augment (Redundant/Incremental Sharpe) needs a shared ",
            "common window across: ", paste(strat_cols, collapse = ", "), "."
          ),
          "i" = "Check strat_returns_wide (R/plan_strategy_correlation.R) for a strategy whose history no longer overlaps the others."
        ))
      }

      sharpe_full <- vapply(strat_cols, function(col) {
        r <- full_rets[[col]]
        r <- r[!is.na(r)]
        if (length(r) < 2L) return(NA_real_)
        ann <- annualise_returns(r, periods_per_year = 12L)
        ann$sharpe
      }, numeric(1L))
      names(sharpe_full) <- strat_cols

      # ── correlation_max: max |r| with any OTHER strategy ─────────────────
      corr_max <- vapply(strat_cols, function(s) {
        others <- setdiff(strat_cols, s)
        max(abs(strat_corr_matrix_leaderboard[s, others]))
      }, numeric(1L))
      names(corr_max) <- strat_cols

      # ── redundant flag: |r| >= REDUNDANCY_THRESH with a higher-Sharpe peer ──
      redundant <- vapply(strat_cols, function(s) {
        peers <- setdiff(strat_cols, s)
        any(vapply(peers, function(p) {
          high_corr <- abs(strat_corr_matrix_leaderboard[s, p]) >= REDUNDANCY_THRESH
          better    <- !is.na(sharpe_full[[p]]) && !is.na(sharpe_full[[s]]) &&
                       sharpe_full[[p]] > sharpe_full[[s]]
          high_corr && better
        }, logical(1L)))
      }, logical(1L))
      names(redundant) <- strat_cols

      # ── incremental Sharpe: Sharpe(all N) − Sharpe(all N minus this one) ──
      #
      # Definition: each strategy receives an equal weight (1/N). The portfolio
      # is formed from the full-period aligned return matrix. Incremental Sharpe
      # measures how much the equal-weight portfolio Sharpe changes when the
      # strategy is included vs excluded.
      #
      # Positive incremental Sharpe → strategy improves the portfolio.
      # Negative incremental Sharpe → portfolio is better without it.
      #
      # Uses annualise_returns() (from utils_metrics.R) for consistency with the
      # rest of the leaderboard (geometric CAGR / annualised vol).
      ret_mat <- as.matrix(full_rets[, strat_cols])

      sharpe_ew <- function(ret_matrix) {
        n_col <- ncol(ret_matrix)
        if (n_col < 1L) return(NA_real_)
        w <- rep(1 / n_col, n_col)
        port_ret <- as.numeric(ret_matrix %*% w)
        ann <- annualise_returns(port_ret, periods_per_year = 12L)
        ann$sharpe
      }

      sharpe_all <- sharpe_ew(ret_mat)

      incr_sharpe <- vapply(strat_cols, function(s) {
        excluded <- setdiff(strat_cols, s)
        if (length(excluded) < 1L) return(NA_real_)
        sharpe_excl <- sharpe_ew(ret_mat[, excluded, drop = FALSE])
        sharpe_all - sharpe_excl
      }, numeric(1L))
      names(incr_sharpe) <- strat_cols

      # ── Assemble result tibble ─────────────────────────────────────────────
      result <- tibble::tibble(
        code_name         = strat_cols,
        correlation_max   = round(corr_max,    3L),
        redundant         = redundant,
        incremental_sharpe = round(incr_sharpe, 3L)
      ) |>
        left_join(name_map, by = "code_name") |>
        # Expose by both code_name (for programmatic use) and strategy_label (for
        # leaderboard join)
        select(code_name, strategy_label, correlation_max, redundant, incremental_sharpe)

      # fail-loud-not-null.md: an un-mapped code_name must abort, not
      # silently produce an NA strategy_label that then fails to join onto
      # the leaderboard by "strategy" (indistinguishable from "outside the
      # correlation universe").
      if (anyNA(result$strategy_label)) {
        unmapped <- result$code_name[is.na(result$strategy_label)]
        cli::cli_abort(c(
          "x" = paste0(
            length(unmapped), " strategy code_name(s) in strat_corr_matrix_leaderboard ",
            "have no entry in strat_corr_augment's name_map: ", paste(unmapped, collapse = ", "), "."
          ),
          "i" = paste0(
            "Add the missing code_name -> display label mapping to name_map above -- it ",
            "must match col_map_monthly/col_map_daily in R/plan_leaderboard.R's ",
            "strat_deflated_sharpe target."
          )
        ))
      }

      result
    }),

    # ── Daily-native return series for the five daily strategies (#733) ──────
    # Kept SEPARATE from strat_returns_wide's monthly `ym` spine because
    # strat_deflated_sharpe (R/plan_leaderboard.R) needs each daily
    # strategy's return series at its OWN native frequency (ann_factor =
    # 252) to compute naive_sharpe/deflated_sharpe consistently with the
    # figures already published elsewhere on the leaderboard for these rows
    # (STRATEGY_OBS_ANN_FACTOR) -- resampling to monthly BEFORE computing
    # deflated_sharpe would shrink T_obs and change the statistic's
    # properties for no reason; only the CORRELATION matrix (which needs a
    # common spine across strategies of different native frequency) is
    # built from the monthly-RESAMPLED version, via .resample_daily_to_monthly()
    # in strat_returns_wide below.
    #
    # Returns a plain named list (not a joined tibble): each strategy's
    # dates generally do NOT align 1:1 with any other's (different trading
    # calendars, different history start dates), so there is no shared
    # `date` spine to join onto here -- unlike the monthly `ym` parts below,
    # which share a coarser key. Each element is a tibble with `date` and
    # `ret` columns.
    #
    # Source selection per strategy (matches R/plan_leaderboard.R's
    # .norm_cmr()/.norm_olmar()/.norm_tom()/.norm_rsc()/.norm_aw() so the
    # series feeding K_eff is the SAME series the leaderboard's own row is
    # scored on, not a lookalike):
    #   cmr:         the lookback chosen PRE-OOS by cmr_selection$chosen
    #                (S41/#910 item 1, #917; R/plan_commodities_mean_
    #                reversion.R's .cmr_select_pre_oos_lookback()) -- the
    #                SAME target .norm_cmr() reads, not a re-derivation.
    #   olmar_1:     olmar_portfolio$net_ret (R/plan_olmar.R).
    #   tom:         tom_portfolio$ret_net (R/plan_turn_of_month.R).
    #   risk_state:  rsc_portfolio$ret_strategy -- the SPY_overlay series
    #                (R/plan_risk_state.R; .norm_rsc() filters rsc_metrics
    #                to this same variant).
    #   avoid_worst: aw_practical_backtest$ret_strategy -- the VIX-triggered
    #                protection strategy's OWN daily returns
    #                (R/plan_avoid_worst.R; matches .norm_aw()'s source,
    #                aw_strategy_metrics, both keyed off ret_strategy).
    #                Previously (#813 follow-up) this replicated aw_metrics'
    #                "Remove 10 Worst" hindsight scenario -- plain SPY
    #                buy-and-hold with its worst 10 days deleted after the
    #                fact -- which fed K_eff/deflated Sharpe/SSR/cost
    #                sensitivity for a series the leaderboard never actually
    #                held.
    targets::tar_target(strat_returns_daily_native, {
      library(dplyr)

      best_lookback <- cmr_selection$chosen
      cmr_source <- switch(best_lookback,
        "1m" = cmr_returns_1m,
        "3m" = cmr_returns_3m,
        "6m" = cmr_returns_6m,
        cli::cli_abort(c(
          "x" = "Unrecognised CMR lookback {.val {best_lookback}} from cmr_selection.",
          "i" = "Expected one of '1m', '3m', '6m' (R/plan_commodities_mean_reversion.R)."
        ))
      )
      cmr_daily <- cmr_source |>
        transmute(date = as.Date(date), ret = strategy_ret)

      # #751 (owner decision 2026-09-24): same pre-OOS selection pattern as
      # cmr_daily above, but reading cmr_selection_conditioned$chosen --
      # ITS OWN pre-OOS pick (which lookback wins conditioned may differ
      # from which wins unconditioned, S41/#910 item 1, #917) -- so the
      # series feeding K_eff/deflated Sharpe for "CMR Conditioned" is the
      # SAME one .norm_cmr_conditioned() (R/plan_leaderboard.R) selects for
      # that leaderboard row, not a lookalike. net_ret_conditioned (not
      # net_ret) is the CONDITIONED column -- see R/plan_commodities_mean_
      # reversion.R's cmr_metrics_*_conditioned targets for the same rename
      # rationale.
      best_lookback_conditioned <- cmr_selection_conditioned$chosen
      cmr_conditioned_source <- switch(best_lookback_conditioned,
        "1m" = cmr_portfolio_1m_conditioned,
        "3m" = cmr_portfolio_3m_conditioned,
        "6m" = cmr_portfolio_6m_conditioned,
        cli::cli_abort(c(
          "x" = "Unrecognised CMR lookback {.val {best_lookback_conditioned}} from cmr_selection_conditioned.",
          "i" = "Expected one of '1m', '3m', '6m' (R/plan_commodities_mean_reversion.R)."
        ))
      )
      cmr_conditioned_daily <- cmr_conditioned_source |>
        # cash_weight / rf_ret (#919, "blend" basis): carried with the series
        # so strat_deflated_sharpe can form the SAME excess series as the
        # leaderboard path (net_ret_conditioned - cash_weight * rf_ret).
        # Extra columns are ignored by every other consumer (they read
        # $date / $ret only).
        transmute(date = as.Date(date), ret = net_ret_conditioned,
                  cash_weight = cash_weight, rf_ret = rf_ret)

      olmar_daily <- olmar_portfolio |>
        transmute(date = as.Date(date), ret = net_ret)

      tom_daily <- tom_portfolio |>
        transmute(date = as.Date(date), ret = ret_net)

      risk_state_daily <- rsc_portfolio |>
        transmute(date = as.Date(date), ret = ret_strategy)

      # Avoid Worst (#813 follow-up): the VIX-triggered protection
      # strategy's OWN daily returns (aw_practical_backtest$ret_strategy),
      # never aw_metrics' SPY-minus-worst-10-days hindsight scenario -- see
      # this target's header comment above.
      avoid_worst_daily <- aw_practical_backtest |>
        filter(!is.na(ret_strategy)) |>
        transmute(date = as.Date(date), ret = ret_strategy)

      list(
        cmr             = cmr_daily,
        cmr_conditioned = cmr_conditioned_daily,
        olmar_1         = olmar_daily,
        tom             = tom_daily,
        risk_state      = risk_state_daily,
        avoid_worst     = avoid_worst_daily
      )
    }),

    # ── Leaderboard-wide return alignment (#728 items 1+2, widened by #733) ──
    # Widens strat_returns_aligned's scope from 5 strategies to the 16 named
    # in STRAT_RETURNS_WIDE_CODES above. Deliberately uses full_join (spine =
    # union of every ym across all sources), NOT inner_join: an inner_join
    # across N series lets any one series' shorter history truncate every
    # other series to its overlap window -- the forbidden pattern in
    # .claude/rules/fail-loud-not-null.md ("One series' gap silently deletes
    # the period for all of them"). NA cells here are real (a strategy has
    # no return that month) and are handled downstream by
    # .build_wide_corr_matrix()'s pairwise-complete correlation, not by
    # dropping rows.
    #
    # #733: the five daily-frequency parts are built by resampling
    # strat_returns_daily_native's native series to monthly via
    # .resample_daily_to_monthly() (compounding, with partial months
    # excluded and reported -- see that function's roxygen) so they can
    # join the SAME `ym` spine as the 11 already-monthly parts below.
    targets::tar_target(strat_returns_wide, {
      library(dplyr)

      # #937 (refs #919): Stock MAX, Factor MAX and Factor DRIF enter through
      # their OWN full-length portfolio series (the same objects the
      # leaderboard's Full-Period rows are scored on), NOT through
      # port_returns. port_returns' monthly spine is bounded to the overlap of
      # the two STOCK series (R/plan_portfolio_opt.R) -- right for the
      # covariance/PSO/optimiser code that needs a common window, wrong here:
      # it cut Factor MAX 740 -> 193 months, Factor DRIF 691 -> 193 and Stock
      # MAX 255 -> 195, so strat_deflated_sharpe scored a different window
      # from the leaderboard row it sits beside. Consumers that need a common
      # window restrict it themselves, visibly (strat_corr_augment's
      # complete-case full_rets; .build_wide_corr_matrix is pairwise).
      # Stock DRIF is deliberately still read from port_returns: its own
      # series defines the spine start and ends with the spine, so it is not
      # truncated (checked on the store: 195 months either way).
      stk_max_col <- stk_max_portfolio |>
        filter(!is.na(port_ret)) |>
        select(ym, stk_max = port_ret)
      stk_drif_col <- port_returns |>
        filter(!is.na(stk_drif)) |>
        select(ym, stk_drif)
      fac_max_col <- fm_portfolio |>
        filter(!is.na(portfolio_ret)) |>
        select(ym, fac_max = portfolio_ret)
      fac_drif_col <- drif_portfolio |>
        filter(!is.na(portfolio_ret)) |>
        select(ym, fac_drif = portfolio_ret)

      # LTR: same ym-from-date derivation as strat_returns_aligned above.
      ltr_col <- ltr_portfolio |>
        filter(!is.na(port_ret)) |>
        mutate(ym = format(as.Date(date), "%Y-%m")) |>
        select(ym, ltr = port_ret)

      # XGB DRIF: xgb_drif_portfolio already carries ym (R/plan_xgb_signal.R
      # derives it from stk_monthly, same convention as port_returns).
      xgb_col <- xgb_drif_portfolio |>
        filter(!is.na(port_ret)) |>
        select(ym, xgb_drif = port_ret)

      # Mom Pre-Peak / Post-Peak / 12-2: returns tables key on exec_date
      # (the trade's actual execution date), not ym -- see
      # .mom_prepeak_compute_returns() in R/plan_mom_prepeak.R.
      mom_prepeak_col <- mom_prepeak_returns |>
        filter(!is.na(ret_ls)) |>
        mutate(ym = format(as.Date(exec_date), "%Y-%m")) |>
        select(ym, mom_prepeak = ret_ls)

      mom_postpeak_col <- mom_postpeak_returns |>
        filter(!is.na(ret_ls)) |>
        mutate(ym = format(as.Date(exec_date), "%Y-%m")) |>
        select(ym, mom_postpeak = ret_ls)

      mom_combined_col <- mom_combined_returns |>
        filter(!is.na(ret_ls)) |>
        mutate(ym = format(as.Date(exec_date), "%Y-%m")) |>
        select(ym, mom_combined = ret_ls)

      # Value (HML): ev_portfolios$ret_value_hml, keyed on date (R/plan_ev_ebit.R).
      value_hml_col <- ev_portfolios |>
        filter(!is.na(ret_value_hml)) |>
        mutate(ym = format(as.Date(date), "%Y-%m")) |>
        select(ym, value_hml = ret_value_hml)

      # Managed Futures: mf_portfolios$ret_ls (the canonical long-short MOP
      # 2012 series -- see mf_underperformance_periods's own comment,
      # R/plan_managed_futures.R), keyed on date.
      managed_futures_col <- mf_portfolios |>
        filter(!is.na(ret_ls)) |>
        mutate(ym = format(as.Date(date), "%Y-%m")) |>
        select(ym, managed_futures = ret_ls)

      # #733: monthly-resample each daily-native series and rename its
      # `ret` column to the strategy's code_name so it can enter
      # .full_join_return_spine() alongside the already-monthly parts
      # above. label = names(strat_returns_daily_native) so
      # .resample_daily_to_monthly()'s cli_inform() exclusion messages
      # name the actual strategy, not a generic placeholder.
      #
      # Base-R column rename (names<-), NOT dplyr::rename(!!nm := ret):
      # targets' tidy_eval feature (tar_option_get("tidy_eval"), default
      # TRUE) eagerly unquotes any `!!` found ANYWHERE in a target's command
      # body at PLAN-DEFINITION time (rlang::expr()'s AST walk does not
      # respect the enclosing function(nm) {...} closure's scope -- `nm` is
      # only bound at lapply()'s RUN time, so plan-definition-time unquoting
      # fails with "object 'nm' not found", confirmed via
      # targets:::tar_tidy_eval() -> rlang::expr() -> enexpr() in this
      # target's own call stack). base::names<-() has no unquoting syntax
      # for tidy_eval to misfire on.
      daily_monthly_cols <- lapply(names(strat_returns_daily_native), function(nm) {
        d <- strat_returns_daily_native[[nm]]
        out <- .resample_daily_to_monthly(d$date, d$ret, min_days = 15L, label = nm)
        names(out)[names(out) == "ret"] <- nm
        out
      })

      parts <- c(
        list(
          stk_max_col, stk_drif_col, fac_max_col, fac_drif_col,
          ltr_col, xgb_col, mom_prepeak_col, mom_postpeak_col,
          mom_combined_col, value_hml_col, managed_futures_col
        ),
        daily_monthly_cols
      )

      .full_join_return_spine(parts) |>
        arrange(ym)
    }),

    # ── strat_returns_wide on the GROSS-of-internal-cost basis (#567) ───────
    # The leaderboard cost pass deducts its own measured-turnover cost, so it
    # must start from the series before each strategy's internal cost; see
    # build_strat_returns_gross_wide(). cmr uses the lookback chosen PRE-OOS
    # (cmr_selection$chosen), the same pick strat_returns_daily_native uses.
    targets::tar_target(strat_returns_gross_wide, {
      cmr_gross_port <- switch(cmr_selection$chosen,
        "1m" = cmr_portfolio_1m,
        "3m" = cmr_portfolio_3m,
        "6m" = cmr_portfolio_6m,
        cli::cli_abort(c(
          "x" = "Unrecognised CMR lookback {.val {cmr_selection$chosen}} from cmr_selection.",
          "i" = "Expected one of '1m', '3m', '6m' (R/plan_commodities_mean_reversion.R)."
        ))
      )
      cmr_cond_gross_port <- switch(cmr_selection_conditioned$chosen,
        "1m" = cmr_portfolio_1m_conditioned,
        "3m" = cmr_portfolio_3m_conditioned,
        "6m" = cmr_portfolio_6m_conditioned,
        cli::cli_abort(c(
          "x" = "Unrecognised CMR lookback {.val {cmr_selection_conditioned$chosen}} from cmr_selection_conditioned.",
          "i" = "Expected one of '1m', '3m', '6m' (R/plan_commodities_mean_reversion.R)."
        ))
      )
      build_strat_returns_gross_wide(
        ltr_portfolio = ltr_portfolio,
        mom_returns = list(
          mom_prepeak = mom_prepeak_returns,
          mom_postpeak = mom_postpeak_returns,
          mom_combined = mom_combined_returns
        ),
        ev_portfolios = ev_portfolios,
        mf_portfolios = mf_portfolios, mf_params = mf_params,
        cmr_port = cmr_gross_port, cmr_conditioned_port = cmr_cond_gross_port,
        olmar_portfolio = olmar_portfolio,
        tom_portfolio = tom_portfolio, rsc_portfolio = rsc_portfolio
      )
    }),

    # ── strat_returns_wide on the EXCESS basis (#937, refs #919) ─────────────
    # strat_returns_wide mixes TOTAL (Value HML, Managed Futures, OLMAR-1, TOM,
    # Risk State, Avoid Worst), EXCESS and BLEND (CMR Conditioned) columns. Any
    # statistic that is a Sharpe (or built from one) must be computed on the
    # excess basis: this puts every column there through the return-basis
    # registry (hd_return_basis()) via .strat_excess_wide() -- the SAME routine
    # and rf sources strat_corr_augment uses -- so the leaderboard's Sharpe
    # Stability Ratio (SSR) reads it instead of the raw table. Rows with no rf
    # for a total/blend column are NA and counted in a warning, never 0-filled.
    targets::tar_target(strat_returns_wide_excess, {
      .strat_excess_wide(
        strat_returns_wide, STRAT_RETURNS_WIDE_CODES,
        label_map    = STRAT_CODE_LABELS,
        daily_native = strat_returns_daily_native,
        rf_src       = .strat_rf_sources(
          ev_portfolios, mf_portfolios, olmar_portfolio, tom_portfolio,
          rsc_portfolio, aw_daily_rf, strat_returns_daily_native
        )
      )
    }),

    # ── Leaderboard-wide correlation matrix (#728 item 2 CONTRACT) ───────────
    # Same shape as strat_corr_matrix above (square, symmetric, unit
    # diagonal, code_name row/colnames) but scoped to
    # STRAT_RETURNS_WIDE_CODES instead of the 5-strategy family, and built
    # via .build_wide_corr_matrix() (pairwise-complete, NOT complete-case).
    targets::tar_target(strat_corr_matrix_leaderboard, {
      .build_wide_corr_matrix(
        strat_returns_wide, STRAT_RETURNS_WIDE_CODES, min_obs = CORR_MIN_OBS
      )
    }),

    # ── Leaderboard-wide Vertox K_eff (#728 items 1+2) ────────────────────────
    # Distinct from strat_keff_vertox (family-scoped, 5 strategies) above --
    # this is the number surfaced on the leaderboard as `k_eff_leaderboard`
    # (R/plan_leaderboard.R's strat_deflated_sharpe), named apart from the
    # family-scoped `k_eff_family` so no consumer can confuse "effective
    # tests within one family" with "effective tests across the whole
    # leaderboard" (#728's core finding). seed = 160 matches
    # strat_keff_vertox above for reproducibility (issue #160).
    targets::tar_target(strat_keff_vertox_leaderboard, {
      hd_strat_keff_vertox(
        strat_corr_matrix_leaderboard, n_sim = 20000L, seed = 160L
      )
    })
  )
}
