---
paths:
  - "R/plan_*backtest*.R"
  - "R/plan_*qa*.R"
  - "R/tar_plans/plan_*.R"
---
# Rule: Backtest Robustness (Parameter Sensitivity & Regime Testing)

## When This Applies
Any project that backtests a trading strategy, betting model, or signal.

## CRITICAL: Reject Sharp Peaks, Require Plateaus

A strategy that only works at one "perfect" parameter setting is overfit.
Robust strategies work across a **broad region** of parameter space.

## Mandatory Checks

### 1. Parameter Sensitivity Sweep

Every backtest pipeline with tunable parameters MUST include a
`qa_parameter_robustness` target that varies each key param ±20%
and measures Sharpe/ROI degradation.

```r
tar_target(qa_parameter_robustness, {
  # For each tunable parameter, evaluate at -20%, base, +20%
  param_grid <- expand.grid(
    min_edge = c(0.024, 0.03, 0.036),
    rho = c(-0.156, -0.13, -0.104)
  )

  results <- purrr::pmap_dfr(param_grid, function(...) {
    params <- list(...)
    pnl <- run_backtest_with_params(params)
    tibble::tibble(!!!params, roi = pnl$roi, sharpe = pnl$sharpe)
  })

  # FAIL if Sharpe drops >50% at any ±20% perturbation
  base_sharpe <- results$sharpe[results$min_edge == 0.03 & results$rho == -0.13]
  worst_sharpe <- min(results$sharpe)
  ratio <- worst_sharpe / base_sharpe

  if (!is.na(ratio) && ratio < 0.5) {
    cli::cli_warn(c(
      "!" = "Parameter sensitivity: Sharpe drops {round((1-ratio)*100)}% at ±20%",
      "i" = "Strategy may be overfit to specific parameters"
    ))
  }

  results
}, cue = tar_cue(mode = "always"))
```

### 1b. Dense Parameter-Neighbourhood Plateau Check (S39, #849)

The ±20% two-point sweep above catches gross overfitting cheaply, but a
parameter can pass it while still being an isolated peak: two endpoints
cannot see a "wobbly" neighbourhood, and ±20% is not dense enough to match
Bollinger's stated practice ("if a 20-day moving average works but 16, 17,
18, 19, 21, 22, 23 and 24 don't produce broadly similar behaviour, the
system gets thrown out. He doesn't optimise it.").

For any strategy with a **small, interpretable parameter set**, sweep a
dense neighbourhood of the primary tunable integer parameter(s) — the
immediate ±4 integers around the production value (8 neighbours), or an
equivalent fine-grained grid for a continuous parameter — via
`historicaldata::hd_param_neighbourhood()`. It asserts, across the WHOLE
neighbourhood, both (a) no single neighbour retains less than 50% of the
centre's metric, and (b) the neighbourhood's coefficient of variation does
not exceed 0.30 (the function's roxygen derives both thresholds).

**Consequence: hard abort by default**, not a warning. A strategy whose
dense neighbourhood is a `"peak"` is discarded, not hand-tuned toward the
best-performing single value. The only path to ship one anyway is an
explicit, documented human override (Class C,
`human-in-the-loop-decision-points`) via `HD_S39_ACKNOWLEDGED_PEAKS`
(`R/plan_qa_gates.R`). An `"indeterminate"` verdict (too few neighbours
evaluated, or a missing metric) is never treated as a pass.

**Current coverage (status per candidate; read a verdict from its target,
never from this file).** The gate's existence is not coverage: only a strategy
marked "wired" is checked.

| Candidate (integer lookback) | Status | Notes |
|---|---|---|
| OLMAR-1, `window` | **wired** | `qa_olmar_window_neighbourhood`, via `compute_olmar_window_neighbourhood_sharpes()` (re-runs `olmar_backtest()`). |
| Managed Futures, `lookback = 12L` | **not yet wired (centre check failed)** | A re-run function exists (`.mf_variant_portfolio()`, `R/plan_managed_futures.R`), but its centre run (lookback 12) gives Sharpe 0.4535 against the published `mf_metrics` 0.477: the helper keeps the 13 warm-up months that production drops (their signal is NA). Wiring waits for a helper that reproduces the published row to 0.0005. No verdict is recorded here and no parameter changes (`resulting-prohibition`). |
| Commodity momentum, `lookback = 12` | **not yet wired** | Candidate for a later PR: `build_commodity_signals()` plus `backtest_commodity_momentum()` (`R/commodities_momentum.R`) look like a cheap re-run; not confirmed. |
| Commodity mean reversion, `lookback_months` | **not yet wired** | `hd_commodity_mr_signal()` (`packages/historicaldata/R/commodities_mean_reversion.R`); no neighbourhood re-run function. |
| Mean reversion, `lookback_vol = 21L` and `risk_lookback = 63L` | **not wirable today** | No standalone re-run function (`R/plan_mean_reversion.R`); needs one first. |
| Mom 12-2, `plan_jst_trend.R` | **not yet wired** | Lookback and re-run function unconfirmed. |

Issue #849 item 4 (a Bollinger Band test case) is **not doable**: no Bollinger
or Keltner strategy exists in the repo (the names appear only in comments), so
there is nothing to run the gate against.

### 2. Regime-Conditional Evaluation

Separate backtest results by **volatility regime** (or equivalent risk
proxy). A strategy that only profits in low-vol and loses in high-vol
has hidden risk.

```r
tar_target(qa_regime_robustness, {
  # Classify each period as high/low vol
  bets <- ah_walkforward_all |>
    dplyr::mutate(
      regime = dplyr::if_else(
        rolling_vol > median(rolling_vol, na.rm = TRUE),
        "high_vol", "low_vol"
      )
    )

  bets |>
    dplyr::group_by(model, regime) |>
    dplyr::summarise(
      n_bets = dplyr::n(),
      roi_pct = round(100 * sum(net) / sum(stake), 1),
      sharpe = mean(net) / sd(net),
      .groups = "drop"
    )
})
```

**Diagnostic-stratum leakage (#600):** the `regime` column above must be computed from data strictly prior to the
window it stratifies -- never from `rolling_vol` drawn from the same window as the P&L
being evaluated, as the illustrative snippet above does. See
`look-ahead-bias-prevention`'s Diagnostic-stratum leakage section for the wrong/right
worked example and the required as-of-open construction.

### 3. Multi-Frequency Evaluation (where applicable)

For strategies that could be evaluated at different frequencies, test
at multiple timescales (daily, weekly, monthly aggregation). For
single-event markets (football matches), this means testing per-season
and per-league stability.

### 4. Falsification Test Summary (Mandatory)

Every backtest report MUST include a falsification test summary alongside
standard metrics. This tests whether the strategy's apparent edge survives
against simulated environments where no real edge exists.

| Metric | Description | Fail threshold |
|--------|-------------|---------------|
| K_eff_acf | Effective sample size *in time* after autocorrelation adjustment (Newey-West, per series) | < 30 |
| K_eff_strat | Effective *number of independent strategies* tested, correlation-aware (Vertox) | (input to deflated Sharpe, not a pass/fail) |
| Delta_Z | Z-score gap between strategy and null | < 1.96 |
| Stage 1 rejection rate | % of 5 simulation environments where strategy is rejected as noise | < 80% (must reject in 4/5) |
| Deflated Sharpe (DSR) | Sharpe corrected for non-normality AND multiple testing, using `K_eff_strat` (not raw M) as the trial count | DSR p-value > 0.05 |
| CVaR (95%) | Conditional Value at Risk | Worse than benchmark |

**Two distinct `K_eff` quantities — never conflate:** `K_eff_acf`
(`calculate_keff()`, autocorrelation-adjusted effective sample size *in time*,
per strategy) and `K_eff_strat` (`hd_strat_keff_vertox()`, correlation-aware
effective *count of strategies* across the tested portfolio). Bare `K_eff` is
reserved — always use a method-suffixed name. The deflated Sharpe ratio
(`hd_deflated_sharpe(r, K_trials = round(K_eff_strat))`) takes `K_eff_strat`,
NOT the raw strategy count `M`: on a correlated portfolio the raw count
over-penalises (the strategies are not independent tests).

**The DSR hurdle depends on N AND V, not just N (#558).** `hd_deflated_sharpe()`
also accepts `trial_sharpe_var` (V) — the variance of the Sharpe ratios across
the `K_trials` trial population, per Bailey, Borwein, Lopez de Prado & Zhu
(2014): \eqn{E[\max SR] \approx \sqrt{V}\cdot E[\max Z]}. `V` defaults to `1`
(unit-variance trial pool), matching every call before #558 — but a trial pool
containing low-trade, erratic "junk" strategies has a wider Sharpe dispersion
and therefore a genuinely higher honest hurdle at the SAME `K_trials`; passing
`V = 1` for such a pool understates the hurdle (the "junk-variance trap").
`trial_sharpe_var` is a DIMENSIONLESS multiplier on the null dispersion
(`V = T_obs * Var(per-period SR)`, hurdle `E[max Z] * sqrt(V) / sqrt(T_obs)`), so
passing `var()` of annualised or per-period Sharpes to it is a unit error (#959).
When the population of trial Sharpes is available, compute it with
`hd_trial_sharpe_var()` (annualised units), divide by `ann_factor`, and pass the
result as `trial_sharpe_var_stat` (statistic-units convention) rather than
leaving the default. Screen the trial population for low-trade strategies (a `min_trades`
gate) BEFORE computing `V` from it — junk strategies inflate V by definition,
so they must be excluded from the population the hurdle is calibrated against,
not merely from the survivor list reported afterward.

Report these in a dedicated table in every backtest output, not just the
equity curve and raw Sharpe. References: [Backtests Lie](https://www.vertoxquant.com/p/backtests-lie),
[The Effective Number of Tested Strategies](https://www.vertoxquant.com/p/the-effective-number-of-tested-strategies) (Vertox), Lopez de Prado (2018) Deflated Sharpe Ratio.

### 5. K_eff-Guided Search Stopping (Correlated-Variant Multiple Testing)

When you iteratively add variants of an already-tested strategy (HRP Phase 1 →
Phase 2 → Phase 3, ADV-cap on/off, multiple Kelly fractions, universe
restrictions), each new variant is **highly correlated** with the prior ones.
Vertox's monotonicity axiom says such a variant adds **< 1** to `K_eff_strat`
even though it adds 1 to the raw count `M`. Reporting each variant's Sharpe as
an independent gain inflates apparent edge — the gains are partly a
multiple-testing artefact.

**Stop rule:** halt hyperparameter / variant search when the *marginal*
`K_eff_strat` gain from adding a variant falls below a threshold (default: a
new variant must raise `K_eff_strat` by ≥ 0.25 to justify a separate reported
result). Track `K_eff_strat / M` (the independence ratio) across the search:
when it drops sharply, you are mining correlated variants, not discovering
independent edge.

```r
# Before reporting a new strategy variant as a distinct result:
k_before <- hd_strat_keff_vertox(corr_without_variant, seed = 160L)
k_after  <- hd_strat_keff_vertox(corr_with_variant,    seed = 160L)
if (k_after - k_before < 0.25) {
  cli::cli_warn(c(
    "!" = "Variant adds only {round(k_after - k_before, 2)} to K_eff_strat",
    "i" = "Highly correlated with existing strategies; its Sharpe gain is partly a multiple-testing artefact. Apply deflated Sharpe before reporting."
  ))
}
```


### 6. Walk-Forward Correlation (WFC) across the Full Grid

The checks above (ss1 sweep, heatmap) evaluate robustness locally or
visually.  WFC quantifies whether the IS optimisation surface has
structural predictive power by computing the Pearson and Spearman
correlation between IS and OOS metric across every parameter combination
(Tinsley 2026, SSRN 6324079).

WFC = rho(X, Y) over all theta in P, where X(theta) is the IS Sharpe
and Y(theta) is the OOS Sharpe for that parameter combination.

2x2 diagnostic matrix (Tinsley p.4):

High WFC + positive OOS  ->  Structural edge
High WFC + negative OOS  ->  Consistently loss-making
Low  WFC + positive OOS  ->  Spurious luck / over-fit
Low  WFC + negative OOS  ->  Noise

Calibration thresholds from paper Figure 4: high approx 0.881,
moderate approx 0.581, low approx 0.234.  Project working threshold: 0.70
(midpoint of moderate-high range).  See backtest-robustness rule for
the project-level hd_wf_correlation() wrapper.

Correlation is not edge: high WFC proves predictive consistency, not
profitability.  High WFC + positive OOS is the target.

WFC complements, not replaces, ss1-5 above.  See
knowledge/wiki/walk-forward-correlation.md for the full digest and
R/plan_wf_correlation.R + packages/historicaldata/R/wf_correlation.R
for the implementation (issue 297).

## Robustness Heatmap

When reporting results with a tuned parameter, include a heatmap of
the objective (Sharpe or ROI) across a 2D param grid. Reject if the
optimal cell is an isolated peak surrounded by negative performance.

## Red Flags

| Pattern | Problem |
|---------|---------|
| Single optimal parameter | Overfit — real edge spans a region |
| Strategy works in 1 league only | Sample-specific, not generalizable |
| Strategy works in 1 season only | Temporal anomaly, not systematic |
| Sharpe > 2.0 in backtest | Suspiciously good — check for leakage first |

## What This Rule Prevents

- Publishing a "+5% ROI" result that only exists at `min_edge = 0.0317`
- Deploying a strategy that fails in the first high-vol regime
- Confusing in-sample parameter mining with genuine edge

## §6 PBO and Path-DSR via CPCV

The deflated Sharpe and K_eff_strat tools (§4) correct the *reported* Sharpe
for multiple testing across the strategy set. CPCV (Combinatorial Purged
Cross-Validation, López de Prado 2018, AFML Ch. 12) adds a complementary
diagnostic: instead of one OOS path, generate a **distribution** of OOS paths
and compute:

### §6.1 Probability of Backtest Overfitting (PBO)

PBO is the fraction of CPCV paths on which the in-sample (IS) best strategy
ranks below the OOS median (Bailey et al. 2014). It diagnoses whether the
*resampling scheme itself* repeatedly selects the same strategy — a different
angle from K_eff_strat (which asks about the strategy *set*).

```r
paths     <- hd_cpcv_paths(n_groups = 6L, n_test_groups = 2L)  # 15 paths
pbo_res   <- hd_pbo(is_scores, oos_scores)
# pbo near 1 → strong evidence of overfitting
# pbo near 0 → IS-best tends to rank above OOS median
```

### §6.2 Path-DSR

> See `knowledge/wiki/cpcv-purged-embargo.md` §Path-DSR for the derivation.

Compute the deflated Sharpe using the **distribution of path Sharpes** as the
estimate of the underlying Sharpe distribution, rather than the single OOS
Sharpe. This provides a more conservative DSR estimate that accounts for path
uncertainty:

```r
path_sharpes <- sapply(paths, function(p) mean(p$ret) / sd(p$ret) * sqrt(12))
path_dsr     <- hd_deflated_sharpe(path_sharpes, K_trials = round(K_eff_strat))
```

### §6.3 Two complementary layers — report both

| Layer | Tool | What it guards against |
|---|---|---|
| Multiple testing (strategy set) | DSR via `K_eff_strat` | Choosing the luckiest strategy from a correlated set |
| Resampling over-fitting | PBO via CPCV | IS-selection bias in the CV scheme itself |
| Path variability | Path-DSR | Single-path Sharpe estimate variance |

Neither supersedes the other. Report all three in every robustness summary.

### §6.4 Project status

CPCV helpers scaffolded in `packages/historicaldata/R/cpcv.R` (#299).
Full pipeline integration (plan_*.R targets per strategy) is deferred to
the #299 follow-up PR. Cross-reference: #297 (WFC), #160 (K_eff_strat).

## §7 Spec-First (#854)

A strategy that cites an external source (a paper, a fund factsheet, a
published rule) ships the **literal spec first**:

1. The first implementation is the source's own specification, with the
   source's own parameters, and its baseline result is reported in full
   (whatever it is).
2. Every later parameter or rule change is justified in the PR body BEFORE the
   re-run, naming the evidence (not the outcome) that motivates it. A change
   whose only motivation is the previous result is "resulting"
   (`resulting-prohibition`).
3. The literal-spec baseline stays in the report next to every variant, so a
   reader sees what the changes bought.

Related: `resulting-prohibition`; `detection-power-required` requirement 4;
`cross-geography-pervasiveness`.

**Enforcement: no mechanical gate.** This is a prose control. The only checks
are the PR-body checklist and the `critic` review; nothing detects a re-run
that was not justified first.

## Related Rules

- `look-ahead-bias-prevention` — temporal leakage; §5 covers purge + embargo
- `backtest-partitions` — train/test/validation splits
- `statistical-reporting` — FPR, effect sizes
- `resulting-prohibition` — judge revisions by process, not outcome
- `cross-geography-pervasiveness` — geographic replication requirement
- `earnings-mean-reversion` — decay priors in feature construction
