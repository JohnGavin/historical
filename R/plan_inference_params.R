# Inference parameters: one home for the statistical levels and bootstrap
# settings used by the crypto Sharpe verdict (#1230).
#
# Owner decision 2026-12-22: no hand-typed parameters inside rule code. Every
# value lives here, and a target that reads `inference_params` is rebuilt when
# (and only when) a value it reads changes. Today the readers are
# `crypto_sharpe_inference` and `crypto_rescue_test`.
#
# NOT migrated here (follow-ups, listed in the PR body): `boot_params`
# (R/plan_bootstrap_ci.R), the leaderboard's detection power (alpha) and the
# paired-test defaults. Moving them changes published verdicts, so each needs
# its own PR. Note (1 - 0.90) / 2 is 0.04999999999999999 in floating point,
# not 0.05, so deriving `boot_params$ci_lo` from `ci_level` would shift the
# published leaderboard quantiles by one ulp.

# The values, as a plain function: the one home. The `inference_params` target
# returns it unchanged, and the research harness (R/harness_*.R) reads its
# interval level, draws and seed from here (#1270).
inference_params_list <- function() {
  list(
    # Significance level for the deflated-Sharpe leg of PASS.
    # Owner default 2026-12-22, #1230.
    alpha = 0.10,
    # Two-sided interval level for the Sharpe interval and the paired gap.
    # Owner default 2026-12-22, #1230.
    ci_level = 0.90,
    # Probability that a true Sharpe of size `mde_sharpe` clears the interval
    # test (used only to size the smallest detectable Sharpe). #1230.
    target_power = 0.80,
    # Bootstrap draws for every interval and sign-flip test. #1230.
    n_draws = 2000L,
    # Bootstrap seed: same seed, same interval. #1230.
    seed = 1230L,
    # Minimum paired observations before an interval is reported. #1230.
    min_n = 20L
  )
}

plan_inference_params <- function() {
  list(
    targets::tar_target(inference_params, inference_params_list())
  )
}
