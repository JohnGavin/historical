# Register the two-leg mf_tsm variant (SPY+GLD) as a NEW trial (Refs #1105, #1101).
#
# The trial count K (hd_strategy_spec_trial_count()) is the number of distinct
# specifications in the research log. The two-leg variant is not the strategy
# that earned Watch: it is a new specification, so it is logged as its own
# hypothesis group with its own implementation row, and K rises by one.
#
# Append-only and unsealed, per .claude/rules/research-log-honesty.md: the
# variant is registered with status `testing` BEFORE its T0 result is read into
# any claim; the outcome is a later, explicit status row. The parameters are
# read from the `mf_params` target's own command, not retyped (one home).
#
# Idempotent: if a hypothesis with this claim + predictor exists, nothing is
# written.
#
# Run (repo root):
#   nix develop . --command Rscript scripts/seed_hl_t0_trial.R
#
# Optional first argument: a base_dir override (tests / dry runs); default is
# the tracked inst/extdata/research_log/.

pkgload::load_all(here::here("packages", "historicaldata"), quiet = TRUE)
source(here::here("R", "plan_managed_futures.R"))

args <- commandArgs(trailingOnly = TRUE)
base_dir <- if (length(args) >= 1L) args[[1]] else NULL

CLAIM <- paste0(
  "A 12-month time-series momentum sign signal on SPY and GLD, with the ",
  "parameters of mf_tsm unchanged, earns a positive net excess return ",
  "that survives a deflated-Sharpe correction for the logged trial count"
)
PREDICTOR <- "mf_tsm two-leg variant (SPY+GLD)"

hyp <- hd_rlog_query("hypotheses", base_dir = base_dir)
if (any(!is.na(hyp$economic_claim) & hyp$economic_claim == CLAIM &
        !is.na(hyp$predictor) & hyp$predictor == PREDICTOR)) {
  cat("seed_hl_t0_trial: written=0 skipped=1\n")
  cat("  skipped (this specification is already registered)\n")
  quit(save = "no", status = 0L)
}

# Parameters: evaluate the mf_params target's own command expression.
plan <- plan_managed_futures()
is_params <- vapply(plan, function(t) identical(t$settings$name, "mf_params"),
                    logical(1))
mf_params <- eval(plan[[which(is_params)]]$command$expr[[1]])

params <- list(
  legs                = as.list(.HL_T0_LEGS),
  lookback_months     = mf_params$lookback,
  vol_target          = mf_params$vol_target,
  max_leverage        = mf_params$max_leverage,
  cost_monthly        = mf_params$cost_monthly,
  signal_lag_months   = 1L
)

hyp_id  <- hd_rlog_uuid()
impl_id <- hd_rlog_uuid()

hyp_row <- tibble::tibble(
  uuid            = hyp_id,
  economic_claim  = CLAIM,
  dependent_var   = "monthly net excess return",
  predictor       = PREDICTOR,
  sample_spec     = "SPY and GLD monthly ETF total returns, full ETF history",
  null_hypothesis = "Net annual excess return <= 0, or deflated Sharpe p > 0.5",
  status          = "testing",
  extra_json      = as.character(jsonlite::toJSON(list(
    kind                = "strategy_idea",
    preregistered       = FALSE,
    seal_omitted_reason = paste0(
      "legs were chosen by venue availability, but both legs' full-sample ",
      "ETF returns were known when chosen, so sealing would commit to ",
      "nothing"
    ),
    issue               = 1105L,
    drop_rule           = paste0(
      "drop if net annual excess return <= 0 OR deflated Sharpe p > 0.5 ",
      "(issue #1105, fixed before the result was computed)"
    )
  ), auto_unbox = TRUE))
)

impl_row <- tibble::tibble(
  uuid          = impl_id,
  parent_uuid   = hyp_id,
  code_ref      = "R/plan_managed_futures.R::.hl_t0_two_leg",
  notebook_path = NA_character_,
  params_json   = as.character(jsonlite::toJSON(params, auto_unbox = TRUE)),
  extra_json    = NA_character_
)

hd_rlog_append("hypotheses", hyp_row, base_dir = base_dir)
hd_rlog_append("implementations", impl_row, base_dir = base_dir)

cat("seed_hl_t0_trial: written=2 skipped=0\n")
cat("  hypothesis uuid:", hyp_id, "\n")
cat("  implementation uuid:", impl_id, "\n")
