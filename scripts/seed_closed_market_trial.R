# Register the closed-market stock-perp hypotheses as trials (Refs #1080, #1090).
#
# Two hypotheses, each its own specification, so each raises the trial count K
# (hd_strategy_spec_trial_count()) by one:
#   1. #1080 step 1: the HOURLY premium x closed-session interaction.
#   2. #1090: the 5-MINUTE premium / own-return / XYZ100-lead signals.
# Both are pre-registered in docs/prereg/closed-market-hourly-1080.md BEFORE any
# premium or return statistic has been computed on real data, so each row is
# SEALED at inception (hd_rlog_seal) with status `proposed`, per
# .claude/rules/research-log-honesty.md. The outcome is a later, explicit
# status row; nothing here edits an existing row.
#
# Append-only and idempotent: a hypothesis whose claim + predictor already exist
# is skipped. Builds never write the log (#968): this is an owner-run script.
#
# Run (repo root):
#   nix develop . --command Rscript scripts/seed_closed_market_trial.R
# Optional first argument: a base_dir override (tests / dry runs); the default is
# the tracked inst/extdata/research_log/. Do NOT point it at the real log until
# the owner has read the pre-registration.

pkgload::load_all(here::here("packages", "historicaldata"), quiet = TRUE)
source(here::here("R", "hl_closed_market.R"))

args <- commandArgs(trailingOnly = TRUE)
base_dir <- if (length(args) >= 1L) args[[1]] else NULL
p <- cm_prereg()
DOC <- "docs/prereg/closed-market-hourly-1080.md"

specs <- list(
  list(
    claim = paste0(
      "On US-listed xyz stock and index perps, the hourly funding premium ",
      "(perp over oracle, averaged over the hour ending at the funding stamp) ",
      "predicts the next hour's perp return net of funding more negatively ",
      "when the NYSE regular session is shut than when it is open"
    ),
    dependent_var = "next-hour log return of the long perp minus the funding the long pays over that hour",
    predictor = "premium minus its prior-24-hour mean, interacted with a NYSE-regular-session-shut flag",
    sample_spec = paste0(
      "US-listed xyz markets in data/hl_xyz_us_markets.csv; hourly bars with at least ",
      p$min_trades, " trades; from 2026-04-21; the bar spanning 09:30 New York on a trading day dropped"
    ),
    null_hypothesis = paste0(
      "The interaction coefficient is zero or positive, or its |t| (standard errors ",
      "clustered by hour) is below ", p$t_bar
    ),
    code_ref = "R/hl_closed_market.R::cm_interaction",
    issue = 1080L,
    drop_rule = paste0(
      "PASS needs interaction t <= -", p$t_bar, ", and the same sign with t <= -", p$t_bar_side,
      " in both time halves, the most liquid third and the skip-one-bar variant; ",
      "INDETERMINATE if the oracle's closed-hours behaviour is unknown, closed bars < ",
      p$min_closed_bars, ", or a miss is underpowered; FAIL otherwise"
    )
  ),
  list(
    claim = paste0(
      "On US-listed xyz stock and index perps, the premium of mid over oracle, ",
      "the perp's own 15-minute return and the XYZ100 15-minute return predict the ",
      "next 15-minute mid return with a higher rank correlation when the NYSE ",
      "regular session is shut than when it is open, and enough survives one bar ",
      "of delay, funding and the base-tier fee to leave a positive mean"
    ),
    dependent_var = "mid return over the 15 minutes starting one 5-minute slot after the signal",
    predictor = "premium-to-oracle less its 1-day mean; own 15-minute mid return; XYZ100 15-minute mid return",
    sample_spec = paste0(
      "perp_ctx_5m for the US-listed xyz markets in data/hl_xyz_us_markets.csv from 2026-11-22; ",
      "thresholds in docs/prereg/closed-market-hourly-1080.md section 'Pre-registration for #1090'"
    ),
    null_hypothesis = paste0(
      "Closed-session rank IC does not exceed its within-session shuffle 99th percentile, ",
      "or does not exceed the regular-session IC by the stated margin, or the net mean ",
      "per trade is not above zero"
    ),
    code_ref = NA_character_,
    issue = 1090L,
    drop_rule = "see the 'Pre-registration for #1090' section: PASS / FAIL / INDETERMINATE rules"
  )
)

hyp <- hd_rlog_query("hypotheses", base_dir = base_dir)
written <- 0L
skipped <- 0L
for (s in specs) {
  if (any(!is.na(hyp$economic_claim) & hyp$economic_claim == s$claim &
          !is.na(hyp$predictor) & hyp$predictor == s$predictor)) {
    skipped <- skipped + 1L
    next
  }
  hyp_id <- hd_rlog_uuid()
  impl_id <- hd_rlog_uuid()
  hyp_row <- tibble::tibble(
    uuid            = hyp_id,
    economic_claim  = s$claim,
    dependent_var   = s$dependent_var,
    predictor       = s$predictor,
    sample_spec     = s$sample_spec,
    null_hypothesis = s$null_hypothesis,
    status          = "proposed",
    extra_json      = as.character(jsonlite::toJSON(list(
      kind = "strategy_idea", preregistered = TRUE, issue = s$issue,
      prereg_doc = DOC, drop_rule = s$drop_rule
    ), auto_unbox = TRUE))
  )
  hyp_row <- hd_rlog_seal(hyp_row)
  impl_row <- tibble::tibble(
    uuid = impl_id, parent_uuid = hyp_id, code_ref = s$code_ref,
    notebook_path = NA_character_,
    # the hourly constants belong to the #1080 row only; #1090 has no code yet
    params_json = if (identical(s$issue, 1080L)) {
      as.character(jsonlite::toJSON(p, auto_unbox = TRUE))
    } else {
      NA_character_
    },
    extra_json = NA_character_
  )
  hd_rlog_append("hypotheses", hyp_row, base_dir = base_dir)
  hd_rlog_append("implementations", impl_row, base_dir = base_dir)
  written <- written + 2L
  cat("  hypothesis uuid:", hyp_id, "(issue", s$issue, ")\n")
}
cat(sprintf("seed_closed_market_trial: written=%d skipped=%d\n", written, skipped))
