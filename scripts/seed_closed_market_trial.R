# Register the closed-market stock-perp hypotheses as trials (Refs #1080, #1090).
#
# Two hypotheses, each its own specification, so each raises the trial count K
# (hd_strategy_spec_trial_count()) by one:
#   1. #1080 step 1: the HOURLY premium x closed-session interaction.
#   2. #1090: the 5-MINUTE premium / own-return signals (two signals).
# Both are pre-registered in docs/prereg/closed-market-hourly-1080.md BEFORE any
# premium or return statistic has been computed on real data, so each row is
# SEALED at inception (hd_rlog_seal) with status `proposed`, per
# .claude/rules/research-log-honesty.md. The outcome is a later, explicit
# status row; nothing here edits an existing row.
#
# Every threshold in the sealed text is built from cm_prereg() / cm_prereg_1090()
# (R/hl_closed_market.R), never typed here; a test compares the two.
#
# Append-only and idempotent: a hypothesis whose claim + predictor already exist
# is skipped. Builds never write the log (#968): this is an owner-run script.
#
# Run (repo root):
#   nix develop . --command Rscript scripts/seed_closed_market_trial.R <base_dir>
#   nix develop . --command Rscript scripts/seed_closed_market_trial.R --write-tracked-log
# The first form writes to a scratch base_dir (tests / dry runs). The tracked
# inst/extdata/research_log/ is written ONLY with the explicit flag
# --write-tracked-log; with neither argument the script refuses (exit 2). Do not
# pass the flag until the owner has read the pre-registration.

pkgload::load_all(here::here("packages", "historicaldata"), quiet = TRUE)
source(here::here("R", "hl_closed_market.R"))

args <- commandArgs(trailingOnly = TRUE)
write_tracked <- "--write-tracked-log" %in% args
pos <- args[!startsWith(args, "--")]
if (length(pos) > 1L || (length(pos) == 1L && write_tracked)) {
  cat("seed_closed_market_trial: give EITHER a base_dir OR --write-tracked-log\n")
  quit(status = 2L)
}
if (length(pos) == 0L && !write_tracked) {
  cat("seed_closed_market_trial: refused: no base_dir and no --write-tracked-log\n")
  quit(status = 2L)
}
base_dir <- if (length(pos) == 1L) pos[[1]] else NULL
p <- cm_prereg()
q <- cm_prereg_1090()
DOC <- "docs/prereg/closed-market-hourly-1080.md"
POP <- "data/hl_xyz_us_markets.csv"
sha <- function(path) digest::digest(file = here::here(path), algo = "sha256")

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
      "US-listed xyz markets in ", POP, " as committed in the pre-registration PR ",
      "(survivor-only: every delisted market is unclassified and outside it); hourly bars with at least ",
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
      " in both time halves, the most liquid third and the skip-one-bar variant, ",
      "and carries the caveat survivor_only_population; ",
      "FAIL if the interaction is at t >= +", p$t_bar, " (wrong sign) whatever the power; ",
      "INDETERMINATE if the oracle's closed-hours behaviour or the funding-hour convention ",
      "is not determined, closed bars < ", p$min_closed_bars,
      ", or a miss is underpowered; otherwise FAIL"
    ),
    extra = list(prereg_doc_sha256 = sha(DOC), population_sha256 = sha(POP))
  ),
  list(
    claim = paste0(
      "On US-listed xyz stock and index perps, the premium of mid over oracle and ",
      "the perp's own 15-minute return each predict the next 15-minute mid return ",
      "with a higher rank correlation when the NYSE regular session is shut than ",
      "when it is open, and for the same signal enough survives one bar of delay, ",
      "funding and the base-tier fee to leave a positive mean"
    ),
    dependent_var = "mid return over the 15 minutes starting one 5-minute slot after the signal",
    predictor = "premium-to-oracle less its 1-day mean; own 15-minute mid return",
    sample_spec = paste0(
      "perp_ctx_5m for the US-listed xyz markets in ", POP, " (survivor-only) from 2026-11-22; ",
      "thresholds in ", DOC, " section 'Pre-registration for #1090'"
    ),
    null_hypothesis = paste0(
      "For every signal: closed-session rank IC does not exceed the ", cm_pct_label(1 - q$tail),
      " percentile of its within-slot shuffle (", q$n_shuffles, " shuffles; ", format(q$alpha),
      " / ", q$n_signals, " signals), or does not exceed the regular-session IC by ",
      format(q$ic_gap_min), ", or the ", cm_pct_label(q$tail),
      " percentile of the block-bootstrap net mean per trade is not above zero"
    ),
    code_ref = NA_character_,
    issue = 1090L,
    drop_rule = paste0(
      "PASS needs ONE signal to meet ALL of: closed IC >= ", format(q$ic_closed_min),
      " and above the ", cm_pct_label(1 - q$tail), " percentile of its shuffle; closed minus regular IC >= ",
      format(q$ic_gap_min), "; net mean per trade > 0 with the ", cm_pct_label(q$tail),
      " percentile of its closed-block bootstrap above 0; the expected sign in both halves ",
      "of the closed blocks; it carries the caveat survivor_only_population. ",
      "See the 'Pre-registration for #1090' section for INDETERMINATE and FAIL"
    ),
    extra = list(prereg_doc_sha256 = sha(DOC), population_sha256 = sha(POP))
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
    extra_json      = as.character(jsonlite::toJSON(c(list(
      kind = "strategy_idea", preregistered = TRUE, issue = s$issue,
      prereg_doc = DOC, drop_rule = s$drop_rule), s$extra), auto_unbox = TRUE))
  )
  hyp_row <- hd_rlog_seal(hyp_row)
  impl_row <- tibble::tibble(
    uuid = impl_id, parent_uuid = hyp_id, code_ref = s$code_ref,
    notebook_path = NA_character_,
    # the constants of each hypothesis, from their one home
    params_json = as.character(jsonlite::toJSON(
      if (identical(s$issue, 1080L)) p else q, auto_unbox = TRUE)),
    extra_json = NA_character_
  )
  hd_rlog_append("hypotheses", hyp_row, base_dir = base_dir)
  hd_rlog_append("implementations", impl_row, base_dir = base_dir)
  written <- written + 2L
  cat("  hypothesis uuid:", hyp_id, "(issue", s$issue, ")\n")
}
cat(sprintf("seed_closed_market_trial: written=%d skipped=%d\n", written, skipped))
