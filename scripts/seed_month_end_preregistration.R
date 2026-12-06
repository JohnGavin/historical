# Pre-register the two month-end trials through the admission gate (Refs #1120, #587).
#
# The research log already holds two unsealed backlog ideas, `p1_spy_tlt_month_end`
# and `p2_bond_end_of_month` (status `proposed`, issue #962). For each, this script
# runs two steps, each skipped on its own when already done (so a partial failure
# can be resumed):
#   1. write a v2-sealed admission row, through hd_admission_preregister()
#      (skipped when the predictor already has an admission row);
#   2. append a `testing` revision row (parent_uuid = the idea row), strictly after
#      the admission row was sealed (skipped when the idea row already has a
#      `testing` child).
# The `testing` row is what makes the specification count towards K
# (hd_strategy_spec_trial_count(): 14 -> 16).
#
# Append-only: every row is a new parquet file, written only through package
# functions. A second run writes nothing.
#
# Run (repo root):
#   nix develop . --command Rscript scripts/seed_month_end_preregistration.R <base_dir>
#
# The base_dir argument (the research-log directory, for example
# <this tree>/inst/extdata/research_log) is REQUIRED: the package default resolves
# against whichever tree is calling, which is how rows end up in the wrong place.

args <- commandArgs(trailingOnly = TRUE)
if (length(args) < 1L || !nzchar(args[[1]])) {
  stop("seed_month_end_preregistration: pass the research-log base_dir as the ",
       "first argument (for example inst/extdata/research_log of THIS tree); ",
       "there is no default.", call. = FALSE)
}
base_dir <- normalizePath(args[[1]], mustWork = TRUE)

pkg_dir <- file.path(dirname(normalizePath(sub("^--file=", "", grep("^--file=",
  commandArgs(FALSE), value = TRUE)[1]))), "..", "packages", "historicaldata")
pkgload::load_all(normalizePath(pkg_dir), quiet = TRUE)

# ---- Sealed text pieces (typed once; both rows share them) -------------------

FIELD_NOTE <- paste0(
  "The pass rule stated in this text governs. The dependent_var, null_hypothesis ",
  "and sample_spec fields are writer defaults for portfolio admission and do not ",
  "define this test."
)

CALENDAR <- paste0(
  "Trading days are the dates on which SPY has a row in hd_ohlcv(). Trading day n ",
  "of a month counts from the first trading day of that calendar month (day 1); ",
  "day -1 is the last trading day of the month, day -2 the one before it, and so on. ",
  "Abort if the SPY and TLT dates differ, or if a month has fewer than 19 or more than ",
  "23 trading days."
)

CASH <- paste0(
  "Cash is the daily risk-free series used by the project's turn-of-month strategy: ",
  "the Fama-French daily RF factor from hd_factors(dataset = \"FF3\", frequency = ",
  "\"daily\"), divided by 100 (the daily_rf target; tom_portfolio$rf_ret). ",
  "Excess return is the daily return minus that cash return, summed to a monthly ",
  "figure; days out of the trade count as zero excess."
)

PARTITIONS <- paste0(
  "The pass test uses in-sample months only: from 2002-08, the first full month in ",
  "which both series exist (TLT starts 2002-07-30), to 2023-12, which is 257 months ",
  "(21.4 years). The holdout, 2024-01 to 2026-03, is ALREADY OBSERVED (data exist to ",
  "2026-04-10): it is reported separately and labelled \"observed; do not judge by ",
  "outcome\". The partial final month is excluded."
)

PASS_RULE <- paste0(
  "Pass rule: the net in-sample monthly excess series passes hd_deflated_sharpe with ",
  "ann_factor 12 and the default V at p < 0.05, with K = strat_k_trials_logged read at ",
  "evaluation time. K must be at least 16: abort and name the missing group if it is ",
  "lower; if it is higher, use it and report the gap. Costs are 10 bps per round trip, ",
  "one round trip per month."
)

POWER <- paste0(
  "Power: at an expected annual Sharpe of 0.5 the detection calculation needs about ",
  "24.8 years while the in-sample period is about 21.4 years, so the test is ",
  "underpowered at 0.5 (well powered only near Sharpe 1). A non-pass is recorded as ",
  "inconclusive-underpowered, not refuted, unless the upper 95% bound of the in-sample ",
  "annual Sharpe estimate is below 0.5, in which case it is recorded as refuted."
)

COMBINATION <- paste0(
  "If both p1 and p2 pass, they are combined as equal-capital sleeves rebalanced ",
  "monthly (50/50), reported as one series. The combined series is reported, not ",
  "separately tested, and adds no trial. No other weighting is tried."
)

SPECS <- list(
  list(
    predictor = "p1_spy_tlt_month_end",
    target_regime = "equity/bond",
    hypothesis = paste0(
      "Calendar rebalancing flow near month end: holding the month-to-date underperformer ",
      "of SPY and TLT from the close of trading day 16 to the close of day -1 earns a ",
      "positive net excess return. ",
      "Signal at the close of trading day 15: the month-to-date total return (adjusted ",
      "close against the last close of the prior month) of SPY and of TLT; the lower one ",
      "is the underperformer. Buy it at the close of day 16 (t+1) and hold to the close ",
      "of day -1; returns accrue from day 17 through day -1. The deciding series is ",
      "long-only. Expected gross annual Sharpe 0.5 to 1; the required sample is computed ",
      "at 0.5. Ideas read from https://edgealchemy.robotwealth.com/p/how-wealth-managers-pay-you-to-trade ",
      "and https://edgealchemy.robotwealth.com/p/the-trades-that-last-are-the-ones ",
      "(read for ideas only). ",
      FIELD_NOTE, " ", CALENDAR, " ", CASH, " ", PARTITIONS, " ", PASS_RULE, " ", POWER, " ",
      "Admission also requires two mechanism checks, which are part of the pass rule, ",
      "not kill criteria, and add 0 trials. Define S as the window return (close of day ",
      "16 to close of day -1) of the underperformer minus that of the outperformer. ",
      "(a) Gap size: the mean of S in the top third of absolute month-to-date gaps ",
      "exceeds the mean in the bottom third by at least one standard error of the ",
      "difference (descriptive; full-sample cut-offs; INDETERMINATE if any third has ",
      "fewer than 30 months). (b) Placebo window (signal on days 1-5, hold days 6-10): ",
      "supported if |t| < 2 (HAC, monthly), INDETERMINATE if fewer than 200 months. ",
      "A deflated-Sharpe pass with (a) or (b) not supported is recorded as \"effect ",
      "without mechanism\" and is not admitted. ",
      "Reported, 0 trials: the day-17 entry sensitivity; baselines over the same window ",
      "(always SPY, always TLT, 50/50). ",
      COMBINATION
    ),
    mechanism = paste0(
      "Fixed-weight balanced funds, target-date funds and robo-advisers rebalance on a ",
      "calendar near month end, selling the month-to-date outperformer of stocks and bonds ",
      "and buying the underperformer, regardless of price [#1120]"
    ),
    counterparty = paste0(
      "Price-insensitive calendar rebalancers (balanced, target-date and robo-adviser funds). ",
      "Dealers absorb this flow intraday but avoid holding inventory risk over the last week ",
      "of the month; the return, if any, is pay for holding that risk over days 16 to month ",
      "end, at a size far below the flow."
    ),
    kill_criterion = paste0(
      "Kill if the prospectus or annual report of any two of the three largest US ",
      "target-date fund series (Vanguard Target Retirement, Fidelity Freedom, T. Rowe Price ",
      "Retirement) states that the series stopped rebalancing on a calendar schedule and ",
      "moved to threshold-only or continuous rebalancing. Checked each January from the ",
      "documents filed in the prior year."
    ),
    combination_rule = COMBINATION,
    dependent_var = "net excess return of the long-only deciding series, days 17 to -1",
    null_hypothesis = paste0(
      "Mean net excess return of the deciding series <= 0, or deflated Sharpe p >= 0.05 ",
      "at the logged trial count."
    )
  ),
  list(
    predictor = "p2_bond_end_of_month",
    target_regime = "bond",
    hypothesis = paste0(
      "Index-duration extension at month end: a long TLT position from the close of trading ",
      "day -4 to the close of day -1, that is three daily returns (days -3, -2 and -1), ",
      "flat otherwise, earns a positive net excess return. The deciding series is ",
      "long-only. Expected gross annual Sharpe 0.5 to 1; the required sample is computed ",
      "at 0.5. ",
      FIELD_NOTE, " ", CALENDAR, " ", CASH, " ", PARTITIONS, " ", PASS_RULE, " ", POWER, " ",
      "Reported diagnostics, 0 trials, which do not decide the verdict: the reversal ",
      "over days 1-3 of the next month; a quarter-end against other-months comparison. ",
      "Reported, 0 trials: the claimed mid-2023 to end-2024 drawdown (it spans in-sample ",
      "and holdout); the correlation with p1 and with tom. ",
      COMBINATION
    ),
    mechanism = paste0(
      "Bond index duration extends at month end when new long issues enter and short bonds ",
      "leave the index; index-tracking and benchmarked bond funds buy duration in the last ",
      "days of the month to match it [#1120]"
    ),
    counterparty = paste0(
      "Index-tracking and benchmarked bond managers who must match index duration at month ",
      "end, regardless of price; the return, if any, is pay for supplying duration over the ",
      "last three trading days of the month (held from the close of day -4)."
    ),
    kill_criterion = paste0(
      "Kill if the published methodology of the Bloomberg US Treasury Index stops ",
      "rebalancing at month end (for example, moves to daily or mid-month rebalancing). ",
      "Checked each January from the methodology document in force on 1 January."
    ),
    combination_rule = COMBINATION,
    dependent_var = "net excess return of the long-only deciding series, days -3 to -1",
    null_hypothesis = paste0(
      "Mean net excess return of the deciding series <= 0, or deflated Sharpe p >= 0.05 ",
      "at the logged trial count."
    )
  )
)

hyp_all <- hd_rlog_query("hypotheses", base_dir = base_dir)
written <- 0L
skipped <- 0L

for (sp in SPECS) {
  # Step 0: the unsealed idea row (needed for step 2 and to find its children).
  idea <- hyp_all[!is.na(hyp_all$predictor) & hyp_all$predictor == sp$predictor &
                    is.na(hyp_all$commit_hash) &
                    !is.na(hyp_all$status) & hyp_all$status == "proposed", , drop = FALSE]
  idea <- idea[order(idea$timestamp), , drop = FALSE]
  if (nrow(idea) != 1L) {
    stop("expected exactly one unsealed proposed idea row for ", sp$predictor,
         "; found ", nrow(idea), call. = FALSE)
  }

  # Step 1: admission row.
  adm <- hd_admission_read(strategy = sp$predictor, base_dir = base_dir)
  if (nrow(adm) > 0L) {
    adm_uuid <- adm$uuid[[nrow(adm)]]
    cat("seed_month_end_preregistration: skipped admission for", sp$predictor,
        "(admission row", adm_uuid, "exists)\n")
    skipped <- skipped + 1L
  } else {
    adm_uuid <- hd_admission_preregister(
      strategy         = sp$predictor,
      hypothesis       = sp$hypothesis,
      expected         = list(target_regime = sp$target_regime),
      reviewer         = "owner",
      mechanism        = sp$mechanism,
      counterparty     = sp$counterparty,
      kill_criterion   = sp$kill_criterion,
      mechanism_status = "untested",
      combination_rule = sp$combination_rule,
      expected_sharpe  = 0.5,
      ann_factor       = 12,
      base_dir         = base_dir
    )
    cat("seed_month_end_preregistration: written admission", sp$predictor, "\n")
    cat("  admission uuid:", adm_uuid, "\n")
    written <- written + 1L
    Sys.sleep(2)  # the revision row's timestamp must be strictly later
  }

  # Step 2: testing revision row of the idea.
  kids <- hyp_all[!is.na(hyp_all$parent_uuid) & hyp_all$parent_uuid == idea$uuid[[1]] &
                    !is.na(hyp_all$status) & hyp_all$status == "testing", , drop = FALSE]
  if (nrow(kids) > 0L) {
    cat("seed_month_end_preregistration: skipped testing row for", sp$predictor,
        "(a testing child of the idea row exists)\n")
    skipped <- skipped + 1L
    next
  }
  rev_row <- tibble::tibble(
    uuid            = hd_rlog_uuid(),
    parent_uuid     = idea$uuid[[1]],
    economic_claim  = idea$economic_claim[[1]],
    dependent_var   = sp$dependent_var,
    predictor       = sp$predictor,
    sample_spec     = idea$sample_spec[[1]],
    null_hypothesis = sp$null_hypothesis,
    status          = "testing",
    extra_json      = as.character(jsonlite::toJSON(list(
      kind                = "strategy_idea",
      preregistered       = TRUE,
      admission_uuid      = adm_uuid,
      issue               = 1120L,
      seal_omitted_reason = paste0(
        "the sealed claim is the admission row ", adm_uuid,
        "; this row only moves the idea to testing"
      )
    ), auto_unbox = TRUE))
  )
  hd_rlog_append("hypotheses", rev_row, base_dir = base_dir)
  cat("seed_month_end_preregistration: written testing row for", sp$predictor, "\n")
  cat("  testing uuid:  ", rev_row$uuid[[1]], "\n")
  written <- written + 1L
  Sys.sleep(2)
}

cat(sprintf("seed_month_end_preregistration: written=%d skipped=%d\n", written, skipped))
cat("K =", hd_strategy_spec_trial_count(base_dir = base_dir), "\n")
