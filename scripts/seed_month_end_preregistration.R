# Pre-register the two month-end trials through the admission gate (Refs #1120, #587).
#
# The research log already holds two unsealed backlog ideas, `p1_spy_tlt_month_end`
# and `p2_bond_end_of_month` (status `proposed`, issue #962). This script:
#   1. writes a v2-sealed admission row for each, through hd_admission_preregister();
#   2. then appends a `testing` revision row for each (parent_uuid = the idea row),
#      strictly after the admission row was sealed.
# The `testing` row is what makes the specification count towards K
# (hd_strategy_spec_trial_count(): 14 -> 16).
#
# Append-only: every row is a new parquet file, written only through package
# functions. Idempotent: a predictor that already has an admission row is skipped
# (and its revision row too), so a second run writes nothing.
#
# Run (repo root):
#   nix develop . --command Rscript scripts/seed_month_end_preregistration.R
#
# Optional first argument: a base_dir override (tests / dry runs); default is the
# tracked inst/extdata/research_log/.

pkgload::load_all(here::here("packages", "historicaldata"), quiet = TRUE)

args <- commandArgs(trailingOnly = TRUE)
base_dir <- if (length(args) >= 1L) args[[1]] else NULL

SHARED_SAMPLE <- paste0(
  "Sample: daily adjusted closes of SPY and TLT (hd_ohlcv), full months only. ",
  "Pass test on in-sample months to 2023-12-31; the holdout 2024-01 to 2026-03 ",
  "is reported separately (observed; do not judge by outcome). ",
  "The deciding series is long-only, in excess of cash, with 10 bps cost per round trip. ",
  "Pass = hd_deflated_sharpe with ann_factor 12, K = the logged trial count including ",
  "this trial, p < 0.05."
)

SPECS <- list(
  list(
    predictor = "p1_spy_tlt_month_end",
    target_regime = "equity/bond",
    hypothesis = paste0(
      "Calendar rebalancing flow near month end: going long the month-to-date ",
      "underperformer of SPY and TLT (TLT when SPY led, SPY when TLT led, measured from the ",
      "prior month-end close to the close of trading day 15) from the close of trading day 16 ",
      "to the close of the last trading day earns a positive net excess return. ",
      "Signal at the close of day 15, entry at the close of day 16 (t+1). ",
      "Expected gross annual Sharpe 0.5 to 1; the required sample is computed at 0.5. ",
      SHARED_SAMPLE, " ",
      "Diagnostics, which are 0 trials: the two-legged series S (long the underperformer, ",
      "short the outperformer); quarter-end versus other months mean of S (supported if the ",
      "gap is at least 1 standard error; INDETERMINATE if either group has fewer than 30 months); ",
      "day-17 entry sensitivity; baselines; and a placebo window (signal days 1-5, hold days 6-10)."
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
      "Kill if the pre-registered mechanism checks fail: the placebo window (signal days 1-5, ",
      "hold days 6-10) shows |t| >= 2, or the top-third vs bottom-third month-to-date gap ",
      "difference in S is under one standard error; or if published fund documents or flow ",
      "studies show the main fixed-weight fund families moved from calendar to threshold or ",
      "daily rebalancing."
    ),
    combination_rule = NA_character_,
    dependent_var = "net excess return of the long-only deciding series, days 16 to month end",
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
      "day -4 to the close of the last trading day of the month, flat otherwise, earns a ",
      "positive net excess return. ",
      "Expected gross annual Sharpe taken as 0.5 to 1, the same range as p1; the required ",
      "sample is computed at 0.5. ",
      "Same partitions, costs and pass rule as p1. ",
      SHARED_SAMPLE, " ",
      "Diagnostics, which are 0 trials: the reversal check (days 1-3 of the next month) and ",
      "the quarter-end check."
    ),
    mechanism = paste0(
      "Bond index duration extends at month end when new long issues enter and short bonds ",
      "leave the index; index-tracking and benchmarked bond funds buy duration in the last ",
      "days of the month to match it [#1120]"
    ),
    counterparty = paste0(
      "Index-tracking and benchmarked bond managers who must match index duration at month ",
      "end, regardless of price; the return, if any, is pay for supplying duration over the ",
      "last four trading days."
    ),
    kill_criterion = paste0(
      "Kill if the main bond index providers move their rebalance away from month end, or if ",
      "the pre-registered reversal check (days 1-3 of the next month) shows no partial ",
      "reversal and the quarter-end check shows no larger effect, i.e. the pattern does not ",
      "behave like a flow."
    ),
    combination_rule = paste0(
      "If both p1 and p2 pass, combine them as equal-capital sleeves rebalanced monthly ",
      "(50/50 of capital), one combined series; no other weighting is tried."
    ),
    dependent_var = "net excess return of the long-only deciding series, last four trading days",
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
  adm <- hd_admission_read(strategy = sp$predictor, base_dir = base_dir)
  if (nrow(adm) > 0L) {
    cat("seed_month_end_preregistration: skipped", sp$predictor,
        "(admission row already exists)\n")
    skipped <- skipped + 1L
    next
  }

  idea <- hyp_all[!is.na(hyp_all$predictor) & hyp_all$predictor == sp$predictor &
                    is.na(hyp_all$commit_hash) &
                    !is.na(hyp_all$status) & hyp_all$status == "proposed", ,
                  drop = FALSE]
  idea <- idea[order(idea$timestamp), , drop = FALSE]
  if (nrow(idea) != 1L) {
    stop("expected exactly one unsealed proposed idea row for ", sp$predictor,
         "; found ", nrow(idea), call. = FALSE)
  }

  adm_uuid <- hd_admission_preregister(
    strategy        = sp$predictor,
    hypothesis      = sp$hypothesis,
    expected        = list(target_regime = sp$target_regime),
    reviewer        = "owner",
    mechanism       = sp$mechanism,
    counterparty    = sp$counterparty,
    kill_criterion  = sp$kill_criterion,
    mechanism_status = "untested",
    combination_rule = sp$combination_rule,
    expected_sharpe = 0.5,
    ann_factor      = 12,
    base_dir        = base_dir
  )
  Sys.sleep(2)  # the revision row's timestamp must be strictly later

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

  cat("seed_month_end_preregistration: written", sp$predictor, "\n")
  cat("  admission uuid:", adm_uuid, "\n")
  cat("  testing uuid:  ", rev_row$uuid[[1]], "\n")
  written <- written + 2L
  Sys.sleep(2)
}

cat(sprintf("seed_month_end_preregistration: written=%d skipped=%d\n", written, skipped))
cat("K =", hd_strategy_spec_trial_count(base_dir = base_dir), "\n")
