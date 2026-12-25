# Log the two Kalshi trials of #1215 in the research log, so the trial count K rises by two.
#
# K (hd_strategy_spec_trial_count(), target strat_k_trials_logged, #1107) is the number of
# distinct specifications in the research log. #1215 adds two, whether or not Step 2 passes:
#   1. the Revision 1 gate change (made after seeing a gate result: a forking path);
#   2. the one pre-registered Step 2 pooled test.
# Each trial gets, in this order and each step skipped when already done:
#   a. a v2-sealed admission row (hd_admission_preregister(); the S51 admission gate needs one
#      before a group's first counted row);
#   b. a `testing` hypothesis row and one implementation row carrying the parameters;
#   c. the outcome as a later, explicit status row (append-only).
#
# HONESTY NOTE, repeated in each admission row: these rows were written AFTER the Step 2 result
# was computed (the admission gate was met only when verify.sh failed on the first, unsealed
# attempt). Their seal therefore does not date the pre-registration. The governing
# pre-registration is the plan mirrored in #1215, written before any outcome data was read.
#
# Run (repo root):
#   nix develop . --command Rscript scripts/seed_kalshi_step2_trials.R <base_dir>
# base_dir (the research-log directory, for example inst/extdata/research_log of THIS tree) is
# REQUIRED: the package default resolves against whichever tree is calling.

args <- commandArgs(trailingOnly = TRUE)
if (length(args) < 1L || !nzchar(args[[1]])) {
  stop("seed_kalshi_step2_trials: pass the research-log base_dir as the first argument; ",
       "there is no default.", call. = FALSE)
}
base_dir <- normalizePath(args[[1]], mustWork = TRUE)

pkg_dir <- file.path(dirname(normalizePath(sub("^--file=", "", grep("^--file=",
  commandArgs(FALSE), value = TRUE)[1]))), "..", "packages", "historicaldata")
pkgload::load_all(normalizePath(pkg_dir), quiet = TRUE)

LATE <- paste0(
  "Logged after the Step 2 result was computed: this seal does not date the pre-registration, ",
  "which is the plan mirrored in issue #1215."
)
# The revised gate was not pre-registered: Revision 1 was made after the original gate's result
# was seen (before any outcome data), so it is a forking path, not a pre-registered test.
LATE_GATE <- paste0(
  "Logged after the Step 2 result was computed: this seal does not date the revision. The revised ",
  "gate was chosen after the original gate's result was seen and before any outcome data were ",
  "read (Revision 1 of the plan mirrored in issue #1215); it is a forking path, not a ",
  "pre-registered test."
)

trials <- list(
  list(
    claim = paste0(
      "The standard deviation s of the Kalshi implied distribution of a scheduled US release ",
      "separates events well enough to serve as a ranking and split variable: under the revised ",
      "gate no rounded value of s holds more than 25% of a type's events and no more than 25% of ",
      "events with 8 priors tie the prior median. ", LATE_GATE
    ),
    preregistered = FALSE,
    predictor = "Kalshi s gate, Revision 1 (#1215)",
    dependent_var = "share of events at one rounded value of s; share tying the prior median",
    sample_spec = "usable settled Kalshi events of four release types (Fed rate, CPI, unemployment, GDP)",
    null_hypothesis = "A type with more than 25% of events at one value, or tying the median, drops out",
    mechanism = "A rank and a median split break on ties, so the gate tests the tie structure of s directly [#1215]",
    counterparty = "None: a data-quality gate for a sizing input, not a trade; it takes no position against anyone.",
    kill_criterion = "Kill if fewer than 80 usable event days remain after the 8-prior rule, the pre-registered minimum.",
    outcome_status = "supported",
    outcome_note = "all four types passed the revised gate; 125 usable event days after the 8-prior rule",
    params = list(max_share = 0.25, prior_min = 8L, digits = 2L,
                  edge_rule = "one adjacent width beyond the outer strike",
                  distinct_count_condition = "removed"),
    code_ref = "packages/historicaldata/R/kalshi.R::hd_kalshi_gate"
  ),
  list(
    claim = paste0(
      "The percentile u of the Kalshi implied standard deviation among earlier events of the same ",
      "type predicts the normalised absolute release-day move of S&P 500, 2-year and 10-year yields, ",
      "oil, the dollar index and BTC, and halving an equal-risk basket of S&P 500, oil, dollar and ",
      "BTC on above-median days does not lower its Sharpe ratio after a 10 basis point cost. ", LATE
    ),
    preregistered = TRUE,
    predictor = "Kalshi u pooled test (#1215 Step 2)",
    dependent_var = "absolute close-to-close move on the release day over its trailing 30-day mean",
    sample_spec = "event days of the types that passed the revised gate, with at least 8 prior events",
    null_hypothesis = "The u coefficient is not above zero at 5% (month-clustered), or the managed Sharpe is below the unmanaged one",
    mechanism = "Variance falls once a release resolves the uncertainty, so pre-release dispersion in Kalshi prices measures how much is at stake (Diercks, Katz and Wright 2026, FEDS 2026-010) [doi:10.17016/FEDS.2026.010]",
    counterparty = "Holders of full size through scheduled releases, who carry the announcement shock; the book cuts size on high-uncertainty days instead of taking the other side.",
    kill_criterion = "Step 2 does not run if fewer than 80 usable event days remain after the 8-prior rule, the pre-registered minimum.",
    outcome_status = "refuted",
    outcome_note = "u coefficient negative (month-clustered one-sided p 0.98); managed Sharpe below unmanaged",
    params = list(prior_min = 8L, digits = 2L, window = 30L, vol_window = 60L, halve_scale = 0.5,
                  cost = 0.001, alpha = 0.05, cluster = "calendar month", one_sided = TRUE),
    code_ref = "packages/historicaldata/R/kalshi_step2.R::hd_kalshi_step2"
  )
)

extra <- function(...) as.character(jsonlite::toJSON(list(...), auto_unbox = TRUE))
written <- 0L
skipped <- 0L
for (tr in trials) {
  # a. admission row
  adm <- hd_admission_read(strategy = tr$predictor, base_dir = base_dir)
  if (nrow(adm) > 0L) {
    adm_uuid <- adm$uuid[[nrow(adm)]]
    skipped <- skipped + 1L
  } else {
    adm_uuid <- hd_admission_preregister(
      strategy = tr$predictor, hypothesis = tr$claim, expected = list(),
      reviewer = "fixer agent, pending owner review", mechanism = tr$mechanism,
      counterparty = tr$counterparty, kill_criterion = tr$kill_criterion,
      mechanism_status = "untested", base_dir = base_dir
    )
    written <- written + 1L
    Sys.sleep(2)   # the testing row's timestamp must be strictly later than the seal
  }

  # b. testing row and implementation (skipped when the group already has one)
  hyp <- hd_rlog_query("hypotheses", base_dir = base_dir)
  mine <- hyp[!is.na(hyp$predictor) & hyp$predictor == tr$predictor & hyp$status == "testing" &
                !is.na(hyp$economic_claim) & hyp$economic_claim == tr$claim, , drop = FALSE]
  if (nrow(mine) > 0L) {
    hyp_id <- mine$uuid[[1]]
    skipped <- skipped + 1L
  } else {
    hyp_id <- hd_rlog_uuid()
    hd_rlog_append("hypotheses", tibble::tibble(
      uuid = hyp_id, economic_claim = tr$claim, dependent_var = tr$dependent_var,
      predictor = tr$predictor, sample_spec = tr$sample_spec, null_hypothesis = tr$null_hypothesis,
      status = "testing",
      extra_json = extra(kind = "strategy_idea", preregistered = tr$preregistered, issue = 1215L,
                         admission_uuid = adm_uuid,
                         seal_omitted_reason = paste0("the sealed claim is the admission row ", adm_uuid,
                                                      "; this row only counts the trial"))
    ), base_dir = base_dir)
    hd_rlog_append("implementations", tibble::tibble(
      uuid = hd_rlog_uuid(), parent_uuid = hyp_id, code_ref = tr$code_ref,
      notebook_path = NA_character_,
      params_json = as.character(jsonlite::toJSON(tr$params, auto_unbox = TRUE)),
      extra_json = NA_character_
    ), base_dir = base_dir)
    written <- written + 1L
    Sys.sleep(2)
  }

  # c. the outcome, a later explicit status row
  hyp <- hd_rlog_query("hypotheses", base_dir = base_dir)
  done <- hyp[!is.na(hyp$parent_uuid) & hyp$parent_uuid == hyp_id & hyp$status == tr$outcome_status, , drop = FALSE]
  if (nrow(done) > 0L) {
    skipped <- skipped + 1L
  } else {
    hd_rlog_append("hypotheses", tibble::tibble(
      uuid = hd_rlog_uuid(), parent_uuid = hyp_id, economic_claim = tr$claim,
      dependent_var = tr$dependent_var, predictor = tr$predictor, sample_spec = tr$sample_spec,
      null_hypothesis = tr$null_hypothesis, status = tr$outcome_status,
      extra_json = extra(kind = "strategy_idea", preregistered = tr$preregistered, issue = 1215L,
                         admission_uuid = adm_uuid, outcome = tr$outcome_note)
    ), base_dir = base_dir)
    written <- written + 1L
  }
}
cat(sprintf("seed_kalshi_step2_trials: written=%d skipped=%d\n", written, skipped))
