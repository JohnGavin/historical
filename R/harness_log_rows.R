# Research harness, part 1 (#1270): the rows a study puts in the research log, built as
# plain data. Nothing here writes: the functions that do live in scripts/harness_log_write.R,
# because gate S47 forbids a function in R/ from naming a log writer (a build must never
# write the log, rule research-log-honesty). This file only builds rows and READS the log.
#
# Order of a study's log entries (all before any bar is read for a result):
#   1. the strategy-admission row (mechanism, counterparty, kill criterion; gate S51);
#   2. ONE sealed hypothesis row, status "testing", whose predictor is the strategy name
#      given to the admission row; the study hash and the decision rule are in
#      `sample_spec`, so the seal covers them;
#   3. one implementation row per trial (settings + trial id + dataset version);
#   4. the log is read back and must hold exactly the study's trials.
# After the run: one results row per trial and one status row (claim and predictor
# repeated exactly, so the ledger groups them with the hypothesis).

#' Arguments of the admission call for a study
#' @return Named list for the admission function of the package.
#' @noRd
hx_admission_args <- function(study, trials, base_dir = NULL) {
  list(
    strategy = study$name,
    hypothesis = study$claim,
    expected = list(),
    reviewer = study$reviewer,
    mechanism = study$mechanism,
    counterparty = study$counterparty,
    kill_criterion = study$kill_criterion,
    expected_sharpe = study$expected_effect,
    ann_factor = 365,
    n_tests = nrow(trials),
    correction = "bonferroni",
    base_dir = base_dir
  )
}

# One-line text of what a study covers, hashed with the seal. For "liquid_crypto" it holds
# the values of the market rule, so the seal covers which coins that means.
.hx_sample_spec <- function(study, study_hash) {
  .hx_need_rule(study)
  paste0(
    "window ", format(study$from), " to ", format(study$to), "; markets ",
    paste(study$markets, collapse = ","),
    if (!is.null(study$market_rule)) paste0("; market rule ", hx_canonical_json(study$market_rule)),
    "; bar ", study$bar, "; dataset version ",
    study$version, "; study_hash ", study_hash, "; decision rule: ", study$decision_rule
  )
}

#' The sealed hypothesis row (status "testing")
#' @return One-row tibble, sealed (method v1: uuid, claim, dependent_var, predictor,
#'   sample_spec and null are hashed).
#' @noRd
hx_hypothesis_row <- function(study, study_hash, trials) {
  row <- tibble::tibble(
    uuid = hd_rlog_uuid(),
    parent_uuid = NA_character_,
    economic_claim = study$claim,
    dependent_var = study$metric,
    predictor = study$name,
    sample_spec = .hx_sample_spec(study, study_hash),
    null_hypothesis = study[["null"]],
    status = "testing",
    extra_json = as.character(jsonlite::toJSON(list(
      kind = "harness_study", issue = 1270L, preregistered = TRUE,
      study_hash = study_hash, dataset_version = study$version,
      n_trials = nrow(trials), primary_trial_id = hx_primary_id(study, trials)
    ), auto_unbox = TRUE))
  )
  hd_rlog_seal(row)
}

#' One implementation row per trial
#'
#' The code version (the commit) goes in `extra_json` only: it is not in `params_json`, so it
#' is not part of a trial id or the study hash.
#' @param code_version 40-character commit hash, from [hx_code_version()].
#' @noRd
hx_impl_rows <- function(study, trials, hyp_uuid, code_version) {
  .hx_check_code_version(code_version)
  tibble::tibble(
    uuid = vapply(seq_len(nrow(trials)), function(i) hd_rlog_uuid(), character(1)),
    parent_uuid = hyp_uuid,
    code_ref = "R/harness_engine.R::hx_run",
    notebook_path = NA_character_,
    params_json = vapply(seq_len(nrow(trials)), function(i) {
      hx_canonical_json(c(trials$settings[[i]], list(trial_id = trials$trial_id[i],
                                                       dataset_version = study$version)))
    }, character(1)),
    extra_json = hx_canonical_json(list(code_version = code_version))
  )
}

# The log's own rows of one table, or a zero-row schema when it has no file yet.
.hx_log_rows <- function(table, base_dir) {
  dir <- file.path(hd_rlog_path(base_dir), table)
  if (length(list.files(dir, pattern = "\\.parquet$")) == 0L) return(hd_rlog_schema(table))
  hd_rlog_query(table, base_dir = base_dir)
}

# One field of each extra_json string, as character (NA when absent).
.hx_json_field <- function(js, field) {
  vapply(js, function(x) {
    if (is.na(x) || !nzchar(x) || !isTRUE(jsonlite::validate(x))) return(NA_character_)
    v <- jsonlite::fromJSON(x, simplifyVector = FALSE)[[field]]
    if (is.null(v) || length(v) != 1L || is.list(v)) NA_character_ else as.character(v)
  }, character(1), USE.NAMES = FALSE)
}

#' The hypothesis rows of a study (by study hash) that are in the log
#' @return Tibble of hypothesis rows (zero rows when the study was never logged).
#' @noRd
hx_find_logged <- function(study_hash, base_dir = NULL) {
  h <- .hx_log_rows("hypotheses", base_dir)
  if (nrow(h) == 0L) return(h)
  kind <- .hx_json_field(h$extra_json, "kind")
  hash <- .hx_json_field(h$extra_json, "study_hash")
  h[!is.na(kind) & kind == "harness_study" & !is.na(hash) & hash == study_hash, , drop = FALSE]
}

#' Abort unless the log holds exactly this study's trials
#'
#' One sealed, still-verifying hypothesis row with this study hash, and one implementation
#' row per trial under it, each with the trial id and dataset version of the study. The
#' engine ([hx_run_study()]) calls this first, so no result can exist for a trial the log
#' does not hold.
#' @return Invisibly, the hypothesis uuid.
#' @noRd
hx_assert_logged <- function(study, trials, base_dir = NULL) {
  h <- hx_find_logged(hx_study_hash(study, trials), base_dir)
  if (nrow(h) != 1L) {
    cli::cli_abort(c(
      "x" = "The research log holds {nrow(h)} hypothesis row{?s} for this study; it must hold exactly 1.",
      "i" = "Log the study first (scripts/run_study.R); a result for an unlogged trial is not allowed."
    ))
  }
  if (is.na(h$commit_hash) || !isTRUE(hd_rlog_seal_verify(h)$ok)) {
    cli::cli_abort(c("x" = "The study's hypothesis row is not sealed, or no longer matches its seal."))
  }
  impl <- .hx_log_rows("implementations", base_dir)
  mine <- impl[!is.na(impl$parent_uuid) & impl$parent_uuid == h$uuid, , drop = FALSE]
  ids <- .hx_json_field(mine$params_json, "trial_id")
  ver <- .hx_json_field(mine$params_json, "dataset_version")
  if (nrow(mine) != nrow(trials) || anyNA(ids) || anyDuplicated(ids) > 0L ||
      !setequal(ids, trials$trial_id)) {
    cli::cli_abort(c(
      "x" = "The log holds {nrow(mine)} implementation row{?s} for this study; its {nrow(trials)} trial{?s} must each be there once.",
      "i" = "Log rows and trials differ, so the engine does not run."
    ))
  }
  if (!all(ver == study$version)) {
    cli::cli_abort(c("x" = "A logged implementation row names a different dataset version than the study."))
  }
  invisible(h$uuid)
}

#' Results rows, one per trial, for the whole window
#' @param metrics Tibble: trial_id, partition, n_obs, cagr, sharpe_hac, max_dd,
#'   turnover_annual, and any further columns (stored in extra_json).
#' @param impl_uuid Named character: implementation uuid by trial id.
#' @param run_date Date of the run.
#' @param code_version 40-character commit hash the run was made at (kept in `extra_json`).
#' @noRd
hx_results_rows <- function(study, study_hash, metrics, impl_uuid, run_date, code_version) {
  .hx_check_code_version(code_version)
  extra_cols <- setdiff(names(metrics), c("trial_id", "partition", "n_obs", "cagr",
                                          "sharpe_hac", "max_dd", "turnover_annual"))
  tibble::tibble(
    uuid = vapply(seq_len(nrow(metrics)), function(i) hd_rlog_uuid(), character(1)),
    parent_uuid = unname(impl_uuid[metrics$trial_id]),
    strategy_id = paste0(study$name, ":", metrics$trial_id),
    partition = metrics$partition,
    cagr = metrics$cagr, sharpe_hac = metrics$sharpe_hac, max_dd = metrics$max_dd,
    turnover_annual = metrics$turnover_annual, n_obs = as.integer(metrics$n_obs),
    results_db_run_date = as.Date(run_date),
    extra_json = vapply(seq_len(nrow(metrics)), function(i) {
      hx_canonical_json(c(list(trial_id = metrics$trial_id[i], study_hash = study_hash,
                               code_version = code_version),
                          as.list(metrics[i, extra_cols, drop = FALSE])))
    }, character(1))
  )
}

#' The status row after the run (claim and predictor repeated exactly; not sealed)
#' @param status One of hd_rlog_statuses() other than "testing".
#' @param reason One line: why this status.
#' @noRd
hx_status_row <- function(study, study_hash, hyp_uuid, status, reason) {
  tibble::tibble(
    uuid = hd_rlog_uuid(),
    parent_uuid = hyp_uuid,
    economic_claim = study$claim,
    dependent_var = NA_character_,
    predictor = study$name,
    sample_spec = NA_character_,
    null_hypothesis = NA_character_,
    status = status,
    extra_json = as.character(jsonlite::toJSON(list(
      kind = "harness_study_status", issue = 1270L, preregistered = FALSE,
      seal_omitted_reason = paste0(
        "status row written after the outcome; the claim is sealed in its parent row ",
        hyp_uuid),
      study_hash = study_hash, reason = reason
    ), auto_unbox = TRUE))
  )
}

#' Compare a fresh run with the results already in the log
#'
#' Every trial lands in exactly one of match, differ or missing. A trial matches when the
#' number of days, the HAC Sharpe, the annual growth rate (`cagr`), the largest fall
#' (`max_dd`), the yearly turnover, the net Sharpe, and the paired Sharpe difference with its
#' interval, sign-flip p value and number of pairs are equal within `tol`; NA equals NA, and NA against a number is a difference (a value that
#' turned into NA, or came back from NA, is not "the same"). A logged trial the fresh run
#' does not have is counted as `n_extra`.
#' @param metrics As for [hx_results_rows()] (the report's `log_metrics`).
#' @return List: n_logged, n_match, n_differ, n_missing, n_extra, ok (TRUE only when something
#'   is logged and every trial matches and none is missing or extra).
#' @noRd
hx_compare_logged <- function(study_hash, metrics, base_dir = NULL, tol = 1e-9) {
  r <- .hx_log_rows("results", base_dir)
  hash <- .hx_json_field(r$extra_json, "study_hash")
  r <- r[!is.na(hash) & hash == study_hash, , drop = FALSE]
  id <- .hx_json_field(r$extra_json, "trial_id")
  k <- match(metrics$trial_id, id)
  eq <- function(a, b) {
    a <- as.numeric(a); b <- as.numeric(b)
    (is.na(a) & is.na(b)) | (!is.na(a) & !is.na(b) & abs(a - b) <= tol * pmax(1, abs(a)))
  }
  same <- !is.na(k) & eq(r$sharpe_hac[k], metrics$sharpe_hac) & eq(r$n_obs[k], metrics$n_obs)
  for (f in intersect(c("cagr", "max_dd", "turnover_annual"), names(metrics))) {
    same <- same & eq(r[[f]][k], metrics[[f]])
  }
  for (f in intersect(c("sharpe_net", "paired_diff", "paired_ci_lo", "paired_ci_hi",
                        "paired_p_signflip", "paired_n"), names(metrics))) {
    logged <- as.numeric(.hx_json_field(r$extra_json, f))[k]
    same <- same & eq(logged, metrics[[f]])
  }
  same <- same %in% TRUE
  n_extra <- sum(!id %in% metrics$trial_id)
  n_match <- sum(same); n_differ <- sum(!is.na(k) & !same); n_missing <- sum(is.na(k))
  list(n_logged = nrow(r), n_match = n_match, n_differ = n_differ, n_missing = n_missing,
       n_extra = n_extra,
       ok = nrow(r) > 0L && n_match == nrow(metrics) && n_differ == 0L && n_missing == 0L &&
         n_extra == 0L)
}
