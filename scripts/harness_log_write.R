# The ONLY place the research harness writes to the research log (#1270).
#
# These functions live in scripts/, not R/, because gate S47 forbids any R/ code from
# naming a log writer: a build or a target must never write the log (research-log-honesty).
# A study run is a script someone starts, never a target.
#
# Source after R/harness_*.R and the historicaldata package. Every function takes the
# log's base_dir; NULL is the committed log, so tests always pass a temporary one.

#' Log a study BEFORE any result exists
#'
#' Order: the admission row, one sealed hypothesis row (status testing), one implementation
#' row per trial in a single batch, then a read-back that must find exactly the trials.
#' A study whose hash is already logged is not logged again.
#' @return List: study_hash, hyp_uuid, logged (TRUE when new rows were written).
hx_log_study <- function(study, trials, base_dir = NULL) {
  study_hash <- hx_study_hash(study, trials)
  have <- hx_find_logged(study_hash, base_dir)
  if (nrow(have) > 0L) {
    hx_assert_logged(study, trials, base_dir)
    return(list(study_hash = study_hash, hyp_uuid = have$uuid, logged = FALSE))
  }
  do.call(hd_admission_preregister, hx_admission_args(study, trials, base_dir))
  hyp <- hx_hypothesis_row(study, study_hash, trials)
  impl <- hx_impl_rows(study, trials, hyp$uuid)
  hd_rlog_append("hypotheses", hyp, base_dir = base_dir)
  hd_rlog_append("implementations", impl, base_dir = base_dir)
  hx_assert_logged(study, trials, base_dir)
  list(study_hash = study_hash, hyp_uuid = hyp$uuid, logged = TRUE)
}

#' Log the results and the status of a run
#'
#' One results row per trial and one status row, only for a study already logged; a study
#' whose results are already in the log is compared, not written again.
#' @param report From hx_report().
#' @return List: wrote (TRUE/FALSE) and, when not written, the comparison.
hx_log_results <- function(study, trials, report, base_dir = NULL, run_date = Sys.Date()) {
  hyp_uuid <- hx_assert_logged(study, trials, base_dir)
  study_hash <- hx_study_hash(study, trials)
  prior <- hx_compare_logged(study_hash, report$log_metrics, base_dir)
  if (prior$n_logged > 0L) return(list(wrote = FALSE, comparison = prior))
  impl <- hd_rlog_query("implementations", base_dir = base_dir)
  impl <- impl[!is.na(impl$parent_uuid) & impl$parent_uuid == hyp_uuid, , drop = FALSE]
  impl_uuid <- stats::setNames(impl$uuid, .hx_json_field(impl$params_json, "trial_id"))
  rows <- hx_results_rows(study, study_hash, report$log_metrics, impl_uuid, run_date)
  hd_rlog_append("results", rows, base_dir = base_dir)
  if (!is.na(report$decision$status)) {
    hd_rlog_append("hypotheses",
                   hx_status_row(study, study_hash, hyp_uuid, report$decision$status,
                                 report$decision$reason), base_dir = base_dir)
  }
  list(wrote = TRUE, comparison = NULL)
}
