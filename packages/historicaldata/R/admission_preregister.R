# Strategy Admission Pre-Registration via the Research Log (#496, supersedes PR #511)
#
# PR #511 added a bespoke `strategy_admission` table (registry_admission.R)
# whose upsert-by-strategy silently overwrote expectations on re-registration
# with no seal and no audit trail -- exactly the "resulting"/post-hoc
# rationalisation failure pre-registration exists to prevent (see
# .claude/rules/research-log-honesty.md and .claude/rules/resulting-prohibition.md).
#
# This module records a strategy-admission hypothesis as a `hypotheses` row
# in the EXISTING research-log store (research_log.R, research_log_seal.R)
# instead: sealed at inception via hd_rlog_seal(), append-only (no upsert, no
# UPDATE statement anywhere in this file), and a revision is a NEW row whose
# parent_uuid links back to the sealed row it revises -- never a silent
# overwrite. See #902 for the additional counterparty/kill_criterion fields.
#
# Field mapping onto the `hypotheses` schema (research_log.R):
#   economic_claim  -- the admission hypothesis (free text rationale)
#   dependent_var   -- fixed: "portfolio_incremental_sharpe" (what admission
#                      is actually a claim about -- the PORTFOLIO's
#                      risk-adjusted return, not the candidate's own return)
#   predictor       -- the candidate strategy identifier
#   sample_spec     -- the expected target regime (where a value was
#                      supplied) -- the closest existing field to "what
#                      regime/sample this hypothesis is scoped to"
#   null_hypothesis -- fixed, standard null for this hypothesis class
#   status          -- hd_rlog_statuses() vocabulary; "proposed" at
#                      pre-registration time
#   extra_json      -- everything the hypotheses schema has no column for:
#                      reviewer, expected_incr_sharpe, expected_var_reduction,
#                      expected_target_regime, expected_max_corr,
#                      counterparty (#902), kill_criterion (#902),
#                      mechanism, mechanism_status, combination_rule,
#                      falsification_run_id (#587; sealed with seal v2
#                      "sha256-v2-admission", except mechanism_status),
#                      expected_sharpe + its detection-power requirement,
#                      and the gate_result (if supplied), tagged
#                      kind = "strategy_admission" so hd_admission_read() can
#                      find these rows among all other hypotheses.

# ── Private helpers ──────────────────────────────────────────────────────────

.admission_empty_tibble <- function() {
  tibble::tibble(
    uuid                    = character(),
    parent_uuid             = character(),
    strategy                = character(),
    hypothesis              = character(),
    status                  = character(),
    commit_hash             = character(),
    sealed_at               = as.POSIXct(character()),
    admitted_at             = as.POSIXct(character()),
    reviewer                = character(),
    mechanism               = character(),
    mechanism_status        = character(),
    combination_rule        = character(),
    falsification_run_id    = character(),
    seal_method             = character(),
    counterparty            = character(),
    kill_criterion          = character(),
    expected_incr_sharpe    = double(),
    expected_var_reduction  = double(),
    expected_target_regime  = character(),
    expected_max_corr       = double(),
    expected_sharpe         = double(),
    min_n_years             = double(),
    min_n_years_corrected   = double(),
    gate_overall            = character()
  )
}

# Pull one field out of a parsed extra_json list, or NA of the right type.
.admission_field <- function(parsed, field, na_value) {
  vapply(parsed, function(x) {
    v <- if (is.null(x)) NULL else x[[field]]
    if (is.null(v) || length(v) == 0L || (is.character(v) && !nzchar(v))) {
      na_value
    } else {
      v[[1]]
    }
  }, na_value)
}

# Single non-NA, non-blank character string.
.adm_nonempty_string <- function(x) {
  is.character(x) && length(x) == 1L && !is.na(x) && nzchar(trimws(x))
}

# Single non-blank string on ONE line (no CR / LF): a sealed free-text field
# must not carry a line break, which would blur the seal's line-based layout.
.adm_oneline_string <- function(x) {
  .adm_nonempty_string(x) && !grepl("[\r\n]", x)
}

# One home for the two admission-gate patterns (#587). The writer and the S51
# gate (R/strategy_verdict.R) both call the exported validators below.
.ADM_KILL_BAD_RE <- "underperform|sharpe|drawdown|[0-9]+ years? of"
.ADM_MECH_TOKEN_RE <- "\\[(?:doi:[^\\]\\s]+|#[0-9]+|wiki:[^\\]\\s]+)\\]\\s*$"

# Look up one falsification run in bt.run (NULL when it cannot be resolved).
# Parameterised SELECT (no string pasting), the convention of registry_*.R:
# dbplyr is not a dependency of this package.
.adm_resolve_run <- function(con, run_id) {
  if (is.null(con) || !.adm_nonempty_string(run_id)) return(NULL)
  has_table <- DBI::dbGetQuery(
    con,
    paste0("SELECT COUNT(*) AS n FROM information_schema.tables ",
           "WHERE table_schema = ? AND table_name = ?"),
    params = list("bt", "run")
  )$n
  if (!isTRUE(has_table > 0)) {
    cli::cli_abort(c(
      "x" = "The registry connection {.arg con} has no {.code bt.run} table.",
      "i" = "{.arg falsification_run_id} cannot be resolved; pass a registry opened with {.fn hd_registry_open}."
    ))
  }
  DBI::dbGetQuery(
    con,
    "SELECT run_uuid, strategy_id, pipeline_version FROM bt.run WHERE run_uuid = ?",
    params = list(run_id)
  )
}

#' Admission-gate validators (mechanism, kill criterion, C1)
#'
#' The checks [hd_admission_preregister()] applies at write time, exported so
#' the S51 gate re-applies exactly the same rules to rows already in the
#' research log. All are vectorised and never return `NA`: an `NA` or blank
#' input is `FALSE`.
#'
#' * `hd_admission_mechanism_ok()`: one line (no line break) ending in a
#'   source token `[doi:...]`, `[#nnn]` or `[wiki:...]`.
#' * `hd_admission_kill_ok()`: non-blank, and NOT returns-based. A kill
#'   criterion matching `underperform|sharpe|drawdown|[0-9]+ years? of`
#'   (case-insensitive) is rejected: returns-based kill rules are
#'   outcome-driven (`underperformance-prior`, `resulting-prohibition`).
#' * `hd_admission_c1_ok()`: C1. TRUE when `status` is `"untested"`, or when
#'   `run_id` is the `run_uuid` of a row of `runs` whose `strategy_id` equals
#'   `strategy` and whose `pipeline_version` is `"falsification"`.
#'
#' @param x Character vector to check.
#' @param status,run_id,strategy Character vectors (recycled): the
#'   `mechanism_status`, the `falsification_run_id` and the strategy.
#' @param runs `NULL` or a data frame with `run_uuid`, `strategy_id` and
#'   `pipeline_version` (rows of `bt.run`). `NULL` resolves nothing.
#' @return Logical vector, never `NA`.
#' @family governance
#' @name hd_admission_validators
#' @examples
#' hd_admission_mechanism_ok("Funds de-risk after volatility spikes [#587]")
#' hd_admission_kill_ok(c("the VIX closes above 35 on five consecutive days",
#'                        "Sharpe < 0"))
NULL

#' @rdname hd_admission_validators
#' @export
hd_admission_mechanism_ok <- function(x) {
  x <- as.character(x)
  ok <- !is.na(x) & !grepl("[\r\n]", x)
  ok[ok] <- grepl(.ADM_MECH_TOKEN_RE, x[ok], perl = TRUE)
  ok
}

#' @rdname hd_admission_validators
#' @export
hd_admission_kill_ok <- function(x) {
  x <- as.character(x)
  ok <- !is.na(x) & nzchar(trimws(x))
  ok[ok] <- !grepl(.ADM_KILL_BAD_RE, x[ok], ignore.case = TRUE)
  ok
}

#' @rdname hd_admission_validators
#' @export
hd_admission_c1_ok <- function(status, run_id, strategy, runs = NULL) {
  n <- max(length(status), length(run_id), length(strategy))
  status   <- rep_len(as.character(status), n)
  run_id   <- rep_len(as.character(run_id), n)
  strategy <- rep_len(as.character(strategy), n)
  ok <- !is.na(status) & status == "untested"
  have_runs <- is.data.frame(runs) && nrow(runs) > 0L &&
    all(c("run_uuid", "strategy_id", "pipeline_version") %in% names(runs))
  if (have_runs) {
    hit <- vapply(seq_len(n), function(i) {
      !is.na(run_id[i]) && !is.na(strategy[i]) && any(
        runs$run_uuid %in% run_id[i] &
          runs$strategy_id %in% strategy[i] &
          runs$pipeline_version %in% "falsification"
      )
    }, logical(1))
    ok <- ok | (!is.na(status) & hit)
  }
  ok
}

# ── Writer ────────────────────────────────────────────────────────────────────

#' Pre-register a strategy-admission hypothesis in the research log
#'
#' Records a candidate strategy's admission hypothesis as a SEALED
#' (see [hd_rlog_seal()]) row in the research log's `hypotheses` table,
#' following [research-log-honesty](../../../.claude/rules/research-log-honesty.md):
#' sealed at inception, before any outcome is known, and never silently
#' overwritten. If a SEALED admission hypothesis already exists for
#' `strategy`, this function aborts unless `revises = TRUE`, in which case
#' the new row's `parent_uuid` links back to the prior sealed row -- a
#' revision is always a new, linked row, never an edit to the old one (the
#' research log is append-only in any case: there is no UPDATE path here).
#'
#' @param strategy Character. Unique strategy identifier (matches
#'   `strategy_names$code_name` convention).
#' @param hypothesis Character. Free-text rationale for admission (evidence,
#'   not outcome -- see `.claude/rules/resulting-prohibition.md`).
#' @param expected A named list of pre-registered expectations:
#'   \describe{
#'     \item{incr_sharpe}{Numeric. Expected incremental Sharpe contribution.}
#'     \item{var_reduction}{Numeric. Expected annualised variance reduction.}
#'     \item{target_regime}{Character. Market regime the strategy is designed
#'       for (e.g. `"trending"`, `"mean-reverting"`, `"all-weather"`).}
#'     \item{max_corr}{Numeric. Maximum expected correlation with existing
#'       strategies.}
#'   }
#'   Missing list elements are stored as `NA`.
#' @param reviewer Character. Name or GitHub handle of the reviewer. Required.
#' @param mechanism Character. REQUIRED. One line stating the economic
#'   mechanism, ending with a source token: `[doi:...]`, `[#nnn]` (an issue)
#'   or `[wiki:...]` (a wiki page). A mechanism with no source aborts.
#' @param counterparty Character, one line. REQUIRED (NA, empty or a line
#'   break aborts). Who is on the other side of the trade, and why this
#'   strategy, rather than a larger participant, earns the return (#902 row 5
#'   -- "If I can't name the mechanism and the counterparty, I don't have an
#'   edge"; #587).
#' @param kill_criterion Character, one line. REQUIRED (NA, empty or a line
#'   break aborts). An
#'   observable condition under which this strategy is withdrawn, stated
#'   BEFORE admission (#902 row 9). A returns-based rule (matching
#'   `underperform`, `sharpe`, `drawdown` or `N years of`, case-insensitive)
#'   aborts: such rules are outcome-driven (`underperformance-prior`,
#'   `resulting-prohibition`).
#' @param mechanism_status Character: one of `"untested"` (default),
#'   `"confirmed"`, `"weakening"`, `"falsified"`. Anything other than
#'   `"untested"` aborts unless `falsification_run_id` resolves (via `con`) to
#'   a `bt.run` row with `pipeline_version = "falsification"` for the same
#'   strategy (C1). The status is NOT part of the seal: it moves, and each
#'   move is a new row recorded with `revises = TRUE`.
#' @param combination_rule Character scalar on one line, or `NA_character_`
#'   (default). How this strategy would be combined with the others. Sealed.
#' @param falsification_run_id Character or `NA_character_` (default). The
#'   `bt.run.run_uuid` that supports a `mechanism_status` other than
#'   `"untested"`.
#' @param con A DBI connection to the registry (see [hd_registry_open()]),
#'   used only to resolve `falsification_run_id`. Default `NULL`.
#' @param expected_sharpe Numeric scalar > 0, or `NA_real_` (default). The
#'   Sharpe ratio this strategy is expected to deliver. When supplied,
#'   [hd_detection_power()] is called to compute the sample (in years) that
#'   would be needed to detect it, recorded alongside the expectation --
#'   `.claude/rules/detection-power-required.md` requirement 4: state the
#'   required sample BEFORE backtesting, not after.
#' @param ann_factor Numeric. Periods per year, passed to
#'   [hd_detection_power()] when `expected_sharpe` is supplied. Default `12`.
#' @param n_tests,correction Passed to [hd_detection_power()]'s
#'   multiple-testing correction. Defaults `1`, `"none"`.
#' @param target_power Passed to [hd_detection_power()]. Default `0.80`.
#' @param gate_result Optional tibble returned by [hd_strategy_value_gate()].
#'   If supplied, its `attr(gate_result, "overall")` is recorded and the full
#'   tibble is serialised into `extra_json` via [jsonlite::toJSON()].
#' @param revises Logical. Must be `TRUE` to pre-register a strategy that
#'   already has a SEALED admission hypothesis -- see Details. Default
#'   `FALSE`.
#' @param base_dir Override research-log base directory (see
#'   [hd_rlog_path()]).
#' @param seal Logical. Seal the new row immediately via [hd_rlog_seal()]
#'   with `method = "sha256-v2-admission"`, which hashes the six v1 claim
#'   fields plus `mechanism`, `counterparty`, `kill_criterion`,
#'   `combination_rule` and the pre-registered `expected_*` fields. Default
#'   `TRUE`. Set `FALSE` only for genuinely provisional drafts that are not
#'   yet a real pre-registration.
#'
#' @return Invisibly returns the new row's `uuid` (character).
#' @family governance
#' @export
#' @examples
#' \dontrun{
#' hd_admission_preregister(
#'   strategy       = "trend_em",
#'   hypothesis     = "Adds trend-following diversification in EM; uncorrelated with value tilt",
#'   expected       = list(incr_sharpe = 0.08, var_reduction = 0.002,
#'                         target_regime = "trending", max_corr = 0.35),
#'   reviewer       = "john",
#'   mechanism      = "Risk-limited funds cut exposure after volatility spikes [#587]",
#'   counterparty   = "Risk-limited funds forced to cut exposure regardless of price",
#'   kill_criterion = "the VIX closes above 35 on five consecutive trading days",
#'   expected_sharpe = 0.6
#' )
#' }
hd_admission_preregister <- function(
    strategy,
    hypothesis,
    expected        = list(),
    reviewer,
    mechanism,
    counterparty    = NA_character_,
    kill_criterion  = NA_character_,
    mechanism_status = c("untested", "confirmed", "weakening", "falsified"),
    combination_rule = NA_character_,
    falsification_run_id = NA_character_,
    con             = NULL,
    expected_sharpe = NA_real_,
    ann_factor      = 12,
    n_tests         = 1,
    correction      = c("none", "bonferroni"),
    target_power    = 0.80,
    gate_result     = NULL,
    revises         = FALSE,
    base_dir        = NULL,
    seal            = TRUE) {

  correction <- match.arg(correction)

  if (!is.character(strategy) || length(strategy) != 1L || !nzchar(strategy)) {
    cli::cli_abort(c(
      "x" = "{.arg strategy} must be a non-empty character string.",
      "i" = "Got {.val {strategy}}."
    ))
  }
  if (!is.character(hypothesis) || length(hypothesis) != 1L || !nzchar(hypothesis)) {
    cli::cli_abort(c(
      "x" = "{.arg hypothesis} must be a non-empty character string.",
      "i" = "Got {.val {hypothesis}}."
    ))
  }
  if (missing(reviewer) || !is.character(reviewer) || length(reviewer) != 1L || !nzchar(reviewer)) {
    cli::cli_abort(c(
      "x" = "{.arg reviewer} must be a non-empty character string.",
      "i" = "Got {.val {reviewer}}."
    ))
  }

  # ── Admission gate (#587): mechanism, counterparty, kill criterion, C1 ────
  # Placed AFTER the three checks above so their error text is unchanged.
  if (missing(mechanism) || !isTRUE(hd_admission_mechanism_ok(mechanism))) {
    cli::cli_abort(c(
      "x" = "{.arg mechanism} must be one line ending in a source token.",
      "i" = "Accepted tokens: {.code [doi:...]}, {.code [#nnn]} or {.code [wiki:...]}.",
      "i" = "Got {.val {if (missing(mechanism)) NA_character_ else mechanism}}."
    ))
  }
  if (!.adm_oneline_string(counterparty)) {
    cli::cli_abort(c(
      "x" = "{.arg counterparty} must be a non-empty character string on one line.",
      "i" = "Name who is on the other side and why this strategy earns the return (#587).",
      "i" = "Got {.val {counterparty}}."
    ))
  }
  if (!.adm_oneline_string(kill_criterion)) {
    cli::cli_abort(c(
      "x" = "{.arg kill_criterion} must be a non-empty character string on one line.",
      "i" = "State an observable condition for withdrawing the strategy, BEFORE admission.",
      "i" = "Got {.val {kill_criterion}}."
    ))
  }
  if (!isTRUE(hd_admission_kill_ok(kill_criterion))) {
    bad_re <- .ADM_KILL_BAD_RE  # a cli `{}` expression starting with a dot is a style
    cli::cli_abort(c(
      "x" = "{.arg kill_criterion} is returns-based.",
      "i" = "A rule matching {.code {bad_re}} is outcome-driven: see the {.val underperformance-prior} rule (and {.val resulting-prohibition}).",
      "i" = "Use an observable trigger (for example a market-state level), not a performance threshold.",
      "i" = "Got {.val {kill_criterion}}."
    ))
  }
  if (length(combination_rule) != 1L ||
      (!is.na(combination_rule) && !.adm_oneline_string(combination_rule))) {
    cli::cli_abort(c(
      "x" = "{.arg combination_rule} must be NA or a non-empty character string on one line.",
      "i" = "Got {.val {combination_rule}}."
    ))
  }
  mechanism_status <- match.arg(mechanism_status)
  if (!identical(mechanism_status, "untested")) {
    # C1: a status beyond "untested" must rest on a recorded falsification run
    # for THIS strategy. No writer produces such runs yet, so nothing can
    # leave "untested" until one exists -- intended.
    runs <- .adm_resolve_run(con, falsification_run_id)
    if (!isTRUE(hd_admission_c1_ok(mechanism_status, falsification_run_id,
                                   strategy, runs))) {
      cli::cli_abort(c(
        "x" = "{.arg mechanism_status} {.val {mechanism_status}} needs a falsification run.",
        "i" = paste0(
          "{.arg falsification_run_id} must resolve, via {.arg con}, to a ",
          "{.code bt.run} row with {.code pipeline_version = \"falsification\"} ",
          "for strategy {.val {strategy}}."
        ),
        "i" = "Got {.arg falsification_run_id} = {.val {falsification_run_id}}."
      ))
    }
  }

  # ── Sealed-claim guard: never silently overwrite (research-log-honesty) ──
  existing <- hd_admission_read(strategy = strategy, base_dir = base_dir)
  parent_uuid <- NA_character_
  if (nrow(existing) > 0L) {
    sealed_existing <- existing[!is.na(existing$commit_hash) & nzchar(existing$commit_hash), , drop = FALSE]
    if (nrow(sealed_existing) > 0L) {
      if (!isTRUE(revises)) {
        latest <- sealed_existing[order(sealed_existing$sealed_at), ][nrow(sealed_existing), ]
        cli::cli_abort(c(
          "x" = "A sealed admission hypothesis already exists for strategy {.val {strategy}}.",
          "i" = "Sealed at {.val {format(latest$sealed_at)}}; uuid {.val {latest$uuid}}.",
          "i" = paste0(
            "Pass {.arg revises} = TRUE to record this as a NEW row that links back to ",
            "the sealed claim -- a sealed hypothesis is never silently overwritten ",
            "(.claude/rules/research-log-honesty.md)."
          )
        ))
      }
      latest <- sealed_existing[order(sealed_existing$sealed_at), ][nrow(sealed_existing), ]
      parent_uuid <- latest$uuid
    }
  }

  # ── Expected-metric extraction ────────────────────────────────────────────
  exp_incr_sharpe <- expected[["incr_sharpe"]]    %||% NA_real_
  exp_var_reduc   <- expected[["var_reduction"]]  %||% NA_real_
  exp_regime      <- expected[["target_regime"]]  %||% NA_character_
  exp_max_corr    <- expected[["max_corr"]]       %||% NA_real_

  # ── Detection power on the EXPECTED Sharpe (requirement 4: state the
  # required sample BEFORE backtesting) ─────────────────────────────────────
  detection <- NULL
  if (!is.na(expected_sharpe)) {
    if (!is.numeric(expected_sharpe) || expected_sharpe <= 0) {
      cli::cli_abort(c(
        "x" = "{.arg expected_sharpe} must be NA or a single positive number.",
        "i" = "Got {.val {expected_sharpe}}."
      ))
    }
    detection <- hd_detection_power(
      sharpe_annual = expected_sharpe,
      ann_factor    = ann_factor,
      target_power  = target_power,
      n_tests       = n_tests,
      correction    = correction
    )
  }

  gate_overall <- NA_character_
  gate_json    <- NULL
  if (!is.null(gate_result)) {
    rlang::check_installed("jsonlite")
    gate_overall <- attr(gate_result, "overall") %||% NA_character_
    gate_json    <- jsonlite::toJSON(as.data.frame(gate_result), auto_unbox = TRUE)
  }

  rlang::check_installed("jsonlite")
  extra <- list(
    kind                    = "strategy_admission",
    reviewer                = reviewer,
    mechanism               = mechanism,
    mechanism_status        = mechanism_status,
    combination_rule        = combination_rule,
    falsification_run_id    = falsification_run_id,
    counterparty            = counterparty,
    kill_criterion          = kill_criterion,
    expected_incr_sharpe    = exp_incr_sharpe,
    expected_var_reduction  = exp_var_reduc,
    expected_target_regime  = exp_regime,
    expected_max_corr       = exp_max_corr,
    expected_sharpe         = expected_sharpe,
    detection_min_n_years   = if (is.null(detection)) NA_real_ else detection$min_n_years,
    detection_min_n_years_corrected = if (is.null(detection)) NA_real_ else detection$min_n_years_corrected,
    detection_n_tests       = if (is.null(detection)) NA_real_ else detection$n_tests,
    detection_correction    = if (is.null(detection)) NA_character_ else detection$correction,
    gate_overall            = gate_overall,
    gate_detail_json        = if (is.null(gate_json)) NA_character_ else as.character(gate_json)
  )

  row <- tibble::tibble(
    uuid            = hd_rlog_uuid(),
    parent_uuid     = parent_uuid,
    economic_claim  = hypothesis,
    dependent_var   = "portfolio_incremental_sharpe",
    predictor       = strategy,
    sample_spec     = exp_regime,
    null_hypothesis = paste0(
      "Candidate strategy '", strategy, "' adds no incremental value to the ",
      "existing portfolio (incremental Sharpe <= 0, no diversification benefit)."
    ),
    status          = "proposed",
    extra_json      = as.character(jsonlite::toJSON(
      extra, auto_unbox = TRUE, null = "null", na = "null", digits = NA
    ))
  )

  if (isTRUE(seal)) {
    # v2: also hashes mechanism, counterparty, kill_criterion, combination_rule
    # and the expected_* fields held in extra_json (see hd_rlog_seal()).
    row <- hd_rlog_seal(row, method = "sha256-v2-admission")
  }

  hd_rlog_append("hypotheses", row, base_dir = base_dir)

  invisible(row$uuid[[1]])
}

# ── Reader ────────────────────────────────────────────────────────────────────

#' Read strategy-admission pre-registrations from the research log
#'
#' Returns every `hypotheses` row written by [hd_admission_preregister()]
#' (identified by `extra_json$kind == "strategy_admission"`), with the
#' admission-specific fields unpacked into columns. A strategy that has been
#' revised (see [hd_admission_preregister()]'s `revises` argument) appears
#' as multiple rows linked via `parent_uuid` -- this function returns ALL of
#' them (oldest first); pass `strategy` to filter, or take the last row per
#' `strategy` for "current" expectations.
#'
#' @param strategy Optional character scalar. If supplied, returns only rows
#'   for this strategy.
#' @param base_dir Override research-log base directory (see
#'   [hd_rlog_path()]).
#' @return A tibble, one row per pre-registration, oldest first. Zero rows
#'   (with the correct columns) if no admission hypotheses have been
#'   recorded yet.
#' @family governance
#' @export
#' @examples
#' \dontrun{
#' hd_admission_read()
#' hd_admission_read(strategy = "trend_em")
#' }
hd_admission_read <- function(strategy = NULL, base_dir = NULL) {
  rows <- tryCatch(
    hd_rlog_query("hypotheses", base_dir = base_dir),
    warning = function(w) hd_rlog_schema("hypotheses")
  )
  if (nrow(rows) == 0L) return(.admission_empty_tibble())

  rlang::check_installed("jsonlite")
  parsed <- lapply(rows$extra_json, function(x) {
    if (is.na(x) || !nzchar(x)) return(NULL)
    tryCatch(jsonlite::fromJSON(x), error = function(e) NULL)
  })
  is_admission <- vapply(parsed, function(x) {
    !is.null(x) && !is.null(x$kind) && identical(x$kind[[1]], "strategy_admission")
  }, logical(1))

  rows   <- rows[is_admission, , drop = FALSE]
  parsed <- parsed[is_admission]
  if (nrow(rows) == 0L) return(.admission_empty_tibble())

  out <- tibble::tibble(
    uuid                   = rows$uuid,
    parent_uuid            = rows$parent_uuid,
    strategy               = rows$predictor,
    hypothesis             = rows$economic_claim,
    status                 = rows$status,
    commit_hash            = rows$commit_hash,
    sealed_at              = rows$sealed_at,
    admitted_at            = rows$timestamp,
    reviewer               = .admission_field(parsed, "reviewer", NA_character_),
    mechanism              = .admission_field(parsed, "mechanism", NA_character_),
    mechanism_status       = .admission_field(parsed, "mechanism_status", NA_character_),
    combination_rule       = .admission_field(parsed, "combination_rule", NA_character_),
    falsification_run_id   = .admission_field(parsed, "falsification_run_id", NA_character_),
    seal_method            = rows$seal_method,
    counterparty          = .admission_field(parsed, "counterparty", NA_character_),
    kill_criterion         = .admission_field(parsed, "kill_criterion", NA_character_),
    expected_incr_sharpe   = as.double(.admission_field(parsed, "expected_incr_sharpe", NA_real_)),
    expected_var_reduction = as.double(.admission_field(parsed, "expected_var_reduction", NA_real_)),
    expected_target_regime = .admission_field(parsed, "expected_target_regime", NA_character_),
    expected_max_corr      = as.double(.admission_field(parsed, "expected_max_corr", NA_real_)),
    expected_sharpe        = as.double(.admission_field(parsed, "expected_sharpe", NA_real_)),
    min_n_years            = as.double(.admission_field(parsed, "detection_min_n_years", NA_real_)),
    min_n_years_corrected  = as.double(.admission_field(parsed, "detection_min_n_years_corrected", NA_real_)),
    gate_overall           = .admission_field(parsed, "gate_overall", NA_character_)
  )

  out <- out[order(out$sealed_at, out$admitted_at), ]

  if (!is.null(strategy)) {
    out <- out[!is.na(out$strategy) & out$strategy == strategy, , drop = FALSE]
  }

  tibble::as_tibble(out)
}
