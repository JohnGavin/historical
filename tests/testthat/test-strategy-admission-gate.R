testthat::local_edition(3)
# S51 extension (#587): after the gate timestamp, every research-log group that
# reaches a counted status needs a v2-sealed admission row (mechanism,
# counterparty, kill criterion) sealed BEFORE its first counted row, and every
# non-legacy register row must point at such a group. Three outcomes are never
# collapsed: PASS / FAIL (qa_s51_fail) / INDETERMINATE (qa_s51_indeterminate).
# Each planted fault below must FAIL; the positive controls must PASS.

pkg_path <- if (dir.exists(here::here("packages/historicaldata"))) {
  here::here("packages/historicaldata")
} else {
  file.path(dirname(here::here()), "packages/historicaldata")
}
suppressMessages(pkgload::load_all(pkg_path, quiet = TRUE))
source(here::here("R/strategy_verdict.R"))
source(here::here("R/plan_strategy_verdict.R"))

# Fixtures use their own gate so they never depend on the real one.
gate <- as.POSIXct("2020-01-01", tz = "UTC")
t_after  <- function() as.POSIXct("2099-01-01", tz = "UTC")  # later than any seal made now
t_before <- function() as.POSIXct("2021-01-01", tz = "UTC")  # earlier than any seal made now

.mech <- "Risk-limited funds cut exposure after volatility spikes [#587]"
.cpty <- "Risk-limited funds forced to cut exposure regardless of price"
.kill <- "the VIX closes above 35 on five consecutive trading days"

new_dir <- function() {
  d <- tempfile("rlog-s51-")
  dir.create(d)
  d
}

log_row <- function(d, claim, predictor, status, ts, uuid = hd_rlog_uuid(),
                    extra_json = NULL) {
  row <- tibble::tibble(uuid = uuid, timestamp = ts, economic_claim = claim,
                        predictor = predictor, status = status)
  if (!is.null(extra_json)) row$extra_json <- extra_json
  suppressMessages(suppressWarnings(hd_rlog_append(
    "hypotheses", row, base_dir = d
  )))
  invisible(uuid)
}

admit <- function(d, strategy, ...) {
  args <- list(strategy = strategy, hypothesis = paste("admission of", strategy),
               reviewer = "tester", mechanism = .mech, counterparty = .cpty,
               kill_criterion = .kill, base_dir = d)
  over <- list(...)
  args[names(over)] <- over
  suppressMessages(do.call(hd_admission_preregister, args))
}

hyp <- function(d) hd_rlog_query("hypotheses", base_dir = d)

reg <- function(ids = "new_strat", uuids = NA_character_) {
  tibble::tibble(strategy_id = ids, reason = NA_character_,
                 hypothesis_uuid = uuids)
}

# S51 admission table -> the same abort path the target uses.
run_gate <- function(register, hypotheses, ...) {
  check_strategy_register(
    build_admission_gate_table(register, hypotheses, gate = gate, ...)
  )
}

test_that("a post-gate group logged straight to refuted with no admission FAILS", {
  d <- new_dir()
  log_row(d, "claim-a", "strat_a", "refuted", t_after())
  expect_error(run_gate(reg(character(), character()), hyp(d)),
               class = "qa_s51_fail")
})

test_that("positive control: the same group with an earlier v2 admission PASSES", {
  d <- new_dir()
  admit(d, "strat_a")
  log_row(d, "claim-a", "strat_a", "refuted", t_after())
  out <- run_gate(reg(character(), character()), hyp(d))
  expect_identical(attr(out, "summary")[["fail"]], 0L)
  expect_identical(attr(out, "summary")[["pass"]], 1L)
})

test_that("an admission row sealed AFTER the first counted row FAILS", {
  d <- new_dir()
  log_row(d, "claim-a", "strat_a", "testing", t_before())
  admit(d, "strat_a")
  expect_error(run_gate(reg(character(), character()), hyp(d)),
               class = "qa_s51_fail")
})

test_that("the first counted row, not a later one, sets the deadline", {
  d <- new_dir()
  admit(d, "strat_a")
  # first counted row is BEFORE the seal; a later counted row must not hide it
  log_row(d, "claim-a", "strat_a", "testing", t_before())
  log_row(d, "claim-a", "strat_a", "refuted", t_after())
  expect_error(run_gate(reg(character(), character()), hyp(d)),
               class = "qa_s51_fail")
})

test_that("a group whose first counted row is before the gate is not subject", {
  d <- new_dir()
  log_row(d, "claim-old", "strat_old", "refuted",
          as.POSIXct("2019-06-01", tz = "UTC"))
  out <- build_admission_gate_table(reg(character(), character()), hyp(d),
                                    gate = gate)
  expect_equal(nrow(out), 0L)
})

test_that("an admission for a different predictor does not cover the group", {
  d <- new_dir()
  admit(d, "strat_other")
  log_row(d, "claim-a", "strat_a", "supported", t_after())
  expect_error(run_gate(reg(character(), character()), hyp(d)),
               class = "qa_s51_fail")
})

test_that("an unsealed admission row does not satisfy the gate", {
  d <- new_dir()
  admit(d, "strat_a", seal = FALSE)  # no commit_hash, no seal_method
  log_row(d, "claim-a", "strat_a", "refuted", t_after())
  expect_error(run_gate(reg(character(), character()), hyp(d)),
               class = "qa_s51_fail")
})

test_that("a v1-sealed admission row does not satisfy the gate", {
  d <- new_dir()
  admit(d, "strat_a")
  log_row(d, "claim-a", "strat_a", "refuted", t_after())
  h <- hyp(d)
  i <- which(!is.na(h$extra_json) & grepl("strategy_admission", h$extra_json))
  h$commit_hash[i] <- NA_character_
  h$seal_method[i] <- NA_character_
  h[i, ] <- hd_rlog_seal(h[i, ], sealed_at = as.POSIXct("2021-06-01", tz = "UTC"),
                         overwrite = TRUE)  # v1: does not cover counterparty / kill
  expect_true(hd_rlog_seal_verify(h[i, ])$ok)
  expect_error(run_gate(reg(character(), character()), h), class = "qa_s51_fail")
})

test_that("an edited sealed kill criterion makes the admission fail verification", {
  d <- new_dir()
  admit(d, "strat_a")
  log_row(d, "claim-a", "strat_a", "refuted", t_after())
  h <- hyp(d)
  i <- which(!is.na(h$extra_json) & grepl("strategy_admission", h$extra_json))
  h$extra_json[i] <- sub("VIX closes above 35", "market is calm", h$extra_json[i],
                         fixed = TRUE)
  expect_error(run_gate(reg(character(), character()), h), class = "qa_s51_fail")
})

test_that("a validly sealed admission with a returns-based kill criterion FAILS", {
  d <- new_dir()
  admit(d, "strat_a")
  log_row(d, "claim-a", "strat_a", "refuted", t_after())
  h <- hyp(d)
  i <- which(!is.na(h$extra_json) & grepl("strategy_admission", h$extra_json))
  h$extra_json[i] <- sub("the VIX closes above 35 on five consecutive trading days",
                         "Sharpe below zero", h$extra_json[i], fixed = TRUE)
  h$commit_hash[i] <- NA_character_
  h$seal_method[i] <- NA_character_
  h[i, ] <- hd_rlog_seal(h[i, ], method = "sha256-v2-admission",
                         sealed_at = as.POSIXct("2021-06-01", tz = "UTC"),
                         overwrite = TRUE)
  expect_true(hd_rlog_seal_verify(h[i, ])$ok)   # the seal is intact ...
  expect_error(run_gate(reg(character(), character()), h),  # ... the rule is not met
               class = "qa_s51_fail")
})

test_that("a mechanism_status beyond untested needs a resolvable falsification run", {
  d <- new_dir()
  admit(d, "strat_a")
  log_row(d, "claim-a", "strat_a", "refuted", t_after())
  h <- hyp(d)
  i <- which(!is.na(h$extra_json) & grepl("strategy_admission", h$extra_json))
  h$extra_json[i] <- sub('"mechanism_status":"untested"',
                         '"mechanism_status":"confirmed","x":1', h$extra_json[i],
                         fixed = TRUE)
  # not hashed, so the seal still verifies; C1 is what must catch it. With no
  # runs supplied the gate cannot decide: INDETERMINATE, not PASS and not FAIL.
  expect_error(run_gate(reg(character(), character()), h),
               class = "qa_s51_indeterminate")
  runs_bad <- tibble::tibble(run_uuid = "r1", strategy_id = "strat_a",
                             pipeline_version = "phase1")
  expect_error(run_gate(reg(character(), character()), h, runs = runs_bad),
               class = "qa_s51_fail")
})

test_that("a counted row carrying the admission kind still counts in K and is gated", {
  d <- new_dir()
  log_row(d, "claim-a", "strat_a", "testing", t_after(),
          extra_json = '{"kind":"strategy_admission"}')
  # K: only a `proposed` admission row is a pre-registration, not a trial
  expect_identical(hd_strategy_spec_trial_count(base_dir = d), 1L)
  # S51: the row is the group's first counted row, so the group needs an admission
  expect_error(run_gate(reg(character(), character()), hyp(d)),
               class = "qa_s51_fail")
})

test_that("a proposed admission row is still not a trial", {
  d <- new_dir()
  admit(d, "strat_a")
  expect_identical(hd_strategy_spec_trial_count(base_dir = d), 0L)
})

test_that("nested extra_json is a FAIL, not a crash", {
  d <- new_dir()
  admit(d, "strat_a")
  log_row(d, "claim-a", "strat_a", "refuted", t_after(),
          extra_json = '{"kind":{"a":[1,2]}}')
  h <- hyp(d)
  expect_no_error(build_admission_gate_table(reg(character(), character()), h,
                                             gate = gate))
  # a sealed field rewritten as a nested value no longer verifies
  i <- which(grepl("strategy_admission", h$extra_json, fixed = TRUE))
  h$extra_json[i] <- sub('"counterparty":"[^"]*"',
                         '"counterparty":{"a":[1,2]}', h$extra_json[i])
  expect_error(run_gate(reg(character(), character()), h), class = "qa_s51_fail")
})

test_that("the summary reports strategies and admission groups separately", {
  d <- new_dir()
  admit(d, "strat_a")
  log_row(d, "claim-a", "strat_a", "refuted", t_after())
  tbl <- dplyr::bind_rows(
    tibble::tibble(strategy_id = c("x", "y"), verdict = "PASS", detail = "registered"),
    build_admission_gate_table(reg(character(), character()), hyp(d), gate = gate)
  )
  s <- attr(check_strategy_register(tbl), "summary")
  expect_identical(s[["strategies_pass"]], 2L)
  expect_identical(s[["admission_pass"]], 1L)
  expect_identical(s[["pass"]], 3L)
})

test_that("the admission seal method literal equals the package constant", {
  expect_identical(.S51_ADMISSION_SEAL_METHOD,
                   historicaldata:::.HD_SEAL_METHOD_V2_ADMISSION)
})

# ---- (b) register rows --------------------------------------------------------

test_that("a non-legacy register row without hypothesis_uuid FAILS", {
  d <- new_dir()
  admit(d, "strat_a")
  expect_error(run_gate(reg("brand_new", NA_character_), hyp(d)),
               class = "qa_s51_fail")
  expect_error(run_gate(reg("brand_new", "  "), hyp(d)), class = "qa_s51_fail")
})

test_that("a non-legacy register row whose uuid resolves to nothing FAILS", {
  d <- new_dir()
  admit(d, "strat_a")
  expect_error(run_gate(reg("brand_new", hd_rlog_uuid()), hyp(d)),
               class = "qa_s51_fail")
})

test_that("positive control: a non-legacy row pointing at its own covered group PASSES", {
  d <- new_dir()
  admit(d, "strat_a")
  u <- log_row(d, "claim-a", "strat_a", "refuted", t_after())
  out <- run_gate(reg("strat_a", u), hyp(d))
  expect_identical(attr(out, "summary")[["fail"]], 0L)
})

test_that("a register uuid that points at the admission row itself FAILS", {
  d <- new_dir()
  admit(d, "strat_a")
  h <- hyp(d)
  adm_uuid <- h$uuid[grepl("strategy_admission", h$extra_json, fixed = TRUE)]
  expect_error(run_gate(reg("strat_a", adm_uuid), h), class = "qa_s51_fail")
})

test_that("a register uuid that resolves to another strategy's group FAILS", {
  d <- new_dir()
  admit(d, "strat_a")
  u <- log_row(d, "claim-a", "strat_a", "refuted", t_after())
  # the group is covered, but it is strat_a's, not brand_new's
  expect_error(run_gate(reg("brand_new", u), hyp(d)), class = "qa_s51_fail")
})

test_that("a non-legacy row pointing at an uncovered group FAILS", {
  d <- new_dir()
  u <- log_row(d, "claim-a", "strat_a", "proposed", t_after())
  expect_error(run_gate(reg("brand_new", u), hyp(d)), class = "qa_s51_fail")
})

test_that("legacy ids need no hypothesis_uuid", {
  d <- new_dir()
  admit(d, "strat_a")
  out <- build_admission_gate_table(reg("old_one", NA_character_), hyp(d),
                                    gate = gate, legacy_ids = "old_one")
  expect_equal(nrow(out), 0L)   # nothing subject: not asked for a uuid
  expect_error(run_gate(reg("old_one", NA_character_), hyp(d),
                        legacy_ids = "someone_else"), class = "qa_s51_fail")
})

test_that("S51 admission gate is INDETERMINATE on NULL or malformed input", {
  d <- new_dir()
  admit(d, "strat_a")
  expect_error(run_gate(reg(), NULL), class = "qa_s51_indeterminate")
  expect_error(run_gate(reg(), hyp(d)[, c("uuid", "status")]),
               class = "qa_s51_indeterminate")
  expect_error(run_gate(NULL, hyp(d)), class = "qa_s51_indeterminate")
  expect_error(run_gate(tibble::tibble(strategy_id = "x"), hyp(d)),
               class = "qa_s51_indeterminate")
})

# ---- the committed data --------------------------------------------------------

test_that("the frozen legacy list is today's register ids, unique", {
  committed <- read_strategy_register(here::here("data", "strategy_register.csv"))
  expect_length(S51_LEGACY_IDS, 18L)
  expect_false(anyDuplicated(S51_LEGACY_IDS) > 0L)
  expect_true(all(S51_LEGACY_IDS %in% committed$strategy_id))
})

test_that("positive control: the committed register and research log pass the extension", {
  committed <- read_strategy_register(here::here("data", "strategy_register.csv"))
  h <- hd_rlog_query("hypotheses")
  out <- build_admission_gate_table(committed, h)   # the real gate and legacy list
  expect_false(any(out$verdict %in% c("FAIL", "INDETERMINATE")),
               info = paste(out$detail[out$verdict != "PASS"], collapse = "; "))
})

test_that("the committed gate timestamp is a fixed UTC literal", {
  expect_s3_class(S51_ADMISSION_GATE_UTC, "POSIXct")
  expect_identical(attr(S51_ADMISSION_GATE_UTC, "tzone"), "UTC")
})

test_that("counted statuses match the ones hd_strategy_spec_trial_count() counts", {
  # Drift guard: two copies of the same list, so pin them together by behaviour.
  for (st in hd_rlog_statuses()$status) {
    d <- new_dir()
    log_row(d, "c", "p", st, t_before())
    in_k <- hd_strategy_spec_trial_count(base_dir = d) == 1L
    expect_identical(st %in% S51_COUNTED_STATUSES, in_k, info = st)
  }
})

test_that("qa_strategy_register runs the admission extension and keeps its cue", {
  tg <- plan_strategy_verdict()
  hit <- vapply(tg, function(t) identical(t$settings$name, "qa_strategy_register"),
                logical(1))
  expect_equal(sum(hit), 1L)
  tgt <- tg[[which(hit)]]
  expect_match(paste(deparse(tgt$command$expr[[1]]), collapse = " "),
               "build_admission_gate_table", fixed = TRUE)
  expect_identical(tgt$cue$mode, "always")
})
