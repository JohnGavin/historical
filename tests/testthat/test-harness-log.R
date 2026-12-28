testthat::local_edition(3)
hx_load_harness()

setup_run <- function(seed = 11) {
  tabs <- hx_synth_tables(seed = seed, coins = LETTERS[1:6], drift = -0.03^2 / 2)
  st <- hx_test_study()
  tr <- hx_expand(st)
  list(tabs = tabs, st = st, tr = tr, panel = hx_build_panel(tabs, st, hx_test_rule()))
}

hyp_of <- function(d) hd_rlog_query("hypotheses", base_dir = d)
impl_of <- function(d) hd_rlog_query("implementations", base_dir = d)

test_that("C3: the log holds exactly the trials, before any result; the engine refuses otherwise", {
  s <- setup_run()
  d <- withr::local_tempdir()
  expect_error(hx_run_study(s$st, s$tr, s$panel, d), "exactly 1|must hold")
  out <- suppressMessages(hx_log_study(s$st, s$tr, d, HX_TEST_SHA))
  expect_true(out$logged)
  h <- hyp_of(d)
  expect_equal(sum(h$status == "testing" & !is.na(h$commit_hash)), 1L)
  expect_equal(nrow(impl_of(d)), nrow(s$tr))
  expect_true(any(!is.na(h$extra_json) & grepl("strategy_admission", h$extra_json)))
  # logging again writes nothing
  again <- suppressMessages(hx_log_study(s$st, s$tr, d, HX_TEST_SHA))
  expect_false(again$logged)
  expect_equal(nrow(impl_of(d)), nrow(s$tr))
  expect_no_error(hx_run_study(s$st, s$tr, s$panel, d))
  # a study the log does not hold (one more look-back) must not run
  st2 <- hx_test_study(lookbacks = c(20, 40, 60, 80))
  expect_error(hx_run_study(st2, hx_expand(st2), s$panel, d), "must hold")
})

test_that("C3: a log write that stopped part-way is caught and the engine does not run", {
  s <- setup_run()
  d <- withr::local_tempdir()
  hash <- hx_study_hash(s$st, s$tr)
  hyp <- hx_hypothesis_row(s$st, hash, s$tr)
  impl <- hx_impl_rows(s$st, s$tr, hyp$uuid, HX_TEST_SHA)
  suppressMessages(hd_rlog_append("hypotheses", hyp, base_dir = d))
  suppressMessages(hd_rlog_append("implementations", impl[-1, ], base_dir = d))
  expect_error(hx_assert_logged(s$st, s$tr, d), "implementation row")
  expect_error(hx_run_study(s$st, s$tr, s$panel, d), "implementation row")
})

test_that("a full run writes results and a status, and a rerun only compares", {
  s <- setup_run()
  d <- withr::local_tempdir(); o <- withr::local_tempdir()
  suppressMessages(hx_log_study(s$st, s$tr, d, HX_TEST_SHA))
  run <- hx_run_study(s$st, s$tr, s$panel, d)
  rep <- hx_report(s$st, s$tr, run, s$panel, code_version = HX_TEST_SHA)
  expect_equal(nrow(rep$log_metrics), nrow(s$tr))
  res <- suppressMessages(hx_log_results(s$st, s$tr, rep, d, run_date = as.Date("2026-01-01")))
  expect_true(res$wrote)
  r <- hd_rlog_query("results", base_dir = d)
  expect_equal(nrow(r), nrow(s$tr))
  expect_true(all(r$partition == "Holdout"))
  h <- hyp_of(d)
  st_row <- h[!is.na(h$status) & !h$status %in% c("testing", "proposed"), ]
  if (!is.na(rep$decision$status)) {
    expect_equal(nrow(st_row), 1L)
    expect_equal(st_row$economic_claim, s$st$claim)
    expect_equal(st_row$predictor, s$st$name)
  }
  again <- suppressMessages(hx_log_results(s$st, s$tr, rep, d))
  expect_false(again$wrote)
  expect_equal(again$comparison$n_match, nrow(s$tr))
  expect_equal(again$comparison$n_differ, 0L)
  expect_equal(nrow(hd_rlog_query("results", base_dir = d)), nrow(s$tr))
})

test_that("C4: the same study twice gives identical report files", {
  s <- setup_run()
  files <- c("report.md", "metrics.csv", "paired.csv", "years.csv", "plateau.csv")
  sums <- lapply(1:2, function(i) {
    d <- withr::local_tempdir(); o <- withr::local_tempdir()
    suppressMessages(hx_log_study(s$st, s$tr, d, HX_TEST_SHA))
    rep <- hx_report(s$st, s$tr, hx_run_study(s$st, s$tr, s$panel, d), s$panel,
                  code_version = HX_TEST_SHA)
    hx_write_report(rep, s$st, o)
    unname(tools::md5sum(file.path(o, files)))
  })
  expect_identical(sums[[1]], sums[[2]])
  expect_false(anyNA(sums[[1]]))
})

test_that("decision rule: supported needs a lower bound above 0 AND a plateau; refuted; otherwise inconclusive", {
  pl <- list(verdict = "plateau", reason = "broadly_similar")
  pk <- list(verdict = "peak", reason = "floor")
  mk <- function(lo, hi) list(diff = 0.1, ci_lo = lo, ci_hi = hi, reason = NA_character_)
  expect_equal(hx_decide(mk(0.1, 0.9), pl)$status, "supported")
  expect_equal(hx_decide(mk(0.1, 0.9), pk)$status, "inconclusive-underpowered")
  expect_equal(hx_decide(mk(0.1, 0.9), list(verdict = "indeterminate", reason = "x"))$status,
               "inconclusive-underpowered")
  expect_equal(hx_decide(mk(-0.9, -0.1), pl)$status, "refuted")
  expect_equal(hx_decide(mk(-0.1, 0.9), pl)$status, "inconclusive-underpowered")
  expect_true(is.na(hx_decide(mk(NA_real_, NA_real_), pl)$status))
})

test_that("a date in the Validation partition aborts the report", {
  expect_error(hx_partition_label(as.Date("2026-06-01")), "Validation")
  expect_equal(unique(hx_partition_label(as.Date(c("2024-03-01", "2025-01-01")))), "Holdout")
})

test_that("C7: S47 and S51 stay green on R/ and on a log with the study's rows added", {
  source(here::here("R/plan_qa_gates.R"))
  source(here::here("R/strategy_verdict.R"))
  source(here::here("R/plan_strategy_verdict.R"))
  files <- c(list.files(here::here("R"), pattern = "\\.R$", full.names = TRUE),
             here::here("docs", "_targets.R"))
  out <- check_rlog_build_readonly(build_rlog_writer_table(files))
  expect_identical(attr(out, "summary")[["fail"]], 0L)
  expect_true(any(grepl("harness_", basename(files))))
  # no harness file in R/ names a log writer
  hx <- list.files(here::here("R"), pattern = "^harness_.*\\.R$", full.names = TRUE)
  tbl <- build_rlog_writer_table(hx)
  expect_equal(nrow(tbl), 6L)
  expect_true(all(tbl$verdict == "PASS"))
  # S51 on a copy of a log with this study's rows added
  s <- setup_run()
  d <- withr::local_tempdir()
  suppressMessages(hx_log_study(s$st, s$tr, d, HX_TEST_SHA))
  reg <- tibble::tibble(strategy_id = character(), reason = character(), hypothesis_uuid = character())
  g <- build_admission_gate_table(reg, hyp_of(d))
  expect_equal(nrow(g), 1L)
  expect_identical(g$verdict, "PASS")
  # falsification: the same hypothesis and implementation rows with no admission row FAIL
  d2 <- withr::local_tempdir()
  hash <- hx_study_hash(s$st, s$tr)
  hyp <- hx_hypothesis_row(s$st, hash, s$tr)
  suppressMessages(hd_rlog_append("hypotheses", hyp, base_dir = d2))
  g2 <- build_admission_gate_table(reg, hyp_of(d2))
  expect_identical(g2$verdict, "FAIL")
})

# ── The comparison with the logged results (fix 6) ────────────────────────────────────────

logged_run <- function() {
  s <- setup_run()
  d <- withr::local_tempdir(.local_envir = parent.frame())
  suppressMessages(hx_log_study(s$st, s$tr, d, HX_TEST_SHA))
  run <- hx_run_study(s$st, s$tr, s$panel, d)
  rep <- hx_report(s$st, s$tr, run, s$panel, code_version = HX_TEST_SHA)
  suppressMessages(hx_log_results(s$st, s$tr, rep, d, run_date = as.Date("2026-01-01")))
  c(s, list(dir = d, rep = rep, hash = hx_study_hash(s$st, s$tr)))
}

uuid_for <- function(x, i) {
  impl <- impl_of(x$dir)
  impl <- impl[!is.na(impl$parent_uuid), ]
  impl$uuid[match(x$tr$trial_id[i], .hx_json_field(impl$params_json, "trial_id"))]
}

test_that("C13: the comparison counts every trial once; NA against a number, a missing trial and a changed difference all fail it", {
  x <- logged_run()
  m <- x$rep$log_metrics
  same <- hx_compare_logged(x$hash, m, x$dir)
  expect_true(same$ok); expect_equal(same$n_match, nrow(m)); expect_equal(same$n_extra, 0L)
  # a Sharpe that turned into NA is a difference (it was dropped by na.rm before)
  m1 <- m; m1$sharpe_hac[2] <- NA_real_
  c1 <- hx_compare_logged(x$hash, m1, x$dir)
  expect_false(c1$ok); expect_equal(c1$n_differ, 1L); expect_equal(c1$n_match, nrow(m) - 1L)
  # a number where the log holds NA is a difference too, and NA against NA matches
  m2 <- m1
  d2 <- withr::local_tempdir()
  row <- hx_results_rows(x$st, x$hash, m1[2, ], stats::setNames(uuid_for(x, 2), m1$trial_id[2]),
                         as.Date("2026-01-01"), HX_TEST_SHA)
  expect_true(is.na(row$sharpe_hac))
  suppressMessages(hd_rlog_append("results", row, base_dir = d2))
  c2 <- hx_compare_logged(x$hash, m1[2, ], d2)
  expect_true(c2$ok); expect_equal(c2$n_match, 1L)
  c3 <- hx_compare_logged(x$hash, m[2, ], d2)
  expect_false(c3$ok); expect_equal(c3$n_differ, 1L)
  # a trial the log lacks is missing; a logged trial the run lacks is extra
  c4 <- hx_compare_logged(x$hash, m[1:3, ], d2)
  expect_equal(c4$n_missing, 2L); expect_false(c4$ok)
  c5 <- hx_compare_logged(x$hash, m[2:3, ], x$dir)
  expect_equal(c5$n_extra, nrow(m) - 2L); expect_false(c5$ok)
  # the paired difference and its interval are compared, not only the HAC Sharpe
  # (also the net Sharpe, the sign-flip p value and the number of pairs)
  for (f in c("paired_diff", "paired_ci_lo", "paired_ci_hi", "sharpe_net", "paired_p_signflip",
              "paired_n")) {
    expect_true(f %in% names(m), info = f)
    m3 <- m; m3[[f]][1] <- m3[[f]][1] + 0.01
    expect_equal(hx_compare_logged(x$hash, m3, x$dir)$n_differ, 1L, info = f)
  }
  # the other logged numbers are compared too, so a rewritten report cannot disagree with the log
  for (f in c("cagr", "max_dd", "turnover_annual")) {
    m4 <- m; m4[[f]][1] <- m4[[f]][1] + 0.01
    expect_equal(hx_compare_logged(x$hash, m4, x$dir)$n_differ, 1L, info = f)
  }
  # nothing logged: not ok (and not "0 differ" by accident)
  none <- hx_compare_logged(x$hash, m, withr::local_tempdir())
  expect_false(none$ok); expect_equal(none$n_logged, 0L)
})

# ── Log order and the code version (fixes 8 and 10) ───────────────────────────────────────

test_that("C14: every log row is built before the first append; a study that cannot be logged leaves no admission row", {
  s <- setup_run()
  d <- withr::local_tempdir()
  bad <- s$st
  bad$primary <- list(lookback = 61, horizon = 1, cost = 1, delay = 1)   # not a trial of the grid
  expect_error(suppressMessages(hx_log_study(bad, hx_expand(bad), d, HX_TEST_SHA)), "primary")
  expect_equal(nrow(.hx_log_rows("hypotheses", d)), 0L)
  expect_equal(nrow(.hx_log_rows("implementations", d)), 0L)
  # the logging checks name the same problem without writing
  expect_match(hx_check_logging(bad, hx_expand(bad), d, HX_TEST_SHA), "primary", all = FALSE)
  expect_length(hx_check_logging(s$st, s$tr, d, HX_TEST_SHA), 0L)
  expect_equal(nrow(.hx_log_rows("hypotheses", d)), 0L)
  # a returns-based kill criterion, and a sealed admission of the same name with no study
  worse <- s$st; worse$kill_criterion <- "the Sharpe falls below 0.2"
  expect_match(hx_check_logging(worse, hx_expand(worse), d, HX_TEST_SHA), "returns-based", all = FALSE)
  suppressMessages(do.call(hd_admission_preregister, hx_admission_args(s$st, s$tr, d)))
  expect_match(hx_check_logging(s$st, s$tr, d, HX_TEST_SHA), "sealed admission row already exists", all = FALSE)
})

test_that("C15: the code version is in the implementation rows, results rows and report, and in no id or hash", {
  s <- setup_run()
  d <- withr::local_tempdir()
  other <- strrep("b", 40)
  h1 <- hx_study_hash(s$st, s$tr)
  suppressMessages(hx_log_study(s$st, s$tr, d, other))
  impl <- impl_of(d)
  expect_true(all(.hx_json_field(impl$extra_json, "code_version") == other))
  expect_false(any(grepl(other, impl$params_json)))
  # a different commit gives the same trial ids, params and study hash
  rows2 <- hx_impl_rows(s$st, s$tr, "u", HX_TEST_SHA)
  expect_identical(rows2$params_json, hx_impl_rows(s$st, s$tr, "u", other)$params_json)
  expect_identical(hx_study_hash(s$st, hx_expand(s$st)), h1)
  expect_error(hx_impl_rows(s$st, s$tr, "u", "main"), "40-character")
  run <- hx_run_study(s$st, s$tr, s$panel, d)
  rep <- hx_report(s$st, s$tr, run, s$panel, code_version = other)
  expect_equal(rep$code_version, other)
  o <- withr::local_tempdir(); hx_write_report(rep, s$st, o)
  expect_true(any(grepl(other, readLines(file.path(o, "report.md")), fixed = TRUE)))
  suppressMessages(hx_log_results(s$st, s$tr, rep, d, run_date = as.Date("2026-01-01")))
  expect_true(all(.hx_json_field(hd_rlog_query("results", base_dir = d)$extra_json, "code_version") == other))
})

# ── What the main aborts say (fix 9) ──────────────────────────────────────────────────────

test_that("the main aborts of the log and the report read well", {
  s <- setup_run()
  expect_snapshot(error = TRUE, hx_run_study(s$st, s$tr, s$panel, withr::local_tempdir()))
  expect_snapshot(error = TRUE, hx_partition_label(as.Date("2026-06-01")))
  expect_snapshot(error = TRUE, hx_impl_rows(s$st, s$tr, "u", "main"))
  d <- withr::local_tempdir()
  suppressMessages(hx_log_study(s$st, s$tr, d, HX_TEST_SHA))
  st2 <- hx_test_study(lookbacks = c(20, 40, 60, 80))
  expect_snapshot(error = TRUE, hx_run_study(st2, hx_expand(st2), s$panel, d))
})
