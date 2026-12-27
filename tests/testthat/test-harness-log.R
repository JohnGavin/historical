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
  out <- suppressMessages(hx_log_study(s$st, s$tr, d))
  expect_true(out$logged)
  h <- hyp_of(d)
  expect_equal(sum(h$status == "testing" & !is.na(h$commit_hash)), 1L)
  expect_equal(nrow(impl_of(d)), nrow(s$tr))
  expect_true(any(!is.na(h$extra_json) & grepl("strategy_admission", h$extra_json)))
  # logging again writes nothing
  again <- suppressMessages(hx_log_study(s$st, s$tr, d))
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
  impl <- hx_impl_rows(s$st, s$tr, hyp$uuid)
  suppressMessages(hd_rlog_append("hypotheses", hyp, base_dir = d))
  suppressMessages(hd_rlog_append("implementations", impl[-1, ], base_dir = d))
  expect_error(hx_assert_logged(s$st, s$tr, d), "implementation row")
  expect_error(hx_run_study(s$st, s$tr, s$panel, d), "implementation row")
})

test_that("a full run writes results and a status, and a rerun only compares", {
  s <- setup_run()
  d <- withr::local_tempdir(); o <- withr::local_tempdir()
  suppressMessages(hx_log_study(s$st, s$tr, d))
  run <- hx_run_study(s$st, s$tr, s$panel, d)
  rep <- hx_report(s$st, s$tr, run, s$panel)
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
    suppressMessages(hx_log_study(s$st, s$tr, d))
    rep <- hx_report(s$st, s$tr, hx_run_study(s$st, s$tr, s$panel, d), s$panel)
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
  suppressMessages(hx_log_study(s$st, s$tr, d))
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
