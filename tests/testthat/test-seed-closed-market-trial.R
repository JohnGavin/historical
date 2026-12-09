testthat::local_edition(3)
# scripts/seed_closed_market_trial.R (Refs #1080, #1090): two sealed `proposed`
# hypotheses, idempotent, append-only. Every run uses a temp base_dir; the
# tracked research log is never touched.

.cm_seed_script <- function() here::here("scripts", "seed_closed_market_trial.R")

.run_cm_seed <- function(base_dir) {
  rscript <- file.path(R.home("bin"), "Rscript")
  out <- suppressWarnings(system2(
    rscript, c(shQuote(.cm_seed_script()), shQuote(base_dir)),
    stdout = TRUE, stderr = TRUE
  ))
  out[grepl("^seed_closed_market_trial:", out)]
}

.skip_unless_cm_runnable <- function() {
  testthat::skip_on_cran()
  testthat::skip_if_not(file.exists(.cm_seed_script()), "seed script not found")
  testthat::skip_if_not_installed("pkgload")
}

test_that("the seed writes two sealed proposed hypotheses and is idempotent", {
  .skip_unless_cm_runnable()
  pkgload::load_all(here::here("packages", "historicaldata"), quiet = TRUE)
  d <- tempfile("seed-cm-")
  dir.create(d)
  first <- .run_cm_seed(d)
  second <- .run_cm_seed(d)
  expect_identical(first, "seed_closed_market_trial: written=4 skipped=0")
  expect_identical(second, "seed_closed_market_trial: written=0 skipped=2")

  hyp <- hd_rlog_query("hypotheses", base_dir = d)
  expect_equal(nrow(hyp), 2L)
  expect_true(all(hyp$status == "proposed"))
  expect_true(all(!is.na(hyp$commit_hash)))          # sealed at inception
  expect_true(all(hd_rlog_seal_verify(hyp)$ok))
  expect_equal(nrow(hd_rlog_query("implementations", base_dir = d)), 2L)
  ej <- lapply(hyp$extra_json, jsonlite::fromJSON)
  expect_setequal(vapply(ej, function(x) x$issue, numeric(1)), c(1080, 1090))
  expect_true(all(vapply(ej, function(x) isTRUE(x$preregistered), logical(1))))
})

test_that("rewording a sealed claim is detected [PLANTED: edited claim]", {
  .skip_unless_cm_runnable()
  pkgload::load_all(here::here("packages", "historicaldata"), quiet = TRUE)
  d <- tempfile("seed-cm-")
  dir.create(d)
  .run_cm_seed(d)
  hyp <- hd_rlog_query("hypotheses", base_dir = d)
  expect_true(all(hd_rlog_seal_verify(hyp)$ok))
  hyp$null_hypothesis[1] <- paste(hyp$null_hypothesis[1], "(reworded after the result)")
  expect_warning(v <- hd_rlog_seal_verify(hyp), "no longer matches")
  expect_false(all(v$ok))
})

test_that("the seed does not touch the tracked log", {
  # The default base_dir is the tracked store. The script is only ever pointed
  # at a temp dir here, so the tracked hypotheses table must be unchanged by
  # this test file: it holds no row for these claims.
  .skip_unless_cm_runnable()
  pkgload::load_all(here::here("packages", "historicaldata"), quiet = TRUE)
  hyp <- hd_rlog_query("hypotheses")
  expect_false(any(grepl("closed-market|NYSE regular session is shut",
                         hyp$economic_claim, ignore.case = TRUE), na.rm = TRUE))
})
