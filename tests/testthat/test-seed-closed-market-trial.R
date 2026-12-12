testthat::local_edition(3)
# scripts/seed_closed_market_trial.R (Refs #1080, #1090): two sealed `proposed`
# hypotheses, idempotent, append-only. Every successful run uses a temp base_dir;
# the tracked research log is never written (the script refuses to without an
# explicit flag, and this file never passes it).

.cm_seed_script <- function() here::here("scripts", "seed_closed_market_trial.R")

# Run the seed script with the given arguments; returns the lines it printed
# (only the "seed_closed_market_trial:" ones) and its exit status.
.run_cm_seed_args <- function(args) {
  rscript <- file.path(R.home("bin"), "Rscript")
  out <- suppressWarnings(system2(
    rscript, c(shQuote(.cm_seed_script()), vapply(args, shQuote, "")),
    stdout = TRUE, stderr = TRUE
  ))
  st <- attr(out, "status")
  list(lines = out[grepl("^seed_closed_market_trial:", out)],
       status = if (is.null(st)) 0L else st)
}
.run_cm_seed <- function(base_dir) .run_cm_seed_args(base_dir)$lines

.skip_unless_cm_runnable <- function() {
  testthat::skip_on_cran()
  testthat::skip_if_not(file.exists(.cm_seed_script()), "seed script not found")
  testthat::skip_if_not_installed("pkgload")
  testthat::skip_if_not_installed("digest")
}

.tracked_log_hashes <- function() {
  d <- here::here("inst", "extdata", "research_log")
  f <- sort(list.files(d, recursive = TRUE, full.names = TRUE))
  unname(tools::md5sum(f))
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

test_that("the sealed thresholds equal cm_prereg() / cm_prereg_1090(), not a typed copy", {
  .skip_unless_cm_runnable()
  pkgload::load_all(here::here("packages", "historicaldata"), quiet = TRUE)
  source(here::here("R", "hl_closed_market.R"))
  d <- tempfile("seed-cm-")
  dir.create(d)
  .run_cm_seed(d)
  hyp <- hd_rlog_query("hypotheses", base_dir = d)
  impl <- hd_rlog_query("implementations", base_dir = d)
  ej <- lapply(hyp$extra_json, jsonlite::fromJSON)
  iss <- vapply(ej, function(x) as.integer(x$issue), integer(1))
  h1080 <- which(iss == 1080L); h1090 <- which(iss == 1090L)

  # the constants stored beside each row are the constants in their one home
  pj <- function(i) jsonlite::fromJSON(impl$params_json[impl$parent_uuid == hyp$uuid[i]])
  expect_equal(pj(h1080), cm_prereg())
  expect_equal(pj(h1090), cm_prereg_1090())

  # the numbers in the sealed TEXT are the same ones
  q <- cm_prereg_1090(); p <- cm_prereg()
  expect_match(hyp$null_hypothesis[h1090], paste0(cm_pct_label(1 - q$tail), " percentile"), fixed = TRUE)
  expect_false(grepl("99th percentile", hyp$null_hypothesis[h1090], fixed = TRUE))
  expect_match(ej[[h1090]]$drop_rule, paste0(cm_pct_label(q$tail), " percentile"), fixed = TRUE)
  expect_match(ej[[h1090]]$drop_rule, paste0("closed IC >= ", q$ic_closed_min), fixed = TRUE)
  expect_match(ej[[h1090]]$drop_rule, "ONE signal", fixed = TRUE)
  expect_false(grepl("XYZ100", hyp$economic_claim[h1090], fixed = TRUE))
  expect_match(ej[[h1080]]$drop_rule, paste0("t <= -", p$t_bar), fixed = TRUE)
  expect_match(ej[[h1080]]$drop_rule, paste0("t <= -", p$t_bar_side), fixed = TRUE)
  expect_match(ej[[h1080]]$drop_rule, paste0("t >= +", p$t_bar), fixed = TRUE)   # wrong-sign FAIL
  expect_match(hyp$null_hypothesis[h1080], paste0("below ", p$t_bar), fixed = TRUE)

  # and the document says the same percentile as the sealed text
  doc <- paste(readLines(here::here("docs", "prereg", "closed-market-hourly-1080.md"), warn = FALSE),
               collapse = "\n")
  expect_match(doc, paste0("<!--fig:shuffle_pct-->", cm_pct_label(1 - q$tail), "<!--/fig-->"), fixed = TRUE)

  # sealed fields tie the row to the exact document and population file
  for (i in c(h1080, h1090)) {
    expect_identical(ej[[i]]$prereg_doc_sha256,
                     digest::digest(file = here::here("docs", "prereg", "closed-market-hourly-1080.md"),
                                    algo = "sha256"))
    expect_identical(ej[[i]]$population_sha256,
                     digest::digest(file = here::here("data", "hl_xyz_us_markets.csv"), algo = "sha256"))
  }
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

test_that("the seed refuses the tracked log without the explicit flag", {
  # Compares the tracked research-log files before and after the runs; it never
  # passes --write-tracked-log, so it must find them byte-identical.
  .skip_unless_cm_runnable()
  before <- .tracked_log_hashes()
  expect_gt(length(before), 0L)
  none <- .run_cm_seed_args(character())
  expect_identical(none$status, 2L)
  expect_match(none$lines, "refused", fixed = TRUE)
  both <- .run_cm_seed_args(c(tempfile(), "--write-tracked-log"))
  expect_identical(both$status, 2L)
  expect_identical(.tracked_log_hashes(), before)
})
