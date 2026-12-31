# scripts/verify_main.R -- the R program that scripts/verify.sh runs (#1252).
#
# It used to be one shell string passed to `Rscript -e`, and R refuses a -e
# expression of 10,000 characters or more (and the shell-quoting of apostrophes
# made it hard to edit). It now lives in this file:
#
#   Rscript scripts/verify_main.R            # full mode
#   Rscript scripts/verify_main.R --quick    # parse + docs/_targets.R validate
#
# Full mode ends with the snapshot-ratio ratchet (#578 Phase 3), run as a child
# process (run_snapshot_ratio_check() below) and reported through one status
# marker; see tests/snapshot_ratio_baseline.tsv.
#
# Do not run this file by hand to verify a change: scripts/verify.sh runs it
# inside `nix develop`, from the repo root, and turns the ::VERIFY:...::
# marker lines below into PASS/FAIL and the exit code (0 / 1 / 2). This file
# only PRINTS the markers; it decides nothing except "the root _targets.R did
# not parse" (quit status 1, which verify.sh reports as exit 2, did not run).
#
# Sourcing this file defines the helper functions and runs nothing; the
# program runs only when the file is executed as a script (sys.nframe() == 0).

# ---------------------------------------------------------------------------
# Helpers (top level, so tests/testthat/test-verify-main.R can source() them)
# ---------------------------------------------------------------------------

# A test message is untrusted text and verify.sh greps this program's output
# for its own markers (`grep -q '::VERIFY:PARSE_OK::'`, `tail -1` of the
# status lines). Break any marker-shaped text inside a message so a message can
# never satisfy or spoof one.
scrub_markers <- function(x) {
  gsub("::VERIFY:", ": :VERIFY:", x, fixed = TRUE)
}

# Pull the failure message out of a test_dir() result row so we can tell
# a snapshot mismatch/missing-snapshot failure (testthat mentions
# "snapshot" in the condition message) apart from an ordinary assertion
# failure. Heuristic, based on testthat's documented expect_snapshot()
# message format -- a missing/stale snapshot means the test never ran
# under the old NOT_CRAN-unset regime, not that behaviour regressed.
extract_fail_msg <- function(result_list) {
  msgs <- vapply(result_list, function(cond) {
    if (inherits(cond, "expectation") && !inherits(cond, "expectation_success")) {
      tryCatch(conditionMessage(cond), error = function(e) "<no message>")
    } else {
      NA_character_
    }
  }, character(1))
  paste(msgs[!is.na(msgs)], collapse = " ||| ")
}

# Pull the skip() reason out of a test result row (#580). A skipped test
# (df$skipped > 0) carries an "expectation_skip" condition among its
# recorded results (confirmed empirically against this testthat version --
# NOT "skip", which is a different, unrelated condition class); surfacing
# its message is what makes a rising SKIP count diagnosable instead of
# just visible as a bare number.
extract_skip_msg <- function(result_list) {
  msgs <- vapply(result_list, function(cond) {
    if (inherits(cond, "expectation_skip")) {
      tryCatch(conditionMessage(cond), error = function(e) "<no message>")
    } else {
      NA_character_
    }
  }, character(1))
  msgs <- msgs[!is.na(msgs)]
  if (length(msgs) == 0) "<no skip reason recorded>" else paste(msgs, collapse = " ||| ")
}

# The failure messages of ONE failing test (#1252): the header line
# "file::test" and the first `max_lines` lines of its message, each prefixed
# "    | ". CI used to print only the names of failing tests, so the reason had
# to be reproduced in a fresh clone to be read.
format_fail_message <- function(file, test, result_list, max_lines = 8L) {
  msgs <- vapply(result_list, function(cond) {
    if (inherits(cond, "expectation") && !inherits(cond, "expectation_success") &&
        !inherits(cond, "expectation_skip")) {
      tryCatch(conditionMessage(cond), error = function(e) "<no message>")
    } else {
      NA_character_
    }
  }, character(1))
  msgs <- msgs[!is.na(msgs)]
  lines <- if (length(msgs) == 0) {
    "<no message recorded>"
  } else {
    strsplit(paste(msgs, collapse = "\n"), "\n", fixed = TRUE)[[1]]
  }
  lines <- utils::head(lines, max_lines)
  scrub_markers(c(paste0(file, "::", test), paste0("    | ", lines)))
}

report_suite <- function(res) {
  df <- as.data.frame(res)
  fail_idx <- which((df$failed > 0) | (df$error > 0))
  sig <- sort(paste0(df$file[fail_idx], "::", df$test[fail_idx]))
  snap_sig <- character(0)
  fail_msgs <- character(0)
  for (i in fail_idx) {
    msg <- extract_fail_msg(df$result[[i]])
    if (grepl("snapshot", msg, ignore.case = TRUE)) {
      snap_sig <- c(snap_sig, paste0(df$file[i], "::", df$test[i]))
    }
    # Read the raw result list, not df$result: as.data.frame() leaves the
    # `result` column EMPTY for a test that ended in an uncaught error, and the
    # error's message is the whole point of this block. Row i of df is
    # element i of res.
    fail_msgs <- c(fail_msgs, format_fail_message(df$file[i], df$test[i], res[[i]]$results))
  }
  skip_idx <- which(df$skipped > 0)
  skip_detail <- vapply(skip_idx, function(i) {
    scrub_markers(
      sprintf("%s::%s -- %s", df$file[i], df$test[i], extract_skip_msg(df$result[[i]]))
    )
  }, character(1))
  list(total = nrow(df), failed = length(sig), skipped = sum(df$skipped),
       sig = sig, snap_sig = sort(snap_sig), skip_detail = sort(skip_detail),
       fail_msgs = fail_msgs)
}

# Print one suite's marker blocks, in the order verify.sh has always read them,
# then the new failure-message block (#1252), which verify.sh does not parse:
# it reaches the terminal and the CI log through verify.sh's `tee`.
print_suite <- function(prefix, s) {
  emit_block <- function(name, lines) {
    cat(sprintf("::VERIFY:%s_%s_START::\n", prefix, name))
    if (length(lines) > 0) cat(paste(lines, collapse = "\n"), "\n", sep = "")
    cat(sprintf("::VERIFY:%s_%s_END::\n", prefix, name))
  }
  emit_block("SIGNATURES", s$sig)
  emit_block("SNAPSHOT_FAILS", s$snap_sig)
  emit_block("SKIP_DETAILS", s$skip_detail)
  cat(sprintf("::VERIFY:%s_SUMMARY:: total=%d failed=%d skipped=%d\n",
              prefix, s$total, s$failed, s$skipped))
  emit_block("FAIL_MESSAGES", s$fail_msgs)
}

# Run the snapshot-ratio ratchet (#578 Phase 3) as a CHILD Rscript so that its
# quit() cannot end this program, and return list(status, output). The child's
# exit status is the audit's own (0 PASS, 1 FAIL, 3 INDETERMINATE); anything
# that stops it from running at all is reported as status 2, never as a pass.
# `output` is the child's stdout + stderr; the caller re-prints it through
# scrub_markers() because it is text this program does not control (a test file
# name is part of it).
run_snapshot_ratio_check <- function(root = getwd(),
                                     baseline = "tests/snapshot_ratio_baseline.tsv") {
  script <- file.path(root, "scripts", "audit_snapshot_ratio.R")
  res <- tryCatch({
    out <- suppressWarnings(system2(
      file.path(R.home("bin"), "Rscript"),
      c(shQuote(script), "--quiet", paste0("--root=", shQuote(root)),
        paste0("--baseline=", shQuote(baseline))),
      stdout = TRUE, stderr = TRUE
    ))
    status <- attr(out, "status")
    list(status = if (is.null(status)) 0L else as.integer(status), output = as.character(out))
  }, error = function(e) {
    list(status = 2L, output = paste("could not run the snapshot ratio check:", conditionMessage(e)))
  })
  res
}

# ---------------------------------------------------------------------------
# The program
# ---------------------------------------------------------------------------

.verify_main <- function(quick = FALSE) {
  cat("::VERIFY:CWD::", getwd(), "\n")
  if (!quick) cat("::VERIFY:EDITION::", testthat::edition_get(), "\n")

  parse_ok <- tryCatch({
    parse(file.path("_targets.R"))
    TRUE
  }, error = function(e) {
    message("PARSE_ERROR: ", conditionMessage(e))
    FALSE
  })
  if (!isTRUE(parse_ok)) quit(status = 1, save = "no")
  cat("::VERIFY:PARSE_OK::\n")

  # Validate the REAL pipeline (docs/_targets.R) (#680), always naming script=
  # explicitly -- see the verify.sh header comment for why relying on the
  # ambient (gitignored) _targets.yaml is the bug that issue is about. Does NOT
  # quit() on failure -- unlike the root _targets.R gate above, a failure here
  # is reported via OVERALL_STATUS (exit 1), never treated as "verification did
  # not run" (exit 2).
  docs_parse_ok <- tryCatch({
    parse(file.path("docs", "_targets.R"))
    TRUE
  }, error = function(e) {
    message("DOCS_PARSE_ERROR: ", conditionMessage(e))
    FALSE
  })
  cat("::VERIFY:DOCS_PARSE_OK::", docs_parse_ok, "\n")

  # tar_validate() needs no store and runs no target body -- see the
  # verify.sh header comment for exactly what this does and does not prove.
  validate_start <- Sys.time()
  validate_ok <- if (isTRUE(docs_parse_ok)) {
    tryCatch({
      targets::tar_validate(script = file.path("docs", "_targets.R"), store = tempfile())
      TRUE
    }, error = function(e) {
      message("TAR_VALIDATE_ERROR: ", conditionMessage(e))
      FALSE
    })
  } else {
    message("TAR_VALIDATE_ERROR: skipped -- docs/_targets.R failed to parse")
    FALSE
  }
  validate_elapsed <- as.numeric(Sys.time() - validate_start, units = "secs")
  cat("::VERIFY:TAR_VALIDATE_OK::", validate_ok, "\n")
  cat(sprintf("::VERIFY:TAR_VALIDATE_ELAPSED:: %.2f\n", validate_elapsed))

  if (quick) return(invisible(NULL))

  # scripts/check_dashboard_freshness.R Check 1 (dead target references) and
  # Check 2 (source-vs-render staleness) -- #695, the third render-time
  # surface named by #680 that nothing else in verify.sh catches. FULL MODE
  # ONLY, not --quick: Check 1 needs targets::tar_manifest(docs/_targets.R),
  # which must fully evaluate the real pipeline script (~7-8s warm), and
  # --quick is documented as parse plus structural validate only. Sourced into
  # THIS Rscript process rather than a second nix develop --command call, to
  # avoid a second ~13s nix-develop entry. Does NOT quit() on failure: a problem
  # is reported through the printed ::VERIFY:DASHBOARD_FRESHNESS_STATUS::
  # marker, never treated as "verification did not run".
  source(file.path("scripts", "check_dashboard_freshness.R"))
  invisible(globalenv()$.cdf_main(data_staleness = FALSE))

  # NOT_CRAN=true -- WITHOUT this, testthat silently SKIPS every
  # skip_on_cran()-gated test, and that gate is what this project uses to
  # guard its mandated snapshot tests (error messages, captions, function
  # signatures, target schemas -- see the snapshot-test-policy rule). A
  # plain `Rscript -e test_dir(...)` run leaves NOT_CRAN unset, so those
  # snapshot tests never execute at all -- they get written, committed, and
  # then never checked again. Confirmed empirically 2026-07-19 (#569
  # follow-up) on this exact root suite: NOT_CRAN unset -> 41 skipped;
  # NOT_CRAN=true -> 0 skipped, same 3 baseline failures either way.
  Sys.setenv(NOT_CRAN = "true")
  suppressPackageStartupMessages(library(testthat))
  pkg_path <- file.path("packages", "historicaldata")

  # Root suite: tests/testthat/ exercises repo-root R/ scripts that are
  # NOT part of packages/historicaldata (see tests/testthat.R). Note this
  # is test_dir(), not test_local() -- test_local() fails at repo root
  # because there is no DESCRIPTION file here.
  root_res <- test_dir("tests/testthat", stop_on_failure = FALSE, reporter = "silent")
  print_suite("ROOT", report_suite(root_res))

  # Package suite: packages/historicaldata -- load_all() first so the
  # package tests see the current source, not an installed copy.
  suppressPackageStartupMessages(library(pkgload))
  load_all(pkg_path, quiet = TRUE)
  pkg_res <- test_dir(file.path(pkg_path, "tests", "testthat"),
                      package = "historicaldata", stop_on_failure = FALSE, reporter = "silent")
  print_suite("PKG", report_suite(pkg_res))

  # Snapshot-ratio ratchet (#578 Phase 3): the gap between each test file's
  # snapshot calls and its minimum ratio may not grow, and the committed
  # tests/snapshot_ratio_baseline.tsv must equal the current scan. Run last,
  # after both suites, so a failure here never hides their results; a child
  # process, so a fault in the audit cannot end this program. A problem is
  # reported through the status marker (verify.sh turns 1/3 into FAIL), never
  # by quit().
  cat("--- snapshot ratio ratchet (scripts/audit_snapshot_ratio.R --baseline) ---\n")
  ratio <- run_snapshot_ratio_check()
  cat(scrub_markers(ratio$output), sep = "\n")
  cat(sprintf("::VERIFY:SNAPSHOT_RATIO_STATUS:: %d\n", ratio$status))

  cat("::VERIFY:DONE::\n")
  invisible(NULL)
}

if (sys.nframe() == 0L) {
  .verify_main(quick = "--quick" %in% commandArgs(trailingOnly = TRUE))
}
