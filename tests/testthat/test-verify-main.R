testthat::local_edition(3)

# Tests for scripts/verify_main.R and scripts/verify.sh's exit paths (#1252).
#
# verify.sh used to pass its whole R program to `Rscript -e`, which R limits to
# 10,000 characters. The program now lives in scripts/verify_main.R, which
# defines helper functions at top level and runs only when executed as a script
# (sys.nframe() == 0), so it can be source()'d here without running anything.
#
# Output discipline: verify.sh greps its own output with unanchored patterns,
# and this file runs inside verify.sh's root suite. These tests therefore
# capture ALL output of the code they call and print none of it, and never
# write a marker literal in a test description or in printed text; markers are
# built with marker() below only inside captured values.

marker <- function(name) paste0(":", ":VERI", "FY:", name, ":", ":")

verify_main_path <- here::here("scripts", "verify_main.R")
verify_sh_path <- here::here("scripts", "verify.sh")

load_verify_main <- function() {
  env <- new.env(parent = globalenv())
  out <- utils::capture.output(source(verify_main_path, local = env))
  list(env = env, out = out)
}

# A throwaway test directory holding one test with the given body.
plant_test_dir <- function(body, .local_envir = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = .local_envir)
  writeLines(c('test_that("planted", {', body, "})"), file.path(dir, "test-planted.R"))
  dir
}

run_planted <- function(env, dir) {
  res <- NULL
  utils::capture.output(
    res <- testthat::test_dir(dir, stop_on_failure = FALSE, reporter = "silent")
  )
  env$report_suite(res)
}

test_that("sourcing verify_main.R defines the helpers and runs nothing", {
  loaded <- load_verify_main()
  expect_identical(loaded$out, character(0))
  expect_true(all(c("report_suite", "format_fail_message", "scrub_markers", ".verify_main") %in%
                    ls(loaded$env, all.names = TRUE)))
})

test_that("a failing test's signature and message text are reported", {
  env <- load_verify_main()$env
  dir <- plant_test_dir('  testthat::expect_equal(1, 2, info = "PLANTED-MESSAGE-1252")')
  s <- run_planted(env, dir)
  expect_identical(s$failed, 1L)
  expect_identical(s$sig, "test-planted.R::planted")
  expect_identical(s$fail_msgs[[1]], "test-planted.R::planted")
  expect_true(any(grepl("PLANTED-MESSAGE-1252", s$fail_msgs, fixed = TRUE)))
  expect_true(all(startsWith(s$fail_msgs[-1], "    | ")))
})

test_that("an error that ends a test has its message reported", {
  env <- load_verify_main()$env
  dir <- plant_test_dir('  stop("PLANTED-ERROR-1252")')
  s <- run_planted(env, dir)
  expect_identical(s$failed, 1L)
  expect_true(any(grepl("PLANTED-ERROR-1252", s$fail_msgs, fixed = TRUE)))
  expect_false(any(grepl("no message recorded", s$fail_msgs, fixed = TRUE)))
})

test_that("a message is cut to its first 8 lines", {
  env <- load_verify_main()$env
  long <- list(testthat::new_expectation("failure", paste0("line", 1:20, collapse = "\n")))
  lines <- env$format_fail_message("f.R", "t", long)
  expect_length(lines, 1L + 8L)
  expect_identical(lines[[9]], "    | line8")
})

test_that("a message cannot reproduce a verify.sh marker", {
  env <- load_verify_main()$env
  done <- marker("DONE")
  expect_false(grepl(done, env$scrub_markers(paste("x", done, "y")), fixed = TRUE))

  fail <- list(testthat::new_expectation("failure", paste("boom", done)))
  expect_false(any(grepl(done, env$format_fail_message("f.R", "t", fail), fixed = TRUE)))
  # the same rewrite on the header line (file::test comes from test names)
  hdr <- env$format_fail_message("f.R", paste("t", done), fail)
  expect_false(any(grepl(done, hdr, fixed = TRUE)))

  # ... and on skip details, which print messages too
  dir <- plant_test_dir(paste0('  testthat::skip("', done, '")'))
  s <- run_planted(env, dir)
  expect_length(s$skip_detail, 1L)
  expect_false(grepl(done, s$skip_detail, fixed = TRUE))
})

# --- shell: exit 2 (did not run) must differ from exit 1 (ran, found a problem)
#
# A temp tree holds copies of verify.sh and verify_main.R plus a valid root
# _targets.R, and a fake `nix` first on PATH that drops `develop <dir> --command`
# and runs the rest: these tests already run inside the project shell, so
# Rscript exists and no nested `nix develop` is needed.
make_verify_tree <- function(.local_envir = parent.frame()) {
  tree <- withr::local_tempdir(.local_envir = .local_envir)
  dir.create(file.path(tree, "scripts"))
  dir.create(file.path(tree, "bin"))
  file.copy(verify_sh_path, file.path(tree, "scripts", "verify.sh"))
  file.copy(verify_main_path, file.path(tree, "scripts", "verify_main.R"))
  writeLines("list()", file.path(tree, "_targets.R"))
  fake_nix <- file.path(tree, "bin", "nix")
  writeLines(c("#!/usr/bin/env bash", "shift 3", 'exec "$@"'), fake_nix)
  Sys.chmod(fake_nix, "0755")
  tree
}

run_verify_quick <- function(tree) {
  out <- suppressWarnings(system2(
    "bash", c(file.path(tree, "scripts", "verify.sh"), "--quick"),
    stdout = TRUE, stderr = TRUE,
    env = paste0("PATH=", file.path(tree, "bin"), ":", Sys.getenv("PATH"))
  ))
  status <- attr(out, "status")
  list(status = if (is.null(status)) 0L else status, text = paste(out, collapse = "\n"))
}

test_that("verify.sh exits 2, did not run, when verify_main.R has a syntax error", {
  skip_if(Sys.which("Rscript") == "", "Rscript not on PATH")
  tree <- make_verify_tree()
  cat("x <- (\n", file = file.path(tree, "scripts", "verify_main.R"), append = TRUE)
  r <- run_verify_quick(tree)
  expect_identical(r$status, 2L)
  expect_true(grepl("VERIFICATION DID NOT RUN", r$text, fixed = TRUE))
})

test_that("verify.sh exits 1, not 2, when the program ran and docs/_targets.R is missing", {
  skip_if(Sys.which("Rscript") == "", "Rscript not on PATH")
  tree <- make_verify_tree()
  r <- run_verify_quick(tree)
  expect_identical(r$status, 1L)
  expect_true(grepl("FAIL: docs/_targets.R failed to parse", r$text, fixed = TRUE))
  expect_false(grepl("VERIFICATION DID NOT RUN", r$text, fixed = TRUE))
})

test_that("verify.sh no longer passes its program to Rscript -e (R's 10,000-character limit)", {
  code <- readLines(verify_sh_path)
  code <- code[!grepl("^\\s*#", code)]
  expect_false(any(grepl("Rscript\\s+-e", code)))
  expect_true(any(grepl("verify_main\\.R", code, fixed = FALSE)))
})
