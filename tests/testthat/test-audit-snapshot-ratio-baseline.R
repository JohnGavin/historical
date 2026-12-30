testthat::local_edition(3)

# Tests for the snapshot-ratio ratchet in scripts/audit_snapshot_ratio.R
# (#578 Phase 3): --baseline (check mode) and --write-baseline.
#
# Every case runs the script as a child Rscript against a throwaway fixture
# root (--root=<tmp>), so nothing here reads the repo's real baseline or test
# files. All child output is captured and none is printed by these tests, and no
# verify.sh marker is written anywhere (see test-verify-main.R for why).

audit_script <- here::here("scripts", "audit_snapshot_ratio.R")
BASELINE <- "tests/snapshot_ratio_baseline.tsv"

# One fixture test file: `blocks` test_that() blocks of which `snaps` call
# expect_snapshot(). 4 blocks need 2 snapshots, so (4, 0) is short by 2.
fixture_file <- function(blocks, snaps) {
  plain <- rep('test_that("plain", { expect_true(TRUE) })', max(blocks - snaps, 0L))
  snap <- rep('test_that("snap", { expect_snapshot(1) })', snaps)
  c(plain, snap)
}

# `files` is a named list: file stem -> c(blocks, snaps).
make_root <- function(files, .local_envir = parent.frame()) {
  root <- withr::local_tempdir(.local_envir = .local_envir)
  dir.create(file.path(root, "tests", "testthat"), recursive = TRUE)
  for (nm in names(files)) {
    set_fixture(root, nm, files[[nm]][[1]], files[[nm]][[2]])
  }
  root
}

set_fixture <- function(root, stem, blocks, snaps) {
  writeLines(
    fixture_file(blocks, snaps),
    file.path(root, "tests", "testthat", paste0("test-", stem, ".R"))
  )
}

run_audit <- function(root, ...) {
  out <- suppressWarnings(system2(
    "Rscript",
    c(shQuote(audit_script), "--quiet", "--dirs=tests/testthat",
      paste0("--root=", root), ...),
    stdout = TRUE, stderr = TRUE
  ))
  status <- attr(out, "status")
  list(
    status = if (is.null(status)) 0L else status,
    lines = gsub(root, "<root>", out, fixed = TRUE)
  )
}

baseline_path <- function(root) file.path(root, BASELINE)

write_base <- function(root, ...) run_audit(root, paste0("--write-baseline=", BASELINE), ...)
check_base <- function(root) run_audit(root, paste0("--baseline=", BASELINE))

# A root whose committed baseline already matches its scan: `short.R` is below
# ratio (4 blocks, 0 snapshots, short by 2), `fine.R` is compliant.
make_ratcheted_root <- function(.local_envir = parent.frame()) {
  root <- make_root(list(short = c(4, 0), fine = c(1, 1)), .local_envir = .local_envir)
  expect_identical(write_base(root, "--allow-increase")$status, 0L)
  root
}

test_that("an unchanged tree passes the check", {
  root <- make_ratcheted_root()
  r <- check_base(root)
  expect_identical(r$status, 0L)
  expect_snapshot(cat(r$lines, sep = "\n"))
})

test_that("a new below-ratio file fails the check and is named", {
  root <- make_ratcheted_root()
  set_fixture(root, "newbie", 4, 0)
  r <- check_base(root)
  expect_identical(r$status, 1L)
  expect_snapshot(cat(r$lines, sep = "\n"))
})

test_that("a listed file whose shortfall rises fails the check", {
  root <- make_ratcheted_root()
  set_fixture(root, "short", 10, 0)
  r <- check_base(root)
  expect_identical(r$status, 1L)
  expect_snapshot(cat(r$lines, sep = "\n"))
})

test_that("a shortfall that fell below its row fails until the row is lowered", {
  root <- make_ratcheted_root()
  set_fixture(root, "short", 4, 1)
  r <- check_base(root)
  expect_identical(r$status, 1L)
  expect_snapshot(cat(r$lines, sep = "\n"))

  # the lower-only regeneration is accepted without --allow-increase
  expect_identical(write_base(root)$status, 0L)
  expect_identical(check_base(root)$status, 0L)
  expect_true("tests/testthat/test-short.R\t1" %in% readLines(baseline_path(root)))
})

test_that("a listed file that becomes compliant needs its row removed", {
  root <- make_ratcheted_root()
  set_fixture(root, "short", 4, 2)
  expect_identical(check_base(root)$status, 1L)
  expect_identical(write_base(root)$status, 0L)
  rows <- grep("^[^#]", readLines(baseline_path(root)), value = TRUE)
  expect_identical(rows, character(0))
  expect_identical(check_base(root)$status, 0L)
})

test_that("a row whose file no longer exists is stale and fails the check", {
  root <- make_ratcheted_root()
  file.remove(file.path(root, "tests", "testthat", "test-short.R"))
  r <- check_base(root)
  expect_identical(r$status, 1L)
  expect_snapshot(cat(r$lines, sep = "\n"))
})

test_that("a file that does not parse gives INDETERMINATE and writes nothing", {
  root <- make_ratcheted_root()
  before <- readLines(baseline_path(root))
  writeLines('test_that("x", {', file.path(root, "tests", "testthat", "test-broken.R"))
  r <- check_base(root)
  expect_identical(r$status, 3L)
  expect_snapshot(cat(r$lines, sep = "\n"))

  w <- write_base(root, "--allow-increase")
  expect_identical(w$status, 3L)
  expect_identical(readLines(baseline_path(root)), before)
})

test_that("a missing baseline is INDETERMINATE, not a pass", {
  root <- make_root(list(fine = c(1, 1)))
  r <- check_base(root)
  expect_identical(r$status, 3L)
  expect_snapshot(cat(r$lines, sep = "\n"))
})

test_that("an empty baseline cannot certify a tree with below-ratio files", {
  root <- make_ratcheted_root()
  writeLines("# nothing listed", baseline_path(root))
  r <- check_base(root)
  expect_identical(r$status, 3L)
  expect_snapshot(cat(r$lines, sep = "\n"))
})

test_that("an empty baseline is fine when nothing is below ratio", {
  root <- make_root(list(fine = c(1, 1)))
  expect_identical(write_base(root, "--allow-increase")$status, 0L)
  expect_identical(check_base(root)$status, 0L)
})

test_that("bad, non-integer and duplicate baseline rows are INDETERMINATE", {
  root <- make_ratcheted_root()
  f <- "tests/testthat/test-short.R"

  writeLines(paste0(f, "\ttwo"), baseline_path(root))
  bad <- check_base(root)
  expect_identical(bad$status, 3L)

  writeLines(paste0(f, "\t2\textra"), baseline_path(root))
  expect_identical(check_base(root)$status, 3L)

  writeLines(c(paste0(f, "\t2"), paste0(f, "\t1")), baseline_path(root))
  dup <- check_base(root)
  expect_identical(dup$status, 3L)
  expect_snapshot(cat(c(bad$lines, dup$lines), sep = "\n"))
})

test_that("the written baseline has the committed format and round-trips", {
  root <- make_root(list(zeta = c(4, 0), alpha = c(1, 0), fine = c(1, 1)))
  expect_identical(write_base(root, "--allow-increase")$status, 0L)
  first <- readLines(baseline_path(root))
  expect_snapshot(cat(first, sep = "\n"))

  # rewriting from the same scan is byte-identical, and the check passes on it
  expect_identical(write_base(root)$status, 0L)
  expect_identical(readLines(baseline_path(root)), first)
  expect_identical(check_base(root)$status, 0L)
})

test_that("--write-baseline refuses to raise a row and writes nothing", {
  root <- make_ratcheted_root()
  before <- readLines(baseline_path(root))
  set_fixture(root, "short", 10, 0)
  set_fixture(root, "newbie", 1, 0)
  r <- write_base(root)
  expect_identical(r$status, 1L)
  expect_identical(readLines(baseline_path(root)), before)
  expect_snapshot(cat(r$lines, sep = "\n"))

  # the explicit override is allowed, and visible in the file
  expect_identical(write_base(root, "--allow-increase")$status, 0L)
  expect_identical(check_base(root)$status, 0L)
})

test_that("creating the baseline for the first time needs --allow-increase", {
  root <- make_root(list(short = c(4, 0)))
  r <- write_base(root)
  expect_identical(r$status, 1L)
  expect_false(file.exists(baseline_path(root)))
  expect_snapshot(cat(r$lines, sep = "\n"))
})

test_that("conflicting or dangling flags are usage errors", {
  root <- make_root(list(fine = c(1, 1)))
  both <- run_audit(root, paste0("--baseline=", BASELINE), paste0("--write-baseline=", BASELINE))
  expect_identical(both$status, 2L)
  alone <- run_audit(root, "--allow-increase")
  expect_identical(alone$status, 2L)
  expect_snapshot(cat(c(both$lines, alone$lines), sep = "\n"))
})

test_that("without a baseline flag the exit codes are unchanged", {
  expect_identical(run_audit(make_root(list(fine = c(1, 1))))$status, 0L)
  expect_identical(run_audit(make_root(list(short = c(4, 0))))$status, 1L)
})
