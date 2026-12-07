testthat::local_edition(3)

assign(".RLOG_CHECK_NO_MAIN", TRUE, envir = globalenv())
withr::defer(rm(".RLOG_CHECK_NO_MAIN", envir = globalenv()), teardown_env())
source(here::here("scripts", "rlog_new_rows_commit_check.R"), local = TRUE)

ct <- as.POSIXct("2026-12-06 20:50:00", tz = "UTC")

test_that("a row a few minutes before its commit passes", {
  r <- rlog_commit_check_rows("a.parquet", ct - 300, ct)
  expect_equal(r$verdict, "PASS")
})

test_that("a row 2 hours off fails (falsification: red is reachable)", {
  expect_equal(rlog_commit_check_rows("a.parquet", ct - 7200, ct)$verdict, "FAIL")
})

test_that("a row later than its commit fails even inside the tolerance", {
  expect_equal(rlog_commit_check_rows("a.parquet", ct + 60, ct)$verdict, "FAIL")
})

test_that("a missing timestamp is INDETERMINATE, not a pass", {
  r <- rlog_commit_check_rows("a.parquet", as.POSIXct(NA), ct)
  expect_equal(r$verdict, "INDETERMINATE")
})

test_that("ISO offsets convert to UTC seconds", {
  expect_equal(.tz_offset_secs(c("2026-12-06T20:50:00+01:00", "2026-12-06T20:50:00Z")),
               c(3600, 0))
})

# ---- rlog_commit_check_main() over a temporary git repository ---------------

# A repo whose `main` holds one log file (old.parquet); `branch_fn(repo, g)` then
# makes and commits the branch changes. Returns the repo path.
make_rlog_repo <- function(branch_fn, env = parent.frame()) {
  repo <- withr::local_tempdir(.local_envir = env)
  # A throwaway repo: no global hooks, and an identity of its own (the session's
  # commit identity gate must not apply to a fixture).
  withr::local_envvar(
    GIT_AUTHOR_NAME = "t", GIT_AUTHOR_EMAIL = "t@example.org",
    GIT_COMMITTER_NAME = "t", GIT_COMMITTER_EMAIL = "t@example.org",
    .local_envir = env)
  g <- function(...) {
    system2("git", c("-C", repo, "-c", "core.hooksPath=/dev/null", ...),
            stdout = FALSE, stderr = FALSE)
  }
  g("init", "-q", "-b", "main")
  g("config", "user.email", "t@example.org")
  g("config", "user.name", "t")
  g("config", "commit.gpgsign", "false")
  dir.create(file.path(repo, "inst", "extdata", "research_log", "hypotheses"),
             recursive = TRUE)
  arrow::write_parquet(
    data.frame(timestamp = Sys.time() - 86400 * 30),
    file.path(repo, "inst", "extdata", "research_log", "hypotheses", "old.parquet"))
  g("add", "-A")
  g("commit", "-q", "-m", "base")
  g("checkout", "-q", "-b", "feature")
  branch_fn(repo, g)
  repo
}

add_row_file <- function(repo, g, ts, name = "new.parquet") {
  arrow::write_parquet(
    data.frame(timestamp = ts),
    file.path(repo, "inst", "extdata", "research_log", "hypotheses", name))
  g("add", "-A")
  g("commit", "-q", "-m", "add_row")
}

test_that("main: a fresh row added on the branch PASSES (exit 0)", {
  skip_if_not_installed("arrow")
  repo <- make_rlog_repo(function(repo, g) add_row_file(repo, g, Sys.time() - 60))
  out <- capture.output(code <- rlog_commit_check_main("main", repo = repo))
  expect_equal(code, 0L)
  expect_true(any(grepl("^PASS", out)))
})

test_that("main: a backdated row FAILS (exit 1)", {
  skip_if_not_installed("arrow")
  repo <- make_rlog_repo(function(repo, g) add_row_file(repo, g, Sys.time() - 7200))
  out <- capture.output(code <- rlog_commit_check_main("main", repo = repo))
  expect_equal(code, 1L)
  expect_true(any(grepl("outside tolerance", out)))
})

test_that("main: modifying an existing log file FAILS (append-only)", {
  skip_if_not_installed("arrow")
  repo <- make_rlog_repo(function(repo, g) {
    add_row_file(repo, g, Sys.time() - 60)
    arrow::write_parquet(
      data.frame(timestamp = Sys.time()),
      file.path(repo, "inst", "extdata", "research_log", "hypotheses", "old.parquet"))
    g("add", "-A")
    g("commit", "-q", "-m", "edit_old")
  })
  out <- capture.output(code <- rlog_commit_check_main("main", repo = repo))
  expect_equal(code, 1L)
  expect_true(any(grepl("modified or deleted", out)))
})

test_that("main: deleting an existing log file FAILS (append-only)", {
  skip_if_not_installed("arrow")
  repo <- make_rlog_repo(function(repo, g) {
    add_row_file(repo, g, Sys.time() - 60)
    unlink(file.path(repo, "inst", "extdata", "research_log", "hypotheses", "old.parquet"))
    g("add", "-A")
    g("commit", "-q", "-m", "delete_old")
  })
  out <- capture.output(code <- rlog_commit_check_main("main", repo = repo))
  expect_equal(code, 1L)
  expect_true(any(grepl("modified or deleted", out)))
})

test_that("main: no added log file is INDETERMINATE (exit 3), not a pass", {
  skip_if_not_installed("arrow")
  repo <- make_rlog_repo(function(repo, g) {
    writeLines("x", file.path(repo, "other.txt"))
    g("add", "-A")
    g("commit", "-q", "-m", "unrelated")
  })
  out <- capture.output(code <- rlog_commit_check_main("main", repo = repo))
  expect_equal(code, 3L)
})

test_that("main: an unknown base ref is INDETERMINATE (exit 3)", {
  skip_if_not_installed("arrow")
  repo <- make_rlog_repo(function(repo, g) add_row_file(repo, g, Sys.time() - 60))
  out <- capture.output(code <- rlog_commit_check_main("no-such-ref", repo = repo))
  expect_equal(code, 3L)
})
