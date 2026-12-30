testthat::local_edition(3)
# scripts/restore_commodity_history.R: put a series' lost history back from an
# earlier commit without changing any stored value (#1246). Synthetic data only.

source(here::here("scripts/restore_commodity_history.R"))

tol <- 1e-6
mk <- function(dates, value, id = "CC=F", src = "yahoo") {
  data.frame(date = as.Date(dates), value = value, series_id = id, source = src,
             stringsAsFactors = FALSE)
}
d0 <- as.Date("2026-01-05")
old <- rbind(
  mk(d0 + 0:9, 100 + 0:9),
  mk(d0 + 0:9, 50 + 0:9, id = "GC=F")
)
stored <- rbind(
  mk(d0 + 20:21, c(130, 131)),
  mk(d0 + 0:21, 60 + 0:21, id = "GC=F")
)

test_that("only dates the stored series lacks are added; no stored value moves", {
  r <- rc_restore(stored, old, "CC=F", tol, allow_no_overlap = TRUE)
  expect_identical(r$status, "ok")
  expect_identical(nrow(r$added), 10L)
  expect_identical(nrow(r$data), nrow(stored) + 10L)
  # every stored row is still there with the same value
  key <- function(d) paste(d$series_id, d$source, format(d$date))
  expect_identical(r$data$value[match(key(stored), key(r$data))], stored$value)
  # the other series is untouched (the old GC=F rows are not used)
  expect_identical(r$data[r$data$series_id == "GC=F", "value"],
                   stored[stored$series_id == "GC=F", "value"][order(stored$date[stored$series_id == "GC=F"])])
  # sorted by source, series, date
  expect_false(is.unsorted(r$data$date[r$data$series_id == "CC=F"]))
})

test_that("a shared date within the tolerance is allowed, beyond it is refused", {
  st <- rbind(stored, mk(d0 + 3L, 103 * (1 + 5e-7)))
  ok <- rc_restore(st, old, "CC=F", tol)
  expect_identical(ok$status, "ok")
  expect_identical(ok$shared, 1L)
  expect_identical(nrow(ok$added), 9L)
  # the stored value on the shared date is kept, not the old one
  expect_identical(ok$data$value[ok$data$series_id == "CC=F" & ok$data$date == d0 + 3L],
                   103 * (1 + 5e-7))

  bad <- rbind(stored, mk(d0 + 3L, 103 * 1.01))
  r <- rc_restore(bad, old, "CC=F", tol)
  expect_identical(r$status, "refused")
  expect_match(r$reason, "differ by more than the tolerance", fixed = TRUE)
  expect_identical(r$data, .fm_check_frame(bad, "stored"))
  expect_snapshot(cat(r$reason))
})

test_that("an old commit with no rows, or with a bad value, is refused", {
  expect_match(rc_restore(stored, old, "ZZ=F", tol)$reason, "no rows for ZZ=F", fixed = TRUE)
  for (v in c(0, -1, Inf)) {
    o <- old
    o$value[2] <- v
    expect_identical(rc_restore(stored, o, "CC=F", tol)$status, "refused")
  }
  two <- rbind(old, mk(d0 + 30L, 5, src = "other"))
  expect_match(rc_restore(stored, two, "CC=F", tol)$reason, "sources", fixed = TRUE)
})

test_that("running the restore twice adds nothing the second time", {
  r1 <- rc_restore(stored, old, "CC=F", tol, allow_no_overlap = TRUE)
  r2 <- rc_restore(r1$data, old, "CC=F", tol)
  expect_identical(r2$status, "ok")
  expect_identical(nrow(r2$added), 0L)
  expect_identical(r2$shared, 10L)
  expect_identical(r2$data, r1$data)
})

test_that("stored rows that share no date with the old rows are undecided unless the flag is given", {
  r <- rc_restore(stored, old, "CC=F", tol)
  expect_identical(r$status, "undecided")
  expect_match(r$reason, "no date", fixed = TRUE)
  expect_identical(nrow(r$added), 0L)
  expect_identical(r$data, .fm_check_frame(stored, "stored"))
  ok <- rc_restore(stored, old, "CC=F", tol, allow_no_overlap = TRUE)
  expect_identical(ok$status, "ok")
  expect_identical(nrow(ok$added), 10L)
})

test_that("overlapping dates within the tolerance need no flag", {
  st <- rbind(stored, mk(d0 + 3L, 103 * (1 + 5e-7)))
  r <- rc_restore(st, old, "CC=F", tol)
  expect_identical(r$status, "ok")
  expect_identical(r$shared, 1L)
})

# ---- the command, against a throwaway git repository ----

git <- function(root, ...) {
  # The global hooks path is switched off: a hook must not run in a throwaway repo.
  system2("git", c("-C", shQuote(root), "-c", "user.name=t", "-c", "user.email=t@example.org",
                   "-c", "core.hooksPath=/dev/null", "-c", "commit.gpgsign=false", ...),
          stdout = FALSE, stderr = FALSE)
}
make_repo <- function() {
  root <- withr::local_tempdir(.local_envir = parent.frame())
  dir.create(file.path(root, "data", "raw"), recursive = TRUE)
  file.copy(here::here("data", "data_tolerance.tsv"), file.path(root, "data", "data_tolerance.tsv"))
  git(root, "init", "-q")
  arrow::write_parquet(old, file.path(root, "data", "raw", "commodities.parquet"))
  git(root, "add", "-A")
  git(root, "commit", "-q", "-m", "good")
  sha <- system2("git", c("-C", shQuote(root), "rev-parse", "--short", "HEAD"), stdout = TRUE)
  stopifnot(length(sha) == 1L, nzchar(sha))
  arrow::write_parquet(stored, file.path(root, "data", "raw", "commodities.parquet"))
  list(root = root, sha = sha, file = file.path(root, "data", "raw", "commodities.parquet"))
}
quiet <- function(expr) suppressMessages(testthat::capture_output(force(expr)))

test_that("the command restores, is idempotent, and exits with the documented codes", {
  skip_if(Sys.which("git") == "", "git not available")
  r <- make_repo()
  args <- c("--series=CC=F", paste0("--from-commit=", r$sha), "--allow-no-overlap")
  before <- as.data.frame(arrow::read_parquet(r$file))

  code <- NULL
  quiet(code <- rc_main("--dry-run", root = r$root))                      # usage
  expect_identical(code, 2L)
  quiet(code <- rc_main(c(args, "--bogus"), root = r$root))
  expect_identical(code, 2L)
  quiet(code <- rc_main(c(args, "--dry-run"), root = r$root))
  expect_identical(code, 0L)
  expect_identical(nrow(as.data.frame(arrow::read_parquet(r$file))), nrow(before))  # dry run

  quiet(code <- rc_main(args, root = r$root))
  expect_identical(code, 0L)
  after <- as.data.frame(arrow::read_parquet(r$file))
  expect_identical(nrow(after), nrow(before) + 10L)
  quiet(code <- rc_main(args, root = r$root))                              # second run
  expect_identical(code, 0L)
  expect_identical(nrow(as.data.frame(arrow::read_parquet(r$file))), nrow(after))

  quiet(code <- rc_main(c("--series=CC=F", "--from-commit=deadbeef"), root = r$root))
  expect_identical(code, 3L)                                               # could not decide
})

test_that("the command exits 3 and writes nothing when no date is shared and the flag is off", {
  skip_if(Sys.which("git") == "", "git not available")
  r <- make_repo()
  size <- file.size(r$file)
  code <- NULL
  quiet(code <- rc_main(c("--series=CC=F", paste0("--from-commit=", r$sha)), root = r$root))
  expect_identical(code, 3L)
  expect_identical(file.size(r$file), size)
  expect_identical(nrow(as.data.frame(arrow::read_parquet(r$file))), nrow(stored))
})

test_that("the command refuses (exit 1) and leaves the file alone when a shared date differs", {
  skip_if(Sys.which("git") == "", "git not available")
  r <- make_repo()
  bad <- rbind(stored, mk(d0 + 3L, 103 * 1.01))
  arrow::write_parquet(bad, r$file)
  size <- file.size(r$file)
  code <- NULL
  quiet(code <- rc_main(c("--series=CC=F", paste0("--from-commit=", r$sha)), root = r$root))
  expect_identical(code, 1L)
  expect_identical(file.size(r$file), size)
})

# ---- what the next weekly fetch does with the restored series (F8) ----

weekly_dates <- as.Date("2026-01-05") + 0:59
restored <- local({
  v <- 100 + sin(seq_along(weekly_dates))
  keep <- !(weekly_dates %in% (weekly_dates[40:49]))       # a gap, as 12-14..12-23 is
  mk(weekly_dates[keep], v[keep])
})
full_reply <- function(scale = 1) {
  v <- (100 + sin(seq_along(weekly_dates)))
  mk(weekly_dates, v * scale)
}

test_that("a full reply fills the gap through rule C and moves no stored value", {
  m <- fm_merge(restored, full_reply(), tol)
  expect_identical(m$report$rule, "C")
  expect_identical(m$report$verdict, "PASS")
  expect_identical(m$report$rows_added, 10L)
  expect_identical(nrow(m$data), 60L)
  key <- function(d) format(d$date)
  expect_identical(m$data$value[match(key(restored[-nrow(restored), ]), key(m$data))],
                   restored$value[-nrow(restored)])
})

test_that("a full reply that revises a past value is held as a pending revision, then accepted when it repeats", {
  rev <- full_reply()
  rev$value[5] <- rev$value[5] * 1.05
  m1 <- fm_confirm(restored, rev, NULL, tol, run_date = as.Date("2026-04-01"))
  expect_identical(m1$report$verdict, "PENDING")
  expect_identical(m1$report$label, "revision pending")
  expect_identical(nrow(m1$data), nrow(restored))            # nothing written yet
  m2 <- fm_confirm(restored, rev, m1$pending, tol, run_date = as.Date("2026-04-08"))
  expect_identical(m2$report$label, "auto-accepted")
  expect_identical(nrow(m2$data), 60L)                       # the gap is filled on acceptance
  expect_equal(m2$data$value[m2$data$date == weekly_dates[5]], rev$value[5])
})

test_that("a near-empty reply for the restored series is held as a collapse, never written", {
  m <- fm_merge(restored, restored[nrow(restored), , drop = FALSE], tol)
  expect_identical(m$report$rule, "B")
  expect_identical(m$report$verdict, "FAIL")
  expect_identical(m$report$label, "collapse")
  expect_identical(nrow(m$data), nrow(restored))
})
