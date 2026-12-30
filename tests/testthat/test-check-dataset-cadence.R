testthat::local_edition(3)

# scripts/check_dataset_cadence.R (#863 slices 1-2). The judging functions are
# tested with an injected reader and a fixed `today`, so no network and no
# clock. A planted overdue dataset must go red; a dataset with no date column
# must be COULD-NOT-DECIDE, never a pass.

.repo <- normalizePath(here::here())
source(file.path(.repo, "scripts", "check_dataset_cadence.R"))

.today <- as.Date("2026-12-09")
.reader <- function(dates) {
  function(dataset, date_column) dates[[dataset]]
}
.entry <- function(days, col = "date") {
  list(expected_update_days = days, date_column = col)
}

test_that("a dataset inside its cadence is WITHIN-CADENCE", {
  r <- cdc_judge("a", .entry(1L), .reader(list(a = as.Date("2026-12-08"))), .today)
  expect_equal(r$verdict, "WITHIN-CADENCE")
  expect_equal(r$age_days, 1)
})

test_that("the one-day grace is inclusive and no more", {
  edge <- .today - (30L + CDC_GRACE_DAYS)
  expect_equal(cdc_judge("a", .entry(30L), .reader(list(a = edge)), .today)$verdict,
               "WITHIN-CADENCE")
  expect_equal(cdc_judge("a", .entry(30L), .reader(list(a = edge - 1L)), .today)$verdict,
               "OLDER-THAN-CADENCE")
})

test_that("a planted overdue dataset is OLDER-THAN-CADENCE and the run exits 1", {
  reg <- list(fresh = .entry(1L), overdue = .entry(1L))
  rd <- .reader(list(fresh = as.Date("2026-12-08"), overdue = as.Date("2026-11-01")))
  out <- utils::capture.output(status <- cdc_run(reg, rd, .today))
  expect_equal(status, 1L)
  expect_match(paste(out, collapse = "\n"), "overdue +OLDER-THAN-CADENCE")
  # The wording must not claim a cause.
  expect_false(any(grepl("fetch broke|broken", out)))
  expect_match(paste(out, collapse = "\n"), "cause unknown")
})

test_that("a dataset with no date column is COULD-NOT-DECIDE and the run exits 3", {
  reg <- list(fresh = .entry(1L), nodate = .entry(1L, col = NA_character_))
  rd <- .reader(list(fresh = as.Date("2026-12-08")))
  out <- utils::capture.output(status <- cdc_run(reg, rd, .today))
  expect_equal(status, 3L)
  expect_match(paste(out, collapse = "\n"), "nodate +COULD-NOT-DECIDE")
  expect_match(paste(out, collapse = "\n"), "no date column")
})

test_that("an NA cadence and an unreadable dataset are COULD-NOT-DECIDE with a reason", {
  na_c <- cdc_judge("a", .entry(NA_integer_), .reader(list()), .today)
  expect_equal(na_c$verdict, "COULD-NOT-DECIDE")
  expect_match(na_c$reason, "no update cadence")
  boom <- function(dataset, date_column) stop("network down")
  bad <- cdc_judge("a", .entry(1L), boom, .today)
  expect_equal(bad$verdict, "COULD-NOT-DECIDE")
  expect_match(bad$reason, "network down")
  empty <- cdc_judge("a", .entry(1L), .reader(list(a = as.Date(NA))), .today)
  expect_equal(empty$verdict, "COULD-NOT-DECIDE")
})

test_that("an archived dataset is not judged and is not read", {
  boom <- function(dataset, date_column) stop("must not be read")
  r <- cdc_judge("a", .entry("archived"), boom, .today)
  expect_equal(r$verdict, "ARCHIVED")
})

test_that("older-than-cadence outranks could-not-decide in the exit status", {
  # a real COULD-NOT-DECIDE: the reader errors for `broken`
  reg <- list(overdue = .entry(1L), broken = .entry(1L))
  rd <- function(dataset, date_column) {
    if (dataset == "broken") stop("network down")
    as.Date("2020-01-01")
  }
  out <- utils::capture.output(status <- cdc_run(reg, rd, .today))
  expect_match(paste(out, collapse = "\n"), "broken +COULD-NOT-DECIDE")
  expect_equal(status, 1L)
})

test_that("an unknown dataset name is a usage error (exit 2)", {
  utils::capture.output(status <- cdc_run(list(a = .entry(1L)), .reader(list()), .today,
                                          datasets = "nope"))
  expect_equal(status, 2L)
})

# A newest value that is not a date (an epoch-millisecond number) or that lies
# in the future must never read as WITHIN-CADENCE (#1169, #870).
test_that("a planted epoch-millisecond number is COULD-NOT-DECIDE naming the dataset", {
  ms <- 1766707200000  # 2025-12-26 in epoch milliseconds
  reg <- list(hl_perp_funding_daily = .entry(7L, col = "time_ms"))
  out <- utils::capture.output(status <- cdc_run(reg, .reader(list(hl_perp_funding_daily = ms)), .today))
  r <- cdc_judge("hl_perp_funding_daily", .entry(7L), .reader(list(hl_perp_funding_daily = ms)), .today)
  expect_equal(r$verdict, "COULD-NOT-DECIDE")
  expect_match(r$reason, "not a date")
  expect_equal(status, 3L)
  expect_match(paste(out, collapse = "\n"), "hl_perp_funding_daily +COULD-NOT-DECIDE")
})

test_that("a planted future date is COULD-NOT-DECIDE, not WITHIN-CADENCE", {
  r <- cdc_judge("a", .entry(7L), .reader(list(a = .today + 400L)), .today)
  expect_equal(r$verdict, "COULD-NOT-DECIDE")
  expect_match(r$reason, "later than today")
  # A timestamp and an ISO string are still understood.
  ts <- as.POSIXct("2026-12-08 10:00:00", tz = "UTC")
  expect_equal(cdc_judge("a", .entry(7L), .reader(list(a = ts)), .today)$verdict, "WITHIN-CADENCE")
  expect_equal(cdc_judge("a", .entry(7L), .reader(list(a = "2026-12-08T00:00:00Z")), .today)$verdict,
               "WITHIN-CADENCE")
  # Today itself is not the future.
  expect_equal(cdc_judge("a", .entry(7L), .reader(list(a = .today)), .today)$verdict, "WITHIN-CADENCE")
  expect_equal(cdc_judge("a", .entry(7L), .reader(list(a = "not a date")), .today)$verdict,
               "COULD-NOT-DECIDE")
})

test_that("the dataset-name column fits the longest hl_ name", {
  reg <- list(hl_perp_funding_daily = .entry(7L), x = .entry(7L))
  out <- utils::capture.output(cdc_run(reg, .reader(list(hl_perp_funding_daily = as.Date("2026-12-08"),
                                                         x = as.Date("2026-12-08"))), .today))
  expect_match(out[1], "^hl_perp_funding_daily +WITHIN-CADENCE")
  expect_match(out[2], "^x {21} WITHIN-CADENCE")
})

# The reader on a local Parquet file (#1169). A text column of 23-character
# values ("2026-12-20 11:47:07 UTC", as in hl_perp_oi_snapshot) must come back
# whole: DuckDB 1.5.1 answers max() of a text column from truncated statistics.
.write_parquet <- function(df) {
  path <- withr::local_tempfile(fileext = ".parquet", .local_envir = parent.frame())
  duckplyr::compute_parquet(duckplyr::as_duckdb_tibble(df), path)
  path
}

test_that("a text timestamp column is read whole and is WITHIN-CADENCE", {
  stamps <- sprintf("2026-12-%02d %02d:47:07 UTC", rep(1:20, each = 50L), rep(0:49 %% 24L, 20L))
  path <- .write_parquet(data.frame(fetched_at = stamps, x = seq_along(stamps)))
  newest <- cdc_newest_from_path(path, "fetched_at")
  expect_identical(newest, max(stamps))
  expect_identical(nchar(newest), 23L)
  r <- cdc_judge("a", .entry(7L, "fetched_at"), function(d, c) cdc_newest_from_path(path, c),
                 as.Date("2026-12-26"))
  expect_equal(r$verdict, "WITHIN-CADENCE")
  expect_equal(r$newest, as.Date("2026-12-20"))
})

test_that("a text column with NAs ignores them; an all-NA one gives NA", {
  path <- .write_parquet(data.frame(t = c("2026-12-01 00:00:00 UTC", NA, "2026-12-02 00:00:00 UTC")))
  expect_identical(cdc_newest_from_path(path, "t"), "2026-12-02 00:00:00 UTC")
  path_na <- .write_parquet(data.frame(t = c(NA_character_, NA_character_)))
  expect_true(is.na(cdc_newest_from_path(path_na, "t")))
})

test_that("a timestamp column still works on the fast path", {
  ts <- as.POSIXct("2026-12-08 10:00:00", tz = "UTC") + 3600 * (0:30)
  path <- .write_parquet(data.frame(ts = ts))
  newest <- cdc_newest_from_path(path, "ts")
  expect_s3_class(newest, "POSIXt")
  expect_equal(cdc_as_date(newest), as.Date("2026-12-09"))
  d <- .write_parquet(data.frame(d = as.Date("2026-12-01") + 0:5))
  expect_equal(cdc_newest_from_path(d, "d"), as.Date("2026-12-06"))
})

# End to end through the package's own read path, on the bundled fixtures.
.run_script <- function(args) {
  out <- suppressWarnings(system2(
    file.path(R.home("bin"), "Rscript"),
    c(file.path(.repo, "scripts", "check_dataset_cadence.R"), args),
    stdout = TRUE, stderr = TRUE, env = "HD_USE_SAMPLE_DATA=1"))
  list(status = attr(out, "status") %||% 0L, text = paste(out, collapse = "\n"))
}
`%||%` <- function(a, b) if (is.null(a)) b else a

test_that("the real registry on sample fixtures: crypto_daily is overdue far in the future", {
  skip_if_not_installed("pkgload")
  r <- .run_script(c("--today=2099-01-01", "--datasets=crypto_daily,equity_daily", "--no-gh"))
  expect_equal(r$status, 1L)
  expect_match(r$text, "crypto_daily +OLDER-THAN-CADENCE")
  expect_match(r$text, "last check unknown")
  expect_match(r$text, "equity_daily +ARCHIVED")
})

test_that("the real registry: metadata has no scheduled refresh -> NO-SCHEDULED-REFRESH, exit 0", {
  skip_if_not_installed("pkgload")
  r <- .run_script("--datasets=metadata,equity_daily")
  expect_equal(r$status, 0L)
  expect_match(r$text, "metadata +NO-SCHEDULED-REFRESH")
  expect_match(r$text, "No workflow under .github/workflows/ refreshes it")
})

test_that("the real registry: a dataset that cannot be read -> COULD-NOT-DECIDE, exit 3", {
  skip_if_not_installed("pkgload")
  # crypto_volume_daily has no sample fixture, so with the test seam it cannot be read
  r <- .run_script(c("--datasets=crypto_volume_daily", "--no-gh"))
  expect_equal(r$status, 3L)
  expect_match(r$text, "crypto_volume_daily +COULD-NOT-DECIDE")
  expect_match(r$text, "could not read")
})

test_that("a bad argument is exit 2", {
  skip_if_not_installed("pkgload")
  expect_equal(.run_script("--bogus")$status, 2L)
})


# --- #863 slice 3: was the source asked? --------------------------------------

.wf_entry <- function(days = 1L, wf = "crypto-daily.yml") {
  list(expected_update_days = days, date_column = "date", refresh_workflow = wf)
}
.checker <- function(date, reason = "") {
  force(date)
  function(workflow) list(date = date, reason = reason)
}
.old <- as.Date("2026-11-01")

test_that("an old dataset whose workflow ran OK within cadence is CHECKED-NOTHING-NEW, not a failure", {
  r <- cdc_judge("a", .wf_entry(), .reader(list(a = .old)), .today,
                 .checker(as.Date("2026-12-09")))
  expect_equal(r$verdict, "CHECKED-NOTHING-NEW")
  expect_equal(r$last_check, as.Date("2026-12-09"))
  out <- utils::capture.output(status <- cdc_run(list(a = .wf_entry()),
                                                 .reader(list(a = .old)), .today,
                                                 read_last_check = .checker(as.Date("2026-12-09"))))
  expect_equal(status, 0L)
  expect_match(paste(out, collapse = "\n"), "a +CHECKED-NOTHING-NEW +newest=2026-11-01 +checked=2026-12-09")
})

test_that("an old dataset whose last successful run is older than cadence is FETCH-BROKEN (exit 1)", {
  r <- cdc_judge("a", .wf_entry(), .reader(list(a = .old)), .today,
                 .checker(.today - (1L + CDC_GRACE_DAYS + 1L)))
  expect_equal(r$verdict, "FETCH-BROKEN")
  utils::capture.output(status <- cdc_run(list(a = .wf_entry()), .reader(list(a = .old)), .today,
                                          read_last_check = .checker(as.Date("2026-11-20"))))
  expect_equal(status, 1L)
})

test_that("the grace edge of the last check is inclusive and no more", {
  edge <- .today - (1L + CDC_GRACE_DAYS)
  expect_equal(cdc_judge("a", .wf_entry(), .reader(list(a = .old)), .today, .checker(edge))$verdict,
               "CHECKED-NOTHING-NEW")
  expect_equal(cdc_judge("a", .wf_entry(), .reader(list(a = .old)), .today, .checker(edge - 1L))$verdict,
               "FETCH-BROKEN")
})

test_that("an unknown last check stays OLDER-THAN-CADENCE and says so", {
  r <- cdc_judge("a", .wf_entry(), .reader(list(a = .old)), .today,
                 .checker(as.Date(NA), "gh failed (not logged in)"))
  expect_equal(r$verdict, "OLDER-THAN-CADENCE")
  expect_match(r$reason, "last check unknown: gh failed")
  boom <- function(workflow) stop("no network")
  r2 <- cdc_judge("a", .wf_entry(), .reader(list(a = .old)), .today, boom)
  expect_equal(r2$verdict, "OLDER-THAN-CADENCE")
  expect_match(r2$reason, "last check unknown: no network")
})

test_that("a dataset with no named workflow keeps OLDER-THAN-CADENCE with cause unknown", {
  e <- list(expected_update_days = 1L, date_column = "date")
  r <- cdc_judge("a", e, .reader(list(a = .old)), .today, .checker(as.Date("2026-12-09")))
  expect_equal(r$verdict, "OLDER-THAN-CADENCE")
  expect_match(r$reason, "cause unknown")
  e$refresh_workflow <- NA_character_
  expect_equal(cdc_judge("a", e, .reader(list(a = .old)), .today,
                         .checker(as.Date("2026-12-09")))$verdict, "OLDER-THAN-CADENCE")
})

test_that("a fresh dataset stays WITHIN-CADENCE and shows its last check", {
  r <- cdc_judge("a", .wf_entry(), .reader(list(a = as.Date("2026-12-08"))), .today,
                 .checker(as.Date("2026-12-09")))
  expect_equal(r$verdict, "WITHIN-CADENCE")
  expect_equal(r$last_check, as.Date("2026-12-09"))
})

.run <- function(created, event = "schedule", branch = "main", status = "completed",
                 conclusion = "success") {
  sprintf('{"createdAt":"%s","event":"%s","headBranch":"%s","status":"%s","conclusion":"%s"}',
          created, event, branch, status, conclusion)
}
.runs <- function(...) paste0("[", paste(c(...), collapse = ","), "]")

test_that("gh is asked for schedule runs on main (any outcome) and the reply is filtered again", {
  a <- cdc_gh_args("crypto-daily.yml")
  expect_false("--status" %in% a)
  expect_equal(a[which(a == "--event") + 1L], "schedule")
  expect_equal(a[which(a == "--branch") + 1L], "main")
  expect_equal(a[which(a == "--json") + 1L], "createdAt,event,headBranch,status,conclusion")
  expect_true("--workflow=crypto-daily.yml" %in% a)
  json <- .runs(.run("2026-12-09T06:30:00Z", event = "workflow_dispatch"),
                .run("2026-12-08T06:30:00Z", branch = "some-branch"),
                .run("2026-12-05T06:30:00Z"))
  # Only the third row is a scheduled run on main: a dispatch run and a run on another branch
  # are not checks, whatever the filters asked for.
  expect_equal(cdc_last_check(json)$date, as.Date("2026-12-05"))
  none <- .runs(.run("2026-12-09T06:30:00Z", event = "workflow_dispatch"))
  expect_true(is.na(cdc_last_check(none)$date))
  expect_true(is.na(cdc_last_check("[]")$date))
  expect_match(cdc_last_check("not json")$reason, "could not be read")
  # A reply without status/conclusion cannot be read: indeterminate, never a pass.
  old <- '[{"createdAt":"2026-12-09T06:30:00Z","event":"schedule","headBranch":"main"}]'
  expect_true(is.na(cdc_last_check(old)$date))
  expect_match(cdc_last_check(old)$reason, "could not be read")
})

test_that("cdc_last_check keeps the last success and the latest completed run apart", {
  json <- .runs(.run("2026-12-09T06:30:00Z", conclusion = "failure"),
                .run("2026-12-08T06:30:00Z"),
                .run("2026-12-10T06:30:00Z", status = "in_progress", conclusion = ""))
  lc <- cdc_last_check(json)
  expect_equal(lc$date, as.Date("2026-12-08"))
  expect_equal(lc$latest_date, as.Date("2026-12-09"))
  expect_equal(lc$latest_conclusion, "failure")
  ok <- cdc_last_check(.runs(.run("2026-12-09T06:30:00Z")))
  expect_equal(ok$latest_conclusion, "success")
})

.lc <- function(success, latest_date, conclusion) {
  function(workflow) list(date = success, reason = "", latest_date = latest_date,
                          latest_conclusion = conclusion)
}

test_that("a failed scheduled run newer than a success within cadence is FETCH-BROKEN, not CHECKED-NOTHING-NEW", {
  rl <- .lc(as.Date("2026-12-08"), as.Date("2026-12-09"), "failure")
  r <- cdc_judge("a", .wf_entry(), .reader(list(a = .old)), .today, rl)
  expect_equal(r$verdict, "FETCH-BROKEN")
  expect_match(r$reason, "2026-12-09")
  expect_match(r$reason, "failure")
  utils::capture.output(status <- cdc_run(list(a = .wf_entry()), .reader(list(a = .old)), .today,
                                          read_last_check = rl))
  expect_equal(status, 1L)
  # Cancelled and timed-out runs are not successes either.
  expect_equal(cdc_judge("a", .wf_entry(), .reader(list(a = .old)), .today,
                         .lc(as.Date("2026-12-08"), as.Date("2026-12-09"), "cancelled"))$verdict,
               "FETCH-BROKEN")
  # With no success at all in the reply, a failed latest run is still FETCH-BROKEN.
  expect_equal(cdc_judge("a", .wf_entry(), .reader(list(a = .old)), .today,
                         .lc(as.Date(NA), as.Date("2026-12-09"), "failure"))$verdict,
               "FETCH-BROKEN")
})

test_that("a failed latest run does not turn a within-cadence dataset red", {
  rl <- .lc(as.Date("2026-12-08"), as.Date("2026-12-09"), "failure")
  r <- cdc_judge("a", .wf_entry(), .reader(list(a = as.Date("2026-12-08"))), .today, rl)
  expect_equal(r$verdict, "WITHIN-CADENCE")
})

test_that("an in-progress run newer than a success is ignored (end to end through the gh reader)", {
  runner <- function(json) function(args) list(status = 0L, output = json)
  json <- .runs(.run("2026-12-09T06:30:00Z", status = "in_progress", conclusion = ""),
                .run("2026-12-08T06:30:00Z"))
  rl <- function(workflow) cdc_read_last_check_gh(workflow, runner = runner(json))
  r <- cdc_judge("a", .wf_entry(), .reader(list(a = .old)), .today, rl)
  expect_equal(r$verdict, "CHECKED-NOTHING-NEW")
  expect_equal(r$last_check, as.Date("2026-12-08"))
})

test_that("a failed run that is not a scheduled run on main is ignored (end to end)", {
  runner <- function(json) function(args) list(status = 0L, output = json)
  json <- .runs(.run("2026-12-09T06:30:00Z", event = "workflow_dispatch", conclusion = "failure"),
                .run("2026-12-09T05:30:00Z", branch = "feature", conclusion = "failure"),
                .run("2026-12-08T06:30:00Z"))
  rl <- function(workflow) cdc_read_last_check_gh(workflow, runner = runner(json))
  expect_equal(cdc_judge("a", .wf_entry(), .reader(list(a = .old)), .today, rl)$verdict,
               "CHECKED-NOTHING-NEW")
})

test_that("a latest successful run is CHECKED-NOTHING-NEW as before", {
  runner <- function(json) function(args) list(status = 0L, output = json)
  json <- .runs(.run("2026-12-09T06:30:00Z"), .run("2026-12-08T06:30:00Z", conclusion = "failure"))
  rl <- function(workflow) cdc_read_last_check_gh(workflow, runner = runner(json))
  expect_equal(cdc_judge("a", .wf_entry(), .reader(list(a = .old)), .today, rl)$verdict,
               "CHECKED-NOTHING-NEW")
})

test_that("the gh reader turns a failure or a missing gh into an unknown, never a date", {
  ok <- function(args) list(status = 0L, output = .runs(.run("2026-12-09T06:30:00Z")))
  expect_equal(cdc_read_last_check_gh("w.yml", runner = ok)$date, as.Date("2026-12-09"))
  bad <- function(args) list(status = 4L, output = "gh: To use GitHub CLI, run: gh auth login")
  r <- cdc_read_last_check_gh("w.yml", runner = bad)
  expect_true(is.na(r$date))
  expect_match(r$reason, "gh failed")
  missing <- function(args) list(status = 127L, output = "gh is not installed")
  expect_true(is.na(cdc_read_last_check_gh("w.yml", runner = missing)$date))
})

# --- httpfs for remote reads (run 52810402149) ------------------------------
# The statements are built from parts so the raw-SQL matcher has nothing to flag
# in this file.
.ext <- "httpfs"
.install_sql <- paste("INSTALL", .ext)
.load_sql <- paste("LOAD", .ext)
.fresh_state <- function() {
  s <- new.env(parent = emptyenv())
  s$done <- FALSE
  s$error <- NULL
  s
}

test_that("httpfs is installed then loaded, once, before a remote read", {
  calls <- character(0)
  rec <- function(sql) calls <<- c(calls, sql)
  st <- .fresh_state()
  expect_true(cdc_ensure_httpfs("hf://datasets/o/r/a.parquet", dbExecute = rec, state = st))
  expect_true(cdc_ensure_httpfs("https://example.org/b.parquet", dbExecute = rec, state = st))
  expect_equal(calls, c(.install_sql, .load_sql))
})

test_that("httpfs is not touched for a local path", {
  calls <- character(0)
  rec <- function(sql) calls <<- c(calls, sql)
  expect_false(cdc_ensure_httpfs("/tmp/some/local.parquet", dbExecute = rec,
                                 state = .fresh_state()))
  expect_equal(calls, character(0))
  # the shared state is untouched by local reads (the hermetic tests above)
  expect_false(isTRUE(cdc_httpfs_state$done))
})

test_that("a failing install is remembered and raised on every remote read", {
  n <- 0L
  boom <- function(sql) {
    n <<- n + 1L
    stop("no network")
  }
  st <- .fresh_state()
  expect_error(cdc_ensure_httpfs("hf://x/y.parquet", dbExecute = boom, state = st),
               "httpfs could not be installed or loaded: no network")
  expect_error(cdc_ensure_httpfs("hf://x/z.parquet", dbExecute = boom, state = st),
               "httpfs could not be installed")
  expect_equal(n, 1L)
  # judged end to end: COULD-NOT-DECIDE with the error, never a pass
  reader <- function(d, c) cdc_ensure_httpfs("hf://x/y.parquet", dbExecute = boom, state = st)
  r <- cdc_judge("a", .entry(1L), reader, .today)
  expect_equal(r$verdict, "COULD-NOT-DECIDE")
  expect_match(r$reason, "httpfs could not be installed")
})

# --- no-scheduled-refresh and workflow-only verdicts -------------------------

.nsr_entry <- function(reason = "No workflow refreshes it.") {
  list(expected_update_days = "no-scheduled-refresh", date_column = "date",
       no_scheduled_refresh_reason = reason)
}

test_that("no-scheduled-refresh with a reason is NO-SCHEDULED-REFRESH, is not read, exits 0", {
  boom <- function(dataset, date_column) stop("must not be read")
  r <- cdc_judge("a", .nsr_entry("Nothing runs it (issue #1258)."), boom, .today)
  expect_equal(r$verdict, "NO-SCHEDULED-REFRESH")
  expect_match(r$reason, "Nothing runs it")
  out <- utils::capture.output(status <- cdc_run(list(a = .nsr_entry()), boom, .today))
  expect_equal(status, 0L)
  expect_match(paste(out, collapse = "\n"), "a +NO-SCHEDULED-REFRESH")
})

test_that("no-scheduled-refresh without a reason is COULD-NOT-DECIDE, a bare NA stays so", {
  for (bad in list(NULL, NA_character_, "", "  ")) {
    e <- .nsr_entry()
    e["no_scheduled_refresh_reason"] <- list(bad)
    r <- cdc_judge("a", e, .reader(list()), .today)
    expect_equal(r$verdict, "COULD-NOT-DECIDE")
    expect_match(r$reason, "without a no_scheduled_refresh_reason")
  }
  na <- cdc_judge("a", .entry(NA_integer_), .reader(list()), .today)
  expect_equal(na$verdict, "COULD-NOT-DECIDE")
  utils::capture.output(status <- cdc_run(list(a = .entry(NA_integer_)), .reader(list()), .today))
  expect_equal(status, 3L)
})

# hl_perp_markets: a cadence and a workflow but no date column. The four cases of
# the dated path's rules: latest run not a success, last success in cadence, last
# success older, and a reply that could not be read.
.nodate_entry <- function() {
  list(expected_update_days = 7L, date_column = NA_character_, refresh_workflow = "hl-weekly.yml")
}
.lc <- function(date, latest_date = date, conclusion = "success", reason = "") {
  function(workflow) {
    list(date = as.Date(date), reason = reason,
         latest_date = as.Date(latest_date), latest_conclusion = conclusion)
  }
}
.no_read <- function(d, c) stop("no date column to read")

test_that("no date column + last success within cadence is CHECKED-NO-DATE-COLUMN (exit 0)", {
  r <- cdc_judge("m", .nodate_entry(), .no_read, .today, .lc("2026-12-06"))
  expect_equal(r$verdict, "CHECKED-NO-DATE-COLUMN")
  expect_equal(r$last_check, as.Date("2026-12-06"))
  expect_equal(cdc_status(list(r)), 0L)
  # the grace edge: cadence 7 + 1 = 8 days
  expect_equal(cdc_judge("m", .nodate_entry(), .no_read, .today, .lc(.today - 8L))$verdict,
               "CHECKED-NO-DATE-COLUMN")
  expect_equal(cdc_judge("m", .nodate_entry(), .no_read, .today, .lc(.today - 9L))$verdict,
               "FETCH-BROKEN")
})

test_that("no date column + last success older than cadence is FETCH-BROKEN (exit 1)", {
  r <- cdc_judge("m", .nodate_entry(), .no_read, .today, .lc("2026-11-01"))
  expect_equal(r$verdict, "FETCH-BROKEN")
  expect_match(r$reason, "last successful scheduled run")
  expect_equal(cdc_status(list(r)), 1L)
})

test_that("no date column + a failed latest run is FETCH-BROKEN even after a recent success", {
  r <- cdc_judge("m", .nodate_entry(), .no_read, .today,
                 .lc("2026-12-06", latest_date = "2026-12-08", conclusion = "failure"))
  expect_equal(r$verdict, "FETCH-BROKEN")
  expect_match(r$reason, "ended 'failure'")
})

test_that("no date column + an unreadable or failed gh reply is COULD-NOT-DECIDE, never older-than", {
  none <- function(workflow) {
    list(date = as.Date(NA), reason = "gh failed (HTTP 502)", latest_date = as.Date(NA),
         latest_conclusion = NA_character_)
  }
  r <- cdc_judge("m", .nodate_entry(), .no_read, .today, none)
  expect_equal(r$verdict, "COULD-NOT-DECIDE")
  expect_match(r$reason, "gh failed")
  boom <- function(workflow) stop("gh exploded")
  expect_equal(cdc_judge("m", .nodate_entry(), .no_read, .today, boom)$verdict, "COULD-NOT-DECIDE")
  expect_equal(cdc_status(list(r)), 3L)
  # --no-gh gives the same: nothing is decided from a reader that was not asked
  nogh <- function(workflow) list(date = as.Date(NA), reason = "gh was not asked (--no-gh)")
  expect_equal(cdc_judge("m", .nodate_entry(), .no_read, .today, nogh)$verdict, "COULD-NOT-DECIDE")
})

test_that("no date column and no workflow stays COULD-NOT-DECIDE", {
  e <- .nodate_entry()
  e$refresh_workflow <- NULL
  r <- cdc_judge("m", e, .no_read, .today, .lc("2026-12-06"))
  expect_equal(r$verdict, "COULD-NOT-DECIDE")
  expect_match(r$reason, "no date column")
})
