testthat::local_edition(3)
source(here::here("scripts", "check_hl_book_coverage.R"))

# The order-book health check (#1103): the last 6 drained hours of the public ledger. NO
# network: the fake client is the one the drain tests use (.bk_client: "HF" is a folder).
# Ledgers are real parquet files with the columns the drain writes.
#
# `now` 14:30 on 2026-12-07 with a 4 hour drain lag: the gated hours are 04:00 .. 09:00 that day.

.now <- as.POSIXct("2026-12-07 14:30:00", tz = "UTC")
.gated <- sprintf("2026-12-07T%02d:00Z", 4:9)

# A ledger: one row per `minutes` (minute of the day). `n_ok` 0 = a run whose replies all failed.
.bkcov_ledger <- function(day, minutes, n_ok = 40L, n_http = 0L) {
  n <- length(minutes)
  data.frame(
    run_time = as.POSIXct(paste(day, "00:00:00"), tz = "UTC") + 60 * minutes,
    collector = rep("cf-2", n), set_source = rep("hf", n), n_coins = rep(15L, n), n_skipped = rep(0L, n),
    n_replies = rep(45L, n), n_ok = rep_len(as.integer(n_ok), n),
    n_http_failed = rep_len(as.integer(n_http), n), n_unparsed = rep(0L, n),
    n_requests_planned = rep(45L, n), overhead = rep(4L, n), reason = rep("", n), stringsAsFactors = FALSE)
}
.every5 <- function(from_h = 0, to_h = 24) seq(from_h * 60, to_h * 60 - 5, by = 5)

.put_ledger <- function(remote, day, df) {
  p <- file.path(remote, "hyperliquid", "perp_l2_book_runs", paste0("date=", day), "cf-2.parquet")
  dir.create(dirname(p), recursive = TRUE, showWarnings = FALSE)
  arrow::write_parquet(df, p)
  invisible(p)
}

# A dataset folder with a ledger for 2026-12-04 .. 2026-12-06 (full days) and 2026-12-07 (to 13:00).
# `today` overrides the minutes of 2026-12-07.
.remote <- function(today = .every5(0, 13), n_ok = 40L, n_http = 0L) {
  remote <- withr::local_tempdir(.local_envir = parent.frame())
  for (d in c("2026-12-04", "2026-12-05", "2026-12-06")) .put_ledger(remote, d, .bkcov_ledger(d, .every5()))
  .put_ledger(remote, "2026-12-07", .bkcov_ledger("2026-12-07", today, n_ok = n_ok, n_http = n_http))
  remote
}

.no_outages <- .bkcov_empty_outages()
.check <- function(remote, client = .bk_client(list(), remote), ...) {
  hl_bkcov_check(client, now = .now, runs_per_hour = 12L, outages = .no_outages,
                 work_dir = withr::local_tempdir(.local_envir = parent.frame()), ...)
}

test_that("a collector that ran every 5 minutes PASSES over the 6 gated hours", {
  r <- .check(.remote())
  expect_equal(r$status, 0L)
  expect_equal(r$table$hour, .gated)
  expect_equal(r$table$slots, rep(12L, 6L))
  expect_equal(r$table$status, rep("PASS", 6L))
  expect_equal(r$report$day, c("2026-12-04", "2026-12-05", "2026-12-06"))
  expect_equal(r$report$runs, rep(288L, 3L))
})

# FALSIFIED on purpose (2026-12-07): with the 07:00 hour emptied (the fixture below) this
# exited 1 and named 2026-12-07T07:00Z; with the ledger complete it exited 0 (test above).
test_that("planted fault: an hour with no run FAILS and is named; the other hours pass", {
  keep <- setdiff(.every5(0, 13), seq(7 * 60, 8 * 60 - 5, by = 5))
  r <- .check(.remote(today = keep))
  expect_equal(r$status, 1L)
  expect_equal(r$table$hour[r$table$status == "FAIL"], "2026-12-07T07:00Z")
  expect_equal(r$table$slots[r$table$hour == "2026-12-07T07:00Z"], 0L)
  expect_equal(sum(r$table$status == "PASS"), 5L)
})

test_that("the line is half of the expected runs: 6 of 12 passes, 5 fails", {
  at7 <- function(n) c(setdiff(.every5(0, 13), seq(7 * 60, 8 * 60 - 5, by = 5)), seq(7 * 60, by = 5, length.out = n))
  expect_equal(.check(.remote(today = at7(6L)))$status, 0L)
  r5 <- .check(.remote(today = at7(5L)))
  expect_equal(r5$status, 1L)
  expect_equal(r5$table$slots[r5$table$hour == "2026-12-07T07:00Z"], 5L)
})

test_that("a run whose replies all failed (n_ok 0) is a missed run", {
  r <- .check(.remote(n_ok = 0L))
  expect_equal(r$status, 1L)
  expect_equal(r$table$slots, rep(0L, 6L))
})

test_that("the share of failed replies and the set source are reported but never gated", {
  r <- .check(.remote(n_http = 9L))
  expect_equal(r$status, 0L)
  expect_equal(r$table$http_failed_pct, rep(20, 6L))                # 9 of 45 replies
  expect_match(r$table$set_source[1], "^hf:12$")
})

test_that("a day with no ledger file FAILS its hours; the older days are only reported", {
  remote <- .remote()
  unlink(file.path(remote, "hyperliquid", "perp_l2_book_runs", "date=2026-12-07"), recursive = TRUE)
  r <- .check(remote)
  expect_equal(r$status, 1L)
  expect_equal(r$table$note, rep("no ledger file", 6L))
  remote2 <- .remote()
  unlink(file.path(remote2, "hyperliquid", "perp_l2_book_runs", "date=2026-12-05"), recursive = TRUE)
  r2 <- .check(remote2)
  expect_equal(r2$status, 0L)                                       # an older day is never gated
  expect_equal(r2$report$runs, c(288L, 0L, 288L))
})

test_that("a window across midnight reads both days", {
  r <- hl_bkcov_check(.bk_client(list(), .remote()), now = as.POSIXct("2026-12-07 05:30:00", tz = "UTC"),
                      runs_per_hour = 12L, outages = .no_outages, work_dir = withr::local_tempdir())
  expect_equal(r$table$hour[c(1L, 6L)], c("2026-12-06T19:00Z", "2026-12-07T00:00Z"))
  expect_equal(r$status, 0L)
})

test_that("the cadence comes from the cron line: */10 expects 6 an hour and halves the line", {
  toml <- withr::local_tempfile(fileext = ".toml")
  writeLines(c("# crons = [\"*/1 * * * *\"]", "[triggers]", "crons = [\"*/10 * * * *\"]"), toml)
  expect_equal(hl_bkcov_runs_per_hour(toml), 6L)
  expect_equal(hl_bkcov_runs_per_hour(), 12L)                       # the committed wrangler.toml
  # 3 runs an hour is enough at */10 (half of 6) and not enough at */5 (half of 12)
  few <- seq(0, 13 * 60 - 1, by = 20)
  remote <- .remote(today = few)
  ok <- hl_bkcov_check(.bk_client(list(), remote), now = .now, runs_per_hour = 6L, outages = .no_outages,
                       work_dir = withr::local_tempdir())
  expect_equal(ok$status, 0L)
  bad <- hl_bkcov_check(.bk_client(list(), remote), now = .now, runs_per_hour = 12L, outages = .no_outages,
                        work_dir = withr::local_tempdir())
  expect_equal(bad$status, 1L)
})

test_that("a cron line this check cannot read is an error, never a guess", {
  write_toml <- function(line) {
    f <- withr::local_tempfile(fileext = ".toml", .local_envir = parent.frame())
    writeLines(c("[triggers]", line), f)
    f
  }
  expect_error(hl_bkcov_runs_per_hour(write_toml('crons = ["0 * * * *"]')), class = "hl_bkcov_unreadable")
  expect_error(hl_bkcov_runs_per_hour(write_toml('crons = ["*/7 * * * *"]')), class = "hl_bkcov_unreadable")
  expect_error(hl_bkcov_runs_per_hour(write_toml('crons = ["*/5 * * * *", "0 3 * * *"]')), class = "hl_bkcov_unreadable")
  expect_error(hl_bkcov_runs_per_hour(write_toml("name = 'x'")), class = "hl_bkcov_unreadable")
  expect_error(hl_bkcov_runs_per_hour(file.path(tempdir(), "no-such.toml")), class = "hl_bkcov_unreadable")
})

test_that("a known outage turns only its own failing hour into KNOWN", {
  keep <- setdiff(.every5(0, 13), seq(7 * 60, 8 * 60 - 5, by = 5))
  remote <- .remote(today = keep)
  window <- data.frame(start = as.POSIXct("2026-12-07 06:30:00", tz = "UTC"),
                       end = as.POSIXct("2026-12-07 07:30:00", tz = "UTC"),
                       reason = "wrong code deployed", stringsAsFactors = FALSE)
  r <- hl_bkcov_check(.bk_client(list(), remote), now = .now, runs_per_hour = 12L, outages = window,
                      work_dir = withr::local_tempdir())
  expect_equal(r$status, 0L)
  expect_equal(r$table$status[r$table$hour == "2026-12-07T07:00Z"], "KNOWN")
  expect_equal(r$table$note[r$table$hour == "2026-12-07T07:00Z"], "wrong code deployed")
  # the same outage window elsewhere does not excuse the hour
  elsewhere <- window
  elsewhere$start <- as.POSIXct("2026-12-07 08:00:00", tz = "UTC")
  elsewhere$end <- as.POSIXct("2026-12-07 09:00:00", tz = "UTC")
  r2 <- hl_bkcov_check(.bk_client(list(), remote), now = .now, runs_per_hour = 12L, outages = elsewhere,
                       work_dir = withr::local_tempdir())
  expect_equal(r2$status, 1L)
})

test_that("known_outages.tsv: the committed file reads, a bad one is an error", {
  committed <- hl_bkcov_read_outages()
  expect_s3_class(committed, "data.frame")
  expect_true(all(committed$start < committed$end))
  expect_true(all(nzchar(committed$reason)))
  f <- withr::local_tempfile(fileext = ".tsv")
  writeLines(c("# a comment", "start_utc\tend_utc\treason",
               "2026-12-07T06:00Z\t2026-12-07T08:30Z\twrong code in the collector (manual redeploy)"), f)
  o <- hl_bkcov_read_outages(f)
  expect_equal(nrow(o), 1L)
  expect_equal(o$start, as.POSIXct("2026-12-07 06:00:00", tz = "UTC"))
  expect_match(o$reason, "wrong code")
  bad <- function(lines) {
    g <- withr::local_tempfile(fileext = ".tsv", .local_envir = parent.frame())
    writeLines(lines, g)
    expect_error(hl_bkcov_read_outages(g), class = "hl_bkcov_unreadable")
  }
  bad(c("start_utc\tend_utc\treason", "2026-12-07T06:00Z\t2026-12-07T08:30Z\t"))           # no reason
  bad(c("start_utc\tend_utc\treason", "2026-12-07T06:00Z\t2026-12-07T05:00Z\tbackwards"))
  bad(c("start_utc\tend_utc\treason", "yesterday\t2026-12-07T05:00Z\ttext"))
  bad(c("start\tend\twhy"))
  bad(character())
  expect_error(hl_bkcov_read_outages(file.path(tempdir(), "none.tsv")), class = "hl_bkcov_unreadable")
})

# FALSIFIED on purpose (2026-12-07): the listing failure below gave exit 3; without the planted
# failure the same call gave 0.
test_that("an unreadable source is INDETERMINATE (3), never a pass; a known FAIL outranks it", {
  remote <- .remote()
  client <- .bk_client(list(), remote)
  attr(client, "state")$hf_fail <- "date=2026-12-07"
  r <- .check(remote, client = client)
  expect_equal(r$status, 3L)
  expect_equal(r$table$status, rep("UNDECIDED", 6L))
  # a ledger that is listed but is not a parquet file
  remote2 <- .remote()
  writeLines("not parquet", file.path(remote2, "hyperliquid", "perp_l2_book_runs", "date=2026-12-07", "cf-2.parquet"))
  expect_equal(.check(remote2)$status, 3L)
  # a ledger without the columns this check needs
  remote3 <- .remote()
  .put_ledger(remote3, "2026-12-07", data.frame(run_time = as.POSIXct("2026-12-07 05:00:00", tz = "UTC")))
  expect_equal(.check(remote3)$status, 3L)
  # an empty hour on one day outranks an unreadable other day
  remote4 <- .remote(today = integer())
  client4 <- .bk_client(list(), remote4)
  expect_equal(.check(remote4, client = client4)$status, 1L)
  r5 <- hl_bkcov_check(.bk_client(list(), remote4), now = as.POSIXct("2026-12-07 05:30:00", tz = "UTC"),
                       runs_per_hour = 12L, outages = .no_outages, work_dir = withr::local_tempdir())
  expect_equal(r5$status, 1L)
  c6 <- .bk_client(list(), remote4)
  attr(c6, "state")$hf_fail <- "date=2026-12-06"
  r6 <- hl_bkcov_check(c6, now = as.POSIXct("2026-12-07 05:30:00", tz = "UTC"), runs_per_hour = 12L,
                       outages = .no_outages, work_dir = withr::local_tempdir())
  expect_equal(r6$status, 1L)
  expect_true(any(r6$table$status == "UNDECIDED"))
})

test_that("the command line: 0 PASS, 1 FAIL, 2 usage, 3 INDETERMINATE", {
  good <- .remote()
  capture.output(st <- suppressMessages(.bkcov_main(character(), client = .bk_client(list(), good), now = .now)))
  expect_equal(st, 0L)
  keep <- setdiff(.every5(0, 13), seq(7 * 60, 8 * 60 - 5, by = 5))
  bad <- .remote(today = keep)
  out <- capture.output(st1 <- suppressMessages(.bkcov_main(character(), client = .bk_client(list(), bad), now = .now)))
  expect_equal(st1, 1L)
  expect_true(any(grepl("2026-12-07T07:00Z", out)))
  msgs <- testthat::capture_messages(.bkcov_main(character(), client = .bk_client(list(), bad), now = .now))
  expect_match(paste(msgs, collapse = ""), "FAIL: .*2026-12-07T07:00Z")
  broken <- list(hf_list = function(path) stop("HF unavailable"), hf_download = function(path, dest) stop("no"))
  capture.output(st3 <- suppressMessages(.bkcov_main(character(), client = broken, now = .now)))
  expect_equal(st3, 3L)
  # an unreadable cron line is 3, not a guess
  toml <- withr::local_tempfile(fileext = ".toml")
  writeLines("crons = [\"15 * * * *\"]", toml)
  capture.output(st4 <- suppressMessages(.bkcov_main(character(), client = .bk_client(list(), good), now = .now, wrangler = toml)))
  expect_equal(st4, 3L)
  expect_equal(suppressMessages(.bkcov_main("--hours=0")), 2L)
  expect_equal(suppressMessages(.bkcov_main("--nope")), 2L)
  expect_equal(suppressMessages(.bkcov_main(c("--hours=6", "--hours=7"))), 2L)
})

test_that("the drain workflow runs the check after the ack step and feeds its code into the verdict", {
  wf <- readLines(here::here(".github", "workflows", "hl-book-drain.yml"), warn = FALSE)
  at <- function(pattern) grep(pattern, wf)[1]
  expect_false(is.na(at("check_hl_book_coverage\\.R")))
  expect_lt(at("name: Delete the published runs from D1"), at("name: Coverage check"))
  expect_lt(at("name: Coverage check"), at("name: Verdict"))
  start <- at("name: Coverage check")
  block <- wf[start:(start + 12L)]
  expect_true(any(grepl('echo "code=\\$code" >> "\\$GITHUB_OUTPUT"', block)))
  expect_true(any(grepl("^\\s+exit 0$", block)))
  expect_true(any(grepl("COVERAGE: \\$\\{\\{ steps\\.coverage\\.outputs\\.code \\}\\}", wf)))
  expect_true(any(grepl('for c in .*"\\$\\{COVERAGE:-3\\}"', wf)))
})
