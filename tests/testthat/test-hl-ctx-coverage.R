testthat::local_edition(3)
source(here::here("scripts", "check_hl_ctx_coverage.R"))

# The 7-day coverage check (#1113). NO network: fake client; "HF" is a folder holding each
# day's raw file. Documents are built by the drain's own hl_drain_doc(), so every kind of
# slot looks exactly as the drain publishes it. A slot is full (every requested exchange
# answered), partial, truncated, missing or undecided; only full slots count to the bar.

.now <- as.POSIXct("2026-11-30 14:00:00", tz = "UTC")            # window: 2026-11-22 .. 2026-11-28 (D-8 .. D-2)
.week <- format(as.Date("2026-11-22") + 0:6, "%Y-%m-%d")
.all_slots <- function(day) paste0(day, "/", format(seq(as.POSIXct(paste(day, "00:00"), tz = "UTC"),
                                                         by = 300, length.out = 288L), "%H%M", tz = "UTC"))

# One document line per slot id:
#   ok        both requested exchanges answered             -> full
#   one_of_3  1 of 3 requested exchanges answered           -> partial
#   all_429   every requested exchange failed               -> missing (no parsed rows)
#   header    the perpDexs-failed marker, nothing requested -> missing
#   truncated every polled exchange answered, list cut off  -> truncated
#   cut       an "ok" document that lost its tail           -> undecided
#   no_list   perpDexs ok but no reply entry at all         -> undecided
.kinds <- c("ok", "one_of_3", "all_429", "header", "truncated", "cut", "no_list")
.r429 <- function(dex) list(dex = dex, status = 429L, body = raw(0), offset_s = 3)
.doc_line <- function(slot_id, kind) {
  v <- switch(kind,
    ok = .hl_kv_value(slot_id, .hl_ok_replies()),
    one_of_3 = .hl_kv_value(slot_id, list(.hl_ok_replies()[[1]], .r429("flx"), .r429("vntl"))),
    all_429 = .hl_kv_value(slot_id, list(.r429("xyz"), .r429("flx"))),
    header = .hl_kv_value(slot_id, list(), perp_ok = FALSE),
    truncated = .hl_kv_value(slot_id, .hl_ok_replies(), truncated = TRUE),
    cut = .hl_kv_value(slot_id, .hl_ok_replies()),
    no_list = .hl_kv_value(slot_id, list()))
  u <- hl_drain_unframe(v)
  line <- hl_drain_doc(u$header, u$bodies)$line
  if (kind == "cut") substr(line, 1L, nchar(line) %/% 2L) else line
}
.template <- stats::setNames(lapply(.kinds, function(k) .doc_line("2026-11-22/0000", k)), .kinds)
.line_for <- function(slot_id, kind) {
  sub(.hl_iso("2026-11-22/0000"), .hl_iso(slot_id), .template[[kind]], fixed = TRUE)
}
# `kinds`: named by day, a character vector (one kind per slot of that day, recycled) or NULL for no file.
.put_day <- function(remote, day, kinds) {
  if (is.null(kinds)) return(invisible())
  ids <- .all_slots(day)
  kinds <- rep_len(kinds, length(ids))
  hl_drain_write_lines(mapply(.line_for, ids, kinds, USE.NAMES = FALSE), file.path(remote, hl_drain_hf_path("raw", day)))
}
.week_remote <- function(overrides = list()) {
  remote <- withr::local_tempdir(.local_envir = parent.frame())
  for (d in .week) .put_day(remote, d, if (d %in% names(overrides)) overrides[[d]] else "ok")
  if (length(overrides) > 0L) {
    for (d in names(overrides)) if (is.null(overrides[[d]])) unlink(file.path(remote, hl_drain_hf_path("raw", d)))
  }
  remote
}
.check <- function(remote, client = .hl_fake_client(list(), remote), ...) {
  hl_cov_check(client, now = .now, work_dir = withr::local_tempdir(.local_envir = parent.frame()), ...)
}

test_that("a full week of parsed slots PASSES, over the 7 days ending at D-2", {
  r <- .check(.week_remote())
  expect_equal(r$status, 0L)
  expect_equal(r$table$day, .week)
  expect_equal(r$table$full, rep(288L, 7L))
  expect_equal(r$table$partial + r$table$truncated + r$table$missing + r$table$undecided, rep(0L, 7L))
  expect_equal(r$table$status, rep("PASS", 7L))
})

test_that("planted fault: a day of header-only documents FAILS and is named", {
  # all 288 slots have a document, but none has a parsed reply: the gap report would pass this
  r <- .check(.week_remote(list("2026-11-25" = "header")))
  expect_equal(r$status, 1L)
  expect_equal(r$table$day[r$table$status == "FAIL"], "2026-11-25")
  expect_equal(r$table$full[r$table$day == "2026-11-25"], 0L)
  expect_equal(r$table$missing[r$table$day == "2026-11-25"], 288L)
})

test_that("the 99% line: 286 of 288 slots passes, 285 fails", {
  # 288 documents on the day, of which k are header-only
  pass <- .check(.week_remote(list("2026-11-24" = c(rep("header", 2L), rep("ok", 286L)))))
  expect_equal(pass$table$full[pass$table$day == "2026-11-24"], 286L)
  expect_equal(pass$status, 0L)
  fail <- .check(.week_remote(list("2026-11-24" = c(rep("header", 3L), rep("ok", 285L)))))
  expect_equal(fail$table$full[fail$table$day == "2026-11-24"], 285L)
  expect_equal(fail$status, 1L)
})

test_that("a day with no raw file FAILS as 0 slots", {
  r <- .check(.week_remote(list("2026-11-23" = NULL)))
  expect_equal(r$status, 1L)
  expect_equal(r$table$full[r$table$day == "2026-11-23"], 0L)
  expect_equal(r$table$missing[r$table$day == "2026-11-23"], 288L)
  expect_equal(r$table$note[r$table$day == "2026-11-23"], "no raw file")
})

.row <- function(r, day = "2026-11-24") as.list(r$table[r$table$day == day, ])

test_that("each kind of slot is classed: full, partial, truncated, missing, undecided", {
  lines <- unname(unlist(.template))
  expect_equal(stats::setNames(hl_cov_line_class(lines), .kinds),
               c(ok = "full", one_of_3 = "partial", all_429 = "missing", header = "missing",
                 truncated = "truncated", cut = "undecided", no_list = "undecided"))
})

test_that("only full slots count: a day of 1-of-3 replies FAILS although every slot has rows", {
  r <- .check(.week_remote(list("2026-11-24" = "one_of_3")))
  expect_equal(r$status, 1L)
  expect_equal(.row(r)$partial, 288L)
  expect_equal(.row(r)$full, 0L)
  expect_equal(.row(r)$status, "FAIL")
  # the 99% line applies to full slots: 2 partial pass, 3 partial fail
  pass <- .check(.week_remote(list("2026-11-24" = c(rep("one_of_3", 2L), rep("ok", 286L)))))
  expect_equal(c(pass$status, .row(pass)$full, .row(pass)$partial), c(0L, 286L, 2L))
  fail <- .check(.week_remote(list("2026-11-24" = c(rep("one_of_3", 3L), rep("ok", 285L)))))
  expect_equal(c(fail$status, .row(fail)$full, .row(fail)$partial), c(1L, 285L, 3L))
})

test_that("one truncated slot FAILS the day, whatever else is true", {
  r <- .check(.week_remote(list("2026-11-24" = c("truncated", rep("ok", 287L)))))
  expect_equal(r$status, 1L)
  expect_equal(c(.row(r)$full, .row(r)$truncated), c(287L, 1L))
  expect_equal(.row(r)$status, "FAIL")
})

test_that("a slot that cannot be decided is INDETERMINATE (3), never a pass", {
  for (kind in c("cut", "no_list")) {
    r <- .check(.week_remote(list("2026-11-24" = c(kind, rep("ok", 287L)))))
    expect_equal(r$status, 3L, info = kind)
    expect_equal(c(.row(r)$full, .row(r)$undecided), c(287L, 1L), info = kind)
    expect_equal(.row(r)$status, "UNDECIDED", info = kind)
  }
  # ... unless the bar is out of reach even if every undecided slot were full
  r <- .check(.week_remote(list("2026-11-24" = c("cut", rep("header", 3L), rep("ok", 284L)))))
  expect_equal(r$status, 1L)
})

test_that("a line that is not one of ours makes the day INDETERMINATE", {
  remote <- .week_remote()
  p <- file.path(remote, hl_drain_hf_path("raw", "2026-11-24"))
  hl_drain_write_lines(c(hl_drain_read_lines(p), "not a document"), p)
  r <- .check(remote)
  expect_equal(r$status, 3L)
  expect_equal(.row(r)$note, "1 line(s) not recognised")
})

test_that("an unreadable source is INDETERMINATE (3), never a pass; a known FAIL outranks it", {
  # (a truncated file below is the one corruption R does not raise on)
  remote <- .week_remote()
  client <- .hl_fake_client(list(), remote)
  attr(client, "state")$hf_fail <- "2026-11-26"
  r <- .check(remote, client = client)
  expect_equal(r$status, 3L)
  expect_equal(r$table$status[r$table$day == "2026-11-26"], "UNDECIDED")
  remote2 <- .week_remote(list("2026-11-25" = "header"))
  client2 <- .hl_fake_client(list(), remote2)
  attr(client2, "state")$hf_fail <- "2026-11-26"
  expect_equal(.check(remote2, client = client2)$status, 1L)
  # a truncated raw file is read by R without an error, as fewer slots: never a PASS
  remote3 <- .week_remote()
  p <- file.path(remote3, hl_drain_hf_path("raw", "2026-11-27"))
  bytes <- readBin(p, "raw", file.size(p))
  writeBin(bytes[seq_len(length(bytes) %/% 2L)], p)
  expect_equal(.check(remote3)$status, 1L)
})

test_that("the command line: 0 PASS, 1 FAIL, 2 usage, 3 INDETERMINATE", {
  ok <- .week_remote()
  capture.output(st <- suppressMessages(.cov_main(character(), client = .hl_fake_client(list(), ok), now = .now)))
  expect_equal(st, 0L)
  bad <- .week_remote(list("2026-11-25" = "header"))
  out <- capture.output(st1 <- suppressMessages(.cov_main(character(), client = .hl_fake_client(list(), bad), now = .now)))
  expect_equal(st1, 1L)
  expect_true(any(grepl("2026-11-25", out)))
  msgs <- testthat::capture_messages(.cov_main(character(), client = .hl_fake_client(list(), bad), now = .now))
  expect_match(paste(msgs, collapse = ""), "FAIL: .*2026-11-25")
  trunc <- .week_remote(list("2026-11-26" = c("truncated", rep("ok", 287L))))
  msgs <- testthat::capture_messages(capture.output(
    .cov_main(character(), client = .hl_fake_client(list(), trunc), now = .now)))
  expect_match(paste(msgs, collapse = ""), "FAIL: truncated slots on: 2026-11-26")
  cut <- .week_remote(list("2026-11-27" = c("cut", rep("ok", 287L))))
  msgs <- testthat::capture_messages(capture.output(
    st <- .cov_main(character(), client = .hl_fake_client(list(), cut), now = .now)))
  expect_equal(st, 3L)
  expect_match(paste(msgs, collapse = ""), "INDETERMINATE: full or partial cannot be decided for some slots on: 2026-11-27")
  broken <- list(hf_list = function(path) stop("HF unavailable"), hf_download = function(path, dest) stop("no"))
  capture.output(st3 <- suppressMessages(.cov_main(character(), client = broken, now = .now)))
  expect_equal(st3, 3L)
  expect_equal(suppressMessages(.cov_main("--days=0")), 2L)
  expect_equal(suppressMessages(.cov_main("--nope")), 2L)
  expect_equal(suppressMessages(.cov_main(c("--days=7", "--days=8"))), 2L)
})

# The drain workflow reports a coverage FAIL without turning the job red (#1113), but must still
# go red when a day could not be decided. Exit 1 outranks 3, so the exit code alone cannot say
# which; the check prints one fixed-format line the workflow reads.
test_that("COVERAGE_UNDECIDED_DAYS counts the undecided days, always printed", {
  ok <- .week_remote()
  out <- capture.output(st <- suppressMessages(.cov_main(character(), client = .hl_fake_client(list(), ok), now = .now)))
  expect_equal(st, 0L)
  expect_true("COVERAGE_UNDECIDED_DAYS=0" %in% out)
  # a plain FAIL day: exit 1, nothing undecided
  bad <- .week_remote(list("2026-11-25" = "header"))
  out <- capture.output(st <- suppressMessages(.cov_main(character(), client = .hl_fake_client(list(), bad), now = .now)))
  expect_equal(st, 1L)
  expect_true("COVERAGE_UNDECIDED_DAYS=0" %in% out)
  # planted fault: one FAIL day AND one unreadable day: exit 1 (FAIL outranks), one undecided day
  mixed <- .week_remote(list("2026-11-25" = "header"))
  client <- .hl_fake_client(list(), mixed)
  attr(client, "state")$hf_fail <- "2026-11-26"
  out <- capture.output(st <- suppressMessages(.cov_main(character(), client = client, now = .now)))
  expect_equal(st, 1L)
  expect_true("COVERAGE_UNDECIDED_DAYS=1" %in% out)
  # a day cut short is undecided too
  cut <- .week_remote(list("2026-11-27" = c("cut", rep("ok", 287L))))
  out <- capture.output(st <- suppressMessages(.cov_main(character(), client = .hl_fake_client(list(), cut), now = .now)))
  expect_equal(st, 3L)
  expect_true("COVERAGE_UNDECIDED_DAYS=1" %in% out)
})
