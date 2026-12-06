testthat::local_edition(3)
source(here::here("scripts", "check_hl_ctx_coverage.R"))

# The 7-day coverage check (#1113). NO network: fake client; "HF" is a folder holding each
# day's raw file. Documents are built by the drain's own hl_drain_doc(), so a parsed slot
# and a header-only slot look exactly as the drain publishes them.

.now <- as.POSIXct("2026-11-30 14:00:00", tz = "UTC")            # window: 2026-11-22 .. 2026-11-28 (D-8 .. D-2)
.week <- format(as.Date("2026-11-22") + 0:6, "%Y-%m-%d")
.all_slots <- function(day) paste0(day, "/", format(seq(as.POSIXct(paste(day, "00:00"), tz = "UTC"),
                                                         by = 300, length.out = 288L), "%H%M", tz = "UTC"))

# One document line per slot id: "ok" has parsed replies, "header" is the perpDexs-failed marker.
.doc_line <- function(slot_id, kind = c("ok", "header")) {
  kind <- match.arg(kind)
  v <- if (kind == "ok") .hl_kv_value(slot_id, .hl_ok_replies()) else .hl_kv_value(slot_id, list(), perp_ok = FALSE)
  u <- hl_drain_unframe(v)
  hl_drain_doc(u$header, u$bodies)$line
}
.template <- list(ok = .doc_line("2026-11-22/0000", "ok"), header = .doc_line("2026-11-22/0000", "header"))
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
  expect_equal(r$table$slots, rep(288L, 7L))
  expect_equal(r$table$status, rep("PASS", 7L))
})

test_that("planted fault: a day of header-only documents FAILS and is named", {
  # all 288 slots have a document, but none has a parsed reply: the gap report would pass this
  r <- .check(.week_remote(list("2026-11-25" = "header")))
  expect_equal(r$status, 1L)
  expect_equal(r$table$day[r$table$status == "FAIL"], "2026-11-25")
  expect_equal(r$table$slots[r$table$day == "2026-11-25"], 0L)
})

test_that("the 99% line: 286 of 288 slots passes, 285 fails", {
  # 288 documents on the day, of which k are header-only
  pass <- .check(.week_remote(list("2026-11-24" = c(rep("header", 2L), rep("ok", 286L)))))
  expect_equal(pass$table$slots[pass$table$day == "2026-11-24"], 286L)
  expect_equal(pass$status, 0L)
  fail <- .check(.week_remote(list("2026-11-24" = c(rep("header", 3L), rep("ok", 285L)))))
  expect_equal(fail$table$slots[fail$table$day == "2026-11-24"], 285L)
  expect_equal(fail$status, 1L)
})

test_that("a day with no raw file FAILS as 0 slots", {
  r <- .check(.week_remote(list("2026-11-23" = NULL)))
  expect_equal(r$status, 1L)
  expect_equal(r$table$slots[r$table$day == "2026-11-23"], 0L)
  expect_equal(r$table$note[r$table$day == "2026-11-23"], "no raw file")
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
  broken <- list(hf_list = function(path) stop("HF unavailable"), hf_download = function(path, dest) stop("no"))
  capture.output(st3 <- suppressMessages(.cov_main(character(), client = broken, now = .now)))
  expect_equal(st3, 3L)
  expect_equal(suppressMessages(.cov_main("--days=0")), 2L)
  expect_equal(suppressMessages(.cov_main("--nope")), 2L)
  expect_equal(suppressMessages(.cov_main(c("--days=7", "--days=8"))), 2L)
})
