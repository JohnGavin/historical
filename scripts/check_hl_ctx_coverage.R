#!/usr/bin/env Rscript
# 7-day coverage check for the 5-minute Hyperliquid snapshots on Hugging Face (#1113)
#
# The laptop poller may be switched off only when the remote collector (the Cloudflare
# Worker, cf-1) has caught at least 99% of the 288 five-minute slots on every full day of
# the last 7. A slot counts only when its document holds at least one parsed reply: a
# header-only document (the Worker ran but `perpDexs` failed) is a MISSED slot, which the
# gap report (hl_ctx_gap_report.R) cannot see because it counts any document as collected.
#
# The window is the `--days` (default 7) full UTC days ending at D-2, where D is today:
# a day is complete on HF only after the NEXT day's drain, so D-1 may still be filling.
#
# Source: the public raw files `hyperliquid/raw/ctx_poll/date=<d>/cf-1.jsonl.gz` on the
# Hugging Face dataset (read without a token). A reply is parsed when its entry reads
# `"ok":true,"reply":` (the key order drain_hl_ctx_kv.R writes; a failed reply's text is an
# escaped JSON string, so it cannot contain that sequence unescaped).
#
# Usage: Rscript scripts/check_hl_ctx_coverage.R [--days=7]
# Exit status: 0 PASS (every day in the window has >= 99% of 288 slots with parsed rows) |
#   1 FAIL (names the days that fall short; a day with no raw file is 0 slots) | 2 usage |
#   3 INDETERMINATE (Hugging Face or a raw file could not be read, so a day was not decided).
# 1 outranks 3 (a day known to fall short is reported even if another could not be read).

suppressPackageStartupMessages(library(cli))

.cov_find <- function(name) {
  from_file <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  cands <- character()
  if (length(from_file) > 0L) {
    cands <- c(cands, file.path(dirname(normalizePath(sub("^--file=", "", from_file[1]),
                                                       mustWork = FALSE)), name))
  }
  cands <- c(cands, file.path("scripts", name))
  if (requireNamespace("here", quietly = TRUE)) cands <- c(cands, here::here("scripts", name))
  hit <- cands[file.exists(cands)]
  if (length(hit) == 0L) cli::cli_abort(c("x" = "Cannot locate {.file scripts/{name}}"))
  hit[1]
}
source(.cov_find("drain_hl_ctx_kv.R"))

HL_COV_MIN_FRACTION <- 0.99

# Slot ids (unique) of the documents in `lines` that have at least one parsed reply.
hl_cov_parsed_slot_ids <- function(lines) {
  ids <- hl_drain_line_slot_ids(lines)
  parsed <- grepl('"ok":true,"reply":', lines, fixed = TRUE)
  unique(ids[!is.na(ids) & parsed])
}

# `client` needs hf_list and hf_download (see drain_hl_ctx_kv.R). `now` is a POSIXct.
# Returns list(status, table); status is 0, 1 or 3, and table has one row per day with
# columns day, slots, pct, status ("PASS", "FAIL" or "UNDECIDED"), note.
hl_cov_check <- function(client, now = Sys.time(), days = 7L, min_fraction = HL_COV_MIN_FRACTION,
                         collector = HL_DRAIN_COLLECTOR, work_dir = tempfile("hl_cov_")) {
  today <- as.Date(format(as.POSIXct(now, tz = "UTC"), "%Y-%m-%d", tz = "UTC"))
  window <- format(today - 1L - rev(seq_len(days)), "%Y-%m-%d")   # D-2 back, oldest first
  rows <- lapply(window, function(d) {
    h <- tryCatch(hl_drain_hf_day(client, d, work_dir, collector), error = function(e) e)
    if (inherits(h, "error")) {
      return(data.frame(day = d, slots = NA_integer_, pct = NA_real_, status = "UNDECIDED",
                        note = conditionMessage(h), stringsAsFactors = FALSE))
    }
    n <- length(hl_cov_parsed_slot_ids(h$lines))
    pct <- 100 * n / HL_DRAIN_SLOTS_PER_DAY
    ok <- n / HL_DRAIN_SLOTS_PER_DAY >= min_fraction
    data.frame(day = d, slots = n, pct = round(pct, 1), status = if (ok) "PASS" else "FAIL",
               note = if (!h$exists) "no raw file" else "", stringsAsFactors = FALSE)
  })
  tab <- do.call(rbind, rows)
  status <- if (any(tab$status == "FAIL")) 1L else if (any(tab$status == "UNDECIDED")) 3L else 0L
  list(status = status, table = tab)
}

.cov_main <- function(args = commandArgs(trailingOnly = TRUE), client = NULL, now = Sys.time()) {
  bad <- args[!grepl("^--days=[0-9]+$", args)]
  if (length(bad) > 0L || length(args) > 1L) {
    message("usage: check_hl_ctx_coverage.R [--days=7]\nunknown or malformed argument(s): ",
            paste(if (length(bad) > 0L) bad else args, collapse = " "))
    return(2L)
  }
  days <- if (length(args) == 1L) as.integer(sub("^--days=", "", args)) else 7L
  if (is.na(days) || days < 1L || days > 60L) {
    message("usage: --days must be between 1 and 60")
    return(2L)
  }
  if (is.null(client)) client <- hl_drain_hf_client()
  res <- tryCatch(hl_cov_check(client, now = now, days = days), error = function(e) {
    message("INDETERMINATE: ", conditionMessage(e))
    NULL
  })
  if (is.null(res)) return(3L)
  print(res$table, row.names = FALSE)
  short <- res$table$day[res$table$status == "FAIL"]
  unread <- res$table$day[res$table$status == "UNDECIDED"]
  if (res$status == 0L) {
    message(sprintf("PASS: every one of the %d full days has at least %.0f%% of %d slots with parsed rows",
                    days, 100 * HL_COV_MIN_FRACTION, HL_DRAIN_SLOTS_PER_DAY))
  } else {
    if (length(short) > 0L) {
      message("FAIL: below ", sprintf("%.0f%%", 100 * HL_COV_MIN_FRACTION), " of slots with parsed rows on: ",
              paste(short, collapse = ", "))
    }
    if (length(unread) > 0L) {
      message("INDETERMINATE: could not read Hugging Face for: ", paste(unread, collapse = ", "))
    }
  }
  res$status
}

if (sys.nframe() == 0L) {
  quit(save = "no", status = .cov_main())
}
