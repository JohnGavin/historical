#!/usr/bin/env Rscript
# 7-day coverage check for the 5-minute Hyperliquid snapshots on Hugging Face (#1113)
#
# The laptop poller may be switched off only when the remote collector (the Cloudflare
# Worker, cf-1) has a FULL document for at least 99% of the 288 five-minute slots on every
# full day of the last 7. Each slot is one of:
#   full       every exchange the slot asked for has a parsed reply. The number asked for is
#              read from the slot's own document: the Worker writes one reply entry per
#              exchange it requests, failed or not.
#   partial    some of those entries have a parsed reply, not all
#   truncated  the document says `"truncated":true`: the exchange list was longer than the
#              Worker polls, so exchanges were never asked. ANY such slot is a FAIL.
#   missing    no document, or no parsed reply in it (a header-only document: the Worker ran
#              but `perpDexs` failed). The gap report (hl_ctx_gap_report.R) cannot see the
#              latter because it counts any document as collected.
#   undecided  the document cannot be read well enough to say (cut short, unknown header, a
#              reply entry without a readable ok flag, a successful list with no entry).
# Only full slots count towards the 99%.
#
# The window is the `--days` (default 7) full UTC days ending at D-2, where D is today:
# a day is complete on HF only after the NEXT day's drain, so D-1 may still be filling.
#
# Source: the public raw files `hyperliquid/raw/ctx_poll/date=<d>/cf-1.jsonl.gz` on the
# Hugging Face dataset (read without a token). The documents are matched on the key order
# drain_hl_ctx_kv.R writes, without parsing the (large) replies; a failed reply's text is an
# escaped JSON string, so it cannot contain the unescaped keys.
#
# Usage: Rscript scripts/check_hl_ctx_coverage.R [--days=7]
# Exit status: 0 PASS (every day in the window has >= 99% of 288 slots full, none truncated
#   and none undecided) | 1 FAIL (a day has a truncated slot, or too few slots can be full; a
#   day with no raw file is 288 missing slots) | 2 usage | 3 INDETERMINATE (Hugging Face or a
#   raw file could not be read, or a slot or line could not be decided).
# 1 outranks 3 (a day known to fail is reported even if another could not be decided).
# Stdout also carries the line `COVERAGE_UNDECIDED_DAYS=<n>` (n days could not be decided, 0 if
# none), printed whenever the table is; the drain workflow reads it to tell 1 alone from 1 and 3.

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

# The class of each document line: "full", "partial", "truncated", "missing" or "undecided".
hl_cov_line_class <- function(lines) {
  header <- paste0('^\\{"collector":"[^"]*","slot":"[^"]*","perp_dexs_ok":(true|false),',
                   '(?:"perp_dexs_status":(?:null|-?[0-9]+),"perp_dexs_source":(?:null|"[a-z]+"),)?',
                   '"truncated":(true|false),"replies":\\[')
  count <- function(pattern, x) {
    hits <- gregexpr(pattern, x, perl = TRUE, useBytes = TRUE)[[1]]
    sum(hits > 0L)
  }
  entry <- '"fetched_at_us":"[0-9]+","status":-?[0-9]+,"ok":'
  vapply(lines, function(line) {
    head <- substr(line, 1L, 300L)
    m <- regmatches(head, regexec(header, head, perl = TRUE))[[1]]
    if (length(m) != 3L) return("undecided")
    if (m[3] == "true") return("truncated")
    if (!endsWith(line, "]}")) return("undecided")
    asked <- count('"fetched_at_us":"', line)
    ok <- count(paste0(entry, 'true,"reply":'), line)
    failed <- count(paste0(entry, 'false,"reply":'), line)
    if (ok + failed != asked) return("undecided")
    # no entry: the expected header-only marker, unless the list request succeeded
    if (asked == 0L) return(if (m[2] == "false") "missing" else "undecided")
    if (ok == asked) "full" else if (ok > 0L) "partial" else "missing"
  }, character(1), USE.NAMES = FALSE)
}

# Slot counts of one day. A slot with several documents takes the first of these classes that
# any of them has. `unknown` counts lines that are not a document of this day.
hl_cov_day_counts <- function(lines, day) {
  ids <- hl_drain_line_slot_ids(lines)
  mine <- !is.na(ids) & substr(ids, 1L, 10L) == day
  rank <- c("truncated", "full", "partial", "undecided", "missing")
  cls <- hl_cov_line_class(lines[mine])
  ids <- ids[mine]
  ord <- order(match(cls, rank))
  cls <- cls[ord][!duplicated(ids[ord])]
  n <- vapply(rank, function(k) sum(cls == k), integer(1))
  n[["missing"]] <- HL_DRAIN_SLOTS_PER_DAY - sum(n[rank != "missing"])
  c(as.list(n), unknown = sum(!mine))
}

# PASS / FAIL / UNDECIDED for one day's counts. FAIL means the day fails however the undecided
# slots and unknown lines would turn out (or has a truncated slot).
hl_cov_day_status <- function(n, min_fraction = HL_COV_MIN_FRACTION) {
  best <- min(n$full + n$undecided + n$unknown, HL_DRAIN_SLOTS_PER_DAY)
  if (n$truncated > 0L || best / HL_DRAIN_SLOTS_PER_DAY < min_fraction) return("FAIL")
  if (n$undecided + n$unknown > 0L) "UNDECIDED" else "PASS"
}

# `client` needs hf_list and hf_download (see drain_hl_ctx_kv.R). `now` is a POSIXct.
# Returns list(status, table); status is 0, 1 or 3, and table has one row per day with
# columns day, full, partial, truncated, missing, undecided, full_pct, status ("PASS",
# "FAIL" or "UNDECIDED"), note. A day that could not be read has NA counts.
hl_cov_check <- function(client, now = Sys.time(), days = 7L, min_fraction = HL_COV_MIN_FRACTION,
                         collector = HL_DRAIN_COLLECTOR, work_dir = tempfile("hl_cov_")) {
  today <- as.Date(format(as.POSIXct(now, tz = "UTC"), "%Y-%m-%d", tz = "UTC"))
  window <- format(today - 1L - rev(seq_len(days)), "%Y-%m-%d")   # D-2 back, oldest first
  rows <- lapply(window, function(d) {
    h <- tryCatch(hl_drain_hf_day(client, d, work_dir, collector), error = function(e) e)
    if (inherits(h, "error")) {
      return(data.frame(day = d, full = NA_integer_, partial = NA_integer_, truncated = NA_integer_,
                        missing = NA_integer_, undecided = NA_integer_, full_pct = NA_real_,
                        status = "UNDECIDED", note = conditionMessage(h), stringsAsFactors = FALSE))
    }
    n <- hl_cov_day_counts(h$lines, d)
    note <- if (!h$exists) "no raw file" else if (n$unknown > 0L) {
      sprintf("%d line(s) not recognised", n$unknown)
    } else ""
    data.frame(day = d, full = n$full, partial = n$partial, truncated = n$truncated,
               missing = n$missing, undecided = n$undecided,
               full_pct = round(100 * n$full / HL_DRAIN_SLOTS_PER_DAY, 1),
               status = hl_cov_day_status(n, min_fraction), note = note, stringsAsFactors = FALSE)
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
  tab <- res$table
  print(tab, row.names = FALSE)
  # One fixed-format line for the drain workflow (#1113): it reports a FAIL without a red job, but
  # a day that could not be decided must stay red, and exit 1 outranks 3, so the code alone cannot say.
  cat(sprintf("COVERAGE_UNDECIDED_DAYS=%d\n", sum(tab$status == "UNDECIDED")))
  bar <- sprintf("%.0f%%", 100 * HL_COV_MIN_FRACTION)
  cut_off <- tab$day[!is.na(tab$truncated) & tab$truncated > 0L]
  short <- tab$day[tab$status == "FAIL" & tab$full / HL_DRAIN_SLOTS_PER_DAY < HL_COV_MIN_FRACTION]
  unread <- tab$day[is.na(tab$full)]
  unsure <- tab$day[tab$status == "UNDECIDED" & !is.na(tab$full)]
  if (res$status == 0L) {
    message(sprintf("PASS: every one of the %d full days has at least %s of %d slots full and none truncated",
                    days, bar, HL_DRAIN_SLOTS_PER_DAY))
  }
  if (length(short) > 0L) {
    message("FAIL: below ", bar, " of slots full on: ", paste(short, collapse = ", "))
  }
  if (length(cut_off) > 0L) message("FAIL: truncated slots on: ", paste(cut_off, collapse = ", "))
  if (length(unread) > 0L) {
    message("INDETERMINATE: could not read Hugging Face for: ", paste(unread, collapse = ", "))
  }
  if (length(unsure) > 0L) {
    message("INDETERMINATE: full or partial cannot be decided for some slots on: ",
            paste(unsure, collapse = ", "))
  }
  res$status
}

if (sys.nframe() == 0L) {
  quit(save = "no", status = .cov_main())
}
