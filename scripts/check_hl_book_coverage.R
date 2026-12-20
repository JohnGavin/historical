#!/usr/bin/env Rscript
# Health check of the order-book collector (cf-2), read from the public Hugging Face ledger (#1103)
#
# The collector is a Cloudflare Worker on a cron trigger. On 2026-12-07 a manual redeploy put
# the wrong code into it, collection stopped for a while, and no check went red. This check
# answers "did the collector run in the hours that have already been drained?" from the
# public ledger `hyperliquid/perp_l2_book_runs/date=<d>/cf-2.parquet` (one row per run; read
# without a token), so it needs no secret and no access to Cloudflare.
#
# Expected cadence has ONE home: the `crons` line of cloudflare/hl-book-collector/wrangler.toml
# (`*/5 * * * *` is 12 runs an hour). It is read from there, never typed here.
#
# GATE (exit 1): only the last HL_BKCOV_HOURS (6) complete UTC hours that should already be on
# Hugging Face: an hour counts once HL_BKCOV_DRAIN_LAG_HOURS (4) hours have passed since it
# ended. That holds because hl-book-drain.yml runs this right after its own drain, which takes
# every run in D1. GitHub's scheduler starts that workflow late (cadence: header of
# .github/workflows/hl-book-drain.yml), so run by hand between
# drains it can FAIL hours that are simply not drained yet. An hour passes with at least half of its expected runs
# that held at least one parsed reply (`n_ok` > 0: a run whose replies all failed is a missed
# run). An hour with no ledger row at all is the empty-hour fault this check exists for. An hour
# inside a window listed in cloudflare/hl-book-collector/known_outages.tsv (start, end, reason)
# that would otherwise fail is reported as KNOWN and does not fail the check.
#
# REPORT ONLY (never changes the exit code): the share of replies that failed over HTTP in each
# gated hour (429s), the collector set source (hf / cache / fallback), and the run count of the
# HL_BKCOV_REPORT_DAYS days before the gated window.
#
# Usage: Rscript scripts/check_hl_book_coverage.R [--hours=6]
# Exit status: 0 PASS | 1 FAIL (names the hours) | 2 usage | 3 INDETERMINATE (Hugging Face, a
#   ledger, the cron line or the known-outage file could not be read, so an hour was not
#   decided). 1 outranks 3.

suppressPackageStartupMessages(library(cli))

.bkcov_find <- function(rel) {
  from_file <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  cands <- character()
  if (length(from_file) > 0L) {
    here_dir <- dirname(normalizePath(sub("^--file=", "", from_file[1]), mustWork = FALSE))
    cands <- c(cands, file.path(here_dir, rel), file.path(dirname(here_dir), rel))
  }
  cands <- c(cands, rel, file.path("scripts", rel))
  if (requireNamespace("here", quietly = TRUE)) cands <- c(cands, here::here(rel), here::here("scripts", rel))
  hit <- cands[file.exists(cands)]
  if (length(hit) == 0L) cli::cli_abort(c("x" = "Cannot locate {.file {rel}}"), class = "hl_bkcov_unreadable")
  hit[1]
}
# Reused: hl_book_hf_client, hl_book_hf_read, HL_BOOK_RUNS_DIR, HL_BOOK_COLLECTOR.
source(.bkcov_find("drain_hl_l2book_d1.R"))

HL_BKCOV_HOURS <- 6L
HL_BKCOV_DRAIN_LAG_HOURS <- 4L
HL_BKCOV_MIN_FRACTION <- 0.5
HL_BKCOV_REPORT_DAYS <- 3L
HL_BKCOV_WRANGLER <- file.path("cloudflare", "hl-book-collector", "wrangler.toml")
HL_BKCOV_OUTAGES <- file.path("cloudflare", "hl-book-collector", "known_outages.tsv")

.bkcov_unreadable <- function(why) cli::cli_abort(c("x" = "{why}"), class = "hl_bkcov_unreadable")

# Runs an hour from the cron line of wrangler.toml. Only a `*/N` minute field with N a divisor
# of 60 and every other field `*` is understood; anything else aborts (INDETERMINATE), because a
# cadence this check cannot read cannot be gated.
hl_bkcov_runs_per_hour <- function(toml_path = .bkcov_find(HL_BKCOV_WRANGLER)) {
  if (!file.exists(toml_path)) .bkcov_unreadable(sprintf("cannot read %s", toml_path))
  txt <- paste(readLines(toml_path, warn = FALSE), collapse = "\n")
  txt <- gsub("(?m)^\\s*#.*$", "", txt, perl = TRUE)
  m <- regmatches(txt, regexec('crons\\s*=\\s*\\[\\s*"([^"]+)"\\s*\\]', txt))[[1]]
  if (length(m) != 2L) .bkcov_unreadable("no single cron expression in wrangler.toml")
  f <- strsplit(trimws(m[2]), "\\s+")[[1]]
  if (length(f) != 5L || !all(f[2:5] == "*") || !grepl("^\\*/[0-9]+$", f[1])) {
    .bkcov_unreadable("the cron expression is not of the form '*/N * * * *'")
  }
  n <- as.integer(sub("^\\*/", "", f[1]))
  if (is.na(n) || n < 1L || n > 60L || 60L %% n != 0L) .bkcov_unreadable("the cron step is not a divisor of 60")
  60L %/% n
}

.bkcov_empty_outages <- function() {
  data.frame(start = as.POSIXct(character(), tz = "UTC"), end = as.POSIXct(character(), tz = "UTC"),
             reason = character(), stringsAsFactors = FALSE)
}

# known_outages.tsv: tab-separated, header `start_utc<TAB>end_utc<TAB>reason`, times as
# YYYY-MM-DDTHH:MMZ (start inclusive, end exclusive), every row with a non-empty reason. Lines
# starting with # and blank lines are ignored. A missing file, a bad header, a bad time or an
# empty reason aborts: an outage list that cannot be trusted must not silence a FAIL.
hl_bkcov_read_outages <- function(path = .bkcov_find(HL_BKCOV_OUTAGES)) {
  if (!file.exists(path)) .bkcov_unreadable(sprintf("cannot read %s", path))
  lines <- readLines(path, warn = FALSE)
  lines <- lines[nzchar(trimws(lines)) & !grepl("^\\s*#", lines)]
  if (length(lines) == 0L || !identical(lines[1], "start_utc\tend_utc\treason")) {
    .bkcov_unreadable("known_outages.tsv has no header 'start_utc<TAB>end_utc<TAB>reason'")
  }
  if (length(lines) == 1L) return(.bkcov_empty_outages())
  parts <- strsplit(lines[-1], "\t", fixed = TRUE)
  if (!all(lengths(parts) == 3L)) .bkcov_unreadable("a known_outages.tsv row does not have three tab-separated fields")
  tm <- function(i) as.POSIXct(vapply(parts, `[`, character(1), i), format = "%Y-%m-%dT%H:%MZ", tz = "UTC")
  out <- data.frame(start = tm(1L), end = tm(2L), reason = trimws(vapply(parts, `[`, character(1), 3L)),
                    stringsAsFactors = FALSE)
  if (anyNA(out$start) || anyNA(out$end)) .bkcov_unreadable("a known_outages.tsv time is not YYYY-MM-DDTHH:MMZ")
  if (any(out$end <= out$start)) .bkcov_unreadable("a known_outages.tsv window ends before it starts")
  if (any(!nzchar(out$reason))) .bkcov_unreadable("a known_outages.tsv row has no reason")
  out
}

# The ledger of one UTC day: list(exists, df). Aborts (a condition) when HF cannot be read or
# the ledger lacks a column this check needs.
.bkcov_read_day <- function(client, day, work_dir, collector) {
  r <- hl_book_hf_read(client, HL_BOOK_RUNS_DIR, day, work_dir, collector)
  need <- c("run_time", "n_ok", "n_replies", "n_http_failed", "set_source")
  if (r$exists && !all(need %in% names(r$df))) {
    .bkcov_unreadable(sprintf("the ledger of %s lacks column(s): %s", day, paste(setdiff(need, names(r$df)), collapse = ", ")))
  }
  r
}

.bkcov_hour_stats <- function(df, from, to, collector) {
  if (is.null(df) || nrow(df) == 0L) {
    return(list(slots = 0L, http_pct = NA_real_, source = ""))
  }
  t <- as.numeric(df$run_time)
  in_hour <- t >= as.numeric(from) & t < as.numeric(to)
  col <- if ("collector" %in% names(df)) df$collector == collector else rep(TRUE, nrow(df))
  rows <- df[in_hour & col & !is.na(in_hour), , drop = FALSE]
  replies <- sum(rows$n_replies, na.rm = TRUE)
  src <- table(rows$set_source[!is.na(rows$set_source)])
  list(slots = sum(rows$n_ok > 0L, na.rm = TRUE),
       http_pct = if (replies > 0) round(100 * sum(rows$n_http_failed, na.rm = TRUE) / replies, 1) else NA_real_,
       source = paste(sprintf("%s:%d", names(src), as.integer(src)), collapse = " "))
}

# `client` needs hf_list and hf_download (see drain_hl_l2book_d1.R). `now` is a POSIXct.
# Returns list(status (0, 1 or 3), table (one row per gated hour: hour, slots, expected,
# http_failed_pct, set_source, status PASS/FAIL/KNOWN/UNDECIDED, note), report (older days)).
hl_bkcov_check <- function(client, now = Sys.time(), hours = HL_BKCOV_HOURS,
                           lag_hours = HL_BKCOV_DRAIN_LAG_HOURS, runs_per_hour = hl_bkcov_runs_per_hour(),
                           min_fraction = HL_BKCOV_MIN_FRACTION, outages = hl_bkcov_read_outages(),
                           report_days = HL_BKCOV_REPORT_DAYS, collector = HL_BOOK_COLLECTOR,
                           work_dir = tempfile("hl_bkcov_")) {
  now_s <- as.numeric(as.POSIXct(now, tz = "UTC"))
  last_end <- floor((now_s - lag_hours * 3600) / 3600) * 3600            # end of the newest gated hour
  starts <- as.POSIXct(last_end - rev(seq_len(hours)) * 3600, origin = "1970-01-01", tz = "UTC")
  day_of <- function(p) format(p, "%Y-%m-%d", tz = "UTC")
  days <- unique(day_of(starts))
  ledgers <- lapply(stats::setNames(days, days), function(d) {
    tryCatch(.bkcov_read_day(client, d, work_dir, collector), error = function(e) e)
  })
  need <- ceiling(min_fraction * runs_per_hour)
  rows <- lapply(seq_along(starts), function(i) {
    h <- starts[i]
    l <- ledgers[[day_of(h)]]
    hour <- format(h, "%Y-%m-%dT%H:00Z", tz = "UTC")
    if (inherits(l, "error")) {
      return(data.frame(hour = hour, slots = NA_integer_, expected = runs_per_hour, http_failed_pct = NA_real_,
                        set_source = "", status = "UNDECIDED", note = conditionMessage(l), stringsAsFactors = FALSE))
    }
    s <- .bkcov_hour_stats(l$df, h, h + 3600, collector)
    known <- which(outages$start < h + 3600 & outages$end > h)
    status <- if (s$slots >= need) "PASS" else if (length(known) > 0L) "KNOWN" else "FAIL"
    note <- if (status == "KNOWN") outages$reason[known[1]] else if (!l$exists) "no ledger file" else ""
    data.frame(hour = hour, slots = as.integer(s$slots), expected = runs_per_hour, http_failed_pct = s$http_pct,
               set_source = s$source, status = status, note = note, stringsAsFactors = FALSE)
  })
  tab <- do.call(rbind, rows)
  status <- if (any(tab$status == "FAIL")) 1L else if (any(tab$status == "UNDECIDED")) 3L else 0L

  # Report only: the days before the gated window. Read errors show as NA and never change `status`.
  first_day <- as.Date(days[1])
  older <- format(first_day - rev(seq_len(report_days)), "%Y-%m-%d")
  rep_rows <- lapply(older, function(d) {
    l <- tryCatch(.bkcov_read_day(client, d, work_dir, collector), error = function(e) e)
    if (inherits(l, "error")) return(data.frame(day = d, runs = NA_integer_, note = "could not be read", stringsAsFactors = FALSE))
    n <- if (is.null(l$df)) 0L else as.integer(sum(l$df$n_ok > 0L, na.rm = TRUE))
    data.frame(day = d, runs = n, note = if (!l$exists) "no ledger file" else "", stringsAsFactors = FALSE)
  })
  list(status = status, table = tab, report = do.call(rbind, rep_rows))
}

.bkcov_main <- function(args = commandArgs(trailingOnly = TRUE), client = NULL, now = Sys.time(),
                        wrangler = NULL, outages_path = NULL) {
  bad <- args[!grepl("^--hours=[0-9]+$", args)]
  if (length(bad) > 0L || length(args) > 1L) {
    message("usage: check_hl_book_coverage.R [--hours=6]\nunknown or malformed argument(s): ",
            paste(if (length(bad) > 0L) bad else args, collapse = " "))
    return(2L)
  }
  hours <- if (length(args) == 1L) as.integer(sub("^--hours=", "", args)) else HL_BKCOV_HOURS
  if (is.na(hours) || hours < 1L || hours > 24L) {
    message("usage: --hours must be between 1 and 24")
    return(2L)
  }
  if (is.null(client)) client <- hl_book_hf_client()
  res <- tryCatch({
    per_hour <- if (is.null(wrangler)) hl_bkcov_runs_per_hour() else hl_bkcov_runs_per_hour(wrangler)
    known <- if (is.null(outages_path)) hl_bkcov_read_outages() else hl_bkcov_read_outages(outages_path)
    hl_bkcov_check(client, now = now, hours = hours, runs_per_hour = per_hour, outages = known)
  }, error = function(e) {
    message("INDETERMINATE: ", conditionMessage(e))
    NULL
  })
  if (is.null(res)) return(3L)
  print(res$table, row.names = FALSE)
  message("Report only (not gated), runs with a parsed reply on the days before the window:")
  print(res$report, row.names = FALSE)
  short <- res$table$hour[res$table$status == "FAIL"]
  unread <- res$table$hour[res$table$status == "UNDECIDED"]
  known_h <- res$table$hour[res$table$status == "KNOWN"]
  if (length(known_h) > 0L) message("KNOWN outage (not gated): ", paste(known_h, collapse = ", "))
  if (res$status == 0L) {
    message(sprintf("PASS: each of the last %d drained hours has at least %.0f%% of its expected runs with a parsed reply",
                    hours, 100 * HL_BKCOV_MIN_FRACTION))
  } else {
    if (length(short) > 0L) {
      message("FAIL: fewer than ", sprintf("%.0f%%", 100 * HL_BKCOV_MIN_FRACTION),
              " of the expected runs with a parsed reply in: ", paste(short, collapse = ", "))
    }
    if (length(unread) > 0L) message("INDETERMINATE: could not read Hugging Face for: ", paste(unread, collapse = ", "))
  }
  res$status
}

if (sys.nframe() == 0L) {
  quit(save = "no", status = .bkcov_main())
}
