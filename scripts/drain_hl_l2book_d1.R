#!/usr/bin/env Rscript
# Drain of the order-book Worker: Cloudflare D1 -> a staging folder for Hugging Face (#1103)
#
# WHAT THIS IS
#   The Cloudflare Worker (cloudflare/hl-book-collector/worker.js) stores one D1 row every
#   5 minutes, key `run_time` (the cron's scheduled time), holding the raw l2Book replies of
#   every market in the liquid set. This script parses those rows with tested R code and
#   writes, per UTC day of `run_time`, into a staging folder that scripts/hf_upload_commit.sh
#   publishes as ONE commit:
#     <out-dir>/hyperliquid/perp_l2_book/date=<d>/cf-2.parquet        one row per snapshot
#       (coin, pass, precision; the 20 levels a side as list columns)
#     <out-dir>/hyperliquid/perp_l2_book_runs/date=<d>/cf-2.parquet   one row per run: the
#       ledger (what was planned, what parsed, what failed). A run whose replies all
#       failed is still a ledger row, so it is not re-read for ever.
#   Raw reply text is NOT kept on Hugging Face for clean runs (about 100 MB a day); the parquet
#   holds every price, size and order count of every level, as numbers.
#
# WHAT IS PRESERVED BEFORE A D1 ROW IS DELETED (#1121)
#   A run with a failed or refused reply, or a row that cannot be read at all, would lose its
#   evidence when ack deletes it (the parquet holds only what parsed). Such a run's text is
#   kept in ONE immutable file per drain:
#     <out-dir>/hyperliquid/books_raw/date=<UTC day of the drain>/<drain start>_<run id>.jsonl
#   one JSON record per run: {run_time, reason ("unclean" | "corrupt"), preserved}. For a
#   corrupt row `preserved` is the whole row text; for a run with failed or refused replies
#   it is the header line plus the bodies of those replies only (.book_raw_extract). A corrupt
#   row also gets a ledger row (zero counts, reason "corrupt"), so it is not re-read for ever.
#   If the parser has changed since the ledger was published, so that the extraction no longer
#   covers what the ledger counts as failed or refused, the whole row text is kept instead and
#   ack accepts it (so a run is never stuck for ever on parser drift).
#   Ack deletes such a run only after reading a record for it back from Hugging Face whose
#   `preserved` equals the extraction of the current D1 row (or the whole row). Stage also
#   writes records for runs whose ledger row is already published but that have no matching
#   record (published before this existed, or kept by an earlier ack). For a run too old for
#   the 14-day raw search window, stage skips the search and writes the record anyway (a
#   duplicate is harmless). Whole-row fallback records stop at 50 MB per drain: the rest stay in
#   D1 (exit 3).
#
# TWO MODES (the workflow runs them around the upload)
#   --mode=stage (default)  D1 -> staging folder. Reads D1 only; deletes nothing.
#   --mode=ack              AFTER the upload: re-reads each day from Hugging Face (the real
#                           read-back, not the staging folder) and deletes from D1 ONLY the
#                           runs whose ledger row is there AND whose snapshot rows are all
#                           there. Anything else stays in D1 for the next drain.
#
# PUBLISH PROTECTION (hf_upload_commit.sh overwrites a staged path, so this script protects
# the days that already exist). It is the same protocol as the 1-minute candle job's
# (plan W1); the functions are kept self-contained so the two can share one copy later.
#   1. Existence of a day is decided by listing that day's folder, never by trying a
#      download: hf_list() returns "absent" ONLY for HTTP 404; any other status aborts and
#      the day is INDETERMINATE (exit 3, nothing staged for it).
#   2. An existing day file that cannot be read or is inconsistent with its ledger: exit 3
#      (unreadable) or 1 (inconsistent); nothing staged for that day.
#   3. New rows are merged with the old ones on their key (old rows win), then guarded:
#      the merged file must have at least as many rows as the old one and contain every
#      old key, else exit 1 and the day is not staged.
#   4. Upload and read-back are hf_upload_commit.sh's, and --mode=ack's.
#
# Env (never printed): CF_ACCOUNT_ID, CF_D1_DATABASE_ID, CF_D1_API_TOKEN (a token with
# Account, D1, Edit: the drain deletes what it has published). Cloudflare REST API,
# verified against its docs 2026-11-30: POST .../d1/database/<id>/query with
# {"sql": ..., "params": [strings]} returns result[[1]]$results (rows as objects).
#
# Usage: Rscript scripts/drain_hl_l2book_d1.R [--mode=stage|ack] [--out-dir=hf_stage_books]
#
# Exit status: 0 PASS | 1 FAIL (a run could not be read, was corrupt, a merge guard failed,
#   a day's files disagree, or the D1 buffer passed 300 MB) | 2 usage | 3 INDETERMINATE
#   (not configured, or D1/HF could not be read, so a day could not be decided; the raw file's
#   path already exists on Hugging Face; a raw record is missing or differs at ack, or the raw
#   files cannot be read). 1 outranks 3. 3 is never 0.

suppressPackageStartupMessages({
  library(dplyr)
  library(arrow)
  library(cli)
})

.book_find <- function(name) {
  from_file <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  cands <- character()
  if (length(from_file) > 0L) {
    cands <- c(cands, file.path(dirname(normalizePath(sub("^--file=", "", from_file[1]),
                                                       mustWork = FALSE)), name))
  }
  cands <- c(cands, file.path("scripts", name))
  if (requireNamespace("here", quietly = TRUE)) cands <- c(cands, here::here("scripts", name))
  hit <- cands[file.exists(cands)]
  if (length(hit) == 0L) {
    cli::cli_abort(c("x" = "Cannot locate {.file scripts/{name}}", "i" = "tried: {.file {cands}}"))
  }
  hit[1]
}
# Reused from the ctx drain: hl_drain_pacer, .drain_http_abort, .drain_retry,
# hl_drain_hf_client (its hf_list), HL_DRAIN_HF_REPO, HL_DRAIN_HF_ROOT.
source(.book_find("drain_hl_ctx_kv.R"))

HL_BOOK_COLLECTOR <- "cf-2"
HL_BOOK_FORMAT <- "hl-l2book-v1"
HL_BOOK_DIR <- "perp_l2_book"
HL_BOOK_RUNS_DIR <- "perp_l2_book_runs"
HL_BOOK_RAW_DIR <- "books_raw"           # preserved text of runs that lost evidence (#1121)
HL_BOOK_RAW_MAX_DAYS <- 14L              # the raw search window: today - 13 .. today, never longer
HL_BOOK_RAW_WHOLE_MAX_BYTES <- 50e6      # whole-row fallback records stop at this total per drain
HL_BOOK_D1_CHUNK <- 20L                # run rows per read (about 75 KB each)
HL_BOOK_D1_DELETE_CHUNK <- 50L          # bound parameters per delete (D1 allows 100)
HL_BOOK_D1_ALERT_BYTES <- 300e6         # the buffer alert (a free database holds 500 MB)
HL_BOOK_LIST_COLS <- c("bid_px", "bid_sz", "bid_n", "ask_px", "ask_sz", "ask_n")
HL_BOOK_KEYS <- list(book = c("run_time", "coin", "pass"), runs = "run_time")

# ── Unframing one D1 row ────────────────────────────────────────────
.book_corrupt <- function(why) {
  cli::cli_abort(c("x" = "Corrupt D1 row: {why}"), class = "hl_book_corrupt")
}

# Header line (JSON), newline, then the reply bodies as UTF-8 text in header order, each
# of the header's `bytes` length. Returns list(header, bodies (character)). Aborts (class
# hl_book_corrupt) if the header is not what the Worker writes or the lengths do not add up.
hl_book_unframe <- function(text) {
  if (!is.character(text) || length(text) != 1L || is.na(text) || !nzchar(text)) .book_corrupt("empty value")
  value <- charToRaw(enc2utf8(text))
  nl <- which(value == as.raw(10L))[1]
  if (is.na(nl)) .book_corrupt("no header line")
  header <- tryCatch(jsonlite::fromJSON(rawToChar(value[seq_len(nl - 1L)]), simplifyVector = FALSE),
                     error = function(e) .book_corrupt("header is not JSON"))
  if (!is.list(header) || !identical(header$format, HL_BOOK_FORMAT)) .book_corrupt("unknown format")
  if (!is.character(header$collector) || length(header$collector) != 1L) .book_corrupt("no collector")
  if (!is.character(header$slot) ||
      !grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}T[0-9]{2}:[0-9]{2}:[0-9]{2}\\.[0-9]{3}Z$", header$slot)) {
    .book_corrupt("no slot")
  }
  if (!is.list(header$replies)) .book_corrupt("no reply list")
  for (r in header$replies) {
    if (!is.character(r$coin) || !is.numeric(r$pass) || !is.numeric(r$n_sig_figs) ||
        !is.character(r$fetched_at_us) || !grepl("^[0-9]{12,}$", r$fetched_at_us) ||
        !is.numeric(r$status) || !is.logical(r$ok) || !is.numeric(r$bytes) || r$bytes < 0) {
      .book_corrupt("a reply entry is malformed")
    }
  }
  bytes <- vapply(header$replies, function(r) as.numeric(r$bytes), numeric(1))
  rest <- value[-seq_len(nl)]
  if (sum(bytes) != length(rest)) {
    .book_corrupt(sprintf("header says %.0f body bytes, row holds %d", sum(bytes), length(rest)))
  }
  ends <- cumsum(bytes)
  starts <- ends - bytes + 1
  bodies <- vapply(seq_along(bytes), function(i) {
    if (ends[i] < starts[i]) "" else {
      s <- rawToChar(rest[starts[i]:ends[i]])
      Encoding(s) <- "UTF-8"
      s
    }
  }, character(1))
  list(header = header, bodies = bodies)
}

# ── Parsing one l2Book reply ────────────────────────────────────────
.book_num_re <- "^[0-9]+(\\.[0-9]+)?$"

.book_parse_error <- function(why) {
  cli::cli_abort(c("x" = "l2Book reply refused: {why}"), class = "hl_book_parse_error")
}

.book_side <- function(side, what) {
  if (!is.list(side) || length(side) == 0L) .book_parse_error(paste(what, "side is empty or not a list"))
  px <- vapply(side, function(l) if (is.character(l$px)) l$px else NA_character_, character(1))
  sz <- vapply(side, function(l) if (is.character(l$sz)) l$sz else NA_character_, character(1))
  n <- vapply(side, function(l) if (is.numeric(l$n) && length(l$n) == 1L) as.numeric(l$n) else NA_real_, numeric(1))
  if (anyNA(px) || anyNA(sz) || !all(grepl(.book_num_re, px)) || !all(grepl(.book_num_re, sz))) {
    .book_parse_error(paste(what, "level with a missing or non-numeric px/sz"))
  }
  if (anyNA(n) || any(n < 1) || any(n != floor(n))) .book_parse_error(paste(what, "level with a bad order count"))
  px <- as.numeric(px)
  sz <- as.numeric(sz)
  if (any(px <= 0) || any(sz <= 0)) .book_parse_error(paste(what, "level with a non-positive price or size"))
  list(px = px, sz = sz, n = as.integer(n))
}

# One reply -> a one-row tibble (the 20 levels a side as list columns), or an error of class
# hl_book_parse_error. Refused: not JSON; a coin that is not the one asked for; no time;
# not two sides; an empty side; a price or size that is not a plain positive decimal; bids
# not strictly falling or asks not strictly rising; a crossed book (best bid >= best ask).
hl_book_parse <- function(txt, coin, n_sig_figs, run_time, fetched_at, pass) {
  if (!is.character(txt) || length(txt) != 1L || !isTRUE(jsonlite::validate(txt))) .book_parse_error("not JSON")
  doc <- jsonlite::fromJSON(txt, simplifyVector = FALSE)
  if (!is.list(doc) || !identical(doc$coin, coin)) .book_parse_error("coin differs from the one asked for")
  if (!is.numeric(doc$time) || length(doc$time) != 1L || !is.finite(doc$time) || doc$time <= 0) {
    .book_parse_error("no book time")
  }
  if (!is.list(doc$levels) || length(doc$levels) != 2L) .book_parse_error("not two sides")
  bid <- .book_side(doc$levels[[1]], "bid")
  ask <- .book_side(doc$levels[[2]], "ask")
  if (is.unsorted(rev(bid$px), strictly = TRUE)) .book_parse_error("bid prices not strictly falling")
  if (is.unsorted(ask$px, strictly = TRUE)) .book_parse_error("ask prices not strictly rising")
  if (bid$px[1] >= ask$px[1]) .book_parse_error("crossed book")
  out <- dplyr::tibble(
    run_time = run_time, coin = coin,
    dex = if (grepl(":", coin, fixed = TRUE)) sub(":.*$", "", coin) else "",
    pass = as.integer(pass), n_sig_figs = as.integer(n_sig_figs),
    fetched_at = fetched_at,
    book_time = as.POSIXct(doc$time / 1000, origin = "1970-01-01", tz = "UTC"),
    best_bid = bid$px[1], best_ask = ask$px[1],
    n_bid = length(bid$px), n_ask = length(ask$px))
  out$bid_px <- list(bid$px); out$bid_sz <- list(bid$sz); out$bid_n <- list(bid$n)
  out$ask_px <- list(ask$px); out$ask_sz <- list(ask$sz); out$ask_n <- list(ask$n)
  out
}

.book_iso_time <- function(iso) as.POSIXct(sub("Z$", "", iso), format = "%Y-%m-%dT%H:%M:%OS", tz = "UTC")

# One framed row -> list(rows, run, unclean). `rows` has one row per reply that parsed; `run`
# is the ledger row (counts of what was planned, answered, parsed and refused; `reason` is ""
# for an ordinary run); `unclean` holds the positions (1-based, header order) of the replies
# that failed over HTTP or were refused by the parser.
hl_book_doc <- function(header, bodies) {
  run_time <- .book_iso_time(header$slot)
  frames <- list()
  n_http <- 0L
  n_unparsed <- 0L
  unclean <- integer()
  for (i in seq_along(header$replies)) {
    r <- header$replies[[i]]
    if (!isTRUE(r$ok) || !nzchar(bodies[i])) {
      n_http <- n_http + 1L
      unclean <- c(unclean, i)
      next
    }
    at <- as.POSIXct(as.numeric(r$fetched_at_us) / 1e6, origin = "1970-01-01", tz = "UTC")
    parsed <- tryCatch(hl_book_parse(bodies[i], r$coin, r$n_sig_figs, run_time, at, r$pass),
                       hl_book_parse_error = function(e) NULL)
    if (is.null(parsed)) {
      n_unparsed <- n_unparsed + 1L
      unclean <- c(unclean, i)
    } else {
      frames[[length(frames) + 1L]] <- parsed
    }
  }
  rows <- if (length(frames) > 0L) dplyr::bind_rows(frames) else NULL
  run <- dplyr::tibble(
    run_time = run_time, collector = header$collector,
    set_source = if (is.character(header$set_source)) header$set_source else NA_character_,
    n_coins = length(header$coins), n_skipped = length(header$skipped),
    n_replies = length(header$replies), n_ok = length(frames),
    n_http_failed = n_http, n_unparsed = n_unparsed,
    n_requests_planned = as.integer(header$budget$requests %||% NA_integer_),
    overhead = as.integer(header$budget$overhead %||% NA_integer_),
    reason = "")
  list(rows = rows, run = run, unclean = unclean)
}

# The ledger row of a row that could not be read as a run (#1121). It has zero counts, never
# NA, so the day's consistency check (every run has exactly `n_ok` snapshot rows) holds, and
# `reason` says why. The key is the D1 key, as the header may be what is wrong.
.book_corrupt_run <- function(run_time_iso) {
  dplyr::tibble(
    run_time = .book_iso_time(run_time_iso), collector = "", set_source = "",
    n_coins = 0L, n_skipped = 0L, n_replies = 0L, n_ok = 0L,
    n_http_failed = 0L, n_unparsed = 0L, n_requests_planned = 0L, overhead = 0L,
    reason = "corrupt")
}

# ── Preserving what the parquet cannot hold (#1121) ─────────────────
# Clean runs live in the parquet. A run with a failed or refused reply, or a row that cannot
# be read at all, would lose its evidence when the drain deletes the D1 row, so its raw text
# is kept on Hugging Face (hyperliquid/books_raw/, bounded: see .book_raw_extract).

# Unframes one row and applies the drain's own checks. list(un, bad): `bad` is NULL for a row
# that is a readable run of this collector filed under its own slot, else the reason.
.book_row_check <- function(row_text, run_time = NULL) {
  un <- tryCatch(hl_book_unframe(row_text), error = function(e) e)
  if (inherits(un, "error")) return(list(un = NULL, bad = conditionMessage(un)))
  bad <- if (!identical(un$header$collector, HL_BOOK_COLLECTOR)) "collector label differs" else if (
    !is.null(run_time) && !identical(un$header$slot, run_time)) "slot differs from the key" else NULL
  list(un = un, bad = bad)
}

# The text to preserve for one D1 row, or NULL when the row is fully clean (nothing to keep).
# Deterministic: the stage step writes it and the ack step recomputes it from the current D1
# row and compares, so it must depend on the row text and the parser only. Ack accepts a record
# equal to this extraction OR equal to the whole row text (which holds more; see .book_raw_ok).
#   * a corrupt row (see .book_row_check): the whole row text, byte for byte;
#   * a run with failed or refused replies: the header line verbatim, then for each such
#     reply "@<position> <body bytes>\n<body>\n" (the bodies of the unclean replies only, so
#     the volume is bounded; clean replies are in the parquet).
# `expect` (list(lossy, n), from .book_expect_of) is what the PUBLISHED ledger says about the
# run. When it says the run lost evidence but the current parser does not see all of it (the
# parser changed since: the extraction is NULL or covers fewer replies than the ledger counts),
# the WHOLE row text is kept instead, so a run the ledger calls lossy never has nothing to keep.
.book_raw_extract <- function(row_text, run_time = NULL, expect = NULL) {
  row_text <- enc2utf8(row_text)
  chk <- .book_row_check(row_text, run_time)
  if (!is.null(chk$bad)) return(row_text)
  idx <- hl_book_doc(chk$un$header, chk$un$bodies)$unclean
  if (!is.null(expect) && isTRUE(expect$lossy) &&
      (length(idx) == 0L || (!is.na(expect$n) && length(idx) < expect$n))) {
    return(row_text)
  }
  if (length(idx) == 0L) return(NULL)
  header_line <- substr(row_text, 1L, regexpr("\n", row_text, fixed = TRUE) - 1L)
  parts <- vapply(idx, function(i) {
    b <- chk$un$bodies[i]
    sprintf("@%d %d\n%s\n", i, nchar(b, type = "bytes"), b)
  }, character(1))
  enc2utf8(paste0(header_line, "\n", paste(parts, collapse = "")))
}

# Where this drain's raw lines go. The file name carries the drain's start time and the
# workflow run id, so every drain writes a path no earlier drain used.
.book_run_id <- function(env = Sys.getenv) {
  id <- env("GITHUB_RUN_ID", unset = "")
  if (!grepl("^[0-9A-Za-z_-]{1,40}$", id)) return(paste0("local", Sys.getpid()))
  attempt <- env("GITHUB_RUN_ATTEMPT", unset = "")
  # a re-run of a workflow run keeps its run id, so the attempt number keeps the path new
  if (grepl("^[0-9]{1,6}$", attempt)) paste0(id, "-", attempt) else id
}

.book_raw_path <- function(now, run_id) {
  sprintf("%s/%s/date=%s/%s_%s.jsonl", HL_DRAIN_HF_ROOT, HL_BOOK_RAW_DIR,
          format(now, "%Y-%m-%d", tz = "UTC"), format(now, "%Y%m%dT%H%M%SZ", tz = "UTC"), run_id)
}

# Whether a day key is a real calendar date (the key regex alone lets 2026-13-45 through).
.book_valid_day <- function(day) !is.na(as.Date(day, format = "%Y-%m-%d"))

# One search rule for ack, for the days of the runs that NEED a raw record (a lossy or stuck
# run, never every day in D1): every date folder under books_raw/ from the day before the
# oldest such day up to today (UTC) or the newest such day, whichever is later, BOUNDED to the
# last HL_BOOK_RAW_MAX_DAYS days (today - 13 .. today). The bound is sound because stage always
# writes a run's record into the drain day's folder, so a freshly re-staged record is inside it;
# a run older than the bound simply waits for a fresh record and never blocks the day's other
# runs. An invalid date is not part of the window (the caller treats that run as corrupt-keyed).
.book_raw_days <- function(run_days, now) {
  d <- as.Date(run_days[.book_valid_day(run_days)], format = "%Y-%m-%d")
  if (length(d) == 0L) return(character())
  today <- as.Date(format(now, "%Y-%m-%d", tz = "UTC"))
  from <- max(min(d) - 1L, today - (HL_BOOK_RAW_MAX_DAYS - 1L))
  to <- max(today, max(d))
  format(seq(from, to, by = "day"))
}

# Whether the search window of a run day is cut by the bound (the day before it is older than
# the bound). Stage then skips the search and writes the run's record anyway.
.book_raw_window_capped <- function(day, now) {
  today <- as.Date(format(now, "%Y-%m-%d", tz = "UTC"))
  as.Date(day, format = "%Y-%m-%d") - 1L < today - (HL_BOOK_RAW_MAX_DAYS - 1L)
}

.book_no_raw_lines <- function() data.frame(run_time = character(), preserved = character(), stringsAsFactors = FALSE)

.book_raw_unreadable <- function(why) {
  cli::cli_abort(c("x" = "preserved raw lines cannot be read: {why}"), class = "hl_book_raw_unreadable")
}

# Every raw line in one date folder, read back from Hugging Face: a data.frame(run_time,
# preserved). A listing error other than 404 (the client turns 404 into an empty listing), a
# download error or a line that does not parse aborts with class hl_book_raw_unreadable.
.book_raw_read_day <- function(client, day, work_dir) {
  out <- list()
  folder <- sprintf("%s/%s/date=%s", HL_DRAIN_HF_ROOT, HL_BOOK_RAW_DIR, day)
  files <- tryCatch(client$hf_list(folder), error = function(e) .book_raw_unreadable(
    sprintf("listing %s failed (%s)", folder, conditionMessage(e))))
  for (rel in files[grepl("\\.jsonl$", files)]) {
    dest <- file.path(work_dir, rel)
    tryCatch(client$hf_download(rel, dest), error = function(e) .book_raw_unreadable(
      sprintf("download of %s failed (%s)", rel, conditionMessage(e))))
    lines <- tryCatch(readLines(dest, warn = FALSE, encoding = "UTF-8"), error = function(e) .book_raw_unreadable(
      sprintf("%s cannot be read (%s)", rel, conditionMessage(e))))
    for (ln in lines[nzchar(lines)]) {
      doc <- tryCatch(jsonlite::fromJSON(ln, simplifyVector = FALSE), error = function(e) NULL)
      if (!is.list(doc) || !is.character(doc$run_time) || length(doc$run_time) != 1L ||
          !is.character(doc$preserved) || length(doc$preserved) != 1L) {
        .book_raw_unreadable(sprintf("%s has a line that is not a raw record", rel))
      }
      out[[length(out) + 1L]] <- data.frame(run_time = doc$run_time, preserved = enc2utf8(doc$preserved),
                                            stringsAsFactors = FALSE)
    }
  }
  if (length(out) == 0L) data.frame(run_time = character(), preserved = character(), stringsAsFactors = FALSE)
  else do.call(rbind, out)
}

# A reader: reader(run_day) returns the raw lines of that run day's search window. Each date
# folder is fetched once, and a failure is re-signalled (same condition class) on every call
# that needs that folder.
.book_raw_reader <- function(client, work_dir, now) {
  folders <- new.env()
  function(run_day) {
    window <- .book_raw_days(run_day, now)
    parts <- lapply(window, function(day) {
      if (is.null(folders[[day]])) {
        folders[[day]] <- tryCatch(.book_raw_read_day(client, day, work_dir), error = function(e) e)
      }
      folders[[day]]
    })
    failed <- Filter(function(p) inherits(p, "error"), parts)
    if (length(failed) > 0L) rlang::cnd_signal(failed[[1]])
    if (length(parts) == 0L) data.frame(run_time = character(), preserved = character(), stringsAsFactors = FALSE)
    else do.call(rbind, parts)
  }
}

.book_raw_has <- function(lines, run_time, preserved) {
  any(lines$run_time == run_time & lines$preserved == enc2utf8(preserved))
}

# Whether a raw line for this run is on file: the extraction (or, for a run the ledger calls
# lossy that the current parser sees as clean, the whole row) or the whole row text, which
# holds more than any extraction. (Ack accepts the extraction OR the whole row.)
.book_raw_ok <- function(lines, run_time, row_text, keep) {
  (!is.null(keep) && .book_raw_has(lines, run_time, keep)) || .book_raw_has(lines, run_time, row_text)
}

.book_write_raw <- function(records, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  json <- vapply(records, function(x) {
    as.character(jsonlite::toJSON(list(run_time = x$run_time, reason = x$reason, preserved = x$preserved),
                                  auto_unbox = TRUE))
  }, character(1))
  tmp <- paste0(path, ".tmp")
  writeLines(json, tmp, useBytes = TRUE)
  if (!isTRUE(suppressWarnings(file.rename(tmp, path)))) {
    cli::cli_abort(c("x" = "cannot move the raw file into place: {.file {path}}"), class = "hl_book_raw_write")
  }
  invisible(path)
}

# What a ledger says about each of its runs: data.frame(run_time, lossy, n). `lossy` is TRUE
# when the run lost evidence: a failed or refused reply, or a corrupt row. `n` is the number of
# failed plus refused replies (Inf for a corrupt row, NA when a count column is missing). A
# ledger that predates the `reason` column has none corrupt; an unknown count counts as
# unclean, so a missing count column means lossy (kept), never clean.
.book_ledger_expect <- function(ledger) {
  if (is.null(ledger) || nrow(ledger) == 0L) {
    return(data.frame(run_time = character(), lossy = logical(), n = numeric(), stringsAsFactors = FALSE))
  }
  count <- function(col) if (col %in% names(ledger)) as.numeric(ledger[[col]]) else rep(NA_real_, nrow(ledger))
  reason <- if ("reason" %in% names(ledger)) ledger$reason else rep("", nrow(ledger))
  reason[is.na(reason)] <- ""
  n <- count("n_http_failed") + count("n_unparsed")
  corrupt <- reason == "corrupt"
  n[corrupt] <- Inf
  data.frame(run_time = .book_ledger_times(ledger), lossy = is.na(n) | n > 0, n = n, stringsAsFactors = FALSE)
}

.book_expect_of <- function(expect, run_time) {
  i <- match(run_time, expect$run_time)
  if (is.na(i)) NULL else list(lossy = expect$lossy[i], n = expect$n[i])
}

# The run_times of a ledger whose runs lost evidence.
.book_unclean_times <- function(ledger) {
  e <- .book_ledger_expect(ledger)
  e$run_time[e$lossy]
}

# ── Merge and guard ─────────────────────────────────────────────────
.book_norm <- function(df) {
  if (is.null(df)) return(NULL)
  df <- dplyr::as_tibble(df)
  for (cl in intersect(HL_BOOK_LIST_COLS, names(df))) df[[cl]] <- lapply(df[[cl]], function(v) as.vector(unlist(v)))
  df
}

.book_key <- function(df, cols) {
  if (is.null(df) || nrow(df) == 0L) return(character())
  parts <- lapply(cols, function(cl) {
    v <- df[[cl]]
    if (inherits(v, "POSIXct")) sprintf("%.0f", as.numeric(v)) else as.character(v)
  })
  do.call(paste, c(parts, sep = "\r"))
}

# Old rows win: a row already published is never replaced by a re-read of the same key.
hl_book_merge <- function(old, new, key_cols) {
  old <- .book_norm(old)
  new <- .book_norm(new)
  both <- dplyr::bind_rows(old, new)
  if (is.null(both) || nrow(both) == 0L) return(both)
  # a ledger published before the `reason` column existed gets "" for its rows, never NA
  if ("reason" %in% names(both)) both$reason[is.na(both$reason)] <- ""
  both <- both[!duplicated(.book_key(both, key_cols)), , drop = FALSE]
  both[do.call(order, lapply(key_cols, function(cl) both[[cl]])), , drop = FALSE]
}

# NULL when the merged table is a safe replacement of the old one, else the reason.
hl_book_guard <- function(old, merged, key_cols) {
  n_old <- if (is.null(old)) 0L else nrow(old)
  n_new <- if (is.null(merged)) 0L else nrow(merged)
  if (n_new < n_old) return(sprintf("merged file has %d rows, the published one has %d", n_new, n_old))
  lost <- setdiff(.book_key(old, key_cols), .book_key(merged, key_cols))
  if (length(lost) > 0L) return(sprintf("%d published key(s) are missing from the merged file", length(lost)))
  NULL
}

# ── Hugging Face ────────────────────────────────────────────────────
hl_book_hf_path <- function(dir, date, collector = HL_BOOK_COLLECTOR) {
  sprintf("%s/%s/date=%s/%s.parquet", HL_DRAIN_HF_ROOT, dir, date, collector)
}

# The client's hf_download (ctx drain) streams to a file; this one reads the body, so a
# stubbed response is enough to exercise it. A parquet day is tens of MB.
hl_book_hf_client <- function(repo = HL_DRAIN_HF_REPO) {
  base <- hl_drain_hf_client(repo)
  enc <- function(path) {
    paste(vapply(strsplit(path, "/", fixed = TRUE)[[1]], utils::URLencode, character(1), reserved = TRUE),
          collapse = "/")
  }
  list(
    hf_list = base$hf_list,                # 404 -> character(); any other non-200 aborts
    hf_download = function(path, dest) {
      dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)
      resp <- httr2::request(sprintf("https://huggingface.co/datasets/%s/resolve/main/%s", repo, enc(path))) |>
        httr2::req_timeout(900) |> .drain_retry() |> httr2::req_perform()
      st <- httr2::resp_status(resp)
      if (st != 200L) .drain_http_abort("HF download", st)
      part <- paste0(dest, ".part")
      writeBin(httr2::resp_body_raw(resp), part)
      file.rename(part, dest)
      invisible(TRUE)
    }
  )
}

# One day's table on HF. Existence = the day folder's listing (404 = absent; any other
# error propagates). Returns list(exists, df); aborts (class hl_book_unreadable) when the
# file is listed but cannot be downloaded or read.
hl_book_hf_read <- function(client, dir, date, cache_dir, collector = HL_BOOK_COLLECTOR) {
  rel <- hl_book_hf_path(dir, date, collector)
  if (!(rel %in% client$hf_list(dirname(rel)))) return(list(exists = FALSE, df = NULL))
  dest <- file.path(cache_dir, rel)
  client$hf_download(rel, dest)
  df <- tryCatch(.book_norm(arrow::read_parquet(dest)), error = function(e) {
    cli::cli_abort(c("x" = "{.file {rel}} is on Hugging Face but cannot be read: {conditionMessage(e)}"),
                   class = "hl_book_unreadable")
  })
  list(exists = TRUE, df = df)
}

.book_write_parquet <- function(df, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  tmp <- paste0(path, ".tmp")
  arrow::write_parquet(df, tmp, compression = "zstd")
  file.rename(tmp, path)
  invisible(path)
}

# ── D1 over REST ────────────────────────────────────────────────────
# A client is list(d1_list() -> character(run_time, sorted),
#                  d1_get(run_times) -> data.frame(run_time, body),
#                  d1_bytes() -> numeric,
#                  d1_delete(run_times) -> invisible(count),
#                  hf_list(path), hf_download(path, dest)).
hl_book_d1_client <- function(account, database, token, pace = hl_drain_pacer()) {
  url <- sprintf("https://api.cloudflare.com/client/v4/accounts/%s/d1/database/%s/query", account, database)
  query <- function(sql, params = character()) {
    pace()
    resp <- httr2::request(url) |>
      httr2::req_auth_bearer_token(token) |>
      httr2::req_body_json(list(sql = sql, params = as.list(as.character(params)))) |>
      httr2::req_timeout(120) |>
      .drain_retry() |>
      httr2::req_perform()
    st <- httr2::resp_status(resp)
    if (st != 200L) .drain_http_abort("D1 query", st)
    body <- httr2::resp_body_json(resp)
    if (!isTRUE(body$success) || length(body$result) < 1L || !isTRUE(body$result[[1]]$success)) {
      .drain_http_abort("D1 query", st, "success is not true")
    }
    body$result[[1]]$results
  }
  marks <- function(n) paste(rep("?", n), collapse = ",")
  list(
    d1_list = function() {
      rows <- query("SELECT run_time FROM runs ORDER BY run_time")
      vapply(rows, function(r) as.character(r$run_time), character(1))
    },
    d1_get = function(run_times) {
      if (length(run_times) == 0L) return(data.frame(run_time = character(), body = character()))
      rows <- query(sprintf("SELECT run_time, body FROM runs WHERE run_time IN (%s) ORDER BY run_time",
                            marks(length(run_times))), run_times)
      data.frame(run_time = vapply(rows, function(r) as.character(r$run_time), character(1)),
                 body = vapply(rows, function(r) as.character(r$body), character(1)),
                 stringsAsFactors = FALSE)
    },
    d1_bytes = function() {
      rows <- query("SELECT COALESCE(SUM(LENGTH(body)), 0) AS bytes FROM runs")
      as.numeric(rows[[1]]$bytes)
    },
    d1_delete = function(run_times) {
      for (chunk in split(run_times, ceiling(seq_along(run_times) / HL_BOOK_D1_DELETE_CHUNK))) {
        query(sprintf("DELETE FROM runs WHERE run_time IN (%s)", marks(length(chunk))), chunk)
      }
      invisible(length(run_times))
    }
  )
}

hl_book_client <- function(account, database, token, repo = HL_DRAIN_HF_REPO) {
  c(hl_book_d1_client(account, database, token), hl_book_hf_client(repo))
}

# ── The drain ───────────────────────────────────────────────────────
.book_run_days <- function(run_times) {
  ok <- grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}T[0-9]{2}:[0-9]{2}:[0-9]{2}\\.[0-9]{3}Z$", run_times)
  data.frame(run_time = run_times[ok], day = substr(run_times[ok], 1L, 10L), stringsAsFactors = FALSE)
}

.book_ledger_times <- function(df) {
  if (is.null(df) || nrow(df) == 0L) return(character())
  format(df$run_time, "%Y-%m-%dT%H:%M:%OS3Z", tz = "UTC")
}

# What a day's two files say about each other: NULL when consistent, else the reason.
# Every ledger run must have exactly `n_ok` snapshot rows, and every snapshot row a ledger run.
.book_day_consistent <- function(ledger, books) {
  lk <- .book_ledger_times(ledger)
  bk <- .book_ledger_times(books)
  if (length(lk) == 0L && length(bk) == 0L) return(NULL)
  if (length(lk) == 0L) return("snapshot rows exist but there is no ledger")
  have <- table(factor(bk, levels = lk))
  want <- ledger$n_ok
  if (!all(bk %in% lk)) return("snapshot rows belong to runs missing from the ledger")
  bad <- as.integer(have) != as.integer(want)
  if (any(bad)) return(sprintf("%d run(s) have a different number of snapshot rows than the ledger says", sum(bad)))
  NULL
}

# Returns list(status, days (data.frame), staged (files), undecided (messages)).
# `now` and `run_id` name this drain's raw file (see .book_raw_path); they are arguments so a
# test can fix them.
hl_book_drain_run <- function(client, stage_dir, work_dir = tempfile("hl_book_"),
                              merge_fn = hl_book_merge, alert_bytes = HL_BOOK_D1_ALERT_BYTES,
                              now = Sys.time(), run_id = .book_run_id(),
                              whole_row_max_bytes = HL_BOOK_RAW_WHOLE_MAX_BYTES) {
  stage_root <- file.path(stage_dir, HL_DRAIN_HF_ROOT)
  # a leftover from an earlier run in the same folder would be uploaded with this one's files
  unlink(stage_root, recursive = TRUE)
  dir.create(stage_dir, recursive = TRUE, showWarnings = FALSE)
  all_runs <- client$d1_list()
  rd <- .book_run_days(all_runs)
  if (nrow(rd) < length(all_runs)) cli::cli_alert_warning("{length(all_runs) - nrow(rd)} D1 row{?s} with a key that is not an ISO time: ignored")
  raw_rel <- .book_raw_path(now, run_id)
  raw_reader <- .book_raw_reader(client, work_dir, now)
  raw_new <- list()                      # records for this drain's raw file
  whole_bytes <- 0
  whole_skipped <- 0L
  # Adds one record; returns whether it was added. A record that holds the whole row text
  # counts against the size ceiling, and past it the run is left in D1 (no record, so ack keeps it).
  add_raw <- function(run_time, preserved, reason, body) {
    if (identical(preserved, enc2utf8(body))) {
      size <- nchar(preserved, type = "bytes")
      if (whole_bytes + size > whole_row_max_bytes) {
        whole_skipped <<- whole_skipped + 1L
        return(FALSE)
      }
      whole_bytes <<- whole_bytes + size
    }
    raw_new[[length(raw_new) + 1L]] <<- list(run_time = run_time, preserved = preserved, reason = reason)
    TRUE
  }

  rows <- list()
  n_fail <- 0L
  undecided <- character()
  for (d in sort(unique(rd$day))) {
    r <- list(day = d, in_d1 = sum(rd$day == d), on_hf = NA_integer_, built = 0L, snapshots = 0L,
              unreadable = 0L, corrupt = 0L, http_failed = 0L, unparsed = 0L, guard = 0L, preserved = 0L)
    old <- tryCatch(list(runs = hl_book_hf_read(client, HL_BOOK_RUNS_DIR, d, work_dir),
                         book = hl_book_hf_read(client, HL_BOOK_DIR, d, work_dir)),
                    error = function(e) e)
    if (inherits(old, "error")) {
      undecided <- c(undecided, sprintf("%s: %s", d, conditionMessage(old)))
      cli::cli_alert_danger("{d}: cannot read Hugging Face ({conditionMessage(old)})")
      rows[[d]] <- as.data.frame(r)
      next
    }
    why <- .book_day_consistent(old$runs$df, old$book$df)
    if (!is.null(why)) {
      r$guard <- 1L
      n_fail <- n_fail + 1L
      cli::cli_alert_danger("{d}: the published files disagree ({why}); nothing staged for this day")
      rows[[d]] <- as.data.frame(r)
      next
    }
    r$on_hf <- if (is.null(old$runs$df)) 0L else nrow(old$runs$df)
    day_runs <- rd$run_time[rd$day == d]
    todo <- setdiff(day_runs, .book_ledger_times(old$runs$df))

    # Runs already on the ledger that lost evidence but have no matching raw line on Hugging
    # Face (published before the raw lines existed, or an earlier ack kept them): they get a
    # raw line in this drain's file. The ledger is not rewritten.
    expect <- .book_ledger_expect(old$runs$df)
    stuck <- intersect(day_runs, expect$run_time[expect$lossy])
    if (length(stuck) > 0L) {
      # a day older than the search window: no search, the record is written anyway (a
      # duplicate is harmless) into this drain's file, which ack's bounded window covers
      capped <- .book_valid_day(d) && .book_raw_window_capped(d, now)
      have <- if (capped) .book_no_raw_lines() else if (.book_valid_day(d)) {
        tryCatch(raw_reader(d), error = function(e) e)
      } else {
        simpleError(sprintf("the run key's date %s is not a real date; its raw record cannot be searched", d))
      }
      n_capped <- 0L
      if (inherits(have, "error")) {
        undecided <- c(undecided, sprintf("%s: %s", d, conditionMessage(have)))
        cli::cli_alert_danger("{d}: {conditionMessage(have)}")
      } else {
        reasons <- if ("reason" %in% names(old$runs$df)) old$runs$df$reason else rep("", nrow(old$runs$df))
        reason_of <- stats::setNames(ifelse(is.na(reasons), "", reasons), .book_ledger_times(old$runs$df))
        for (chunk in split(stuck, ceiling(seq_along(stuck) / HL_BOOK_D1_CHUNK))) {
          got <- tryCatch(client$d1_get(chunk), error = function(e) e)
          if (inherits(got, "error")) {
            r$unreadable <- r$unreadable + length(chunk)
            cli::cli_alert_danger("{length(chunk)} run(s) of {d} could not be read ({conditionMessage(got)})")
            next
          }
          for (i in seq_len(nrow(got))) {
            keep <- .book_raw_extract(got$body[i], got$run_time[i], .book_expect_of(expect, got$run_time[i]))
            if (is.null(keep) || .book_raw_ok(have, got$run_time[i], got$body[i], keep)) next
            added <- add_raw(got$run_time[i], keep,
                             if (identical(unname(reason_of[got$run_time[i]]), "corrupt")) "corrupt" else "unclean",
                             got$body[i])
            if (added) {
              r$preserved <- r$preserved + 1L
              if (capped) n_capped <- n_capped + 1L
            }
          }
        }
        if (n_capped > 0L) {
          cli::cli_alert_info("{d}: {n_capped} run{?s} older than the {HL_BOOK_RAW_MAX_DAYS}-day raw search window: record{?s} written without a search")
        }
      }
    }

    new_book <- list()
    new_runs <- list()
    for (chunk in split(todo, ceiling(seq_along(todo) / HL_BOOK_D1_CHUNK))) {
      got <- tryCatch(client$d1_get(chunk), error = function(e) e)
      if (inherits(got, "error")) {
        r$unreadable <- r$unreadable + length(chunk)
        cli::cli_alert_danger("{length(chunk)} run(s) of {d} could not be read ({conditionMessage(got)})")
        next
      }
      r$unreadable <- r$unreadable + length(setdiff(chunk, got$run_time))
      for (i in seq_len(nrow(got))) {
        chk <- .book_row_check(got$body[i], got$run_time[i])
        if (!is.null(chk$bad)) {
          # still named and counted as a failure here, once: the row gets a ledger row and its
          # whole text is preserved, so after the ack it is not in D1 to be seen again
          r$corrupt <- r$corrupt + 1L
          cli::cli_alert_danger("{got$run_time[i]}: {chk$bad}")
          new_runs[[length(new_runs) + 1L]] <- .book_corrupt_run(got$run_time[i])
          if (add_raw(got$run_time[i], .book_raw_extract(got$body[i], got$run_time[i]), "corrupt", got$body[i])) {
            r$preserved <- r$preserved + 1L
          }
          next
        }
        doc <- hl_book_doc(chk$un$header, chk$un$bodies)
        new_runs[[length(new_runs) + 1L]] <- doc$run
        if (!is.null(doc$rows)) new_book[[length(new_book) + 1L]] <- doc$rows
        r$built <- r$built + 1L
        r$http_failed <- r$http_failed + doc$run$n_http_failed
        r$unparsed <- r$unparsed + doc$run$n_unparsed
        if (length(doc$unclean) > 0L) {
          if (add_raw(got$run_time[i], .book_raw_extract(got$body[i], got$run_time[i]), "unclean", got$body[i])) {
            r$preserved <- r$preserved + 1L
          }
        }
      }
    }
    # A reply that returned HTTP 200 but that the parser refuses is a failure to be SEEN (the raw
    # text is preserved above, so nothing is lost and publication goes on). Measured 2026-12-08
    # over the public ledger: 0 of ~30000 replies in 4 days (712 runs), so the threshold is 0:
    # any refused reply means the reply shape changed (or the parser has a bug) and needs a look.
    # HTTP failures (429, timeouts) carry no body and are covered by the coverage check.
    if (r$unparsed > 0L) {
      cli::cli_alert_danger("{d}: {r$unparsed} reply(ies) returned HTTP 200 but were refused by the parser; raw text preserved")
    }
    n_fail <- n_fail + r$unreadable + r$corrupt + r$unparsed
    if (length(new_runs) == 0L) {
      rows[[d]] <- as.data.frame(r)
      next
    }
    merged_runs <- merge_fn(old$runs$df, dplyr::bind_rows(new_runs), HL_BOOK_KEYS$runs)
    merged_book <- merge_fn(old$book$df, if (length(new_book) > 0L) dplyr::bind_rows(new_book) else NULL,
                            HL_BOOK_KEYS$book)
    g <- c(runs = hl_book_guard(old$runs$df, merged_runs, HL_BOOK_KEYS$runs),
           book = hl_book_guard(old$book$df, merged_book, HL_BOOK_KEYS$book),
           consistent = .book_day_consistent(merged_runs, merged_book))
    if (length(g) > 0L) {
      r$guard <- 1L
      n_fail <- n_fail + 1L
      cli::cli_alert_danger("{d}: merge guard failed ({paste(names(g), g, sep = ': ', collapse = '; ')}); nothing staged for this day")
      rows[[d]] <- as.data.frame(r)
      next
    }
    r$snapshots <- if (is.null(merged_book)) 0L else nrow(merged_book)
    .book_write_parquet(merged_runs, file.path(stage_root, HL_BOOK_RUNS_DIR, paste0("date=", d),
                                               paste0(HL_BOOK_COLLECTOR, ".parquet")))
    if (!is.null(merged_book) && nrow(merged_book) > 0L) {
      .book_write_parquet(merged_book, file.path(stage_root, HL_BOOK_DIR, paste0("date=", d),
                                                 paste0(HL_BOOK_COLLECTOR, ".parquet")))
    }
    rows[[d]] <- as.data.frame(r)
  }

  # This drain's raw file: new every drain and never overwritten (the upload overwrites a path
  # it is given). Whether the path is already on Hugging Face is decided by listing its
  # folder; if it is, or that cannot be decided, nothing at all is staged (exit 3, so the
  # workflow has nothing to upload) and the runs stay in D1 for the next drain.
  if (length(raw_new) > 0L) {
    taken <- tryCatch(raw_rel %in% client$hf_list(dirname(raw_rel)), error = function(e) e)
    if (inherits(taken, "error") || isTRUE(taken)) {
      why <- if (inherits(taken, "error")) sprintf("cannot list %s (%s)", dirname(raw_rel), conditionMessage(taken)) else
        sprintf("%s already exists on Hugging Face and is never overwritten", raw_rel)
      undecided <- c(undecided, why)
      cli::cli_alert_danger("{why}; nothing staged")
      unlink(stage_root, recursive = TRUE)
    } else {
      .book_write_raw(raw_new, file.path(stage_dir, raw_rel))
    }
  }

  # Whole-row records past the size ceiling were not written: those runs have no record, so ack
  # keeps them in D1, and a later drain tries again.
  if (whole_skipped > 0L) {
    why <- sprintf("%d run(s) need a whole-row raw record but the %g MB ceiling for one drain is reached; they stay in D1",
                   whole_skipped, whole_row_max_bytes / 1e6)
    undecided <- c(undecided, why)
    cli::cli_alert_danger("{why}")
  }

  # The buffer alert: the rows are deleted only after publication, so a stuck drain shows here.
  # A failed size query is "could not check", never "under the limit": it is undecided (exit 3
  # unless a failure already makes it 1), and the staging above is kept.
  bytes <- tryCatch(client$d1_bytes(), error = function(e) {
    why <- sprintf("the D1 buffer size could not be read (%s)", conditionMessage(e))
    undecided <<- c(undecided, why)
    cli::cli_alert_danger("{why}")
    NA_real_
  })
  if (!is.na(bytes) && bytes > alert_bytes) {
    n_fail <- n_fail + 1L
    cli::cli_alert_danger("D1 holds {round(bytes / 1e6)} MB of run rows (alert at {round(alert_bytes / 1e6)} MB)")
  }
  days_tbl <- dplyr::bind_rows(rows)
  staged <- sort(list.files(stage_dir, recursive = TRUE))
  status <- if (n_fail > 0L) 1L else if (length(undecided) > 0L) 3L else 0L
  list(status = status, days = days_tbl, staged = staged, undecided = undecided, d1_bytes = bytes)
}

# ── Acknowledge: delete from D1 what Hugging Face provably holds ─────
# Run AFTER the upload. For every day in D1 it re-reads both files from Hugging Face and
# deletes only runs whose ledger row is there and whose snapshot rows are all there. A run
# that lost evidence (a failed or refused reply, a corrupt row: the ledger says so) is also
# kept unless a raw line for it has been read back from Hugging Face with `preserved`
# identical to what the current D1 row extracts to, or to the whole row text (#1121). Ack looks
# for it in the last 14 days of raw folders only; an older run waits for a fresh record, which
# stage writes into the drain day's folder, and never holds the day's other runs.
hl_book_ack_run <- function(client, work_dir = tempfile("hl_book_ack_"), now = Sys.time()) {
  rd <- .book_run_days(client$d1_list())
  raw_reader <- .book_raw_reader(client, work_dir, now)
  undecided <- character()
  deleted <- 0L
  kept <- 0L
  n_fail <- 0L
  for (d in sort(unique(rd$day))) {
    here <- rd$run_time[rd$day == d]
    hf <- tryCatch(list(runs = hl_book_hf_read(client, HL_BOOK_RUNS_DIR, d, work_dir),
                        book = hl_book_hf_read(client, HL_BOOK_DIR, d, work_dir)),
                   error = function(e) e)
    if (inherits(hf, "error")) {
      undecided <- c(undecided, sprintf("%s: %s", d, conditionMessage(hf)))
      kept <- kept + length(here)
      next
    }
    why <- .book_day_consistent(hf$runs$df, hf$book$df)
    if (!is.null(why)) {
      n_fail <- n_fail + 1L
      cli::cli_alert_danger("{d}: the published files disagree ({why}); nothing deleted for this day")
      kept <- kept + length(here)
      next
    }
    safe <- intersect(here, .book_ledger_times(hf$runs$df))
    expect <- .book_ledger_expect(hf$runs$df)
    lossy <- intersect(safe, expect$run_time[expect$lossy])
    if (length(lossy) > 0L) {
      have <- if (.book_valid_day(d)) tryCatch(raw_reader(d), error = function(e) e) else
        simpleError(sprintf("the run key's date %s is not a real date; its raw record cannot be searched", d))
      if (inherits(have, "error")) {
        undecided <- c(undecided, sprintf("%s: %s; nothing deleted for this day", d, conditionMessage(have)))
        kept <- kept + length(here)
        next
      }
      hold <- character()
      for (chunk in split(lossy, ceiling(seq_along(lossy) / HL_BOOK_D1_CHUNK))) {
        got <- tryCatch(client$d1_get(chunk), error = function(e) e)
        if (inherits(got, "error")) {
          undecided <- c(undecided, sprintf("%s: could not read %d run(s) to compare with their raw lines (%s); kept",
                                            d, length(chunk), conditionMessage(got)))
          hold <- c(hold, chunk)
          next
        }
        for (i in seq_len(nrow(got))) {
          keep <- .book_raw_extract(got$body[i], got$run_time[i], .book_expect_of(expect, got$run_time[i]))
          if (!.book_raw_ok(have, got$run_time[i], got$body[i], keep)) {
            undecided <- c(undecided, sprintf("%s: no raw line identical to the D1 row is on Hugging Face; run kept", got$run_time[i]))
            hold <- c(hold, got$run_time[i])
          }
        }
      }
      safe <- setdiff(safe, hold)
    }
    kept <- kept + length(here) - length(safe)
    if (length(safe) > 0L) {
      done <- tryCatch(client$d1_delete(safe), error = function(e) e)
      if (inherits(done, "error")) {
        undecided <- c(undecided, sprintf("%s: delete failed (%s)", d, conditionMessage(done)))
        kept <- kept + length(safe)
      } else {
        deleted <- deleted + length(safe)
      }
    }
  }
  status <- if (n_fail > 0L) 1L else if (length(undecided) > 0L) 3L else 0L
  list(status = status, deleted = deleted, kept = kept, undecided = undecided)
}

# ── Command line ────────────────────────────────────────────────────
HL_BOOK_STAGE_MARKER <- ".hl_book_stage"

# Stage deletes <out-dir>/hyperliquid before it writes, so a user-given folder is only accepted
# when it is plainly a staging folder: under tempdir(), a name starting with hf_stage (the
# default is hf_stage_books), or holding a marker file the operator put there on purpose.
.book_stage_dir_ok <- function(out_dir) {
  # resolve symlinks through the nearest existing folder (a not-yet-made folder cannot be resolved itself)
  resolve <- function(x) {
    rest <- character()
    while (!file.exists(x) && dirname(x) != x) {
      rest <- c(basename(x), rest)
      x <- dirname(x)
    }
    do.call(file.path, c(list(normalizePath(x, mustWork = FALSE)), as.list(rest)))
  }
  p <- resolve(out_dir)
  tmp <- resolve(tempdir())
  startsWith(p, paste0(tmp, .Platform$file.sep)) || startsWith(basename(p), "hf_stage") ||
    file.exists(file.path(p, HL_BOOK_STAGE_MARKER))
}

.book_main <- function(args = commandArgs(trailingOnly = TRUE), client = NULL, env = Sys.getenv) {
  ok <- grepl("^--out-dir=.+$", args) | grepl("^--mode=(stage|ack)$", args)
  if (any(!ok)) {
    message("usage: drain_hl_l2book_d1.R [--mode=stage|ack] [--out-dir=hf_stage_books]\n",
            "unknown or malformed argument(s): ", paste(args[!ok], collapse = " "))
    return(2L)
  }
  mode <- if (any(args == "--mode=ack")) "ack" else "stage"
  out_dir <- if (any(grepl("^--out-dir=", args))) sub("^--out-dir=", "", args[grepl("^--out-dir=", args)][1]) else "hf_stage_books"
  if (mode == "stage" && !.book_stage_dir_ok(out_dir)) {
    message("usage: --out-dir=", out_dir, " is refused: stage clears <out-dir>/", HL_DRAIN_HF_ROOT, " first, so the folder must be ",
            "under the temp folder, have a name starting with hf_stage, or hold a file named ", HL_BOOK_STAGE_MARKER)
    return(2L)
  }
  if (is.null(client)) {
    vars <- c("CF_ACCOUNT_ID", "CF_D1_DATABASE_ID", "CF_D1_API_TOKEN")
    val <- vapply(vars, function(v) env(v, unset = ""), character(1))
    if (any(!nzchar(val))) {
      message("INDETERMINATE: not configured; missing: ", paste(vars[!nzchar(val)], collapse = ", "))
      return(3L)
    }
    client <- hl_book_client(val[["CF_ACCOUNT_ID"]], val[["CF_D1_DATABASE_ID"]], val[["CF_D1_API_TOKEN"]])
  }
  if (mode == "ack") {
    res <- tryCatch(hl_book_ack_run(client), error = function(e) {
      message("INDETERMINATE: ", conditionMessage(e))
      NULL
    })
    if (is.null(res)) return(3L)
    cli::cli_alert_info("{res$deleted} run{?s} deleted from D1, {res$kept} kept")
    if (res$status == 1L) message("FAIL: a published day is inconsistent; nothing was deleted for it")
    if (res$status == 1L && length(res$undecided) > 0L) message("INDETERMINATE as well: ", paste(res$undecided, collapse = "; "))
    if (res$status == 3L) message("INDETERMINATE: ", paste(res$undecided, collapse = "; "))
    return(res$status)
  }
  res <- tryCatch(hl_book_drain_run(client, out_dir), error = function(e) {
    message("INDETERMINATE: ", conditionMessage(e))
    NULL
  })
  if (is.null(res)) return(3L)
  if (nrow(res$days) > 0L) print(res$days, row.names = FALSE)
  cli::cli_alert_info("{length(res$staged)} file{?s} staged under {.file {out_dir}}")
  if (res$status == 1L) message("FAIL: a run could not be read or was corrupt, a reply was refused by the parser (HTTP 200; raw text kept), a day's files disagree, a merge guard failed, or the D1 buffer is over its alert size")
  if (res$status == 1L && length(res$undecided) > 0L) message("INDETERMINATE as well: ", paste(res$undecided, collapse = "; "))
  if (res$status == 3L) message("INDETERMINATE: ", paste(res$undecided, collapse = "; "))
  res$status
}

if (sys.nframe() == 0L) {
  quit(save = "no", status = .book_main())
}
