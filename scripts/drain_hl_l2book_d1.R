#!/usr/bin/env Rscript
# Drain of the order-book Worker: Cloudflare D1 -> a staging folder for Hugging Face (#1103)
#
# WHAT THIS IS
#   The Cloudflare Worker (cloudflare/hl-book-collector/worker.js) stores one D1 row a
#   minute, key `run_time` (the cron's scheduled time), holding the raw l2Book replies of
#   every market in the liquid set. This script parses those rows with tested R code and
#   writes, per UTC day of `run_time`, into a staging folder that scripts/hf_upload_commit.sh
#   publishes as ONE commit:
#     <out-dir>/hyperliquid/perp_l2_book/date=<d>/cf-2.parquet        one row per snapshot
#       (coin, pass, precision; the 20 levels a side as list columns)
#     <out-dir>/hyperliquid/perp_l2_book_runs/date=<d>/cf-2.parquet   one row per run: the
#       ledger (what was planned, what parsed, what failed). A run whose replies all
#       failed is still a ledger row, so it is not re-read for ever.
#   Raw reply text is NOT kept on Hugging Face (about 100 MB a day); the parquet holds every
#   price, size and order count of every level, as numbers.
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
#   (not configured, or D1/HF could not be read, so a day could not be decided).
#   1 outranks 3. 3 is never 0.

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
HL_BOOK_D1_CHUNK <- 20L                 # run rows per read (about 75 KB each)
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

# One framed row -> list(rows, run). `rows` has one row per reply that parsed; `run` is the
# ledger row (counts of what was planned, answered, parsed and refused).
hl_book_doc <- function(header, bodies) {
  run_time <- .book_iso_time(header$slot)
  frames <- list()
  n_http <- 0L
  n_unparsed <- 0L
  for (i in seq_along(header$replies)) {
    r <- header$replies[[i]]
    if (!isTRUE(r$ok) || !nzchar(bodies[i])) {
      n_http <- n_http + 1L
      next
    }
    at <- as.POSIXct(as.numeric(r$fetched_at_us) / 1e6, origin = "1970-01-01", tz = "UTC")
    parsed <- tryCatch(hl_book_parse(bodies[i], r$coin, r$n_sig_figs, run_time, at, r$pass),
                       hl_book_parse_error = function(e) NULL)
    if (is.null(parsed)) n_unparsed <- n_unparsed + 1L else frames[[length(frames) + 1L]] <- parsed
  }
  rows <- if (length(frames) > 0L) dplyr::bind_rows(frames) else NULL
  run <- dplyr::tibble(
    run_time = run_time, collector = header$collector,
    set_source = if (is.character(header$set_source)) header$set_source else NA_character_,
    n_coins = length(header$coins), n_skipped = length(header$skipped),
    n_replies = length(header$replies), n_ok = length(frames),
    n_http_failed = n_http, n_unparsed = n_unparsed,
    n_requests_planned = as.integer(header$budget$requests %||% NA_integer_),
    overhead = as.integer(header$budget$overhead %||% NA_integer_))
  list(rows = rows, run = run)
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
hl_book_drain_run <- function(client, stage_dir, work_dir = tempfile("hl_book_"),
                              merge_fn = hl_book_merge, alert_bytes = HL_BOOK_D1_ALERT_BYTES) {
  dir.create(stage_dir, recursive = TRUE, showWarnings = FALSE)
  all_runs <- client$d1_list()
  rd <- .book_run_days(all_runs)
  if (nrow(rd) < length(all_runs)) cli::cli_alert_warning("{length(all_runs) - nrow(rd)} D1 row{?s} with a key that is not an ISO time: ignored")
  stage_root <- file.path(stage_dir, HL_DRAIN_HF_ROOT)

  rows <- list()
  n_fail <- 0L
  undecided <- character()
  for (d in sort(unique(rd$day))) {
    r <- list(day = d, in_d1 = sum(rd$day == d), on_hf = NA_integer_, built = 0L, snapshots = 0L,
              unreadable = 0L, corrupt = 0L, http_failed = 0L, unparsed = 0L, guard = 0L)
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
    todo <- setdiff(rd$run_time[rd$day == d], .book_ledger_times(old$runs$df))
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
        un <- tryCatch(hl_book_unframe(got$body[i]), error = function(e) e)
        bad <- if (inherits(un, "error")) conditionMessage(un) else if (
          !identical(un$header$collector, HL_BOOK_COLLECTOR)) "collector label differs" else if (
          !identical(un$header$slot, got$run_time[i])) "slot differs from the key" else NULL
        if (!is.null(bad)) {
          r$corrupt <- r$corrupt + 1L
          cli::cli_alert_danger("{got$run_time[i]}: {bad}")
          next
        }
        doc <- hl_book_doc(un$header, un$bodies)
        new_runs[[length(new_runs) + 1L]] <- doc$run
        if (!is.null(doc$rows)) new_book[[length(new_book) + 1L]] <- doc$rows
        r$built <- r$built + 1L
        r$http_failed <- r$http_failed + doc$run$n_http_failed
        r$unparsed <- r$unparsed + doc$run$n_unparsed
      }
    }
    n_fail <- n_fail + r$unreadable + r$corrupt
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

  # The buffer alert: the rows are deleted only after publication, so a stuck drain shows here.
  bytes <- tryCatch(client$d1_bytes(), error = function(e) NA_real_)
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
# deletes only runs whose ledger row is there and whose snapshot rows are all there.
hl_book_ack_run <- function(client, work_dir = tempfile("hl_book_ack_")) {
  rd <- .book_run_days(client$d1_list())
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
.book_main <- function(args = commandArgs(trailingOnly = TRUE), client = NULL, env = Sys.getenv) {
  ok <- grepl("^--out-dir=.+$", args) | grepl("^--mode=(stage|ack)$", args)
  if (any(!ok)) {
    message("usage: drain_hl_l2book_d1.R [--mode=stage|ack] [--out-dir=hf_stage_books]\n",
            "unknown or malformed argument(s): ", paste(args[!ok], collapse = " "))
    return(2L)
  }
  mode <- if (any(args == "--mode=ack")) "ack" else "stage"
  out_dir <- if (any(grepl("^--out-dir=", args))) sub("^--out-dir=", "", args[grepl("^--out-dir=", args)][1]) else "hf_stage_books"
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
  if (res$status == 1L) message("FAIL: a run could not be read or was corrupt, a day's files disagree, a merge guard failed, or the D1 buffer is over its alert size")
  if (res$status == 3L) message("INDETERMINATE: ", paste(res$undecided, collapse = "; "))
  res$status
}

if (sys.nframe() == 0L) {
  quit(save = "no", status = .book_main())
}
