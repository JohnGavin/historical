#!/usr/bin/env Rscript
# Daily refresh of the published crypto_daily.parquet on Hugging Face (#877)
#
# WHAT THIS IS
#   The public Hugging Face dataset JohnGavin/finance-data serves crypto_daily.parquet (read by
#   historicaldata::hd_ohlcv()-style readers through the registry, schema: date, open, high, low,
#   close, volume, ticker, source, asset_class, updated_at). It was seeded once by duplicating a
#   third-party dataset and nothing ever refreshed it (docs/DATA_SOURCING_LESSONS.md); its newest
#   bar stayed at 2026-04-12. The producer that matches the published file is the Yahoo Finance
#   `{SYMBOL}-USD` daily bar fetch (scripts/fetch_crypto.py / fetch_crypto.R, 14 tickers in the
#   published file). Those scripts write data/raw/crypto_all.parquet, a different file name and
#   without `updated_at`, so they cannot refresh the served file. This script is the scheduled
#   producer: .github/workflows/crypto-daily.yml runs it daily.
#
#   download   crypto_daily.parquet from the public dataset into --out. A missing or unreadable
#              file is exit 3: the job never builds the table from nothing.
#   fetch      for every ticker IN THE PUBLISHED FILE (the published file is the one list of
#              tickers: a ticker is neither added nor dropped here), request the Yahoo daily bars
#              from its newest published day less 7 days (one request per ticker, not the whole
#              history), merge into the published rows on (ticker, date), and write --out with
#              EXACTLY the published columns and types. An overlap row whose OHLCV is unchanged
#              keeps its old row (and its old updated_at); a restated one is replaced, except one with an
#              NA value or a zero volume over a positive one (kept, counted, and printed as a
#              `::warning::` line naming the tickers and dates); a new day is added with
#              updated_at = now. The current UTC day is not published: its bar is still
#              open. A ticker whose request fails three times is SKIPPED: its published rows are
#              unchanged, the others are merged, and the exit code is 3 naming it (#1121 item 3).
#   guard      --old=published --new=merged. For every old ticker: not lost, rows not fewer, newest
#              date not earlier, earliest date not later, every old date still present; per value
#              column no more NA over the old dates; no more duplicate (ticker, day) keys; and the
#              columns and types are identical. Any violation = exit 1.
#              A restated bar with an NA value or a zero volume over a positive one never replaces
#              the published row. A published `date` that is not 00:00:00 UTC is exit 3 (the file
#              read in every command), never a guessed shift. A newest bar older than
#              CRYPTO_STALE_DAYS for ANY ticker is exit 3 naming it. A cast or write failure is
#              exit 3 naming the column.
#
# Usage (every path is given, none is guessed):
#   Rscript scripts/crypto_daily.R download --out=FILE
#   Rscript scripts/crypto_daily.R fetch    --published=FILE --out=FILE
#   Rscript scripts/crypto_daily.R guard    --old=FILE --new=FILE
#
# Exit status: 0 PASS | 1 FAIL (guard violation) | 2 usage |
#   3 INDETERMINATE (cannot download or read a file, a ticker failed, nothing fetched at all, or
#   the newest bar is more than 2 days old). 1 outranks 3. 3 is never 0.
#   `fetch` writes --out only when it holds a change (a new or restated bar) and at least one
#   ticker was fetched; the workflow publishes only when the file exists and the guard passes.

suppressPackageStartupMessages({
  library(dplyr)
  library(arrow)
  library(cli)
})

.cd_find <- function(name) {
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
# The Hugging Face read client (hl_drain_hf_client) is the drain's own: one client, not two.
source(.cd_find("drain_hl_ctx_kv.R"))

# Defined here, not taken from base R (4.4+ only): the same meaning on every R the job may run.
`%||%` <- function(x, y) if (is.null(x)) y else x

CRYPTO_HF_PATH <- "crypto_daily.parquet"
CRYPTO_OVERLAP_DAYS <- 7L        # overlap, so a late or restated bar is refetched
CRYPTO_MAX_ATTEMPTS <- 3L        # tries per ticker before it is skipped for this run
CRYPTO_STALE_DAYS <- 2L          # the newest bar older than this many days = INDETERMINATE
CRYPTO_VALUES <- c("open", "high", "low", "close", "volume")
CRYPTO_REQUIRED <- c("date", CRYPTO_VALUES, "ticker")

# ── Small helpers ───────────────────────────────────────────────────
# A date column value as a Date: Date, POSIXct (read in UTC) or an ISO string.
.cd_day <- function(x) {
  if (inherits(x, "POSIXt")) return(as.Date(x, tz = "UTC"))
  as.Date(x)
}

# Days -> the column class of the published file (Date, POSIXct with its time zone, or text).
.cd_as_col <- function(day, like) {
  if (inherits(like, "POSIXct")) {
    tz <- attr(like, "tzone")
    if (is.null(tz) || !nzchar(tz[1])) tz <- "UTC"
    out <- as.POSIXct(format(day), tz = "UTC")
    attr(out, "tzone") <- tz[1]
    return(out)
  }
  if (inherits(like, "Date")) return(as.Date(day))
  if (is.character(like)) return(format(day))
  cli::cli_abort(c("x" = "The published {.field date} column has an unsupported type ({class(like)[1]})"),
                 class = "crypto_bad_table")
}

.cd_stamp <- function(now, like) {
  if (inherits(like, "POSIXct")) {
    out <- now
    tz <- attr(like, "tzone")
    attr(out, "tzone") <- if (is.null(tz) || !nzchar(tz[1])) "UTC" else tz[1]
    return(out)
  }
  if (inherits(like, "Date")) return(as.Date(now, tz = "UTC"))
  format(now, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
}

# Equal numbers (NA equals NA), to a relative 1e-9.
.cd_same <- function(a, b) {
  a <- as.numeric(a)
  b <- as.numeric(b)
  (is.na(a) & is.na(b)) | (!is.na(a) & !is.na(b) & abs(a - b) <= 1e-9 * pmax(1, abs(a), abs(b)))
}

# ── Read ────────────────────────────────────────────────────────────
# list(df, schema). Aborts (class crypto_bad_table) when the file is unreadable or lacks a column.
crypto_read <- function(path) {
  tbl <- tryCatch(arrow::read_parquet(path, as_data_frame = FALSE), error = function(e) {
    cli::cli_abort(c("x" = "{.file {path}} cannot be read", "i" = conditionMessage(e)),
                   class = "crypto_bad_table")
  })
  df <- as.data.frame(tbl)
  miss <- setdiff(CRYPTO_REQUIRED, names(df))
  if (length(miss) > 0L) {
    cli::cli_abort(c("x" = "{.file {path}} lacks column{?s} {.field {miss}}"), class = "crypto_bad_table")
  }
  # The merge works in whole UTC days. A timestamp that is not 00:00:00 UTC would be a different
  # convention: stop (class crypto_bad_table), never guess a shift.
  if (inherits(df$date, "POSIXt")) {
    secs <- as.numeric(df$date)
    off <- !is.na(secs) & (secs %% 86400 != 0)
    if (any(off)) {
      cli::cli_abort(c("x" = "{.file {path}}: {sum(off)} {.field date} value{?s} not at 00:00:00 UTC (first: {format(df$date[which(off)[1]], tz = 'UTC', usetz = TRUE)})",
                       "i" = "the day convention of the published file changed: not guessing a shift"),
                     class = "crypto_bad_table")
    }
  }
  list(df = df, schema = tbl$schema)
}

.cd_schema_sig <- function(schema) {
  paste(vapply(schema$fields, function(f) paste0(f$name, ":", f$type$ToString()), ""), collapse = ", ")
}

# ── Yahoo ───────────────────────────────────────────────────────────
# One chart reply (the parsed JSON) -> data.frame(date, open, high, low, close, volume) with
# Date dates. A JSON null inside a price array is NA, KEPT IN PLACE: unlist() would drop it and
# shift every later value onto the wrong day. A reply with no timestamp is an empty frame (no bar
# in the range); a reply with an error or no result aborts (class crypto_bad_reply).
crypto_parse_chart <- function(body) {
  res <- body$chart$result
  if (is.null(res) || length(res) == 0L) {
    msg <- body$chart$error$description %||% "no result"
    cli::cli_abort(c("x" = "Yahoo returned no result: {msg}"), class = "crypto_bad_reply")
  }
  r <- res[[1]]
  empty <- data.frame(date = as.Date(character()), open = numeric(), high = numeric(),
                      low = numeric(), close = numeric(), volume = numeric())
  if (is.null(r$timestamp) || length(r$timestamp) == 0L) return(empty)
  ts <- vapply(r$timestamp, as.numeric, numeric(1))
  q <- r$indicators$quote[[1]]
  num <- function(v) {
    x <- q[[v]]
    if (length(x) != length(ts)) {
      cli::cli_abort(c("x" = "Yahoo reply: {.field {v}} has {length(x)} value{?s} for {length(ts)} timestamp{?s}"),
                     class = "crypto_bad_reply")
    }
    vapply(x, function(e) if (is.null(e)) NA_real_ else as.numeric(e), numeric(1))
  }
  out <- data.frame(date = as.Date(as.POSIXct(ts, origin = "1970-01-01", tz = "UTC")),
                    open = num("open"), high = num("high"), low = num("low"),
                    close = num("close"), volume = num("volume"))
  out[!is.na(out$close), , drop = FALSE]
}

# One request for [from, to] (Dates, inclusive of `to`). Network errors and HTTP errors abort.
crypto_yahoo_fetch <- function(symbol, from, to) {
  p1 <- as.integer(as.numeric(as.POSIXct(format(from), tz = "UTC")))
  p2 <- as.integer(as.numeric(as.POSIXct(format(to + 1L), tz = "UTC")))
  url <- sprintf("https://query2.finance.yahoo.com/v8/finance/chart/%s?period1=%d&period2=%d&interval=1d",
                 utils::URLencode(symbol, reserved = TRUE), p1, p2)
  resp <- httr2::request(url) |>
    httr2::req_headers(`User-Agent` = "Mozilla/5.0") |>
    httr2::req_timeout(60) |>
    httr2::req_perform()
  crypto_parse_chart(httr2::resp_body_json(resp))
}

# fetch_fn(symbol, from, to) with up to `attempts` tries and `sleep_fn(seconds)` between them.
# Returns list(ok, data, error); a failure is reported, never swallowed.
crypto_fetch_retry <- function(fetch_fn, symbol, from, to, attempts = CRYPTO_MAX_ATTEMPTS,
                               sleep_fn = Sys.sleep) {
  err <- NULL
  for (i in seq_len(attempts)) {
    got <- tryCatch(fetch_fn(symbol, from, to), error = function(e) e)
    if (!inherits(got, "error")) return(list(ok = TRUE, data = got, error = NULL))
    err <- conditionMessage(got)
    if (i < attempts) sleep_fn(10 * i)
  }
  list(ok = FALSE, data = NULL, error = err)
}

# ── Merge ───────────────────────────────────────────────────────────
.cd_rows <- function(f, tk, pub, now) {
  out <- data.frame(date = .cd_as_col(f$date, pub$date), open = f$open, high = f$high, low = f$low,
                    close = f$close, volume = f$volume, ticker = tk, source = "yahoo",
                    asset_class = "crypto", stringsAsFactors = FALSE)
  if ("updated_at" %in% names(pub)) out$updated_at <- .cd_stamp(now, pub$updated_at)
  out
}

# `pub` = the published table, `fresh` = named list ticker -> data.frame(date, open..volume) of
# the tickers that were fetched. Returns list(table, n_new, n_restated, n_rejected: restated bars
# not taken because they had a missing value or a zero volume; rejected: their ticker and date). The result has exactly
# the columns of `pub`, in its order; a published column this code cannot fill is NA on new rows.
crypto_merge <- function(pub, fresh, now = Sys.time(), today = as.Date(now, tz = "UTC")) {
  pub_key <- paste(pub$ticker, format(.cd_day(pub$date)))
  drop <- integer()
  added <- list()
  n_new <- n_restated <- n_rejected <- 0L
  rejected <- data.frame(ticker = character(), date = character(), stringsAsFactors = FALSE)
  for (tk in names(fresh)) {
    f <- fresh[[tk]]
    f <- f[!is.na(f$close) & f$date < today, , drop = FALSE]
    f <- f[!duplicated(f$date, fromLast = TRUE), , drop = FALSE]
    if (nrow(f) == 0L) next
    hit <- match(paste(tk, format(f$date)), pub_key)
    old <- !is.na(hit)
    same <- rep(FALSE, nrow(f))
    if (any(old)) {
      i <- hit[old]
      same[old] <- Reduce(`&`, lapply(CRYPTO_VALUES, function(v) .cd_same(pub[[v]][i], f[[v]][old])))
    }
    # A restated bar that has a missing value, or a zero volume over a positive one, is a worse
    # row than the published one: the old row is kept and the case is counted.
    bad <- rep(FALSE, nrow(f))
    if (any(old)) {
      i <- hit[old]
      holed <- Reduce(`|`, lapply(CRYPTO_VALUES, function(v) is.na(f[[v]][old])))
      zeroed <- !is.na(f$volume[old]) & f$volume[old] == 0 & !is.na(pub$volume[i]) & pub$volume[i] > 0
      bad[old] <- holed | zeroed
    }
    n_rejected <- n_rejected + sum(old & !same & bad)
    if (any(old & !same & bad)) {
      rejected <- rbind(rejected, data.frame(ticker = tk, date = format(f$date[old & !same & bad]),
                                             stringsAsFactors = FALSE))
    }
    take <- !old | (!same & !bad)              # new days, and restated old days
    n_new <- n_new + sum(!old)
    n_restated <- n_restated + sum(old & !same & !bad)
    drop <- c(drop, hit[old & !same & !bad])
    if (any(take)) added[[tk]] <- .cd_rows(f[take, , drop = FALSE], tk, pub, now)
  }
  kept <- if (length(drop) > 0L) pub[-drop, , drop = FALSE] else pub
  out <- do.call(dplyr::bind_rows, c(list(kept), unname(added)))[names(pub)]
  out <- out[order(out$ticker, .cd_day(out$date)), , drop = FALSE]
  rownames(out) <- NULL
  list(table = out, n_new = n_new, n_restated = n_restated, n_rejected = n_rejected, rejected = rejected)
}

# ── Guard ───────────────────────────────────────────────────────────
# One row per OLD ticker; verdict PASS or FAIL, `why` says what. New tickers are growth, not a
# violation. Returns list(status, tbl): 3 when the old table is empty (nothing was compared).
crypto_guard <- function(old, new) {
  if (nrow(old) == 0L) {
    return(list(status = 3L, tbl = data.frame(), why = "the published table has no rows: nothing to compare"))
  }
  od <- .cd_day(old$date)
  nd <- .cd_day(new$date)
  rows <- lapply(sort(unique(old$ticker)), function(tk) {
    o <- od[old$ticker == tk]
    n <- nd[new$ticker == tk]
    o <- o[!is.na(o)]
    n <- n[!is.na(n)]
    why <- character()
    if (length(n) == 0L) {
      why <- "the ticker is lost"
    } else {
      n_old <- sum(old$ticker == tk)
      n_new <- sum(new$ticker == tk)
      if (n_new < n_old) why <- c(why, sprintf("rows fell from %d to %d", n_old, n_new))
      if (length(o) > 0L) {
        if (max(n) < max(o)) why <- c(why, sprintf("newest date moved from %s to %s", max(o), max(n)))
        if (min(n) > min(o)) why <- c(why, sprintf("earliest date moved from %s to %s", min(o), min(n)))
        gone <- setdiff(format(unique(o)), format(unique(n)))
        if (length(gone) > 0L) why <- c(why, sprintf("%d old date(s) are not in the new table", length(gone)))
      }
    }
    data.frame(ticker = tk, old_rows = sum(old$ticker == tk), new_rows = sum(new$ticker == tk),
               old_newest = if (length(o) > 0L) format(max(o)) else NA_character_,
               new_newest = if (length(n) > 0L) format(max(n)) else NA_character_,
               verdict = if (length(why) == 0L) "PASS" else "FAIL",
               why = paste(why, collapse = "; "), stringsAsFactors = FALSE)
  })
  tbl <- dplyr::bind_rows(rows)
  # Values: over the old (ticker, day) keys, no value column may hold more NA than it did.
  why <- character()
  in_old <- paste(new$ticker, format(nd)) %in% paste(old$ticker, format(od))
  for (v in CRYPTO_VALUES) {
    n_before <- sum(is.na(old[[v]]))
    n_after <- sum(is.na(new[[v]][in_old]))
    if (n_after > n_before) {
      why <- c(why, sprintf("%s has %d missing value(s) over the published dates, was %d", v, n_after, n_before))
    }
  }
  # Keys: no more duplicate (ticker, day) pairs than the old table had.
  d_old <- sum(duplicated(paste(old$ticker, format(od))))
  d_new <- sum(duplicated(paste(new$ticker, format(nd))))
  if (d_new > d_old) why <- c(why, sprintf("%d duplicate (ticker, day) key(s), was %d", d_new, d_old))
  list(status = if (any(tbl$verdict == "FAIL") || length(why) > 0L) 1L else 0L, tbl = tbl,
       why = paste(why, collapse = "; "))
}

# Both files, plus the columns-and-types check. status 0 | 1 | 3 (a file cannot be read).
crypto_guard_files <- function(old_path, new_path) {
  old <- tryCatch(crypto_read(old_path), error = function(e) e)
  if (inherits(old, "error")) return(list(status = 3L, tbl = NULL, why = conditionMessage(old)))
  new <- tryCatch(crypto_read(new_path), error = function(e) e)
  if (inherits(new, "error")) return(list(status = 3L, tbl = NULL, why = conditionMessage(new)))
  res <- crypto_guard(old$df, new$df)
  if (res$status == 3L) return(res)
  a <- .cd_schema_sig(old$schema)
  b <- .cd_schema_sig(new$schema)
  if (!identical(a, b)) {
    res$status <- 1L
    res$why <- sprintf("the columns or types changed: published (%s) vs new (%s)", a, b)
  }
  res
}

# ── Write ───────────────────────────────────────────────────────────
# Cast `df` to the published schema and write it. list(ok, why): a cast or write failure is
# reported (naming the column that cannot be cast), never thrown; no partial file is left.
.cd_write <- function(df, schema, out_path) {
  dir.create(dirname(out_path), recursive = TRUE, showWarnings = FALSE)
  at <- arrow::arrow_table(df)
  tbl <- tryCatch(at$cast(schema), error = function(e) e)
  if (inherits(tbl, "error")) {
    bad <- character()
    for (f in schema$fields) {
      one <- tryCatch(at[[f$name]]$cast(f$type), error = function(e) e)
      if (inherits(one, "error")) {
        bad <- c(bad, sprintf("%s -> %s (%s)", f$name, f$type$ToString(), conditionMessage(one)))
      }
    }
    if (length(bad) == 0L) bad <- conditionMessage(tbl)
    return(list(ok = FALSE, why = paste0("cannot cast the merged table to the published types, column ",
                                         paste(bad, collapse = "; "))))
  }
  done <- tryCatch({ arrow::write_parquet(tbl, out_path, compression = "zstd"); NULL }, error = function(e) e)
  if (inherits(done, "error")) {
    if (file.exists(out_path)) unlink(out_path)
    return(list(ok = FALSE, why = paste0("cannot write ", out_path, ": ", conditionMessage(done))))
  }
  list(ok = TRUE, why = "")
}

# ── The run ─────────────────────────────────────────────────────────
# Reads `published_path`, fetches every ticker in it, merges, writes `out_path` when there is a
# change. fetch_fn / sleep_fn / pace are test seams. Returns list(status, failed, stale, n_new,
# n_restated, wrote, why).
crypto_run <- function(published_path, out_path, fetch_fn = crypto_yahoo_fetch,
                       sleep_fn = Sys.sleep, pace = 0.5, now = Sys.time(),
                       today = as.Date(now, tz = "UTC"), overlap_days = CRYPTO_OVERLAP_DAYS,
                       attempts = CRYPTO_MAX_ATTEMPTS) {
  res <- function(status, why = "", failed = character(), n_new = 0L, n_restated = 0L, wrote = FALSE,
                  stale = FALSE, n_rejected = 0L, stale_tickers = character(), rejected = NULL) {
    list(status = status, failed = failed, stale = stale, stale_tickers = stale_tickers, n_new = n_new,
         n_restated = n_restated, n_rejected = n_rejected, rejected = rejected, wrote = wrote, why = why)
  }
  pub <- tryCatch(crypto_read(published_path), error = function(e) e)
  if (inherits(pub, "error")) return(res(3L, conditionMessage(pub)))
  df <- pub$df
  if (nrow(df) == 0L) return(res(3L, "the published table has no rows: nothing to refresh"))
  days <- .cd_day(df$date)
  tickers <- sort(unique(df$ticker))

  fresh <- list()
  failed <- character()
  for (tk in tickers) {
    last <- max(days[df$ticker == tk], na.rm = TRUE)
    from <- last - overlap_days
    got <- crypto_fetch_retry(fetch_fn, paste0(tk, "-USD"), from, today, attempts, sleep_fn)
    if (got$ok) {
      fresh[[tk]] <- got$data
    } else {
      failed <- c(failed, tk)
      cli::cli_alert_danger("{tk}: SKIPPED after {attempts} tries ({got$error}); its published rows are unchanged")
    }
    if (pace > 0) sleep_fn(pace)
  }
  if (length(fresh) == 0L) {
    return(res(3L, "no ticker could be fetched: nothing to publish", failed = failed))
  }

  merged <- crypto_merge(df, fresh, now = now, today = today)
  changed <- merged$n_new > 0L || merged$n_restated > 0L
  # Stale is judged per ticker: one ticker that stopped must not hide behind the others' new bars.
  newest_by <- tapply(.cd_day(merged$table$date), merged$table$ticker, max, na.rm = TRUE)
  age <- as.numeric(today - as.Date(newest_by, origin = "1970-01-01"))
  stale_tickers <- sort(names(newest_by)[!is.na(age) & age > CRYPTO_STALE_DAYS])
  stale <- length(stale_tickers) > 0L
  if (changed) {
    wrote <- .cd_write(merged$table, pub$schema, out_path)
    if (!wrote$ok) {
      return(res(3L, wrote$why, failed = failed, n_new = merged$n_new, n_restated = merged$n_restated,
                 stale = stale, n_rejected = merged$n_rejected, rejected = merged$rejected))
    }
  }
  why <- character()
  if (length(failed) > 0L) why <- c(why, sprintf("SKIPPED %d ticker(s): %s", length(failed), paste(failed, collapse = ", ")))
  if (stale) {
    why <- c(why, sprintf("newest bar more than %d days old for %d ticker(s), the feed looks frozen: %s",
                          CRYPTO_STALE_DAYS, length(stale_tickers),
                          paste0(stale_tickers, " (", format(as.Date(newest_by[stale_tickers], origin = "1970-01-01")), ")",
                                 collapse = ", ")))
  }
  if (merged$n_rejected > 0L) {
    why <- c(why, sprintf("kept %d published row(s): the restated bar had a missing value or a zero volume",
                          merged$n_rejected))
  }
  if (!changed && length(why) == 0L) why <- "nothing new: every fetched bar is already published"
  status <- if (length(failed) > 0L || stale) 3L else 0L
  res(status, paste(why, collapse = "; "), failed = failed, n_new = merged$n_new,
      n_restated = merged$n_restated, wrote = changed, stale = stale, n_rejected = merged$n_rejected,
      stale_tickers = stale_tickers, rejected = merged$rejected)
}

# ── Command line ────────────────────────────────────────────────────
.cd_usage <- paste0("usage: crypto_daily.R download --out=FILE | fetch --published=FILE --out=FILE | ",
                    "guard --old=FILE --new=FILE")
.cd_required <- list(download = "out", fetch = c("published", "out"), guard = c("old", "new"))

.cd_main <- function(args = commandArgs(trailingOnly = TRUE), client = NULL, fetch_fn = crypto_yahoo_fetch,
                     sleep_fn = Sys.sleep, pace = 0.5) {
  cmd <- if (length(args) > 0L) args[1] else ""
  opts <- args[-1]
  need <- .cd_required[[cmd]]
  if (is.null(need)) { message(.cd_usage); return(2L) }
  bad <- opts[!grepl(paste0("^--(", paste(need, collapse = "|"), ")=.+$"), opts)]
  val <- vapply(need, function(n) {
    hit <- grep(paste0("^--", n, "="), opts, value = TRUE)
    if (length(hit) == 0L) NA_character_ else sub(paste0("^--", n, "="), "", hit[1])
  }, character(1))
  if (length(bad) > 0L || anyNA(val)) {
    message(.cd_usage, "\nmissing or unknown argument(s)", if (length(bad) > 0L) paste(":", paste(bad, collapse = " ")))
    return(2L)
  }

  if (cmd == "download") {
    if (is.null(client)) client <- hl_drain_hf_client()
    got <- tryCatch(client$hf_download(CRYPTO_HF_PATH, val[["out"]]), error = function(e) e)
    if (inherits(got, "error")) {
      message("INDETERMINATE: ", CRYPTO_HF_PATH, " could not be downloaded: ", conditionMessage(got))
      return(3L)
    }
    chk <- tryCatch(crypto_read(val[["out"]]), error = function(e) e)
    if (inherits(chk, "error")) {
      message("INDETERMINATE: ", conditionMessage(chk))
      return(3L)
    }
    cat(sprintf("downloaded %s: %d rows, %d tickers, newest %s\n", CRYPTO_HF_PATH, nrow(chk$df),
                length(unique(chk$df$ticker)), format(max(.cd_day(chk$df$date), na.rm = TRUE))))
    return(0L)
  }
  if (cmd == "fetch") {
    r <- crypto_run(val[["published"]], val[["out"]], fetch_fn = fetch_fn, sleep_fn = sleep_fn, pace = pace)
    cat(sprintf("new bars: %d, restated bars: %d, file written: %s\n", r$n_new, r$n_restated, r$wrote))
    if (nzchar(r$why)) message(if (r$status == 3L) "INDETERMINATE: " else "", r$why)
    # A refused restatement keeps exit 0 but must show on the run summary: a GitHub Actions warning.
    if (r$n_rejected > 0L) {
      kept <- split(r$rejected$date, r$rejected$ticker)
      cat(sprintf("::warning::kept %d published row(s), the restated bar had a missing value or a zero volume: %s\n",
                  r$n_rejected,
                  paste(vapply(names(kept), function(tk) paste0(tk, " ", paste(kept[[tk]], collapse = ",")), ""),
                        collapse = "; ")))
    }
    return(r$status)
  }
  # guard
  g <- crypto_guard_files(val[["old"]], val[["new"]])
  if (!is.null(g$tbl) && nrow(g$tbl) > 0L) print(g$tbl, row.names = FALSE)
  if (g$status == 1L) message("FAIL: the new table loses history or changes its shape; nothing may be published",
                              if (nzchar(g$why)) paste0(" (", g$why, ")"))
  if (g$status == 3L) message("INDETERMINATE: ", g$why)
  g$status
}

if (sys.nframe() == 0L) {
  quit(save = "no", status = .cd_main())
}
