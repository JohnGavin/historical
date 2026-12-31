#!/usr/bin/env Rscript
# Drain of the stablecoin trade collector: Cloudflare D1 -> Hugging Face (#1167, PR 2)
#
# The Worker (cloudflare/hl-trades-collector/worker.js) stores one D1 row per chunk, key
# (run_time, chunk). Trades cannot be fetched again, so a row is deleted only when Hugging
# Face provably holds what it holds. Parsing is scripts/parse_hl_trades.R; the upload is
# scripts/hf_upload_commit.sh (one commit, read back).
#
# PUBLISHED (collector label from worker.js, `cf-1t`):
#   hyperliquid/spot_trades/date=<UTC day of the TRADE>/cf-1t.parquet
#       one row per trade, key (coin, time, tid): coin, time (ms since 1970 UTC), tid, px,
#       sz, side, hash, live (TRUE when seen as a push, not only in a subscription snapshot).
#       `users` (wallet addresses) is never written. A snapshot holds a pair's last 30 trades,
#       so a quiet pair's days can be older than the collector.
#   hyperliquid/spot_trades_runs/date=<UTC day of run_time>/cf-1t.parquet
#       the ledger, one row per D1 chunk, with the md5 of the stored row text.
#   hyperliquid/spot_trades_raw/date=<UTC day of the drain>/<start>_<run id>.jsonl
#       the text of rows that hold something the parquet cannot (a corrupt row, a server
#       error message), with every users array and wallet address removed.
#
# MODES (the workflow runs them around the upload)
#   --mode=stage (default)  D1 -> staging folder. Deletes nothing. Takes slots at least
#       HL_TDRAIN_SETTLE_S old (the run has finished) that the ledger does not list yet, at
#       most HL_TDRAIN_MAX_SLOTS: beyond that, half the oldest and half the newest, so slots
#       held back cannot fill the cap and keep new ones out. So slots are not drained in time
#       order, and the order must not matter: a published px, sz, side or hash never changes,
#       and `live` may only move from FALSE to TRUE (TRUE if any copy of the trade was a
#       push). A day file is rewritten when it gains rows or a flag. A day that cannot be
#       read, or that disagrees, keeps its chunks off the ledger, so a later drain takes them
#       again. The live flag is read from every chunk of a run, ledgered ones included.
#   --mode=ack              Reads Hugging Face again and deletes a D1 row only when ALL hold:
#       the slot is older than HL_TDRAIN_KEEP_S; the ledger lists the chunk with the md5 of
#       the row as it is now; every trade of the row is in its day file with the same values
#       and is flagged live there if D1 shows it as a push;
#       and, for a corrupt row or one with server errors, its raw record is there; and every
#       other chunk of its slot is on the ledger (a held chunk needs its siblings).
#       Anything else stays in D1.
#
# The 48 hours of HL_TDRAIN_KEEP_S keep the daily health check of cf_hl_trades_health.sh
# (24 h of D1 rows) working unchanged; at about 21 MB a day that is about 45 MB of D1.
#
# Env (never printed): CF_ACCOUNT_ID, CF_D1_API_TOKEN (Account, D1, Edit). The database is
# looked up by the name in cloudflare/hl-trades-collector/wrangler.toml.
# Usage: Rscript scripts/drain_hl_trades_d1.R [--mode=stage|ack] [--out-dir=hf_stage_trades]
# Exit status: 0 PASS | 1 FAIL (a corrupt row, a server error message, a published value or
#   file that disagrees) | 2 usage | 3 INDETERMINATE (not configured, or D1 or Hugging Face
#   could not be read, so something was not decided). 1 outranks 3.

suppressPackageStartupMessages({
  library(cli)
  library(dplyr)
  library(arrow)
})

.tdrain_find <- function(rel) {
  from_file <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  cands <- character()
  if (length(from_file) > 0L) {
    here_dir <- dirname(normalizePath(sub("^--file=", "", from_file[1]), mustWork = FALSE))
    cands <- c(cands, file.path(here_dir, rel), file.path(dirname(here_dir), rel))
  }
  cands <- c(cands, rel, file.path("scripts", rel))
  if (requireNamespace("here", quietly = TRUE)) cands <- c(cands, here::here(rel), here::here("scripts", rel))
  hit <- cands[file.exists(cands)]
  if (length(hit) == 0L) cli::cli_abort(c("x" = "Cannot locate {.file {rel}}"), class = "hl_tdrain_unreadable")
  hit[1]
}
source(.tdrain_find("parse_hl_trades.R"), local = TRUE)
# Reused: hl_book_hf_client, hl_book_hf_read, hl_book_merge, hl_book_guard, hl_drain_pacer,
# .book_write_parquet, .book_ledger_times, .book_run_id, .book_stage_dir_ok, HL_DRAIN_HF_ROOT.
source(.tdrain_find("drain_hl_l2book_d1.R"), local = TRUE)

HL_TDRAIN_DIR <- "spot_trades"
HL_TDRAIN_RUNS_DIR <- "spot_trades_runs"
HL_TDRAIN_RAW_DIR <- "spot_trades_raw"
HL_TDRAIN_SETTLE_S <- 1200           # a run lasts HOLD_MS (870 s, worker.js) plus a late start (60 s), the
                                     # last chunk's retries (21 s) and a write; a test keeps this above that sum
HL_TDRAIN_KEEP_S <- 48 * 3600        # must exceed the health check's window (24 h)
HL_TDRAIN_MAX_SLOTS <- 1000L         # per drain (about 3.5 days), so a backlog is bounded
HL_TDRAIN_GET_SLOTS <- 12L           # run_times per D1 read
HL_TDRAIN_DELETE_ROWS <- 40L         # rows per delete (2 bound parameters each, D1 allows 100)
HL_TDRAIN_WRANGLER <- file.path("cloudflare", "hl-trades-collector", "wrangler.toml")
HL_TDRAIN_WORKER <- file.path("cloudflare", "hl-trades-collector", "worker.js")
HL_TDRAIN_COLS <- c("coin", "time", "tid", "px", "sz", "side", "hash", "live")
HL_TDRAIN_VALUES <- c("px", "sz", "side", "hash")

# The collector label has one home, worker.js.
hl_trades_collector <- function(path = .tdrain_find(HL_TDRAIN_WORKER)) {
  hit <- grep('^\\s*collector:\\s*"cf-[0-9A-Za-z._-]+"', readLines(path, warn = FALSE), value = TRUE)
  if (length(hit) != 1L) .tdrain_unreadable("no single collector string in worker.js")
  sub('^\\s*collector:\\s*"([^"]+)".*$', "\\1", hit)
}

# ── D1 over REST ────────────────────────────────────────────────────
.tdrain_unreadable <- function(why, class = NULL) {
  cli::cli_abort(c("x" = "{why}"), class = c(class, "hl_tcov_unreadable"))
}

.tdrain_json <- function(req, what) {
  resp <- tryCatch(
    req |>
      httr2::req_timeout(120) |>
      httr2::req_error(is_error = function(resp) FALSE) |>
      httr2::req_retry(max_tries = 4, retry_on_failure = TRUE, is_transient = function(resp) {
        httr2::resp_status(resp) %in% c(429L, 500L, 502L, 503L, 504L)
      }) |>
      httr2::req_perform(),
    error = function(e) .tdrain_unreadable(sprintf("%s: the request failed", what))
  )
  if (httr2::resp_status(resp) != 200L) {
    .tdrain_unreadable(sprintf("%s: HTTP %d", what, httr2::resp_status(resp)))
  }
  tryCatch(httr2::resp_body_json(resp), error = function(e) .tdrain_unreadable(sprintf("%s: the reply is not JSON", what)))
}

# list(created (epoch s), query(sql, params) -> rows) of the database named in wrangler.toml.
hl_trades_d1_connect <- function(account, token, wrangler = .tdrain_find(HL_TDRAIN_WRANGLER)) {
  line <- grep("^database_name *=", readLines(wrangler, warn = FALSE), value = TRUE)
  db_name <- if (length(line) == 1L) sub('^database_name *= *"([A-Za-z0-9_-]+)".*$', "\\1", line) else ""
  if (!grepl("^[A-Za-z0-9_-]+$", db_name)) .tdrain_unreadable("no database_name in wrangler.toml")
  base <- sprintf("https://api.cloudflare.com/client/v4/accounts/%s/d1/database", account)
  auth <- function(url) httr2::req_auth_bearer_token(httr2::request(url), token)
  found <- .tdrain_json(httr2::req_url_query(auth(base), name = db_name, per_page = 100), "D1 database list")
  if (!isTRUE(found$success)) .tdrain_unreadable("D1 database list: success is not true")
  hit <- Filter(function(d) identical(d$name, db_name), found$result)
  if (length(hit) == 0L) {
    .tdrain_unreadable(sprintf("the D1 database %s does not exist", db_name), "hl_tcov_no_database")
  }
  if (length(hit) != 1L) .tdrain_unreadable(sprintf("the D1 database %s was not found exactly once", db_name))
  url <- sprintf("%s/%s/query", base, hit[[1]]$uuid)
  # created_at of the database, e.g. 2026-12-13T12:00:00.000Z
  created_at <- hit[[1]]$created_at
  list(
    created = if (.trades_is_string(created_at)) hl_trades_time(substr(created_at, 1L, 19L)) else NA_real_,
    query = function(sql, params) {
      body <- .tdrain_json(httr2::req_body_json(auth(url), list(sql = sql, params = as.list(params))), "D1 query")
      if (!isTRUE(body$success) || !isTRUE(body$result[[1]]$success)) .tdrain_unreadable("D1 query: success is not true")
      body$result[[1]]$results
    }
  )
}

# A drain client is list(d1_keys(until_iso) -> data.frame(run_time, chunk),
#   d1_get(run_times) -> data.frame(run_time, chunk, body), d1_delete(data.frame(run_time, chunk)),
#   hf_list(path), hf_download(path, dest)).
hl_trades_client <- function(account, token, pace = hl_drain_pacer()) {
  db <- hl_trades_d1_connect(account, token)
  query <- function(sql, params) {
    pace()
    db$query(sql, params)
  }
  chr <- function(res, name) vapply(res, function(r) as.character(r[[name]]), character(1))
  int <- function(res, name) vapply(res, function(r) as.integer(r[[name]]), integer(1))
  d1 <- list(
    d1_keys = function(until_iso) {
      res <- query("SELECT run_time, chunk FROM chunks WHERE run_time <= ? ORDER BY run_time, chunk", until_iso)
      data.frame(run_time = chr(res, "run_time"), chunk = int(res, "chunk"), stringsAsFactors = FALSE)
    },
    d1_get = function(run_times) {
      marks <- paste(rep("?", length(run_times)), collapse = ",")
      res <- query(sprintf("SELECT run_time, chunk, body FROM chunks WHERE run_time IN (%s) ORDER BY run_time, chunk", marks), run_times)
      data.frame(
        run_time = chr(res, "run_time"), chunk = int(res, "chunk"), body = chr(res, "body"),
        stringsAsFactors = FALSE
      )
    },
    d1_delete = function(keys) {
      for (part in split(seq_len(nrow(keys)), ceiling(seq_len(nrow(keys)) / HL_TDRAIN_DELETE_ROWS))) {
        where <- paste(rep("(run_time = ? AND chunk = CAST(? AS INTEGER))", length(part)), collapse = " OR ")
        params <- as.vector(rbind(keys$run_time[part], as.character(keys$chunk[part])))
        query(paste("DELETE FROM chunks WHERE", where), params)
      }
      invisible(nrow(keys))
    }
  )
  c(d1, hl_book_hf_client())
}

# ── Small pieces ────────────────────────────────────────────────────
.tdrain_iso <- function(epoch_s) format(as.POSIXct(epoch_s, origin = "1970-01-01", tz = "UTC"), "%Y-%m-%dT%H:%M:%S.000Z", tz = "UTC")
.tdrain_posix <- function(epoch_s) as.POSIXct(epoch_s, origin = "1970-01-01", tz = "UTC")
.tdrain_date <- function(time_ms) format(.tdrain_posix(floor(time_ms / 1000)), "%Y-%m-%d", tz = "UTC")
.tdrain_row_key <- function(df) if (nrow(df) == 0L) character() else paste(df$run_time, df$chunk)

.tdrain_md5 <- function(text) {
  tmp <- tempfile()
  on.exit(unlink(tmp))
  writeBin(charToRaw(enc2utf8(text)), tmp)
  unname(tools::md5sum(tmp))
}

# The text kept of a row that needs keeping: every users array emptied and every wallet
# address (0x and exactly 40 hex digits; a trade hash has 64) removed. Textual on purpose, so
# it works on a row that cannot be parsed.
.tdrain_strip_users <- function(text) {
  out <- gsub('"users"\\s*:\\s*\\[(\\s*"[^"\\[\\]{}]*"\\s*,?)*\\s*\\]', '"users":[]', enc2utf8(text), perl = TRUE)
  gsub("0x[0-9a-fA-F]{40}(?![0-9a-fA-F])", "0x<removed>", out, perl = TRUE)
}

.tdrain_key <- function(df) {
  if (is.null(df) || nrow(df) == 0L) return(character())
  paste(df$coin, sprintf("%.0f", df$time), sprintf("%.0f", df$tid), sep = "\r")
}

# Published values win; new keys are added; live is TRUE if either side says so.
hl_trades_merge <- function(old, new) {
  both <- dplyr::bind_rows(old, new[, HL_TDRAIN_COLS, drop = FALSE])
  keys <- .tdrain_key(both)
  pushed <- keys[both$live %in% TRUE]
  both <- both[!duplicated(keys), , drop = FALSE]
  both$live <- .tdrain_key(both) %in% pushed
  both[order(both$coin, both$time, both$tid), , drop = FALSE]
}

# How many trades of `new` are in `old` (same key) with a different price, size, side or hash.
.tdrain_conflicts <- function(old, new) {
  if (is.null(old) || nrow(old) == 0L || nrow(new) == 0L) return(0L)
  at <- match(.tdrain_key(new), .tdrain_key(old))
  differs <- Reduce(`|`, lapply(HL_TDRAIN_VALUES, function(cl) new[[cl]] != old[[cl]][at]))
  sum(!is.na(at) & (is.na(differs) | differs))
}

# How many trades of `old` have a different live flag in `merged`, which holds all of them.
.tdrain_flagged <- function(old, merged) {
  if (is.null(old) || nrow(old) == 0L) return(0L)
  sum(merged$live[match(.tdrain_key(old), .tdrain_key(merged))] != old$live)
}

# NULL when `merged` is a safe replacement of the published `old`, else the reason.
hl_trades_guard <- function(old, merged) {
  if (is.null(old) || nrow(old) == 0L) return(NULL)
  if (nrow(merged) < nrow(old)) return(sprintf("merged file has %d rows, the published one has %d", nrow(merged), nrow(old)))
  at <- match(.tdrain_key(old), .tdrain_key(merged))
  if (anyNA(at)) return(sprintf("%d published trade(s) are missing from the merged file", sum(is.na(at))))
  changed <- vapply(HL_TDRAIN_VALUES, function(cl) !identical(old[[cl]], merged[[cl]][at]), logical(1))
  changed <- c(changed, live = any(old$live %in% TRUE & !merged$live[at] %in% TRUE))
  if (any(changed)) return(paste("published values would change:", paste(names(changed)[changed], collapse = ", ")))
  NULL
}

# One D1 row -> list(ledger (one row), trades (data.frame or NULL), why (corrupt reason)).
.tdrain_row <- function(run_time, chunk, body, collector) {
  one <- tryCatch({
    parsed <- hl_trades_row(run_time, body)
    if (!identical(parsed$header$collector, collector)) .trades_corrupt("collector label differs")
    if (as.integer(parsed$header$chunk) != chunk) .trades_corrupt("chunk number differs from the key")
    parsed
  }, hl_trades_corrupt = function(e) e)
  bad <- inherits(one, "hl_trades_corrupt")
  h <- if (bad) NULL else one$header
  time_of <- function(x) .tdrain_posix(if (.trades_is_string(x)) hl_trades_time(x) else NA_real_)
  ledger <- dplyr::tibble(
    run_time = time_of(run_time), chunk = as.integer(chunk),
    invocation = if (bad) "" else h$invocation,
    collector = collector,
    flushed_at = time_of(h$flushed_at), connected_at = time_of(h$connected_at),
    connected_s = if (bad) 0 else as.numeric(h$connected_s),
    final = if (bad) FALSE else isTRUE(h$final),
    dropped = if (bad) 0 else as.numeric(h$dropped),
    n_messages = if (bad) 0L else length(h$messages),
    n_trades = if (bad || is.null(one$trades)) 0L else nrow(one$trades),
    n_errors = if (bad) 0L else length(one$errors),
    coins = if (bad) "" else paste(h$coins, collapse = ";"),
    reason = if (bad) "corrupt" else if (length(one$errors) > 0L) "errors" else "",
    body_md5 = .tdrain_md5(body),
    raw_file = ""
  )
  list(ledger = ledger, trades = if (bad) NULL else one$trades, why = if (bad) cli::ansi_strip(conditionMessage(one)) else "")
}

.tdrain_read <- function(client, dir, day, work_dir, collector) {
  tryCatch(hl_book_hf_read(client, dir, day, work_dir, collector), error = function(e) e)
}

# The ledgers of some run days: list(df (NULL if none), by_day, unread (messages named by day)).
hl_trades_ledgers <- function(client, days, work_dir, collector) {
  by_day <- list()
  unread <- character()
  for (d in days) {
    r <- .tdrain_read(client, HL_TDRAIN_RUNS_DIR, d, work_dir, collector)
    if (inherits(r, "error")) {
      unread[d] <- sprintf("%s: the ledger cannot be read (%s)", d, conditionMessage(r))
    } else if (r$exists) {
      by_day[[d]] <- r$df
    }
  }
  list(df = if (length(by_day) > 0L) dplyr::bind_rows(by_day) else NULL, by_day = by_day, unread = unread)
}

.tdrain_ledger_keys <- function(df) if (is.null(df) || nrow(df) == 0L) character() else paste(.book_ledger_times(df), df$chunk)

# Fetches the bodies of `keys`, a few slots at a time. A read that fails or a listed row that
# is not returned is reported in `undecided`. `slot_rows` also holds the other chunks of the
# same slots that D1 returned.
.tdrain_bodies <- function(client, keys) {
  got <- list()
  all_got <- list()
  undecided <- character()
  slots <- unique(keys$run_time)
  for (part in split(slots, ceiling(seq_along(slots) / HL_TDRAIN_GET_SLOTS))) {
    res <- tryCatch(client$d1_get(part), error = function(e) e)
    if (inherits(res, "error")) {
      undecided <- c(undecided, sprintf("%d slot(s) from %s could not be read from D1 (%s)", length(part), part[1], conditionMessage(res)))
      next
    }
    want <- keys[keys$run_time %in% part, , drop = FALSE]
    all_got[[length(all_got) + 1L]] <- res
    res <- res[.tdrain_row_key(res) %in% .tdrain_row_key(want), , drop = FALSE]
    missing <- nrow(want) - nrow(res)
    if (missing > 0L) undecided <- c(undecided, sprintf("%d listed row(s) from %s were not returned by D1", missing, part[1]))
    got[[length(got) + 1L]] <- res
  }
  rows <- if (length(got) > 0L) do.call(rbind, got) else data.frame(run_time = character(), chunk = integer(), body = character())
  slot_rows <- if (length(all_got) > 0L) do.call(rbind, all_got) else rows
  list(rows = rows, slot_rows = slot_rows, undecided = undecided)
}

.tdrain_slot_keys <- function(keys, max_slots) {
  keys[keys$run_time %in% utils::head(sort(unique(keys$run_time)), max_slots), , drop = FALSE]
}

# Stage's choice of slots. Held slots are only known once fetched, so oldest-first alone would
# let them fill the cap for ever: beyond the cap, take half from each end.
.tdrain_stage_keys <- function(keys, max_slots) {
  slots <- sort(unique(keys$run_time))
  if (length(slots) > max_slots) {
    slots <- c(utils::head(slots, max_slots - max_slots %/% 2L), utils::tail(slots, max_slots %/% 2L))
  }
  keys[keys$run_time %in% slots, , drop = FALSE]
}

# ── Stage ───────────────────────────────────────────────────────────
# Returns list(status, staged, fail, undecided, n_rows, n_trades).
hl_trades_drain_run <- function(client, stage_dir, work_dir = tempfile("hl_tdrain_"), now = Sys.time(),
                                run_id = .book_run_id(), collector = hl_trades_collector(),
                                max_slots = HL_TDRAIN_MAX_SLOTS) {
  stage_root <- file.path(stage_dir, HL_DRAIN_HF_ROOT)
  unlink(stage_root, recursive = TRUE)
  dir.create(stage_dir, recursive = TRUE, showWarnings = FALSE)
  fail <- character()
  undecided <- character()
  n_rows <- 0L
  n_trades <- 0L
  done <- function() {
    list(
      status = if (length(fail) > 0L) 1L else if (length(undecided) > 0L) 3L else 0L,
      staged = sort(list.files(stage_dir, recursive = TRUE)), fail = fail, undecided = undecided,
      n_rows = n_rows, n_trades = n_trades
    )
  }

  keys <- client$d1_keys(.tdrain_iso(as.numeric(now) - HL_TDRAIN_SETTLE_S))
  if (nrow(keys) == 0L) return(done())
  iso_ok <- grepl(.HL_TRADES_ISO_RE, keys$run_time)
  if (any(!iso_ok)) fail <- c(fail, sprintf("%d D1 row(s) have a key that is not an ISO time; they stay in D1", sum(!iso_ok)))
  keys <- keys[iso_ok, , drop = FALSE]
  led <- hl_trades_ledgers(client, unique(substr(keys$run_time, 1L, 10L)), work_dir, collector)
  undecided <- c(undecided, unname(led$unread))
  todo <- keys[!substr(keys$run_time, 1L, 10L) %in% names(led$unread), , drop = FALSE]
  todo <- todo[!.tdrain_row_key(todo) %in% .tdrain_ledger_keys(led$df), , drop = FALSE]
  if (nrow(todo) == 0L) return(done())
  fetched <- .tdrain_bodies(client, .tdrain_stage_keys(todo, max_slots))
  undecided <- c(undecided, fetched$undecided)
  rows <- fetched$rows
  if (nrow(rows) == 0L) return(done())

  docs <- lapply(seq_len(nrow(rows)), function(i) .tdrain_row(rows$run_time[i], rows$chunk[i], rows$body[i], collector))
  ledger <- dplyr::bind_rows(lapply(docs, `[[`, "ledger"))
  for (i in which(ledger$reason == "corrupt")) {
    fail <- c(fail, sprintf("%s chunk %d: %s", rows$run_time[i], rows$chunk[i], docs[[i]]$why))
  }
  if (any(ledger$n_errors > 0L)) fail <- c(fail, sprintf("%d chunk(s) hold a server error message", sum(ledger$n_errors > 0L)))

  # Trades of the readable rows, de-duplicated. The live flag needs whole runs, so it is read
  # from every chunk of their slots, also one ledgered by an earlier drain.
  trades <- hl_trades_rows(rows[ledger$reason != "corrupt", , drop = FALSE])$trades
  if (nrow(trades) > 0L) {
    whole <- hl_trades_rows(fetched$slot_rows)$trades
    trades$live <- whole$live[match(.tdrain_key(trades), .tdrain_key(whole))]
  }
  days <- if (nrow(trades) > 0L) .tdrain_date(trades$time) else character()
  bad_days <- character()
  for (d in sort(unique(days))) {
    old <- .tdrain_read(client, HL_TDRAIN_DIR, d, work_dir, collector)
    if (inherits(old, "error")) {
      undecided <- c(undecided, sprintf("%s: the published trades cannot be read (%s)", d, conditionMessage(old)))
      bad_days <- c(bad_days, d)
      next
    }
    new <- trades[days == d, , drop = FALSE]
    conflicts <- .tdrain_conflicts(old$df, new)
    merged <- hl_trades_merge(old$df, new)
    why <- if (conflicts > 0L) {
      sprintf("%d trade(s) differ from the published row of the same coin, time and id", conflicts)
    } else {
      hl_trades_guard(old$df, merged)
    }
    if (!is.null(why)) {
      fail <- c(fail, sprintf("%s: %s; nothing staged for this day", d, why))
      bad_days <- c(bad_days, d)
      next
    }
    added <- nrow(merged) - if (is.null(old$df)) 0L else nrow(old$df)
    if (added > 0L || .tdrain_flagged(old$df, merged) > 0L) {
      n_trades <- n_trades + added
      .book_write_parquet(merged, file.path(stage_dir, hl_book_hf_path(HL_TDRAIN_DIR, d, collector)))
    }
  }

  # A chunk with a trade in a day that was not staged stays off the ledger, to be taken again.
  held <- vapply(docs, function(x) !is.null(x$trades) && nrow(x$trades) > 0L && any(.tdrain_date(x$trades$time) %in% bad_days), logical(1))

  keep <- which(!held & ledger$reason != "")
  if (length(keep) > 0L) {
    raw_rel <- sprintf("%s/%s/date=%s/%s_%s.jsonl", HL_DRAIN_HF_ROOT, HL_TDRAIN_RAW_DIR,
                       format(now, "%Y-%m-%d", tz = "UTC"), format(now, "%Y%m%dT%H%M%SZ", tz = "UTC"), run_id)
    taken <- tryCatch(raw_rel %in% client$hf_list(dirname(raw_rel)), error = function(e) e)
    if (inherits(taken, "error") || isTRUE(taken)) {
      undecided <- c(undecided, sprintf("%s is taken or cannot be checked; nothing staged", raw_rel))
      unlink(stage_root, recursive = TRUE)
      return(done())
    }
    ledger$raw_file[keep] <- raw_rel
    lines <- vapply(keep, function(i) {
      as.character(jsonlite::toJSON(list(
        run_time = rows$run_time[i], chunk = rows$chunk[i], reason = ledger$reason[i],
        body_md5 = ledger$body_md5[i], preserved = .tdrain_strip_users(rows$body[i])
      ), auto_unbox = TRUE))
    }, character(1))
    dir.create(dirname(file.path(stage_dir, raw_rel)), recursive = TRUE, showWarnings = FALSE)
    writeLines(lines, file.path(stage_dir, raw_rel), useBytes = TRUE)
  }

  new_rows <- ledger[!held, , drop = FALSE]
  run_day <- substr(rows$run_time[!held], 1L, 10L)
  for (d in sort(unique(run_day))) {
    old <- led$by_day[[d]]
    merged <- hl_book_merge(old, new_rows[run_day == d, , drop = FALSE], c("run_time", "chunk"))
    why <- hl_book_guard(old, merged, c("run_time", "chunk"))
    if (!is.null(why)) {
      fail <- c(fail, sprintf("%s: ledger guard failed (%s)", d, why))
      next
    }
    n_rows <- n_rows + sum(run_day == d)
    .book_write_parquet(merged, file.path(stage_dir, hl_book_hf_path(HL_TDRAIN_RUNS_DIR, d, collector)))
  }
  done()
}

# ── Acknowledge ─────────────────────────────────────────────────────
# The raw records of one file on Hugging Face, as "run_time chunk" -> preserved text.
.tdrain_raw_read <- function(client, rel, work_dir) {
  if (!rel %in% client$hf_list(dirname(rel))) return(character())
  dest <- file.path(work_dir, rel)
  client$hf_download(rel, dest)
  docs <- lapply(readLines(dest, warn = FALSE, encoding = "UTF-8"), jsonlite::fromJSON, simplifyVector = FALSE)
  stats::setNames(
    vapply(docs, function(x) enc2utf8(x$preserved), character(1)),
    vapply(docs, function(x) paste(x$run_time, x$chunk), character(1))
  )
}

# Returns list(status, deleted, kept, fail, undecided).
hl_trades_ack_run <- function(client, work_dir = tempfile("hl_tack_"), now = Sys.time(),
                              collector = hl_trades_collector(), max_slots = HL_TDRAIN_MAX_SLOTS) {
  fail <- character()
  undecided <- character()
  keys <- client$d1_keys(.tdrain_iso(as.numeric(now) - HL_TDRAIN_KEEP_S))
  keys <- keys[grepl(.HL_TRADES_ISO_RE, keys$run_time), , drop = FALSE]
  done <- function(deleted = 0L) {
    list(
      status = if (length(fail) > 0L) 1L else if (length(undecided) > 0L) 3L else 0L,
      deleted = deleted, kept = nrow(keys) - deleted, fail = fail, undecided = undecided
    )
  }
  if (nrow(keys) == 0L) return(done())
  led <- hl_trades_ledgers(client, unique(substr(keys$run_time, 1L, 10L)), work_dir, collector)
  undecided <- c(undecided, unname(led$unread))
  ledger_keys <- .tdrain_ledger_keys(led$df)
  on_ledger <- .tdrain_row_key(keys) %in% ledger_keys
  # a slot with a chunk still off the ledger keeps all of them: the retry reads its live flags
  cand <- .tdrain_slot_keys(keys[on_ledger & !keys$run_time %in% keys$run_time[!on_ledger], , drop = FALSE], max_slots)
  if (nrow(cand) == 0L) return(done())
  fetched <- .tdrain_bodies(client, cand)
  undecided <- c(undecided, fetched$undecided)
  rows <- fetched$rows
  # live as D1 shows it now, read from every chunk of the slots, as stage does
  whole <- hl_trades_rows(fetched$slot_rows)$trades

  cache <- new.env()
  cached <- function(name, read) {
    if (is.null(cache[[name]])) cache[[name]] <- tryCatch(read(), error = function(e) e)
    cache[[name]]
  }
  safe <- logical(nrow(rows))
  for (i in seq_len(nrow(rows))) {
    at <- paste(rows$run_time[i], rows$chunk[i])
    entry <- led$df[match(at, ledger_keys), ]
    if (!identical(.tdrain_md5(rows$body[i]), entry$body_md5)) {
      fail <- c(fail, sprintf("%s: the row in D1 is not the row the ledger lists; kept", at))
      next
    }
    ok <- TRUE
    if (entry$reason != "corrupt") {
      doc <- .tdrain_row(rows$run_time[i], rows$chunk[i], rows$body[i], collector)
      if (doc$ledger$reason == "corrupt") {
        fail <- c(fail, sprintf("%s: published as readable, no longer parses; kept", at))
        next
      }
      mine <- doc$trades
      days <- if (is.null(mine) || nrow(mine) == 0L) character() else .tdrain_date(mine$time)
      for (d in unique(days)) {
        old <- cached(paste("day", d), function() hl_book_hf_read(client, HL_TDRAIN_DIR, d, work_dir, collector))
        if (inherits(old, "error")) {
          undecided <- c(undecided, sprintf("%s: the published trades of %s cannot be read; kept", at, d))
          ok <- FALSE
          next
        }
        new <- mine[days == d, , drop = FALSE]
        absent <- sum(!.tdrain_key(new) %in% .tdrain_key(old$df))
        differ <- .tdrain_conflicts(old$df, new)
        pushed <- whole$live[match(.tdrain_key(new), .tdrain_key(whole))] %in% TRUE
        at_old <- match(.tdrain_key(new), .tdrain_key(old$df))
        unflagged <- sum(pushed & !is.na(at_old) & !old$df$live[at_old] %in% TRUE)
        if (absent > 0L || differ > 0L || unflagged > 0L) {
          fail <- c(fail, sprintf(
            "%s: %d trade(s) absent from, %d different and %d live not flagged in the published day %s; kept",
            at, absent, differ, unflagged, d
          ))
          ok <- FALSE
        }
      }
    }
    if (ok && entry$reason != "") {
      raw <- cached(paste("raw", entry$raw_file), function() .tdrain_raw_read(client, entry$raw_file, work_dir))
      if (inherits(raw, "error")) {
        undecided <- c(undecided, sprintf("%s: the raw record cannot be read; kept", at))
        ok <- FALSE
      } else if (!any(names(raw) == at & raw == .tdrain_strip_users(rows$body[i]))) {
        undecided <- c(undecided, sprintf("%s: no raw record identical to the D1 row is on Hugging Face; kept", at))
        ok <- FALSE
      }
    }
    safe[i] <- ok
  }
  if (!any(safe)) return(done())
  gone <- tryCatch(client$d1_delete(rows[safe, c("run_time", "chunk")]), error = function(e) e)
  if (inherits(gone, "error")) {
    undecided <- c(undecided, sprintf("the delete failed (%s)", conditionMessage(gone)))
    return(done())
  }
  done(sum(safe))
}

# ── Command line ────────────────────────────────────────────────────
.tdrain_main <- function(args = commandArgs(trailingOnly = TRUE), client = NULL, env = Sys.getenv, now = Sys.time()) {
  ok <- grepl("^--out-dir=.+$", args) | grepl("^--mode=(stage|ack)$", args)
  if (any(!ok)) {
    message("usage: drain_hl_trades_d1.R [--mode=stage|ack] [--out-dir=hf_stage_trades]\n",
            "unknown or malformed argument(s): ", paste(args[!ok], collapse = " "))
    return(2L)
  }
  mode <- if (any(args == "--mode=ack")) "ack" else "stage"
  given <- grep("^--out-dir=", args, value = TRUE)
  out_dir <- if (length(given) > 0L) sub("^--out-dir=", "", given[1]) else "hf_stage_trades"
  if (mode == "stage" && !.book_stage_dir_ok(out_dir)) {
    message("usage: --out-dir=", out_dir, " is refused: stage clears <out-dir>/", HL_DRAIN_HF_ROOT,
            " first, so the folder must be under the temp folder or have a name starting with hf_stage")
    return(2L)
  }
  if (is.null(client)) {
    vars <- c("CF_ACCOUNT_ID", "CF_D1_API_TOKEN")
    val <- vapply(vars, function(v) env(v, unset = ""), character(1))
    if (any(!nzchar(val))) {
      message("INDETERMINATE: not configured; missing: ", paste(vars[!nzchar(val)], collapse = ", "))
      return(3L)
    }
  }
  res <- tryCatch({
    if (is.null(client)) client <- hl_trades_client(val[["CF_ACCOUNT_ID"]], val[["CF_D1_API_TOKEN"]])
    if (mode == "ack") hl_trades_ack_run(client, now = now) else hl_trades_drain_run(client, out_dir, now = now)
  }, error = function(e) {
    message("INDETERMINATE: ", cli::ansi_strip(conditionMessage(e)))
    NULL
  })
  if (is.null(res)) return(3L)
  if (mode == "ack") {
    message(sprintf("%d row(s) deleted from D1, %d older than %d h kept", res$deleted, res$kept, HL_TDRAIN_KEEP_S %/% 3600))
  } else {
    message(sprintf("%d new ledger row(s), %d new trade(s), %d file(s) staged", res$n_rows, res$n_trades, length(res$staged)))
  }
  for (m in utils::head(res$fail, 20L)) message("FAIL: ", m)
  for (m in utils::head(res$undecided, 20L)) message("INDETERMINATE: ", m)
  res$status
}

if (sys.nframe() == 0L) {
  quit(save = "no", status = .tdrain_main())
}
