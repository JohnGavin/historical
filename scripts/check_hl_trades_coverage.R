#!/usr/bin/env Rscript
# Coverage gate of the stablecoin trade collector (cf-1t), D1 and drained data (#1167)
#
# Answers: did the Worker collect what traded? It reads the last --hours of chunks from D1
# and, for what the drain (scripts/drain_hl_trades_d1.R) has published, from the ledger and
# trade files on Hugging Face (D1 first, so a row deleted meanwhile is not lost from view),
# and judges three things:
#   (a) slots: at least 99% of the 5-minute cron slots have a run whose final row says it was
#       connected 300 s or longer (all its connections together) and dropped no message, and
#       which first connected within 60 s of its run_time. A run belongs to the slot
#       floor(run_time / 300) * 300: Cloudflare fires the cron 48 s past the grid, and the
#       slot never matches the run_time by equality. A late re-delivery of a slot that never
#       ran on time does not count as held. A run whose header has no connection time never
#       connected; an unreadable one is INDETERMINATE.
#       Slots count from the start of the window, clipped only by the recorded
#       creation of the D1 database (plus 30 minutes for the cron to start), never by the
#       first row found. A slot is due once now >= slot + 300 s + 900 s (the hold of 870 s plus
#       30 s to flush; HL_TCOV_RUN_END_S, tied to HOLD_MS of worker.js by a test). A run killed
#       for CPU time shows here as a run with no final row (see the rollback rule below).
#   (a2) coverage: from the first due slot to the end of the last due one, the time in no
#       connection (the union of the runs' connections, the run before the window included)
#       is at most 1% of the span. Every gap over 30 s is listed with its from and to. Rows
#       of D1 give each connection's opened and closed times; a published row gives only
#       connected_at and connected_s, taken as one interval (the seconds are a sum, not a
#       span, so a run with a reconnect storm of brief connections may be overstated).
#       A run with chunks but no final row (died, or killed) covers from its first connection
#       for the connected_s of its LAST chunk (not up to the flush time). Each uncovered second
#       is classed R1a (no invocation was alive then: a lost, late or dead run) or R1b (an
#       invocation was alive, from its first connection, or its start if it never connected, to
#       its last flush, but no socket of it was open: an outage). Both are listed per UTC day. A day FAILs when it has uncovered time AND the
#       candles show trades lost in the 15-minute bars that hold that time (the 0.5% rule of (b)
#       stays the acceptance). The 1% share limit below stays as well.
#   (a3) CPU rollback rule: invocations (by the header's `invocation`, so a died invocation whose
#       slot was re-delivered and finished still counts one) that never wrote a final row, per UTC
#       day. More than 2% of a day's invocations (a day with at least 200) on 2 consecutive days
#       FAILs, saying to revert HOLD_MS to 330000. An invocation killed before its first flush
#       leaves no row and is not seen here: the Worker's Metrics page shows those.
#   (b) per pair: trades and summed size collected, against the official 15-minute candles
#       (`n` and `v` of candleSnapshot, fetched now), lose at most 0.5%. Only closed bars
#       lying wholly inside the collected span (first connection to newest flush) are judged.
#       A pair with no trades is "NO TRADES", not a pass. If more was collected than a candle
#       counts, or the count falls short while the size matches exactly, `n` does not count
#       what the websocket sends: UNDECIDED.
#   (c) at least 100 @166 trades arrived as live pushes (not in a subscription snapshot).
# A server error message (a rejected subscription) is skipped, counted and FAILs the run.
# The pairs come from the row headers (their one home is the Worker's worker.js).
# The drain deletes a D1 row only 48 h after its slot and only once Hugging Face holds it,
# so a window longer than that (--hours up to 336, the 14-day acceptance) rests on the
# published ledger and trades. An unreadable Hugging Face is INDETERMINATE.
#
# Env (never printed): CF_ACCOUNT_ID, CF_D1_API_TOKEN. The database is looked up by the name
#   in cloudflare/hl-trades-collector/wrangler.toml. Candles are public.
# Usage: Rscript scripts/check_hl_trades_coverage.R [--hours=24] [--if-deployed]
#   --if-deployed (the daily scheduled run): when the D1 database does not exist, or holds no
#   chunk at all and nothing of the last 14 days is published, say NOT CHECKED and exit 0; the daily health check of
#   cloudflare-workers.yml is what fails on a Worker that stores nothing.
# Exit status: 0 PASS | 1 FAIL | 2 usage | 3 INDETERMINATE (D1 or the candles could not be
#   read, too little has been collected to judge, or a unit mismatch). 1 outranks 3.

suppressPackageStartupMessages(library(cli))

.tcov_find <- function(rel) {
  from_file <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  cands <- character()
  if (length(from_file) > 0L) {
    here_dir <- dirname(normalizePath(sub("^--file=", "", from_file[1]), mustWork = FALSE))
    cands <- c(cands, file.path(here_dir, rel), file.path(dirname(here_dir), rel))
  }
  cands <- c(cands, rel, file.path("scripts", rel))
  if (requireNamespace("here", quietly = TRUE)) cands <- c(cands, here::here(rel), here::here("scripts", rel))
  hit <- cands[file.exists(cands)]
  if (length(hit) == 0L) cli::cli_abort(c("x" = "Cannot locate {.file {rel}}"), class = "hl_tcov_unreadable")
  hit[1]
}
# Sources parse_hl_trades.R too. Reused: hl_trades_d1_connect, hl_trades_ledgers,
# hl_book_hf_client, hl_book_hf_read, hl_trades_collector.
source(.tcov_find("drain_hl_trades_d1.R"), local = TRUE)

HL_TCOV_HOURS <- 24L
HL_TCOV_MAX_HOURS <- 336L
HL_TCOV_SLOT_S <- 300
HL_TCOV_BAR_S <- 900
HL_TCOV_RUN_END_S <- 900          # a slot is due once now >= slot + HL_TCOV_SLOT_S + this: any run of it
                                  # starts before slot + 300 and holds HOLD_MS (870 s, worker.js), plus 30 s
                                  # to flush. A test keeps it equal to HOLD_MS / 1000 + 30.
HL_TCOV_ROLLBACK_SHARE <- 0.02    # (a3): more than this share of a day's invocations with no final row ...
HL_TCOV_ROLLBACK_MIN_RUNS <- 200L # ... on a day with at least this many invocations (a part day is not judged) ...
HL_TCOV_ROLLBACK_DAYS <- 2L       # ... on this many consecutive days is the CPU-limit sign
HL_TCOV_START_GRACE_S <- 1800     # after the database is created: cron propagation, first run
HL_TCOV_MIN_HELD_S <- 300
HL_TCOV_MAX_START_S <- 60         # a run counts for its slot only if it first connected this soon after run_time
HL_TCOV_MAX_GAP_SHARE <- 0.01     # (a2): share of the judged span that may lie in no connection
HL_TCOV_GAP_REPORT_S <- 30        # (a2): gaps longer than this are listed
HL_TCOV_MIN_SLOT_SHARE <- 0.99
HL_TCOV_MAX_LOSS <- 0.005
HL_TCOV_SIZE_TOL <- 1e-9          # relative: below this the summed sizes are "the same"
HL_TCOV_SPAN_SLACK_H <- 1         # hours short of --hours that are still judged
HL_TCOV_GATE_COIN <- "@166"       # the pair the gate counts live pushes of (plan of #1167)
HL_TCOV_MIN_LIVE <- 100L
HL_TCOV_ROW_SLOTS <- 12L          # run_times per D1 read
HL_TCOV_DEPLOYED_DAYS <- 14L     # published days looked at before saying "nothing deployed"
HL_TCOV_INFO_URL <- "https://api.hyperliquid.xyz/info"

.tcov_unreadable <- function(why) cli::cli_abort(c("x" = "{why}"), class = "hl_tcov_unreadable")

.tcov_iso <- function(epoch_s) format(as.POSIXct(epoch_s, origin = "1970-01-01", tz = "UTC"), "%Y-%m-%dT%H:%M:%S.000Z", tz = "UTC")

# A candleSnapshot reply (parsed JSON) -> data.frame(t (seconds), n, v), or an abort. A bar
# with no trades may be left out by the exchange, so a missing bar counts as zero.
hl_tcov_candles <- function(doc, coin) {
  if (!is.list(doc) || !is.null(names(doc))) .tcov_unreadable(sprintf("the candle reply of %s is not a list of bars", coin))
  ok <- vapply(doc, function(b) {
    is.list(b) && identical(b$s, coin) && identical(b$i, "15m") &&
      .trades_is_count(b$t) && .trades_is_count(b$n) &&
      .trades_is_string(b$v) && grepl(.HL_TRADES_NUM_RE, b$v)
  }, logical(1))
  if (!all(ok)) .tcov_unreadable(sprintf("a candle of %s is missing a field or is of another pair", coin))
  data.frame(
    t = vapply(doc, function(b) as.numeric(b$t) / 1000, numeric(1)),
    n = vapply(doc, function(b) as.numeric(b$n), numeric(1)),
    v = vapply(doc, function(b) as.numeric(b$v), numeric(1))
  )
}

# One pair against its candles over the bars starting at `bars` (seconds).
hl_tcov_pair <- function(coin, trades, candles, bars) {
  mine <- trades[trades$coin == coin, , drop = FALSE]
  bar_of <- floor(mine$time / 1000 / HL_TCOV_BAR_S) * HL_TCOV_BAR_S
  at <- match(bars, candles$t)
  n <- ifelse(is.na(at), 0, candles$n[at])
  v <- ifelse(is.na(at), 0, candles$v[at])
  got_n <- vapply(bars, function(b) sum(bar_of == b), numeric(1))
  got_v <- vapply(bars, function(b) sum(mine$sz[bar_of == b]), numeric(1))
  total_n <- sum(n)
  total_v <- sum(v)
  lost_n <- if (total_n > 0) sum(pmax(0, n - got_n)) / total_n else 0
  lost_v <- if (total_v > 0) sum(pmax(0, v - got_v)) / total_v else 0
  excess <- sum(pmax(0, got_n - n)) / max(1, total_n)
  note <- ""
  status <- if (total_n == 0 && sum(got_n) == 0) {
    "NO TRADES"
  } else if (excess > HL_TCOV_MAX_LOSS) {
    note <- "more collected than the candles count: the units differ"
    "UNDECIDED"
  } else if (lost_n > HL_TCOV_MAX_LOSS && lost_v <= HL_TCOV_SIZE_TOL) {
    note <- "count short but size the same: the units differ"
    "UNDECIDED"
  } else if (lost_n > HL_TCOV_MAX_LOSS || lost_v > HL_TCOV_MAX_LOSS) {
    "FAIL"
  } else {
    "PASS"
  }
  data.frame(
    coin = coin, candle_n = total_n, collected = sum(got_n),
    lost_trades_pct = round(100 * lost_n, 3), lost_size_pct = round(100 * lost_v, 3),
    status = status, note = note, stringsAsFactors = FALSE
  )
}

.tcov_days <- function(from_s, to_s) {
  format(seq(as.Date(.tcov_iso_day(from_s)), as.Date(.tcov_iso_day(to_s)), by = "day"))
}
.tcov_iso_day <- function(epoch_s) substr(.tcov_iso(epoch_s), 1L, 10L)

# Adds to the parsed D1 rows what the drain has published of the window [since, now_s]: the
# ledger rows of chunks D1 no longer holds, and the published trades. `res` is what
# hl_trades_rows() returned for `rows`.
hl_tcov_add_published <- function(res, rows, client, since, now_s, work_dir = tempfile("hl_tcov_")) {
  collector <- hl_trades_collector()
  days <- .tcov_days(since, now_s)
  led <- hl_trades_ledgers(client, days, work_dir, collector)
  if (length(led$unread) > 0L) .tcov_unreadable(led$unread[[1]])
  pub <- led$df
  if (!is.null(pub)) {
    times <- .book_ledger_times(pub)
    pub <- pub[as.numeric(pub$run_time) >= since & !paste(times, pub$chunk) %in% paste(rows$run_time, rows$chunk), , drop = FALSE]
  }
  res$n_published <- if (is.null(pub)) 0L else nrow(pub)

  cols <- c("coin", "time", "tid", "sz", "live")
  trades <- list(res$trades[, cols, drop = FALSE])
  for (d in days) {
    r <- hl_book_hf_read(client, HL_TDRAIN_DIR, d, work_dir, collector)
    if (r$exists) {
      trades[[length(trades) + 1L]] <- as.data.frame(r$df[r$df$time / 1000 >= since, cols, drop = FALSE])
    }
  }
  trades <- do.call(rbind, trades)
  if (nrow(trades) > 0L) {
    key <- .tdrain_key(trades)
    trades$live <- as.logical(stats::ave(trades$live, key, FUN = any))
    trades <- trades[!duplicated(key), , drop = FALSE]
  }
  res$trades <- trades
  if (res$n_published == 0L) return(res)

  bad <- pub[pub$reason == "corrupt", , drop = FALSE]
  res$failed <- rbind(res$failed, data.frame(
    run_time = .book_ledger_times(bad), chunk = bad$chunk,
    reason = rep("corrupt (published raw record)", nrow(bad)), stringsAsFactors = FALSE
  ))
  errs <- pub[pub$n_errors > 0L, , drop = FALSE]
  res$errors <- rbind(res$errors, data.frame(
    run_time = .book_ledger_times(errs), chunk = errs$chunk,
    message = rep("(published raw record)", nrow(errs)), stringsAsFactors = FALSE
  ))
  good <- pub[pub$reason != "corrupt", , drop = FALSE]
  if (nrow(good) == 0L) return(res)
  res$chunks <- rbind(res$chunks, data.frame(
    run_time = .book_ledger_times(good), invocation = good$invocation, chunk = good$chunk,
    flushed_at = as.numeric(good$flushed_at), dropped = good$dropped, final = good$final,
    connected_s = good$connected_s, connected_at = as.numeric(good$connected_at), started_at = NA_real_,
    stringsAsFactors = FALSE
  ))
  res$chunks <- res$chunks[order(res$chunks$run_time, res$chunks$invocation, res$chunks$chunk), , drop = FALSE]
  # A published row has one interval: connected_at for connected_s (final rows only; the seconds
  # of an earlier chunk are partial).
  if (!is.null(res$connections)) res$connections$src <- "d1"
  from_at <- as.numeric(good$connected_at)
  res$connections <- rbind(res$connections, data.frame(
    slot = .book_ledger_times(good), invocation = good$invocation, n = 0L, chunk = good$chunk,
    opened = from_at, closed = ifelse(good$final, from_at + good$connected_s, NA_real_),
    src = "hf", stringsAsFactors = FALSE
  ))
  res$coins <- unique(c(res$coins, unlist(strsplit(good$coins, ";", fixed = TRUE))))
  res
}

# The first-connection time of each final chunk of the parsed D1 rows, from its header
# `connected_at`: epoch seconds, NA when the header says null (the run never connected).
# A value that is not a timestamp is not "never connected": it aborts (INDETERMINATE).
# `chunks` is hl_trades_rows()$chunks; the result is aligned to its rows.
.tcov_connected_at <- function(rows, chunks) {
  out <- rep(NA_real_, if (is.null(chunks)) 0L else nrow(chunks))
  if (length(out) == 0L || nrow(rows) == 0L) return(out)
  key <- paste(chunks$run_time, chunks$invocation, chunks$chunk)
  for (i in seq_len(nrow(rows))) {
    body <- rows$body[i]
    nl <- regexpr("\n", body, fixed = TRUE)
    if (!.trades_is_string(body) || nl < 2L || !grepl('"final":true,', substr(body, 1L, min(nl, 600L)), fixed = TRUE)) next
    h <- tryCatch(jsonlite::fromJSON(substr(body, 1L, nl - 1L), simplifyVector = FALSE), error = function(e) NULL)
    if (!is.list(h) || !.trades_is_string(h$slot) || !.trades_is_string(h$invocation) || !.trades_is_count(h$chunk)) next
    at <- match(paste(h$slot, h$invocation, as.integer(h$chunk)), key)
    if (is.na(at)) next
    v <- h$connected_at
    if (is.null(v)) next
    if (!.trades_is_string(v) || !grepl(.HL_TRADES_ISO_RE, v)) {
      .tcov_unreadable(sprintf("the connection time of the run %s (chunk %d) is not a timestamp", h$slot, as.integer(h$chunk)))
    }
    out[at] <- hl_trades_time(v)
  }
  out
}

# The parts of [from, to] in no interval [start[i], end[i]]: data.frame(from, to, seconds), in
# time order (epoch seconds).
.tcov_uncovered <- function(from, to, start, end) {
  s <- pmax(start, from)
  e <- pmin(end, to)
  keep <- !is.na(s) & !is.na(e) & e > s
  s <- s[keep]
  e <- e[keep]
  o <- order(s)
  s <- s[o]
  e <- e[o]
  gf <- numeric()
  gt <- numeric()
  cur <- from
  for (i in seq_along(s)) {
    if (s[i] > cur) {
      gf <- c(gf, cur)
      gt <- c(gt, s[i])
    }
    cur <- max(cur, e[i])
  }
  if (cur < to) {
    gf <- c(gf, cur)
    gt <- c(gt, to)
  }
  data.frame(from = gf, to = gt, seconds = gt - gf)
}

# One row per invocation (slot and invocation id) from the chunk rows: whether it wrote a final row,
# when it was alive (from its first connection, or from its start if it never connected, to its last
# flush: the seconds it takes to connect are not "alive", so a neighbour's start-up is not an outage) and, for one
# with no final row, the interval its last chunk says it was connected: from its first connection for
# the connected_s of that chunk. `conns` is the parsed connections (opened as epoch seconds).
.tcov_invocations <- function(chunks, conns) {
  key <- paste(chunks$run_time, chunks$invocation)
  idx <- split(seq_len(nrow(chunks)), key)
  first_open <- numeric()
  if (!is.null(conns) && nrow(conns) > 0L) {
    ok <- !is.na(conns$opened)
    first_open <- tapply(conns$opened[ok], paste(conns$slot[ok], conns$invocation[ok]), min)
  }
  one <- function(k) {
    ch <- chunks[idx[[k]], , drop = FALSE]
    ch <- ch[order(ch$flushed_at, ch$chunk), , drop = FALSE]
    last <- ch[nrow(ch), , drop = FALSE]
    opened <- if (k %in% names(first_open)) as.numeric(first_open[[k]]) else NA_real_
    given <- ch$started_at[!is.na(ch$started_at)]
    alive_from <- if (!is.na(opened)) opened else if (length(given) > 0L) min(given) else min(ch$flushed_at)
    final <- any(ch$final)
    data.frame(
      run_time = ch$run_time[1], invocation = ch$invocation[1], final = final,
      alive_from = alive_from, alive_to = last$flushed_at,
      open_from = if (final) NA_real_ else opened,
      open_to = if (final) NA_real_ else opened + last$connected_s,
      stringsAsFactors = FALSE
    )
  }
  if (length(idx) == 0L) {
    return(data.frame(
      run_time = character(), invocation = character(), final = logical(), alive_from = numeric(),
      alive_to = numeric(), open_from = numeric(), open_to = numeric(), stringsAsFactors = FALSE
    ))
  }
  do.call(rbind, lapply(names(idx), one))
}

# The uncovered stretches `gaps` (from, to, seconds), cut at UTC midnight so each belongs to one day.
.tcov_split_days <- function(gaps) {
  out <- list()
  for (i in seq_len(nrow(gaps))) {
    from <- gaps$from[i]
    to <- gaps$to[i]
    while (from < to) {
      cut <- (floor(from / 86400) + 1) * 86400
      end <- min(to, cut)
      out[[length(out) + 1L]] <- data.frame(from = from, to = end, seconds = end - from, day = .tcov_iso_day(from))
      from <- end
    }
  }
  if (length(out) == 0L) return(data.frame(from = numeric(), to = numeric(), seconds = numeric(), day = character()))
  do.call(rbind, out)
}

# `days`: data.frame(day, invocations, unfinished). The CPU rollback rule (a3): TRUE when more than
# `share` of the invocations of a day with at least `min_runs` of them have no final row, on `run`
# consecutive calendar days. Returns list(days (with share, judged, over), rollback, over_days).
hl_tcov_rollback <- function(days, share = HL_TCOV_ROLLBACK_SHARE, min_runs = HL_TCOV_ROLLBACK_MIN_RUNS,
                             run = HL_TCOV_ROLLBACK_DAYS) {
  days <- days[order(days$day), , drop = FALSE]
  days$share <- if (nrow(days) > 0L) days$unfinished / days$invocations else numeric()
  days$judged <- days$invocations >= min_runs
  days$over <- days$judged & days$share > share
  hit <- rep(FALSE, nrow(days))
  if (nrow(days) >= run) {
    d <- as.Date(days$day)
    for (i in seq_len(nrow(days) - run + 1L)) {
      at <- i:(i + run - 1L)
      if (all(days$over[at]) && all(diff(as.numeric(d[at])) == 1)) hit[at] <- TRUE
    }
  }
  list(days = days, rollback = any(hit), over_days = days$day[hit])
}

# `client` is list(d1_created() -> epoch seconds the database was created,
# d1_run_times(since_iso) -> character, d1_rows(run_times) ->
# data.frame(run_time, chunk, body), candles(coin, start_ms, end_ms) -> parsed JSON,
# hf_list(path), hf_download(path, dest)).
# Returns list(status (0, 1, 3), fail, undecided (messages), pairs, info).
# `max_gap_share` is the (a2) limit, an argument so that a test isolates one rule.
hl_tcov_check <- function(client, now = Sys.time(), hours = HL_TCOV_HOURS, max_gap_share = HL_TCOV_MAX_GAP_SHARE) {
  now_s <- as.numeric(as.POSIXct(now, tz = "UTC"))
  since <- floor((now_s - hours * 3600) / HL_TCOV_SLOT_S) * HL_TCOV_SLOT_S
  # The run of the slot before the window may still be connected at `since`: it is read, and
  # feeds (a2) only. (b) and the span of what was collected start at `since`.
  read_from <- since - HL_TCOV_SLOT_S
  fail <- character()
  undecided <- character()
  done <- function(pairs = NULL, info = list()) {
    status <- if (length(fail) > 0L) 1L else if (length(undecided) > 0L) 3L else 0L
    list(status = status, fail = fail, undecided = undecided, pairs = pairs, info = info)
  }

  created <- client$d1_created()
  if (length(created) != 1L || !is.finite(created)) .tcov_unreadable("the creation time of the database is unreadable")
  run_times <- client$d1_run_times(.tcov_iso(read_from))
  groups <- split(run_times, ceiling(seq_along(run_times) / HL_TCOV_ROW_SLOTS))
  rows <- do.call(rbind, lapply(groups, client$d1_rows))
  if (is.null(rows)) rows <- data.frame(run_time = character(), chunk = integer(), body = character())
  # D1 first, then Hugging Face: a row the drain deletes in between is already published.
  parsed <- hl_trades_rows(rows)
  if (!is.null(parsed$chunks)) parsed$chunks$connected_at <- .tcov_connected_at(rows, parsed$chunks)
  res <- hl_tcov_add_published(parsed, rows, client, read_from, now_s)
  if (nrow(rows) == 0L && res$n_published == 0L) {
    fail <- "no chunk in the window: the collector wrote nothing"
    return(done())
  }
  if (nrow(res$failed) > 0L) {
    fail <- c(fail, sprintf(
      "%d chunk(s) could not be read (they stay in D1); first: %s chunk %d, %s",
      nrow(res$failed), res$failed$run_time[1], res$failed$chunk[1], res$failed$reason[1]
    ))
  }
  if (nrow(res$errors) > 0L) {
    fail <- c(fail, sprintf(
      "%d error message(s) from the server (skipped); first: %s chunk %d, %s",
      nrow(res$errors), res$errors$run_time[1], res$errors$chunk[1], res$errors$message[1]
    ))
  }
  conns <- res$connections
  if (!is.null(conns)) conns$slot_s <- floor(hl_trades_time(conns$slot) / HL_TCOV_SLOT_S) * HL_TCOV_SLOT_S
  in_window <- if (is.null(conns)) logical() else conns$slot_s >= since
  opened <- if (is.null(conns)) numeric() else conns$opened[in_window & !is.na(conns$opened)]
  if (length(opened) == 0L) {
    fail <- c(fail, "no websocket connection in the window")
    return(done())
  }
  cov_start <- min(opened)
  cov_end <- min(max(res$chunks$flushed_at), now_s)

  # (a) slots
  first_slot <- ceiling(max(since, created + HL_TCOV_START_GRACE_S) / HL_TCOV_SLOT_S) * HL_TCOV_SLOT_S
  last_slot <- floor((now_s - HL_TCOV_SLOT_S - HL_TCOV_RUN_END_S) / HL_TCOV_SLOT_S) * HL_TCOV_SLOT_S
  slots <- if (last_slot >= first_slot) seq(first_slot, last_slot, by = HL_TCOV_SLOT_S) else numeric()
  runs <- res$chunks[res$chunks$final, , drop = FALSE]
  run_s <- hl_trades_time(runs$run_time)
  run_slot <- floor(run_s / HL_TCOV_SLOT_S) * HL_TCOV_SLOT_S
  start_delay <- runs$connected_at - run_s
  held <- runs$connected_s >= HL_TCOV_MIN_HELD_S & runs$dropped == 0 & !is.na(start_delay) & start_delay <= HL_TCOV_MAX_START_S
  n_good <- sum(slots %in% run_slot[held])
  share <- if (length(slots) > 0L) n_good / length(slots) else NA_real_
  span_h <- length(slots) * HL_TCOV_SLOT_S / 3600
  if (span_h < hours - HL_TCOV_SPAN_SLACK_H) {
    undecided <- c(undecided, sprintf("only %.1f h collected of the %d h asked for", span_h, as.integer(hours)))
  }
  if (!is.na(share) && share < HL_TCOV_MIN_SLOT_SHARE) {
    fail <- c(fail, sprintf(
      "(a) %d of %d slots (%.1f%%) had a run that first connected within %d s of its run_time, was connected %d s or longer and dropped nothing; at least %.0f%% needed",
      n_good, length(slots), 100 * share, HL_TCOV_MAX_START_S, HL_TCOV_MIN_HELD_S, 100 * HL_TCOV_MIN_SLOT_SHARE
    ))
  }

  # (a2) coverage of the span from the first due slot to the end of the last one
  gaps <- NULL
  span_s <- NA_real_
  uncovered_s <- NA_real_
  n_inv <- 0L
  n_unfinished <- 0L
  invocation_days <- NULL
  pieces <- NULL
  alive <- NULL
  if (length(slots) > 0L && !is.null(conns)) {
    span_from <- first_slot
    span_to <- last_slot + HL_TCOV_SLOT_S
    span_s <- span_to - span_from
    fin_key <- paste(sprintf("%.0f", run_s), runs$invocation)
    use <- !is.na(conns$opened) & !is.na(conns$closed) &
      paste(sprintf("%.0f", hl_trades_time(conns$slot)), conns$invocation) %in% fin_key
    ivs <- conns[use, , drop = FALSE]
    # a run with chunks but no final row covers from its first connection for the connected_s of its last chunk
    inv <- .tcov_invocations(res$chunks, conns)
    dead <- inv[!inv$final & !is.na(inv$open_from) & !is.na(inv$open_to) & inv$open_to > inv$open_from, , drop = FALSE]
    gaps <- .tcov_uncovered(span_from, span_to, c(ivs$opened, dead$open_from), c(ivs$closed, dead$open_to))
    uncovered_s <- sum(gaps$seconds)
    if (uncovered_s / span_s > max_gap_share) {
      worst <- gaps[which.max(gaps$seconds), ]
      fail <- c(fail, sprintf(
        "(a2) %.0f s of the %.0f s judged (%.2f%%) were in no connection; at most %.2f%% allowed; longest gap %s to %s (%.0f s)",
        uncovered_s, span_s, 100 * uncovered_s / span_s, 100 * max_gap_share,
        .tcov_iso(worst$from), .tcov_iso(worst$to), worst$seconds
      ))
    }
    all_gaps <- gaps
    gaps <- gaps[gaps$seconds > HL_TCOV_GAP_REPORT_S, , drop = FALSE]

    # (a3) invocations with no final row, per day, over the slots that are due
    inv_slot <- floor(hl_trades_time(inv$run_time) / HL_TCOV_SLOT_S) * HL_TCOV_SLOT_S
    due <- inv_slot >= first_slot & inv_slot <= last_slot
    n_inv <- sum(due)
    n_unfinished <- sum(due & !inv$final)
    if (n_inv > 0L) {
      day_of <- .tcov_iso_day(inv_slot[due])
      invocation_days <- data.frame(
        day = sort(unique(day_of)),
        invocations = as.integer(table(day_of)[sort(unique(day_of))]),
        unfinished = as.integer(tapply(!inv$final[due], day_of, sum)[sort(unique(day_of))]),
        stringsAsFactors = FALSE
      )
      roll <- hl_tcov_rollback(invocation_days)
      invocation_days <- roll$days
      if (roll$rollback) {
        fail <- c(fail, sprintf(
          "(a3) more than %.0f%% of the invocations of %s never wrote a final row (CPU-limit sign): revert HOLD_MS to 330000 in worker.js",
          100 * HL_TCOV_ROLLBACK_SHARE, paste(roll$over_days, collapse = " and ")
        ))
      }
    }
    pieces <- .tcov_split_days(all_gaps)
    # R1a: the part of a stretch in no invocation's life; R1b: the rest (an invocation lived, its socket did not)
    alive <- inv[!is.na(inv$alive_from) & !is.na(inv$alive_to), , drop = FALSE]
    pieces$r1a <- vapply(seq_len(nrow(pieces)), function(i) {
      sum(.tcov_uncovered(pieces$from[i], pieces$to[i], alive$alive_from, alive$alive_to)$seconds)
    }, numeric(1))
  }

  # (b) pairs against candles
  first_bar <- ceiling(cov_start / HL_TCOV_BAR_S) * HL_TCOV_BAR_S
  last_bar <- floor(cov_end / HL_TCOV_BAR_S) * HL_TCOV_BAR_S - HL_TCOV_BAR_S
  pairs <- NULL
  bars <- numeric()
  candle_store <- new.env()
  if (last_bar < first_bar) {
    undecided <- c(undecided, "no closed 15-minute bar lies inside the collected span")
  } else {
    bars <- seq(first_bar, last_bar, by = HL_TCOV_BAR_S)
    pairs <- do.call(rbind, lapply(res$coins, function(coin) {
      candles <- tryCatch(
        hl_tcov_candles(client$candles(coin, first_bar * 1000, (last_bar + HL_TCOV_BAR_S) * 1000 - 1), coin),
        error = function(e) e
      )
      assign(coin, candles, envir = candle_store)
      if (inherits(candles, "error")) {
        return(data.frame(
          coin = coin, candle_n = NA_real_, collected = NA_real_, lost_trades_pct = NA_real_,
          lost_size_pct = NA_real_, status = "UNDECIDED",
          note = cli::ansi_strip(conditionMessage(candles)), stringsAsFactors = FALSE
        ))
      }
      hl_tcov_pair(coin, res$trades, candles, bars)
    }))
    bad <- pairs$coin[pairs$status == "FAIL"]
    if (length(bad) > 0L) {
      fail <- c(fail, sprintf("(b) more than %.1f%% lost: %s", 100 * HL_TCOV_MAX_LOSS, paste(bad, collapse = ", ")))
    }
    unsure <- pairs$coin[pairs$status == "UNDECIDED"]
    if (length(unsure) > 0L) undecided <- c(undecided, sprintf("(b) not decided: %s", paste(unsure, collapse = ", ")))
    if (all(pairs$status == "NO TRADES")) undecided <- c(undecided, "(b) no pair traded in the judged bars")
  }

  # (a2) per day: the uncovered seconds, their class, and the candle loss in the bars that hold them
  coverage_days <- NULL
  if (!is.null(pieces) && nrow(pieces) > 0L) {
    coverage_days <- do.call(rbind, lapply(sort(unique(pieces$day)), function(d) {
      pc <- pieces[pieces$day == d, , drop = FALSE]
      lost <- character()
      hit <- unique(unlist(lapply(seq_len(nrow(pc)), function(i) {
        seq(floor(pc$from[i] / HL_TCOV_BAR_S) * HL_TCOV_BAR_S, floor((pc$to[i] - 1e-6) / HL_TCOV_BAR_S) * HL_TCOV_BAR_S, by = HL_TCOV_BAR_S)
      })))
      hit <- intersect(hit, bars)
      if (length(hit) > 0L) {
        for (coin in res$coins) {
          candles <- get0(coin, envir = candle_store)
          if (!is.data.frame(candles)) next
          one <- hl_tcov_pair(coin, res$trades, candles, hit)
          if (one$status %in% c("PASS", "FAIL") && (one$lost_trades_pct > 0 || one$lost_size_pct > 0)) {
            lost <- c(lost, sprintf("%s %.3f%% of trades", coin, one$lost_trades_pct))
          }
        }
      }
      data.frame(
        day = d, uncovered_s = sum(pc$seconds), r1a_s = sum(pc$r1a), r1b_s = sum(pc$seconds - pc$r1a),
        lost = paste(lost, collapse = ", "), stringsAsFactors = FALSE
      )
    }))
    for (i in which(nzchar(coverage_days$lost))) {
      fail <- c(fail, sprintf(
        "(a2) %s: %.0f s in no connection (R1a %.0f s, R1b %.0f s) and the candles show trades lost in the bars that hold them: %s",
        coverage_days$day[i], coverage_days$uncovered_s[i], coverage_days$r1a_s[i], coverage_days$r1b_s[i], coverage_days$lost[i]
      ))
    }
  }

  # (c) live pushes
  live <- sum(res$trades$live & res$trades$coin == HL_TCOV_GATE_COIN)
  if (live < HL_TCOV_MIN_LIVE) {
    undecided <- c(undecided, sprintf(
      "(c) %d live %s pushes, at least %d needed", live, HL_TCOV_GATE_COIN, HL_TCOV_MIN_LIVE
    ))
  }
  done(pairs, list(
    slots = length(slots), slots_held = n_good, live = live, trades = nrow(res$trades),
    gaps = gaps, span_s = span_s, uncovered_s = uncovered_s, coverage_days = coverage_days,
    invocations = n_inv, unfinished_invocations = n_unfinished, invocation_days = invocation_days,
    sum_interval = !is.null(conns) && any(conns$src == "hf", na.rm = TRUE),
    dropped = sum(res$chunks$dropped[!duplicated(res$chunks[c("run_time", "invocation")], fromLast = TRUE)]),
    from = .tcov_iso(cov_start), to = .tcov_iso(cov_end)
  ))
}

# ── The real client ─────────────────────────────────────────────────
hl_tcov_client <- function(account, token) {
  db <- hl_trades_d1_connect(account, token)
  query <- db$query
  c(list(
    d1_created = function() db$created,
    d1_run_times = function(since_iso) {
      res <- query("SELECT DISTINCT run_time FROM chunks WHERE run_time >= ? ORDER BY run_time", since_iso)
      vapply(res, function(r) as.character(r$run_time), character(1))
    },
    d1_rows = function(run_times) {
      marks <- paste(rep("?", length(run_times)), collapse = ",")
      res <- query(sprintf("SELECT run_time, chunk, body FROM chunks WHERE run_time IN (%s) ORDER BY run_time, chunk", marks), run_times)
      data.frame(
        run_time = vapply(res, function(r) as.character(r$run_time), character(1)),
        chunk = vapply(res, function(r) as.integer(r$chunk), integer(1)),
        body = vapply(res, function(r) as.character(r$body), character(1)),
        stringsAsFactors = FALSE
      )
    },
    candles = function(coin, start_ms, end_ms) {
      .tdrain_json(
        httr2::req_body_json(httr2::request(HL_TCOV_INFO_URL), list(
          type = "candleSnapshot",
          req = list(coin = coin, interval = "15m", startTime = start_ms, endTime = end_ms)
        )),
        sprintf("candles of %s", coin)
      )
    }
  ), hl_book_hf_client())
}

# Whether any ledger of the last HL_TCOV_DEPLOYED_DAYS days is published.
.tcov_ever_published <- function(client, now) {
  now_s <- as.numeric(as.POSIXct(now, tz = "UTC"))
  days <- .tcov_days(now_s - (HL_TCOV_DEPLOYED_DAYS - 1L) * 86400, now_s)
  led <- hl_trades_ledgers(client, days, tempfile("hl_tcov_"), hl_trades_collector())
  if (length(led$unread) > 0L) .tcov_unreadable(led$unread[[1]])
  !is.null(led$df)
}

.tcov_main <- function(args = commandArgs(trailingOnly = TRUE), client = NULL, now = Sys.time(), env = Sys.getenv) {
  if_deployed <- "--if-deployed" %in% args
  args <- args[args != "--if-deployed"]
  if (length(args) > 1L || (length(args) == 1L && !grepl("^--hours=[0-9]+$", args))) {
    message("usage: check_hl_trades_coverage.R [--hours=24] [--if-deployed]")
    return(2L)
  }
  hours <- if (length(args) == 1L) suppressWarnings(as.integer(sub("^--hours=", "", args))) else HL_TCOV_HOURS
  if (is.na(hours) || hours < 1L || hours > HL_TCOV_MAX_HOURS) {
    message("usage: --hours must be between 1 and ", HL_TCOV_MAX_HOURS)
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
  not_deployed <- function(why) {
    message("NOT CHECKED: ", why, " (nothing deployed yet)")
    0L
  }
  res <- tryCatch({
    if (is.null(client)) client <- hl_tcov_client(val[["CF_ACCOUNT_ID"]], val[["CF_D1_API_TOKEN"]])
    if (if_deployed && length(client$d1_run_times(.tcov_iso(0))) == 0L && !.tcov_ever_published(client, now)) {
      return(not_deployed("no chunk has ever been stored"))
    }
    hl_tcov_check(client, now = now, hours = hours)
  }, hl_tcov_no_database = function(e) {
    if (if_deployed) return(structure(list(), class = "hl_tcov_absent"))
    message("INDETERMINATE: ", cli::ansi_strip(conditionMessage(e)))
    NULL
  }, error = function(e) {
    message("INDETERMINATE: ", cli::ansi_strip(conditionMessage(e)))
    NULL
  })
  if (is.null(res)) return(3L)
  if (inherits(res, "hl_tcov_absent")) return(not_deployed("the D1 database does not exist"))
  if (length(res$info) > 0L) {
    with(res$info, message(sprintf(
      "Collected %s to %s: %d trades; %d of %d slots held; %d live %s pushes; %.0f messages dropped by the Worker",
      from, to, trades, slots_held, slots, live, HL_TCOV_GATE_COIN, dropped
    )))
  }
  if (!is.null(res$info$gaps) && nrow(res$info$gaps) > 0L) {
    for (i in seq_len(nrow(res$info$gaps))) {
      message(sprintf(
        "(a2) gap in all connections: %s to %s (%.0f s)",
        .tcov_iso(res$info$gaps$from[i]), .tcov_iso(res$info$gaps$to[i]), res$info$gaps$seconds[i]
      ))
    }
  }
  if (!is.null(res$info$coverage_days)) {
    with(res$info$coverage_days, for (i in seq_along(day)) {
      message(sprintf(
        "(a2) %s: %.0f s in no connection: R1a (no invocation alive) %.0f s, R1b (invocation alive, socket down) %.0f s",
        day[i], uncovered_s[i], r1a_s[i], r1b_s[i]
      ))
    })
  }
  if (!is.null(res$info$invocation_days)) {
    with(res$info$invocation_days, for (i in seq_along(day)) {
      message(sprintf(
        "(a3) %s: %d of %d invocations never wrote a final row (%.1f%%)%s",
        day[i], unfinished[i], invocations[i], 100 * share[i], if (!judged[i]) ", part day, not judged" else ""
      ))
    })
  }
  if (isTRUE(res$info$sum_interval)) {
    message("(a2) note: a published row gives connected_s as a sum, not a span; brief reconnects may overstate the cover")
  }
  if (!is.null(res$pairs)) print(res$pairs, row.names = FALSE)
  for (m in res$fail) message("FAIL: ", m)
  for (m in res$undecided) message("INDETERMINATE: ", m)
  if (res$status == 0L) message("PASS: slots, coverage against the candles and live pushes")
  res$status
}

if (sys.nframe() == 0L) {
  quit(save = "no", status = .tcov_main())
}
