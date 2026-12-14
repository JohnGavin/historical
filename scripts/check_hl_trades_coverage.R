#!/usr/bin/env Rscript
# Coverage gate of the stablecoin trade collector (cf-1t), rows read from D1 (#1167)
#
# Answers: did the Worker collect what traded? It reads the last --hours of chunks from D1,
# parses them (scripts/parse_hl_trades.R) and judges three things:
#   (a) slots: at least 99% of the 5-minute cron slots have a run whose final row says it was
#       connected 300 s or longer (all its connections together) and dropped no message.
#       Slots count from the start of the window, clipped only by the recorded
#       creation of the D1 database (plus 30 minutes for the cron to start), never by the
#       first row found. A run killed for CPU time shows here as a missing connection (the
#       kill itself is only visible on the Worker's Metrics page).
#   (b) per pair: trades and summed size collected, against the official 15-minute candles
#       (`n` and `v` of candleSnapshot, fetched now), lose at most 0.5%. Only closed bars
#       lying wholly inside the collected span (first connection to newest flush) are judged.
#       A pair with no trades is "NO TRADES", not a pass. If more was collected than a candle
#       counts, or the count falls short while the size matches exactly, `n` does not count
#       what the websocket sends: UNDECIDED.
#   (c) at least 100 @166 trades arrived as live pushes (not in a subscription snapshot).
# A server error message (a rejected subscription) is skipped, counted and FAILs the run.
# The pairs come from the row headers (their one home is the Worker's worker.js).
# Until the drain of #1167 exists, D1 holds every chunk; rows the drain deletes later would
# read as loss here, so the drain's pull request has to move this check onto drained data.
#
# Env (never printed): CF_ACCOUNT_ID, CF_D1_API_TOKEN. The database is looked up by the name
#   in cloudflare/hl-trades-collector/wrangler.toml. Candles are public.
# Usage: Rscript scripts/check_hl_trades_coverage.R [--hours=24] [--if-deployed]
#   --if-deployed (the daily scheduled run): when the D1 database does not exist, or holds no
#   chunk at all, say NOT CHECKED and exit 0; the daily health check of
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
source(.tcov_find("parse_hl_trades.R"), local = TRUE)

HL_TCOV_HOURS <- 24L
HL_TCOV_MAX_HOURS <- 336L
HL_TCOV_SLOT_S <- 300
HL_TCOV_BAR_S <- 900
HL_TCOV_RUN_END_S <- 360          # a slot is judged once its run has had time to end and flush
HL_TCOV_START_GRACE_S <- 1800     # after the database is created: cron propagation, first run
HL_TCOV_MIN_HELD_S <- 300
HL_TCOV_MIN_SLOT_SHARE <- 0.99
HL_TCOV_MAX_LOSS <- 0.005
HL_TCOV_SIZE_TOL <- 1e-9          # relative: below this the summed sizes are "the same"
HL_TCOV_SPAN_SLACK_H <- 1         # hours short of --hours that are still judged
HL_TCOV_GATE_COIN <- "@166"       # the pair the gate counts live pushes of (plan of #1167)
HL_TCOV_MIN_LIVE <- 100L
HL_TCOV_ROW_SLOTS <- 12L          # run_times per D1 read
HL_TCOV_WRANGLER <- file.path("cloudflare", "hl-trades-collector", "wrangler.toml")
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

# `client` is list(d1_created() -> epoch seconds the database was created,
# d1_run_times(since_iso) -> character, d1_rows(run_times) ->
# data.frame(run_time, chunk, body), candles(coin, start_ms, end_ms) -> parsed JSON).
# Returns list(status (0, 1, 3), fail, undecided (messages), pairs, info).
hl_tcov_check <- function(client, now = Sys.time(), hours = HL_TCOV_HOURS) {
  now_s <- as.numeric(as.POSIXct(now, tz = "UTC"))
  since <- floor((now_s - hours * 3600) / HL_TCOV_SLOT_S) * HL_TCOV_SLOT_S
  fail <- character()
  undecided <- character()
  done <- function(pairs = NULL, info = list()) {
    status <- if (length(fail) > 0L) 1L else if (length(undecided) > 0L) 3L else 0L
    list(status = status, fail = fail, undecided = undecided, pairs = pairs, info = info)
  }

  created <- client$d1_created()
  if (length(created) != 1L || !is.finite(created)) .tcov_unreadable("the creation time of the database is unreadable")
  run_times <- client$d1_run_times(.tcov_iso(since))
  if (length(run_times) == 0L) {
    fail <- "no chunk in the window: the collector wrote nothing"
    return(done())
  }
  groups <- split(run_times, ceiling(seq_along(run_times) / HL_TCOV_ROW_SLOTS))
  rows <- do.call(rbind, lapply(groups, client$d1_rows))
  res <- hl_trades_rows(rows)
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
  opened <- if (is.null(conns)) numeric() else conns$opened[!is.na(conns$opened)]
  if (length(opened) == 0L) {
    fail <- c(fail, "no websocket connection in the window")
    return(done())
  }
  cov_start <- min(opened)
  cov_end <- min(max(res$chunks$flushed_at), now_s)

  # (a) slots
  first_slot <- ceiling(max(since, created + HL_TCOV_START_GRACE_S) / HL_TCOV_SLOT_S) * HL_TCOV_SLOT_S
  last_slot <- floor((now_s - HL_TCOV_RUN_END_S) / HL_TCOV_SLOT_S) * HL_TCOV_SLOT_S
  slots <- if (last_slot >= first_slot) seq(first_slot, last_slot, by = HL_TCOV_SLOT_S) else numeric()
  runs <- res$chunks
  good <- hl_trades_time(runs$run_time[runs$final & runs$connected_s >= HL_TCOV_MIN_HELD_S & runs$dropped == 0])
  n_good <- sum(slots %in% good)
  share <- if (length(slots) > 0L) n_good / length(slots) else NA_real_
  span_h <- length(slots) * HL_TCOV_SLOT_S / 3600
  if (span_h < hours - HL_TCOV_SPAN_SLACK_H) {
    undecided <- c(undecided, sprintf("only %.1f h collected of the %d h asked for", span_h, as.integer(hours)))
  }
  if (!is.na(share) && share < HL_TCOV_MIN_SLOT_SHARE) {
    fail <- c(fail, sprintf(
      "(a) %d of %d slots (%.1f%%) were connected %d s or longer and dropped nothing; at least %.0f%% needed",
      n_good, length(slots), 100 * share, HL_TCOV_MIN_HELD_S, 100 * HL_TCOV_MIN_SLOT_SHARE
    ))
  }

  # (b) pairs against candles
  first_bar <- ceiling(cov_start / HL_TCOV_BAR_S) * HL_TCOV_BAR_S
  last_bar <- floor(cov_end / HL_TCOV_BAR_S) * HL_TCOV_BAR_S - HL_TCOV_BAR_S
  pairs <- NULL
  if (last_bar < first_bar) {
    undecided <- c(undecided, "no closed 15-minute bar lies inside the collected span")
  } else {
    bars <- seq(first_bar, last_bar, by = HL_TCOV_BAR_S)
    pairs <- do.call(rbind, lapply(res$coins, function(coin) {
      candles <- tryCatch(
        hl_tcov_candles(client$candles(coin, first_bar * 1000, (last_bar + HL_TCOV_BAR_S) * 1000 - 1), coin),
        error = function(e) e
      )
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

  # (c) live pushes
  live <- sum(res$trades$live & res$trades$coin == HL_TCOV_GATE_COIN)
  if (live < HL_TCOV_MIN_LIVE) {
    undecided <- c(undecided, sprintf(
      "(c) %d live %s pushes, at least %d needed", live, HL_TCOV_GATE_COIN, HL_TCOV_MIN_LIVE
    ))
  }
  done(pairs, list(
    slots = length(slots), slots_held = n_good, live = live, trades = nrow(res$trades),
    dropped = sum(res$chunks$dropped[!duplicated(res$chunks[c("run_time", "invocation")], fromLast = TRUE)]),
    from = .tcov_iso(cov_start), to = .tcov_iso(cov_end)
  ))
}

# ── The real client ─────────────────────────────────────────────────
.tcov_json <- function(req, what) {
  resp <- tryCatch(
    req |>
      httr2::req_timeout(120) |>
      httr2::req_error(is_error = function(resp) FALSE) |>
      httr2::req_retry(max_tries = 4, retry_on_failure = TRUE, is_transient = function(resp) {
        httr2::resp_status(resp) %in% c(429L, 500L, 502L, 503L, 504L)
      }) |>
      httr2::req_perform(),
    error = function(e) .tcov_unreadable(sprintf("%s: the request failed", what))
  )
  if (httr2::resp_status(resp) != 200L) {
    .tcov_unreadable(sprintf("%s: HTTP %d", what, httr2::resp_status(resp)))
  }
  tryCatch(httr2::resp_body_json(resp), error = function(e) .tcov_unreadable(sprintf("%s: the reply is not JSON", what)))
}

hl_tcov_client <- function(account, token, wrangler = .tcov_find(HL_TCOV_WRANGLER)) {
  line <- grep("^database_name *=", readLines(wrangler, warn = FALSE), value = TRUE)
  db_name <- if (length(line) == 1L) sub('^database_name *= *"([A-Za-z0-9_-]+)".*$', "\\1", line) else ""
  if (!grepl("^[A-Za-z0-9_-]+$", db_name)) .tcov_unreadable("no database_name in wrangler.toml")
  base <- sprintf("https://api.cloudflare.com/client/v4/accounts/%s/d1/database", account)
  auth <- function(url) httr2::req_auth_bearer_token(httr2::request(url), token)
  found <- .tcov_json(httr2::req_url_query(auth(base), name = db_name, per_page = 100), "D1 database list")
  if (!isTRUE(found$success)) .tcov_unreadable("D1 database list: success is not true")
  hit <- Filter(function(d) identical(d$name, db_name), found$result)
  if (length(hit) == 0L) {
    cli::cli_abort(c("x" = "the D1 database {db_name} does not exist"), class = c("hl_tcov_no_database", "hl_tcov_unreadable"))
  }
  if (length(hit) != 1L) .tcov_unreadable(sprintf("the D1 database %s was not found exactly once", db_name))
  url <- sprintf("%s/%s/query", base, hit[[1]]$uuid)
  query <- function(sql, params) {
    body <- .tcov_json(httr2::req_body_json(auth(url), list(sql = sql, params = as.list(params))), "D1 query")
    if (!isTRUE(body$success) || !isTRUE(body$result[[1]]$success)) .tcov_unreadable("D1 query: success is not true")
    body$result[[1]]$results
  }
  # created_at of the database, e.g. 2026-12-13T12:00:00.000Z
  created_at <- hit[[1]]$created_at
  created <- if (.trades_is_string(created_at)) hl_trades_time(substr(created_at, 1L, 19L)) else NA_real_
  list(
    d1_created = function() created,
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
      .tcov_json(
        httr2::req_body_json(httr2::request(HL_TCOV_INFO_URL), list(
          type = "candleSnapshot",
          req = list(coin = coin, interval = "15m", startTime = start_ms, endTime = end_ms)
        )),
        sprintf("candles of %s", coin)
      )
    }
  )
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
    if (if_deployed && length(client$d1_run_times(.tcov_iso(0))) == 0L) {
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
  if (!is.null(res$pairs)) print(res$pairs, row.names = FALSE)
  for (m in res$fail) message("FAIL: ", m)
  for (m in res$undecided) message("INDETERMINATE: ", m)
  if (res$status == 0L) message("PASS: slots, coverage against the candles and live pushes")
  res$status
}

if (sys.nframe() == 0L) {
  quit(save = "no", status = .tcov_main())
}
