#!/usr/bin/env Rscript
# Quality gate for the bar tables the weekly job publishes (Refs #870, #1099)
#
# WHAT THIS IS
#   .github/workflows/hl-weekly.yml stages the Hyperliquid tables in hf_stage/hyperliquid and
#   publishes them in one commit. This script judges the files that ship.
#
# Subcommands (every directory is given, none is guessed):
#   gate     --dir=D [--exceptions=F]
#       Blocks. perp_daily goes through validate_perp_daily(); all eight bar tables go through
#       Q2 (duplicate keys) and Q3 (bar consistency). A bar with volume_base exactly 0 is exempt
#       from the two price-ORDER rules against open and close only (not from low <= high). A row
#       with NA in open, high, low, close or volume_base blocks (rule na_value), and so does a
#       bar dated after today (daily) or timed after now (intraday), in UTC. Rows listed in
#       data/hl_quality_exceptions.tsv are skipped for the listed rule, and counted.
#   withhold --dir=D --old-marker=F [--keep=K]
#       Removes the eight bar tables from the stage, after copying them to K when given. A
#       staged _seeded.json is kept, without the entries for bar tables that are not in the old
#       marker F (added by this run).
#   report   --dir=D
#       Never blocks: Q1 gaps, Q4 grains agree, Q5 stale prices, Q6 zero-volume bars, Q7 peg
#       outliers, Q8 trades vs bars, Q9 freshness, Q10 pre-listing bars and the count of
#       exempted untraded bars.
#       Q10 labels the zero-volume bars before a market's first traded day (from its venue's
#       daily table); Q1 and Q5 are judged without them. Q5 and Q7 are shown, not blocking: Q7
#       is one row over the listed stablecoin pairs of the three spot tables (traded bars only,
#       pairs read from the collector's worker.js). Q8 is one row: per stablecoin pair the
#       collector's ledger lists, the trades it published against spot_15m over the 7 whole UTC
#       days before the newest ledgered day (count, summed size, price inside low..high). It
#       reads the public trade and ledger files from Hugging Face (no token); a file it cannot
#       read, a missing n_trades column or no ledger is NOT RUN. The counts table also goes to
#       $GITHUB_STEP_SUMMARY.
#
# Exit status: 0 PASS (report: the checks ran) | 1 FAIL (gate only) | 2 usage |
#   3 INDETERMINATE (a table missing, unreadable, empty, or lacking a column or a key; an
#   unusable exceptions file or old marker). 1 outranks 3. 3 is never 0.

suppressPackageStartupMessages({
  library(dplyr)
  library(arrow)
  library(cli)
})

.gate_find <- function(...) {
  parts <- c(...)
  from_file <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  cands <- character()
  if (length(from_file) > 0L) {
    here_dir <- dirname(normalizePath(sub("^--file=", "", from_file[1]), mustWork = FALSE))
    cands <- c(cands, do.call(file.path, as.list(c(here_dir, "..", parts))))
  }
  cands <- c(cands, do.call(file.path, as.list(parts)))
  if (requireNamespace("here", quietly = TRUE)) cands <- c(cands, do.call(here::here, as.list(parts)))
  hit <- cands[file_test("-f", cands)]
  if (length(hit) == 0L) {
    cli::cli_abort(c("x" = "Cannot locate {.file {paste(parts, collapse = '/')}}", "i" = "tried: {.file {cands}}"))
  }
  hit[1]
}
# The seed marker's name (HL_HIST_MARKER) is the history guard's: one home.
source(.gate_find("scripts", "hl_history_guard.R"))
source(.gate_find("R", "hl_quality.R"))
source(.gate_find("R", "validate_perp_daily.R"))

# The bar tables and their grain. One home.
HL_GATE_BARS <- data.frame(
  table = c("perp_daily", "perp_hourly", "perp_15m", "perp_4h",
            "spot_daily", "spot_hourly", "spot_15m", "spot_4h"),
  grain = c("1d", "1h", "15m", "4h", "1d", "1h", "15m", "4h"),
  stringsAsFactors = FALSE
)
HL_GATE_VALUE_COLS <- c("open", "high", "low", "close", "volume_base")
HL_GATE_RULES <- c("low_above_open_or_close", "high_below_open_or_close", "low_above_high",
                   "low_not_positive", "volume_negative", "na_value", "duplicate_key",
                   "future_date")
HL_GATE_EXCEPTION_COLS <- c("table", "coin", "bar_time", "rule", "reason")
HL_GATE_EXCEPTIONS <- c("data", "hl_quality_exceptions.tsv")
HL_GATE_PRINT_MAX <- 200L   # violations listed in the log; the rest are counted
# Q8 reader limits. The window itself (HLQ_Q8_WINDOW_DAYS) is in R/hl_quality.R.
HL_GATE_Q8_LOOKBACK_DAYS <- 10L   # days back from now to find the newest ledger file
HL_GATE_Q8_REQ_TIMEOUT_S <- 60    # one request; the reader retries once
HL_GATE_Q8_TOTAL_S <- 300         # all Q8 reading; over it the row is NOT RUN
HL_GATE_Q8_BAR_COLS <- c("coin", "time", "high", "low", "volume_base", "n_trades")
HL_GATE_Q8_TRADE_COLS <- c("coin", "time", "tid", "px", "sz")

.gate_grain <- function(table) HL_GATE_BARS$grain[match(table, HL_GATE_BARS$table)]

# A bar time as it is written in the exceptions file and printed.
hl_gate_time_key <- function(x) {
  if (inherits(x, "Date")) format(x, "%Y-%m-%d") else format(x, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
}

# One bar table, only the columns `cols`. Returns list(data, why): `why` non-NULL = not decided.
hl_gate_read <- function(dir, table, cols) {
  path <- file.path(dir, paste0(table, ".parquet"))
  no <- function(why) list(data = NULL, why = paste0(table, ": ", why))
  if (!file.exists(path)) return(no("the file is missing"))
  d <- tryCatch(as.data.frame(arrow::read_parquet(path, col_select = dplyr::any_of(cols))),
                error = function(e) e)
  if (inherits(d, "error")) return(no(paste("unreadable:", conditionMessage(d))))
  miss <- setdiff(cols, names(d))
  if (length(miss) > 0L) return(no(paste("lacks column(s)", paste(miss, collapse = ", "))))
  if (nrow(d) == 0L) return(no("zero rows"))
  num <- intersect(HL_GATE_VALUE_COLS, cols)
  if (!all(vapply(d[num], is.numeric, logical(1)))) return(no("a price or volume column is not numeric"))
  tcol <- if (.gate_grain(table) == "1d") "date" else "time"
  if (!inherits(d[[tcol]], if (tcol == "date") "Date" else "POSIXct")) {
    return(no(paste0("`", tcol, "` has the wrong type")))
  }
  list(data = d, why = NULL)
}

.gate_cols <- function(table) {
  c("coin", if (.gate_grain(table) == "1d") "date" else "time", HL_GATE_VALUE_COLS)
}

# The known exceptions. Aborts on anything that is not the expected table: a mistyped line
# must not silently skip nothing.
hl_gate_exceptions <- function(path) {
  if (!file.exists(path)) cli::cli_abort(c("x" = "exceptions file {.file {path}} is missing"))
  x <- utils::read.delim(path, sep = "\t", quote = "", comment.char = "", colClasses = "character",
                         check.names = FALSE, na.strings = character())
  if (!identical(names(x), HL_GATE_EXCEPTION_COLS)) {
    cli::cli_abort(c("x" = "{.file {path}} must have the columns {.val {HL_GATE_EXCEPTION_COLS}}"))
  }
  bad <- !x$table %in% HL_GATE_BARS$table | !x$rule %in% HL_GATE_RULES | !nzchar(x$coin) |
    !nzchar(x$bar_time) | !nzchar(x$reason)
  if (any(bad)) {
    cli::cli_abort(c("x" = "{.file {path}}: unusable row{?s} {which(bad)} (unknown table or rule, or an empty field)"))
  }
  x
}

# ── gate ────────────────────────────────────────────────────────────
.gate_no_violations <- function() {
  data.frame(table = character(), market = character(), time = character(), rule = character(),
             stringsAsFactors = FALSE)
}

.gate_key <- function(market, time) paste(market, time, sep = "\r")

# One table. Returns list(violations, counts, undecided, other).
hl_gate_table <- function(dir, table, exceptions, now) {
  grain <- .gate_grain(table)
  tcol <- if (grain == "1d") "date" else "time"
  today <- as.Date(format(now, "%Y-%m-%d", tz = "UTC"))
  counts <- data.frame(table = table, rows = NA_integer_, exempted_untraded = NA_integer_,
                       na_rows = NA_integer_, excepted = NA_integer_, stringsAsFactors = FALSE)
  res <- function(violations = .gate_no_violations(), undecided = character(), other = character()) {
    list(violations = violations, counts = counts, undecided = undecided, other = other)
  }
  cols <- .gate_cols(table)
  if (table == "perp_daily") cols <- union(cols, PERP_DAILY_REQUIRED_COLS)
  got <- hl_gate_read(dir, table, cols)
  if (!is.null(got$why)) return(res(undecided = got$why))
  d <- got$data
  counts$rows <- nrow(d)
  undecided <- character()
  n_key <- sum(is.na(d$coin) | is.na(d[[tcol]]))
  if (n_key > 0L) undecided <- sprintf("%s: %d row(s) without a market or a bar time", table, n_key)
  # perp_daily keeps them: validate_perp_daily() fails a missing key (a FAIL outranks).
  full <- d
  d <- d[!is.na(d$coin) & !is.na(d[[tcol]]), , drop = FALSE]
  na_row <- which(!stats::complete.cases(d[HL_GATE_VALUE_COLS]))
  counts$na_rows <- length(na_row)

  q2 <- hl_q2_duplicates(d, grain)
  q3 <- hl_q3_bar_consistency(d, grain, exempt_untraded = TRUE)
  counts$exempted_untraded <- sum(q3$per_market$n_exempted)
  found <- function(det, rule) {
    if (is.null(det)) return(NULL)
    data.frame(table = table, market = det$market, time = hl_gate_time_key(det$time), rule = rule,
               stringsAsFactors = FALSE)
  }
  future <- if (grain == "1d") which(d$date > today) else which(d$time > now)
  flagged <- function(i, rule) {
    if (length(i) == 0L) return(NULL)
    data.frame(table = table, market = d$coin[i], time = hl_gate_time_key(d[[tcol]][i]), rule = rule,
               stringsAsFactors = FALSE)
  }
  v <- dplyr::bind_rows(
    .gate_no_violations(),
    found(q3$details, q3$details$rule),
    found(q2$details, "duplicate_key"),
    flagged(na_row, "na_value"),
    flagged(future, "future_date"))
  listed <- exceptions[exceptions$table == table, , drop = FALSE]
  is_listed <- paste(.gate_key(v$market, v$time), v$rule) %in%
    paste(.gate_key(listed$coin, listed$bar_time), listed$rule)
  counts$excepted <- sum(is_listed)
  open <- v[!is_listed, , drop = FALSE]

  other <- character()
  if (table == "perp_daily") {
    # A row whose every violation is listed is left out, so the listed exception holds here too.
    skip <- setdiff(.gate_key(v$market[is_listed], v$time[is_listed]), .gate_key(open$market, open$time))
    keep <- full[!.gate_key(full$coin, hl_gate_time_key(full$date)) %in% skip, , drop = FALSE]
    err <- tryCatch({ validate_perp_daily(keep, today = today); NULL }, error = function(e) e)
    if (!is.null(err)) {
      msg <- paste0(table, ": ", conditionMessage(err))
      if (inherits(err, "perp_daily_invalid")) other <- msg else undecided <- c(undecided, msg)
    }
  }
  res(open, undecided, other)
}

hl_gate_run <- function(dir, exceptions_path, now = Sys.time()) {
  ex <- tryCatch(hl_gate_exceptions(exceptions_path), error = function(e) e)
  if (inherits(ex, "error")) {
    return(list(status = 3L, violations = .gate_no_violations(), counts = NULL,
                undecided = conditionMessage(ex), other = character()))
  }
  per <- lapply(HL_GATE_BARS$table, function(t) {
    tryCatch(hl_gate_table(dir, t, ex, now), error = function(e) {
      list(violations = .gate_no_violations(), counts = NULL, other = character(),
           undecided = paste0(t, ": the checks could not run: ", conditionMessage(e)))
    })
  })
  violations <- dplyr::bind_rows(lapply(per, `[[`, "violations"))
  undecided <- unlist(lapply(per, `[[`, "undecided"))
  other <- unlist(lapply(per, `[[`, "other"))
  status <- if (nrow(violations) > 0L || length(other) > 0L) 1L else
    if (length(undecided) > 0L) 3L else 0L
  list(status = status, violations = violations, counts = dplyr::bind_rows(lapply(per, `[[`, "counts")),
       undecided = as.character(undecided), other = as.character(other))
}

# ── withhold ────────────────────────────────────────────────────────
# Nothing is removed unless everything needed to leave a consistent stage is readable.
hl_gate_withhold <- function(dir, old_marker, keep = NA_character_) {
  out <- function(status, why = "", removed = character(), unlisted = character()) {
    list(status = status, why = why, removed = removed, unlisted = unlisted)
  }
  if (!dir.exists(dir)) return(out(3L, paste("no stage folder:", dir)))
  read_marker <- function(path) {
    m <- jsonlite::fromJSON(path, simplifyVector = FALSE)
    if (!is.list(m$tables) || length(m$tables) == 0L) stop("it lists no tables")
    m
  }
  staged_path <- file.path(dir, HL_HIST_MARKER)
  marker <- NULL
  unlisted <- character()
  if (file.exists(staged_path)) {
    old <- tryCatch(read_marker(old_marker), error = function(e) e, warning = function(e) e)
    if (inherits(old, "condition")) return(out(3L, paste("the old marker cannot be read:", conditionMessage(old))))
    marker <- tryCatch(read_marker(staged_path), error = function(e) e, warning = function(e) e)
    if (inherits(marker, "condition")) return(out(3L, paste("the staged marker cannot be read:", conditionMessage(marker))))
    unlisted <- setdiff(intersect(HL_GATE_BARS$table, names(marker$tables)), names(old$tables))
  }
  paths <- file.path(dir, paste0(HL_GATE_BARS$table, ".parquet"))
  here_now <- paths[file.exists(paths)]
  if (!is.na(keep)) {
    dir.create(keep, recursive = TRUE, showWarnings = FALSE)
    if (!dir.exists(keep) || !all(file.copy(here_now, keep, overwrite = TRUE))) {
      return(out(3L, paste("the bar tables could not be copied to", keep)))
    }
  }
  unlink(here_now)
  if (any(file.exists(paths))) return(out(3L, "a bar table could not be removed from the stage"))
  if (length(unlisted) > 0L) {
    marker$tables[unlisted] <- NULL
    jsonlite::write_json(marker, staged_path, auto_unbox = TRUE, pretty = TRUE, na = "null", null = "null",
                         digits = NA)
  }
  out(0L, removed = basename(here_now), unlisted = unlisted)
}

# ── report ──────────────────────────────────────────────────────────
.gate_count_row <- function(check, table, result, note = "", counts = NULL) {
  n <- function(nm) if (is.null(counts)) NA_integer_ else as.integer(counts[[nm]])
  data.frame(check = check, table = table, result = result, n_markets = n("n_markets"),
             n_pass = n("n_pass"), n_fail = n("n_fail"), n_undecided = n("n_indeterminate"),
             note = note, stringsAsFactors = FALSE)
}

# The collector's worker file lists the stablecoin pairs (`COINS`, their one home). NA when it
# cannot be found, which makes the Q7 row NOT RUN; the NA carries why (the paths tried) in attr "why".
.gate_worker_js <- function() {
  tryCatch(.gate_find("cloudflare", "hl-trades-collector", "worker.js"),
           error = function(e) structure(NA_character_, why = conditionMessage(e)))
}

# Q7 for the report: the listed 1:1 stablecoin pairs, on traded bars, over the window the three
# spot tables share (from the next 00:00 UTC at or after the latest of their first bars, so a
# day is not "single grain" only because one table starts later). Aborts when it cannot run;
# the report shows that as NOT RUN.
hl_gate_q7 <- function(keep, worker_js) {
  tabs <- c("spot_15m", "spot_hourly", "spot_daily")
  miss <- setdiff(tabs, names(keep))
  if (length(miss) > 0L) {
    cli::cli_abort(c("x" = "unavailable: {paste(miss, collapse = ', ')}"))
  }
  if (!is.character(worker_js) || length(worker_js) != 1L || is.na(worker_js) ||
        !file.exists(worker_js)) {
    why <- if (is.character(worker_js)) attr(worker_js, "why") else NULL
    cli::cli_abort(c("x" = "the collector's worker file (the pair list) is unavailable",
                     if (!is.null(why)) c("i" = "{why}")))
  }
  # Sourcing defines functions and constants only (its main runs when run as a script).
  pairs <- new.env(parent = globalenv())
  source(.gate_find("scripts", "check_hl_trades_pairs.R"), local = pairs)
  coins <- pairs$hl_pairs_listed(worker_js)
  # Bar times in seconds; an NA time is not a bar of the window (never the window start).
  secs <- list(`15m` = as.numeric(keep$spot_15m$time), `1h` = as.numeric(keep$spot_hourly$time),
               `1d` = as.numeric(keep$spot_daily$date) * 86400)
  no_time <- names(secs)[vapply(secs, function(x) all(is.na(x)), logical(1))]
  if (length(no_time) > 0L) {
    cli::cli_abort(c("x" = "no usable bar time in the spot table(s) of grain: {paste(no_time, collapse = ', ')}"))
  }
  first <- vapply(secs, min, numeric(1), na.rm = TRUE)
  start <- ceiling(max(first) / 86400) * 86400
  by_grain <- list(
    `15m` = keep$spot_15m[which(secs[["15m"]] >= start), , drop = FALSE],
    `1h` = keep$spot_hourly[which(secs[["1h"]] >= start), , drop = FALSE],
    `1d` = keep$spot_daily[which(secs[["1d"]] >= start), , drop = FALSE])
  hl_q7_peg_outliers(by_grain, coins, traded_only = TRUE, max_median_dev = pairs$HL_PAIRS_NEAR)
}

# ── Q8: trades against bars ─────────────────────────────────────────
# The drain's functions and constants (the collector label from worker.js, the Hugging Face
# repo and folder names, the file path) are reused, not copied: sourced the way
# check_hl_trades_coverage.R sources it. Sourcing runs nothing: library loads, constants and
# function definitions only; every main is behind `sys.nframe() == 0L`.
hl_gate_q8_drain_env <- function() {
  env <- new.env(parent = globalenv())
  source(.gate_find("scripts", "drain_hl_trades_d1.R"), local = env)
  env
}

# The path of one day's file on Hugging Face; the file name is the collector label of worker.js.
hl_gate_q8_hf_path <- function(kind, day, drain = hl_gate_q8_drain_env()) {
  dir <- switch(kind,
                ledger = get("HL_TDRAIN_RUNS_DIR", envir = drain),
                trades = get("HL_TDRAIN_DIR", envir = drain),
                cli::cli_abort(c("x" = "unknown Q8 file kind {.val {kind}}")))
  label <- get("hl_trades_collector", envir = drain)(.gate_find("cloudflare", "hl-trades-collector", "worker.js"))
  get("hl_book_hf_path", envir = drain)(dir, day, label)
}

# reader(kind = "ledger" | "trades", day = "YYYY-MM-DD") -> data.frame, NULL when the file is
# absent (HTTP 404), or an abort for any other failure. The public dataset needs no token.
# Its own small client, not the drain's (900 s per request): `req_timeout_s` per request, one retry.
hl_gate_q8_hf_reader <- function(req_timeout_s = HL_GATE_Q8_REQ_TIMEOUT_S) {
  state <- new.env()
  function(kind, day) {
    if (is.null(state$drain)) state$drain <- hl_gate_q8_drain_env()
    rel <- hl_gate_q8_hf_path(kind, day, state$drain)
    encoded <- vapply(strsplit(rel, "/", fixed = TRUE)[[1]], utils::URLencode, character(1), reserved = TRUE)
    url <- sprintf("https://huggingface.co/datasets/%s/resolve/main/%s",
                   get("HL_DRAIN_HF_REPO", envir = state$drain), paste(encoded, collapse = "/"))
    part <- tempfile(fileext = ".parquet")
    on.exit(unlink(part), add = TRUE)
    resp <- tryCatch(
      httr2::request(url) |>
        httr2::req_timeout(req_timeout_s) |>
        httr2::req_error(is_error = function(resp) FALSE) |>
        httr2::req_retry(max_tries = 2, retry_on_failure = TRUE, backoff = function(i) 2,
                         is_transient = function(resp) httr2::resp_status(resp) %in% c(429L, 500L, 502L, 503L, 504L)) |>
        httr2::req_perform(path = part),
      error = function(e) e)
    if (inherits(resp, "error")) {
      cli::cli_abort(c("x" = "{rel}: the request failed ({conditionMessage(resp)})"))
    }
    status <- httr2::resp_status(resp)
    if (status == 404L) return(NULL)
    if (status != 200L) cli::cli_abort(c("x" = "{rel}: HTTP {status}"))
    tryCatch(as.data.frame(arrow::read_parquet(part)), error = function(e) {
      cli::cli_abort(c("x" = "{rel} is published but cannot be read: {conditionMessage(e)}"))
    })
  }
}

# Q8 for the report. The window is the HLQ_Q8_WINDOW_DAYS whole UTC days before the UTC day of the
# newest ledgered slot (that partial day is not judged); the newest ledger is found by looking
# back from `now`, newest day first. At most 1 + 7 ledger files and 7 trade files are read; a trade
# file is read only for a day that has a ledger. Aborts (the report shows NOT RUN) when it cannot
# run: bars unreadable or without n_trades, a reader failure, no ledger, or over `total_s`.
hl_gate_q8 <- function(dir, reader, now, total_s = HL_GATE_Q8_TOTAL_S,
                       clock = function() as.numeric(Sys.time())) {
  started <- clock()
  within_budget <- function() {
    if (clock() - started > total_s) {
      cli::cli_abort(c("x" = "reading the published trades ran over the time budget of {total_s} s"))
    }
  }
  bars <- hl_gate_read(dir, "spot_15m", HL_GATE_Q8_BAR_COLS)
  if (!is.null(bars$why)) cli::cli_abort(c("x" = "{bars$why}"))

  today <- as.Date(format(now, "%Y-%m-%d", tz = "UTC"))
  newest <- NULL
  for (back in 0:HL_GATE_Q8_LOOKBACK_DAYS) {
    within_budget()
    newest <- reader("ledger", format(today - back))
    if (!is.null(newest) && nrow(newest) > 0L) break
    newest <- NULL
  }
  if (is.null(newest)) {
    cli::cli_abort(c("x" = "no ledger published in the last {HL_GATE_Q8_LOOKBACK_DAYS + 1L} days"))
  }
  hl_q8_check_ledger(newest)
  last_day <- as.Date(format(max(newest$run_time), "%Y-%m-%d", tz = "UTC"))
  days <- last_day - rev(seq_len(HLQ_Q8_WINDOW_DAYS))

  ledgers <- list()
  trades <- list()
  for (day in format(days)) {
    within_budget()
    led <- reader("ledger", day)
    if (is.null(led)) next
    ledgers[[length(ledgers) + 1L]] <- as.data.frame(led)
    within_budget()
    trd <- reader("trades", day)
    if (!is.null(trd) && nrow(trd) > 0L) {
      trades[[length(trades) + 1L]] <- as.data.frame(trd)[intersect(HL_GATE_Q8_TRADE_COLS, names(trd))]
    }
  }
  if (length(ledgers) == 0L) {
    cli::cli_abort(c("x" = "no ledger published for the {HLQ_Q8_WINDOW_DAYS} whole UTC days before {last_day}"))
  }
  trades <- if (length(trades) > 0L) dplyr::bind_rows(trades) else {
    data.frame(coin = character(), time = numeric(), tid = numeric(), px = numeric(), sz = numeric(),
               stringsAsFactors = FALSE)
  }
  window <- list(start = as.POSIXct(format(days[1]), tz = "UTC"), end = as.POSIXct(format(last_day), tz = "UTC"))
  hl_q8_trades_vs_bars(bars$data, trades, as.data.frame(dplyr::bind_rows(ledgers)), window)
}

# Returns list(status, counts). Every check that cannot run is a "NOT RUN" row and status 3.
# Q10, Q5, Q7 and Q8 are shown, never blocking: only an error that stops a check makes it NOT RUN.
# `q8_reader` serves Q8's published files (see hl_gate_q8_hf_reader); tests pass a stub.
hl_gate_report <- function(dir, now = Sys.time(), worker_js = .gate_worker_js(),
                           q8_reader = hl_gate_q8_hf_reader(), q8_total_s = HL_GATE_Q8_TOTAL_S) {
  rows <- list()
  failed <- FALSE
  add <- function(row) rows[[length(rows) + 1L]] <<- row
  run <- function(check, table, expr, note) {
    r <- tryCatch(expr, error = function(e) e)
    if (inherits(r, "error")) {
      failed <<- TRUE
      add(.gate_count_row(check, table, "NOT RUN", conditionMessage(r)))
    } else {
      add(.gate_count_row(check, table, r$status, note(r), r$counts))
    }
  }
  not_run <- function(check, table, why) {
    failed <<- TRUE
    add(.gate_count_row(check, table, "NOT RUN", why))
  }
  now_s <- as.numeric(now)
  # One listing boundary per venue, from its daily table (Q10, and the exclusion before Q1, Q5).
  daily <- list(); first_traded <- list(); ft_why <- list()
  for (venue in c("perp", "spot")) {
    t <- paste0(venue, "_daily")
    daily[[t]] <- hl_gate_read(dir, t, .gate_cols(t))
    if (is.null(daily[[t]]$why)) {
      ft <- tryCatch(hl_q_first_traded_day(daily[[t]]$data), error = function(e) e)
      if (inherits(ft, "error")) ft_why[[venue]] <- conditionMessage(ft) else first_traded[[venue]] <- ft
    } else {
      ft_why[[venue]] <- daily[[t]]$why
    }
  }
  keep <- list()                         # the grains Q4 and Q7 use
  for (t in HL_GATE_BARS$table) {
    grain <- .gate_grain(t)
    got <- if (t %in% names(daily)) daily[[t]] else hl_gate_read(dir, t, .gate_cols(t))
    if (!is.null(got$why)) {
      for (ck in c("Q1 gaps", "Q10 pre-listing bars", "Q5 stale prices", "Q6 zero-volume bars",
                   "Q9 freshness", "exempted untraded bars")) {
        not_run(ck, t, got$why)
      }
      next
    }
    d <- got$data
    ft <- first_traded[[sub("_.*$", "", t)]]
    dd <- d; excl <- "pre-listing bars not excluded"
    if (is.null(ft)) {
      not_run("Q10 pre-listing bars", t,
              paste0("the daily table of this venue is unavailable: ",
                     ft_why[[sub("_.*$", "", t)]] %||% "no reason recorded"))
    } else {
      dropped <- tryCatch(hl_q_drop_prelisting(d, grain, ft), error = function(e) e)
      # Markets with no bar left after the drop vanish from Q1 and Q5; Q10 says how many.
      wholly <- 0L
      if (!inherits(dropped, "error")) {
        dd <- dropped; excl <- "pre-listing bars excluded"
        wholly <- length(setdiff(unique(d$coin), unique(dd$coin)))
      } else {
        excl <- paste0("pre-listing bars not excluded: ", conditionMessage(dropped))
      }
      run("Q10 pre-listing bars", t, hl_q10_prelisting(d, grain, ft),
          function(r) paste0(sprintf("%d bar(s) in %d market(s)", sum(r$per_market$n_prelisting),
                                     sum(r$per_market$n_prelisting > 0L)),
                             if (wholly > 0L) sprintf(", %d market(s) wholly pre-listing", wholly) else ""))
    }
    run("Q1 gaps", t, hl_q1_gaps(dd, grain),
        function(r) sprintf("%d missing bar(s); %s", sum(r$details$n_missing), excl))
    run("Q5 stale prices", t, hl_q5_stale_prices(dd, grain),
        function(r) sprintf("shown, not blocking: %d run(s) over the market's own limit; %s",
                            sum(r$details$exceeds), excl))
    run("Q6 zero-volume bars", t, hl_q6_zero_volume(d, grain),
        function(r) sprintf("%d of %d bar(s) have zero volume", sum(r$per_market$n_zero), nrow(d)))
    if (grain == "1d") {
      through <- as.Date(format(now, "%Y-%m-%d", tz = "UTC")) - 1L
      lag_max <- HLQ_FRESH_MAX_LAG_STEPS
    } else {
      step <- HLQ_STEP_SECS[[grain]]
      through <- as.POSIXct(floor(now_s / step) * step, origin = "1970-01-01", tz = "UTC")
      lag_max <- 86400 / step            # 24 hours' worth of bars
    }
    run("Q9 freshness", t, hl_q9_freshness(d, grain, through, max_lag_steps = lag_max),
        function(r) r$reason)
    ex <- tryCatch(sum(hl_q3_bar_consistency(d, grain, exempt_untraded = TRUE)$per_market$n_exempted),
                   error = function(e) e)
    if (inherits(ex, "error")) {
      not_run("exempted untraded bars", t, conditionMessage(ex))
    } else {
      add(.gate_count_row("exempted untraded bars", t, "shown", sprintf("%d bar(s)", ex)))
    }
    if (grain %in% c("15m", "1h", "1d")) {
      cols <- c("coin", if (grain == "1d") "date" else "time", "high", "volume_base",
                if (startsWith(t, "spot")) c("low", "close"))
      keep[[t]] <- d[cols]
    }
  }
  for (venue in c("perp", "spot")) {
    tabs <- paste0(venue, c("_15m", "_hourly", "_daily"))
    label <- paste(venue, "15m/1h/1d")
    miss <- setdiff(tabs, names(keep))
    if (length(miss) > 0L) {
      not_run("Q4 grains agree", label, paste("unavailable:", paste(miss, collapse = ", ")))
      next
    }
    run("Q4 grains agree", label, hl_q4_grains(keep[[tabs[1]]], keep[[tabs[2]]], keep[[tabs[3]]]),
        function(r) "counts are market x comparison")
  }
  run("Q7 peg outliers", "spot 15m/1h/1d", hl_gate_q7(keep, worker_js), function(r) {
    pm <- r$per_market
    sprintf("%d data-error day(s), %d real-depeg day(s); not judged: %d absent, %d not 1:1, %d not cross-checkable",
            sum(pm$n_problem[pm$kind == "judged"]), sum(pm$n_real_depeg_days, na.rm = TRUE),
            sum(pm$kind == "absent"), sum(pm$kind == "not_1to1"),
            sum(pm$kind == "judged" & pm$status == "INDETERMINATE"))
  })
  run("Q8 trades vs bars", "spot 15m", hl_gate_q8(dir, q8_reader, now, total_s = q8_total_s), function(r) {
    pm <- r$per_market
    sprintf("%d bar(s) compared, %d differ; shortfall %d, excess %d, no trades %d, not collected %d (the %d whole UTC days before the newest ledger)",
            sum(pm$judged), sum(pm$failed), sum(pm$shortfall), sum(pm$excess), sum(pm$no_trades),
            sum(pm$not_collected), HLQ_Q8_WINDOW_DAYS)
  })
  list(status = if (failed) 3L else 0L, counts = dplyr::bind_rows(rows))
}

hl_gate_markdown <- function(counts) {
  cell <- function(x) ifelse(is.na(x), "", gsub("[|\r\n]+", " ", as.character(x)))
  body <- do.call(paste, c(lapply(counts, cell), sep = " | "))
  c("## Hyperliquid quality report", "",
    paste0("| ", paste(names(counts), collapse = " | "), " |"),
    paste0("|", strrep("---|", ncol(counts))),
    paste0("| ", body, " |"))
}

# ── Command line ────────────────────────────────────────────────────
.gate_usage <- paste0("usage: hl_quality_gate.R gate --dir=D [--exceptions=F] | ",
                      "withhold --dir=D --old-marker=F [--keep=K] | report --dir=D")
.gate_required <- list(gate = "dir", withhold = c("dir", "old-marker"), report = "dir")
.gate_optional <- list(gate = "exceptions", withhold = "keep")

.gate_main <- function(args = commandArgs(trailingOnly = TRUE), now = Sys.time(),
                       q8_reader = hl_gate_q8_hf_reader()) {
  cmd <- if (length(args) > 0L) args[1] else ""
  opts <- args[-1]
  need <- .gate_required[[cmd]]
  if (is.null(need)) { message(.gate_usage); return(2L) }
  allowed <- c(need, .gate_optional[[cmd]])
  bad <- opts[!grepl(paste0("^--(", paste(allowed, collapse = "|"), ")=.+$"), opts)]
  get <- function(n) {
    hit <- grep(paste0("^--", n, "="), opts, value = TRUE)
    if (length(hit) == 0L) NA_character_ else sub(paste0("^--", n, "="), "", hit[1])
  }
  val <- vapply(need, get, character(1))
  if (length(bad) > 0L || anyNA(val)) {
    message(.gate_usage, "\nmissing or unknown argument(s)", if (length(bad) > 0L) paste(":", paste(bad, collapse = " ")))
    return(2L)
  }

  if (cmd == "gate") {
    ex <- get("exceptions")
    if (is.na(ex)) ex <- do.call(.gate_find, as.list(HL_GATE_EXCEPTIONS))
    r <- hl_gate_run(val[["dir"]], ex, now = now)
    if (!is.null(r$counts) && nrow(r$counts) > 0L) print(r$counts, row.names = FALSE)
    if (nrow(r$violations) > 0L) {
      cat("violations (table, market, time, rule):\n")
      print(utils::head(r$violations, HL_GATE_PRINT_MAX), row.names = FALSE)
      if (nrow(r$violations) > HL_GATE_PRINT_MAX) {
        cat("... and", nrow(r$violations) - HL_GATE_PRINT_MAX, "more\n")
      }
    }
    for (m in r$other) message("FAIL: ", m)
    for (m in r$undecided) message("INDETERMINATE: ", m)
    message(c("PASS: the bar tables may be published", "FAIL: a bar breaks a rule",
              "", "INDETERMINATE: the bar tables could not be judged")[r$status + 1L])
    return(r$status)
  }
  if (cmd == "withhold") {
    r <- hl_gate_withhold(val[["dir"]], val[["old-marker"]], keep = get("keep"))
    if (r$status != 0L) {
      message("INDETERMINATE: ", r$why)
    } else {
      cat("withheld:", paste(r$removed, collapse = ", "), "\n")
      if (length(r$unlisted) > 0L) cat("not listed in the marker:", paste(r$unlisted, collapse = ", "), "\n")
    }
    return(r$status)
  }
  # report
  r <- hl_gate_report(val[["dir"]], now, q8_reader = q8_reader)
  md <- hl_gate_markdown(r$counts)
  cat(md, sep = "\n")
  summary_file <- Sys.getenv("GITHUB_STEP_SUMMARY")
  if (nzchar(summary_file)) cat(md, file = summary_file, sep = "\n", append = TRUE)
  if (r$status != 0L) message("INDETERMINATE: a check could not run (see NOT RUN)")
  r$status
}

if (sys.nframe() == 0L) {
  quit(save = "no", status = .gate_main())
}
