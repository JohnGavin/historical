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
#       exempted untraded bars. With --out, the results file also holds Q9P (pair age), judged
#       against the exchange's own newest bar per pair, read from exchange_last_bar.parquet beside
#       --out (written by the weekly fetch; a missing or unusable record makes every pair
#       INDETERMINATE, never PASS; #1239).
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
source(.gate_find("R", "hl_quality_report.R"))
source(.gate_find("R", "hl_quality_results.R"))
source(.gate_find("R", "validate_perp_daily.R"))

# The bar tables and their grain (HL_GATE_BARS) are in R/hl_quality_report.R: one home.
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

# A separate small read for the delisted flag and the pair name (not in the report's narrow frames):
# one row per market, the newest bar's row decides (old rows carry the flag of an older run).
# Returns list(data, why); `why` non-NULL = no flag could be read for this table.
hl_gate_read_flags <- function(dir, table) {
  path <- file.path(dir, paste0(table, ".parquet"))
  no <- function(why) list(data = NULL, why = paste0(table, ": ", why))
  tcol <- if (.gate_grain(table) == "1d") "date" else "time"
  if (!file.exists(path)) return(no("the file is missing"))
  d <- tryCatch(as.data.frame(arrow::read_parquet(
    path, col_select = dplyr::any_of(c("coin", tcol, "is_delisted", "pair_name")))),
    error = function(e) e)
  if (inherits(d, "error")) return(no(paste("unreadable:", conditionMessage(d))))
  if (!"is_delisted" %in% names(d)) return(no("has no is_delisted column"))
  if (!all(c("coin", tcol) %in% names(d))) return(no("lacks coin or the bar time"))
  d <- d[!is.na(d$coin) & !is.na(d[[tcol]]), , drop = FALSE]
  d <- d[order(d$coin, d[[tcol]]), , drop = FALSE]
  d <- d[!duplicated(d$coin, fromLast = TRUE), , drop = FALSE]
  list(data = data.frame(
    market = as.character(d$coin), is_delisted = as.logical(d$is_delisted),
    pair_name = if ("pair_name" %in% names(d)) as.character(d$pair_name) else rep(NA_character_, nrow(d)),
    stringsAsFactors = FALSE), why = NULL)
}

# The exchange's own last bar per listed market and interval, as the weekly fetch saved it
# (exchange_last_bar.parquet, written by scripts/fetch_hyperliquid.R; #1239). Same shape as
# hl_gate_read_flags(): list(data, why); `why` non-NULL = the record is unusable, and the report
# then judges every pair INDETERMINATE, never PASS. Unusable: missing, unreadable, a column
# missing or of the wrong type, no rows, an `outcome` word outside HLQ_ASK_OUTCOMES, or a
# repeated (instrument_type, coin, interval). The age of a row is judged per row by
# hl_qr_apply_exchange(), not here.
HL_GATE_EXCHANGE_FILE <- "exchange_last_bar.parquet"
HL_GATE_EXCHANGE_COLS <- c("instrument_type", "dex", "coin", "interval", "is_delisted", "outcome",
                           "exchange_last", "window_start", "asked_at", "reason")
hl_gate_read_exchange <- function(dir) {
  no <- function(why) list(data = NULL, why = paste0(HL_GATE_EXCHANGE_FILE, ": ", why))
  if (is.null(dir) || !is.character(dir) || length(dir) != 1L || is.na(dir)) {
    return(list(data = NULL, why = paste0(HL_GATE_EXCHANGE_FILE, ": no folder was given")))
  }
  path <- file.path(dir, HL_GATE_EXCHANGE_FILE)
  if (!file.exists(path)) return(no("the file is missing"))
  d <- tryCatch(as.data.frame(arrow::read_parquet(path)), error = function(e) e)
  if (inherits(d, "error")) return(no(paste("unreadable:", conditionMessage(d))))
  miss <- setdiff(HL_GATE_EXCHANGE_COLS, names(d))
  if (length(miss) > 0L) return(no(paste("lacks column(s)", paste(miss, collapse = ", "))))
  if (nrow(d) == 0L) return(no("zero rows"))
  for (cn in c("exchange_last", "window_start", "asked_at")) {
    if (!inherits(d[[cn]], "POSIXct")) return(no(paste0("`", cn, "` has the wrong type")))
  }
  if (!is.logical(d$is_delisted)) return(no("`is_delisted` has the wrong type"))
  for (cn in c("instrument_type", "coin", "interval", "outcome")) {
    if (!is.character(d[[cn]]) || anyNA(d[[cn]])) return(no(paste0("`", cn, "` is not text or has a NA")))
  }
  bad <- setdiff(unique(d$outcome), HLQ_ASK_OUTCOMES)
  if (length(bad) > 0L) {
    return(no(paste0("`outcome` holds a word outside the vocabulary: ", paste(bad, collapse = ", "))))
  }
  if (anyDuplicated(d[c("instrument_type", "coin", "interval")]) > 0L) {
    return(no("a market and interval appear more than once"))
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
  # q2, q3 (their per_market), found (every violation) and listed (which are excepted) are only
  # carried out, never built here: a bug in row building must not be able to withhold the bars.
  res <- function(violations = .gate_no_violations(), undecided = character(), other = character(),
                  q2 = NULL, q3 = NULL, found = NULL, listed = NULL) {
    list(violations = violations, counts = counts, undecided = undecided, other = other,
         q2 = q2, q3 = q3, found = found, listed = listed)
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
  res(open, undecided, other, q2 = q2$per_market, q3 = q3$per_market, found = v, listed = is_listed)
}

hl_gate_run <- function(dir, exceptions_path, now = Sys.time()) {
  ex <- tryCatch(hl_gate_exceptions(exceptions_path), error = function(e) e)
  if (inherits(ex, "error")) {
    return(list(status = 3L, violations = .gate_no_violations(), counts = NULL,
                undecided = conditionMessage(ex), other = character(),
                rows = .gate_guarded_rows(function() hl_gate_rows_unusable(conditionMessage(ex)))))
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
  # The rows for the quality results file are built AFTER the status, in their own guard: an
  # error there is kept as `why` and changes nothing above.
  rows <- .gate_guarded_rows(function() hl_gate_rows(stats::setNames(per, HL_GATE_BARS$table)))
  list(status = status, violations = violations, counts = dplyr::bind_rows(lapply(per, `[[`, "counts")),
       undecided = as.character(undecided), other = as.character(other), rows = rows)
}

# The run this gate belongs to: the same id the report step reads (one home, R/hl_quality_results.R).
.gate_run_id <- function() hl_qr_run_id()

# `build` returns list(tables, markets); the result adds the run id. An error is kept as
# list(why = <message>) (it is the rows that fail, never the verdict).
.gate_guarded_rows <- function(build) {
  tryCatch(c(list(run_id = .gate_run_id()), build()), error = function(e) list(why = conditionMessage(e)))
}

# One verdict row per table and one row per market and gate check, for the quality results file.
# `per`: the per-table pieces hl_gate_table() returns, named by table. A table whose checks could
# not run (no q2) has a verdict row of INDETERMINATE (kind undecided) and no market rows.
# A market is FAIL when it has an open (not excepted) violation of the check's rules; else
# INDETERMINATE when Q2 or Q3 themselves could not decide it; else PASS.
hl_gate_rows <- function(per) {
  ids <- HLQ_CHECKS$check_id[HLQ_CHECKS$role == "gate" & grepl("market", HLQ_CHECKS$levels, fixed = TRUE)]
  mk <- list(); vd <- list()
  for (t in names(per)) {
    p <- per[[t]]
    n_open_total <- if (is.null(p$found)) 0L else sum(!p$listed)
    if (!is.null(p$q2)) {
      chk <- unname(HLQ_GATE_RULE_CHECK[p$found$rule])
      for (id in ids) {
        own <- switch(id, Q2 = p$q2, Q3 = p$q3, NULL)
        markets <- as.character(p$q2$market)
        lv <- factor(markets, levels = unique(markets))
        n_all <- as.integer(table(factor(p$found$market[chk %in% id], levels = levels(lv))))[as.integer(lv)]
        n_open <- as.integer(table(factor(p$found$market[chk %in% id & !p$listed], levels = levels(lv))))[as.integer(lv)]
        own_st <- if (is.null(own)) rep("PASS", length(markets)) else own$status[match(markets, own$market)]
        own_why <- if (is.null(own)) rep("", length(markets)) else own$reason[match(markets, own$market)]
        st <- ifelse(n_open > 0L, "FAIL", ifelse(own_st %in% "INDETERMINATE", "INDETERMINATE", "PASS"))
        why <- ifelse(n_open > 0L, sprintf("%d open violation(s)", n_open),
                      ifelse(st == "INDETERMINATE", own_why,
                             ifelse(n_all > n_open, sprintf("%d listed exception(s)", n_all - n_open), "")))
        mk[[length(mk) + 1L]] <- data.frame(
          scope = t, check_id = id, market = markets, status = st, n_open = n_open,
          n_excepted = n_all - n_open, reason = why, stringsAsFactors = FALSE)
      }
    }
    kinds <- c(rule = n_open_total > 0L, other = length(p$other) > 0L, undecided = length(p$undecided) > 0L)
    open <- if (is.null(p$found)) NULL else p$found[!p$listed, , drop = FALSE]
    parts <- c(
      if (kinds[["rule"]]) {
        by <- table(unname(HLQ_GATE_RULE_CHECK[open$rule]))
        paste0("open violations: ", paste(names(by), as.integer(by), sep = " x ", collapse = ", "))
      },
      p$other, p$undecided)
    vd[[length(vd) + 1L]] <- data.frame(
      scope = t,
      status = if (kinds[["rule"]] || kinds[["other"]]) "FAIL" else if (kinds[["undecided"]]) "INDETERMINATE" else "PASS",
      detail_class = if (any(kinds)) HLQ_GATE_REASON_KINDS[which(kinds[HLQ_GATE_REASON_KINDS])[1]] else NA_character_,
      reason = paste(parts, collapse = "; "), stringsAsFactors = FALSE)
  }
  list(tables = dplyr::bind_rows(vd),
       markets = if (length(mk) > 0L) dplyr::bind_rows(mk) else .gate_no_market_rows())
}

.gate_no_market_rows <- function() {
  data.frame(scope = character(), check_id = character(), market = character(), status = character(),
             n_open = integer(), n_excepted = integer(), reason = character(), stringsAsFactors = FALSE)
}

# The exceptions file could not be used: no table was judged, every table is INDETERMINATE.
hl_gate_rows_unusable <- function(message) {
  list(tables = data.frame(scope = HL_GATE_BARS$table, status = "INDETERMINATE", detail_class = "undecided",
                           reason = message, stringsAsFactors = FALSE),
       markets = .gate_no_market_rows())
}

# Saved as a temporary file in the same folder, then renamed. A failure is a message: the verdict
# on the bars must not depend on report plumbing (the report then shows NOT RUN).
.gate_write_rows <- function(rows, path) {
  tmp <- tempfile(pattern = "hl_gate_rows_", tmpdir = dirname(path), fileext = ".tmp")
  err <- tryCatch({
    saveRDS(rows, tmp)
    if (!isTRUE(file.rename(tmp, path))) cli::cli_abort(c("x" = "could not rename the temporary file to {.file {path}}"))
    NULL
  }, error = function(e) e, warning = function(w) w)
  if (inherits(err, "condition")) {
    unlink(tmp)
    message("the gate rows were not written: ", conditionMessage(err))
    return(invisible(FALSE))
  }
  invisible(TRUE)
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
# .gate_count_row (one row of the counts table) is in R/hl_quality_report.R.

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

# Returns list(status, counts, results). Every check that cannot run is a "NOT RUN" row and
# status 3. The checks themselves are hl_quality_report() (R/hl_quality_report.R); this reads the
# eight tables and hands Q7 and Q8 their inputs. Q10, Q5, Q7 and Q8 are shown, never blocking:
# only an error that stops a check makes it NOT RUN. `q8_reader` serves Q8's published files (see
# hl_gate_q8_hf_reader); tests pass a stub. `keep_results` also returns the per-market results.
hl_gate_report <- function(dir, now = Sys.time(), worker_js = .gate_worker_js(),
                           q8_reader = hl_gate_q8_hf_reader(), q8_total_s = HL_GATE_Q8_TOTAL_S,
                           keep_results = FALSE, exchange_dir = NULL) {
  frames <- stats::setNames(lapply(HL_GATE_BARS$table, function(t) hl_gate_read(dir, t, .gate_cols(t))),
                            HL_GATE_BARS$table)
  flags <- if (keep_results) {
    stats::setNames(lapply(HL_GATE_BARS$table, function(t) hl_gate_read_flags(dir, t)), HL_GATE_BARS$table)
  }
  exchange <- if (keep_results) hl_gate_read_exchange(exchange_dir)
  out <- hl_quality_report(frames, now,
                           q7 = function(keep) hl_gate_q7(keep, worker_js),
                           q8 = function() hl_gate_q8(dir, q8_reader, now, total_s = q8_total_s),
                           keep_results = keep_results, flags = flags, exchange = exchange)
  out$flags <- flags
  out
}

# ── Writer of the results file (here, not in R/: it writes a file, and only the job runs it) ──
# Validate, write to a temporary file in `tmp_dir` (outside the stage that is published), read it
# back and validate again, then rename it into place. At no moment does a partial or *.tmp file
# exist under the stage. If the rename fails the temporary file is deleted and this aborts: there
# is no copy fallback, because a half-copied file would be published.
hl_qr_write <- function(x, path, tmp_dir) {
  hl_qr_validate(x)
  if (!is.character(tmp_dir) || length(tmp_dir) != 1L || is.na(tmp_dir) || !dir.exists(tmp_dir)) {
    cli::cli_abort(c("x" = "the temporary folder {.file {tmp_dir}} does not exist"))
  }
  stage <- normalizePath(dirname(dirname(path)), mustWork = FALSE)
  tmp_norm <- normalizePath(tmp_dir, mustWork = FALSE)
  if (identical(tmp_norm, stage) || startsWith(tmp_norm, paste0(stage, .Platform$file.sep))) {
    cli::cli_abort(c("x" = "the temporary folder {.file {tmp_dir}} is inside the stage {.file {stage}}",
                     "i" = "a stray file in the stage would block the whole publish"))
  }
  tmp <- tempfile(tmpdir = tmp_dir, fileext = ".parquet")
  ok <- FALSE
  on.exit(if (!ok) unlink(tmp), add = TRUE)
  arrow::write_parquet(x, tmp)
  back <- hl_qr_validate(.hlq_normalise(hl_qr_reader_arrow(tmp)))
  if (!identical(nrow(back), nrow(x))) {
    cli::cli_abort(c("x" = "the file read back has {nrow(back)} row{?s}, not {nrow(x)}"))
  }
  if (!isTRUE(suppressWarnings(file.rename(tmp, path)))) {
    cli::cli_abort(c("x" = "could not move the results file into {.file {path}}",
                     "i" = "no copy fallback: a half-copied file would be published"))
  }
  ok <- TRUE
  invisible(path)
}

# The rows the gate step saved (--rows-out), or NULL when there is no file, or list(why) when it
# cannot be read: the results file then shows the gate checks as NOT RUN, never as a pass.
.gate_read_rows <- function(path) {
  if (is.na(path) || !file.exists(path)) return(NULL)
  tryCatch(readRDS(path), error = function(e) list(why = paste("unreadable:", conditionMessage(e))))
}

# The results file of the report step: build, validate, write. Aborts on any failure.
# Bar tables are read from `dir`, the other tables from the folder of `out`.
.gate_write_results <- function(r, dir, out, tmp_dir, bars, gate_rows_file, now) {
  paths <- stats::setNames(
    file.path(ifelse(HL_HIST_TABLES$table %in% HL_GATE_BARS$table, dir, dirname(out)),
              paste0(HL_HIST_TABLES$table, ".parquet")),
    HL_HIST_TABLES$table)
  when <- stats::setNames(HL_HIST_TABLES$when, HL_HIST_TABLES$table)
  x <- hl_qr_build(r, .gate_read_rows(gate_rows_file), r$flags, hl_qr_table_columns(paths, when),
                   hl_qr_meta(bars, now))
  hl_qr_write(x, out, tmp_dir)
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
.gate_usage <- paste0("usage: hl_quality_gate.R gate --dir=D [--exceptions=F] [--rows-out=F] | ",
                      "withhold --dir=D --old-marker=F [--keep=K] | report --dir=D [--gate-rows=F --out=F --tmp-dir=D --bars=published|withheld]")
.gate_required <- list(gate = "dir", withhold = c("dir", "old-marker"), report = "dir")
.gate_optional <- list(gate = c("exceptions", "rows-out"), withhold = "keep",
                       report = c("gate-rows", "out", "tmp-dir", "bars"))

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
    rows_out <- get("rows-out")
    if (!is.na(rows_out)) {
      stage <- normalizePath(val[["dir"]], mustWork = FALSE)
      target <- file.path(normalizePath(dirname(rows_out), mustWork = FALSE), basename(rows_out))
      if (startsWith(target, paste0(stage, .Platform$file.sep))) {
        message(.gate_usage, "\n--rows-out must not be inside --dir (a stray file there blocks the publish)")
        return(2L)
      }
    }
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
    if (!is.na(rows_out)) .gate_write_rows(r$rows, rows_out)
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
  bars <- get("bars"); out <- get("out"); tmp_dir <- get("tmp-dir")
  if (!is.na(bars) && !bars %in% HLQ_BARS_STATES) {
    message(.gate_usage, "\n--bars must be one of: ", paste(HLQ_BARS_STATES, collapse = ", "))
    return(2L)
  }
  if (!is.na(out) && (is.na(bars) || is.na(tmp_dir))) {
    message(.gate_usage, "\n--out needs --bars and --tmp-dir")
    return(2L)
  }
  r <- hl_gate_report(val[["dir"]], now, q8_reader = q8_reader, keep_results = !is.na(out),
                      exchange_dir = if (is.na(out)) NULL else dirname(out))
  md <- hl_gate_markdown(r$counts)
  cat(md, sep = "\n")
  summary_file <- Sys.getenv("GITHUB_STEP_SUMMARY")
  if (nzchar(summary_file)) cat(md, file = summary_file, sep = "\n", append = TRUE)
  if (r$status != 0L) message("INDETERMINATE: a check could not run (see NOT RUN)")
  if (!is.na(out)) {
    # After the table and the step summary, as without --out; one guard; never 0 on a failure.
    err <- tryCatch({
      .gate_write_results(r, val[["dir"]], out, tmp_dir, bars, get("gate-rows"), now)
      NULL
    }, error = function(e) e)
    if (inherits(err, "error")) {
      message("INDETERMINATE: the results file was not written: ", conditionMessage(err))
      return(3L)
    }
  }
  r$status
}

if (sys.nframe() == 0L) {
  quit(save = "no", status = .gate_main())
}
