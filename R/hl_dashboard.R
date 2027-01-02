# The data behind the Hyperliquid stablecoin page, docs/hyperliquid-data.qmd (Refs #1099).
# Pure functions: each takes data frames or file paths and returns a data frame or a list; only
# hl_dash_write() writes. They are called by the targets of R/hl_dashboard/_targets.R, run by
# scripts/hl_dashboard_build.R (by .github/workflows/hl-dashboard.yml after the weekly run).
# Needs R/hl_quality.R, R/hl_quality_report.R and R/hl_quality_results.R sourced first (the peg,
# the check list and the results file's reader). Runs with arrow, dplyr, jsonlite and cli only.
#
# What it shows. The members are the pairs of the trade collector's COINS list (its one home is
# cloudflare/hl-trades-collector/worker.js) whose Q7 market row in the quality results is PASS or
# FAIL: a judged 1:1 stablecoin pair. The other COINS pairs are listed as "collected, not judged"
# with Q7's own reason and are kept out of every peg number. Nothing here recomputes a quality
# check: the Quality, Depeg days and Schema tabs reshape rows the weekly run stored.
# The published files are JSON plus manifest.json (name, rows, bytes, sha256); the page reads only
# what the manifest lists. The list of files has one home: hl_dash_write() and what the targets
# hand it.

HL_DASH_HF_DIR <- "hyperliquid/dashboard/stablecoins"
HL_DASH_SCHEMA_VERSION <- 1L
HL_DASH_DEFAULT_WINDOW_MONTHS <- 3
HL_DASH_SUMMARY_DAYS <- 90            # the window of the per-pair summary numbers
HL_DASH_MAX_FILE_BYTES <- 5e6         # above this a file is reported as a fact (option C revisit), not failed
HL_DASH_GRAINS <- c("1d", "1h", "15m")
# The widest window (days) still drawn at a finer grain; wider windows draw the next coarser grain.
HL_DASH_GRAIN_MAX_SPAN_DAYS <- c(`1d` = Inf, `1h` = 120, `15m` = 21)
HL_DASH_PEG_CLIP_BPS <- 300           # the peg chart's vertical range; points beyond it are marked
HL_DASH_STATUS_ORDER <- c("FAIL", "INDETERMINATE", "NOT RUN", "shown", "PASS")
HL_DASH_SCHEMA_TABLES <- c("spot_daily", "spot_hourly", "spot_15m", "spot_trades")
HL_DASH_REQUIRED_FILES <- c("facts.json", "members.json", "peg_summary.json", "grain_windows.json",
                            "quality.json", "depeg_days.json", "schema.json", "hover.json")

# Plain-English help per check id (the Quality tab's hover text). Keyed by HLQ_CHECKS$check_id;
# a test asserts the two lists have the same ids, so a new check cannot be shown without help.
HL_DASH_CHECK_HELP <- c(
  Q1 = "Gaps: bars missing between the first and the last bar of the market.",
  Q2 = "Duplicates: two bars for the same market and time.",
  Q3 = "Bar consistency: high at least the open and close, low at most them, volume not negative.",
  G_NA = "Missing values in a price or volume column of a bar that should have them.",
  G_FUTURE = "Future-dated bars: a bar that opens after the time of the run.",
  GATE = "The gate's verdict for the table: a failing gate withholds the bar tables from publishing.",
  Q4 = "Grains agree: the daily, hourly and 15-minute bars of one market tell the same story.",
  Q5 = "Stale prices: the close did not change for longer than the market's own usual run.",
  Q6 = "Zero-volume bars: the share of bars with no volume.",
  Q7 = "Peg outliers: days with a bar further from the peg than the limit; every grain agreeing is a real depeg, one grain only is a data error.",
  Q8 = "Trades against bars: the collected trades compared with each 15-minute bar's trade count.",
  Q9 = "Freshness: how far the last bar trails the time the data runs to.",
  Q9P = "Pair age: how long ago the pair's last bar was, and whether it is quiet or behind.",
  Q10 = "Pre-listing bars: bars before the pair's first traded day.",
  EXU = "Untraded bars that the exceptions file lets through the gate."
)
HL_DASH_TERMS <- c(
  bps = "Basis point: one hundredth of one percent. 50 bps is 0.5% away from the peg.",
  peg = "The price a stablecoin aims to hold: 1.00 in its quote token.",
  proxy = "A stand-in measure. The high-low range of a 15-minute bar is not a quoted spread; it shows how far the price moved inside the bar.",
  estimate = "Volume here is base-token volume times the closing price. The true value sums size times price over every trade, which a bar does not carry.",
  indeterminate = "A check has three outcomes: pass, fail, or could not decide. INDETERMINATE is the third, and its reason says why.",
  usdc = "USDC: a stablecoin pegged to one US dollar, the quote token of most of these pairs."
)

.hld_abort <- function(msg, class = "hl_dash_error", ...) {
  cli::cli_abort(c("x" = msg, ...), class = class, .envir = parent.frame())
}

# The file-name key of a market id: "@150" -> "150". Aborts when two ids collide.
hl_dash_key <- function(id) {
  k <- gsub("^_+|_+$", "", gsub("[^A-Za-z0-9]+", "_", id))
  if (anyNA(k) || any(!nzchar(k)) || anyDuplicated(k) > 0L) {
    .hld_abort("market ids do not map to distinct, non-empty file-name keys")
  }
  k
}

# ── Members ────────────────────────────────────────────────────────────────────────────────────
# The collector's pair list, read by the function that checks it weekly (its source script is
# sourced into its own environment: sourcing defines functions and constants only).
hl_dash_coins <- function(worker_js, pairs_script) {
  env <- new.env(parent = globalenv())
  source(pairs_script, local = env)
  env$hl_pairs_listed(worker_js)
}

# `coins`: the collector's pairs. `qr`: the validated quality results. One row per coin: the Q7
# status and reason, the pair name, and `judged` (status PASS or FAIL). A coin with no Q7 row is
# "no result", never judged. Aborts on an empty list.
hl_dash_members <- function(coins, qr) {
  if (!is.character(coins) || length(coins) == 0L) {
    .hld_abort("the collector's pair list is empty: the page has no member to show")
  }
  q7 <- qr[qr$row_kind == "check" & qr$check_id %in% "Q7" & qr$level %in% "market", , drop = FALSE]
  name_of <- function(id) {
    n <- unique(stats::na.omit(qr$pair_name[qr$market %in% id & !is.na(qr$pair_name) & qr$pair_name != id]))
    if (length(n) > 0L) n[[1L]] else id
  }
  rows <- lapply(coins, function(id) {
    r <- q7[q7$market %in% id, , drop = FALSE]
    st <- if (nrow(r) > 0L) r$status[[1L]] else "no result"
    data.frame(id = id, pair = name_of(id), status = st,
               reason = if (nrow(r) > 0L && !is.na(r$reason[[1L]])) r$reason[[1L]] else "Q7 has no row for this market",
               judged = st %in% c("PASS", "FAIL"), stringsAsFactors = FALSE)
  })
  m <- do.call(rbind, rows)
  dd <- qr[qr$row_kind == "depeg_day", , drop = FALSE]
  m$n_depeg_real <- vapply(m$id, function(i) sum(dd$market %in% i & dd$detail_class %in% "real_depeg"), numeric(1))
  m$n_depeg_error <- vapply(m$id, function(i) sum(dd$market %in% i & !dd$detail_class %in% "real_depeg"), numeric(1))
  m
}

# ── Bars ───────────────────────────────────────────────────────────────────────────────────────
# One spot bar table, `coins` only. Returns coin, t (Date for 1d, else POSIXct UTC), high, low,
# close, volume_base, n_trades, traded, sorted, one row per (coin, t). Aborts on a missing file or
# column, or a duplicate key: the weekly run's Q1-Q3 are not re-run here, but a page must not be
# drawn from a table it cannot read.
hl_dash_bars <- function(path, coins, grain) {
  if (!grain %in% HL_DASH_GRAINS) .hld_abort("unknown grain {.val {grain}}")
  if (!file.exists(path)) .hld_abort("the bar file {.file {path}} is missing")
  tcol <- if (grain == "1d") "date" else "time"
  want <- c("coin", tcol, "high", "low", "close", "volume_base", "n_trades", "traded")
  d <- tryCatch(as.data.frame(arrow::read_parquet(path, col_select = dplyr::any_of(want))),
                error = function(e) .hld_abort("{.file {path}} cannot be read: {conditionMessage(e)}"))
  lost <- setdiff(want, names(d))
  if (length(lost) > 0L) .hld_abort("{.file {path}} lacks column{?s} {.field {lost}}")
  d <- d[d$coin %in% coins, , drop = FALSE]
  names(d)[names(d) == tcol] <- "t"
  ok_t <- if (grain == "1d") inherits(d$t, "Date") else inherits(d$t, "POSIXct")
  if (!ok_t) .hld_abort("{.file {path}}: the time column has the wrong type")
  if (!all(vapply(d[c("high", "low", "close", "volume_base", "n_trades")], is.numeric, logical(1)))) {
    .hld_abort("{.file {path}}: a price, volume or count column is not numeric")
  }
  if (anyNA(d$coin) || anyNA(d$t)) .hld_abort("{.file {path}} has a missing coin or time")
  if (anyDuplicated(d[c("coin", "t")]) > 0L) .hld_abort("{.file {path}} has a duplicate (coin, time) bar")
  d <- d[order(d$coin, d$t), , drop = FALSE]
  if (grain != "1d") attr(d$t, "tzone") <- "UTC"
  rownames(d) <- NULL
  d
}

# Distance from the peg, in basis points, of each bar. Only traded bars carry a distance (an
# untraded bar's price is the last one, not a trade's), so the others are NA, never 0.
#   dev_close_bps = 1e4 * (close - peg); dev_max_bps = 1e4 * (high - peg) or 1e4 * (low - peg),
#   whichever is further from the peg, WITH its sign (a downward depeg stays below the peg; take
#   abs() to compare it with the limit); vol_est_quote = volume_base * close, an ESTIMATE;
#   range_bps = 1e4 * (high - low) / close.
hl_dash_peg <- function(bars, grain, peg = HLQ_PEG) {
  if (!grain %in% HL_DASH_GRAINS) .hld_abort("unknown grain {.val {grain}}")
  tr <- !is.na(bars$traded) & bars$traded
  na_if <- function(v) ifelse(tr, v, NA_real_)
  up <- bars$high - peg
  down <- bars$low - peg
  worst <- ifelse(abs(up) >= abs(down), up, down)     # the side further from the peg, sign kept
  data.frame(
    coin = bars$coin, t = bars$t,
    dev_close_bps = na_if(1e4 * (bars$close - peg)),
    dev_max_bps = na_if(1e4 * worst),
    traded = tr,
    vol_est_quote = na_if(bars$volume_base * bars$close),
    range_bps = na_if(1e4 * (bars$high - bars$low) / bars$close),
    stringsAsFactors = FALSE)
}

.hld_time_chr <- function(t) {
  if (inherits(t, "Date")) format(t, "%Y-%m-%d") else format(t, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
}

# Per pair and grain: where the grain starts and ends and how many bars it has. The page swaps to
# a finer grain only for a window that starts inside its range and is narrower than its span.
# `peg_by_grain`: named list (names = HL_DASH_GRAINS) of hl_dash_peg() frames.
hl_dash_grain_windows <- function(peg_by_grain, ids) {
  finite <- function(x) ifelse(is.finite(x), x, NA_real_)
  rows <- lapply(ids, function(i) {
    g <- lapply(names(peg_by_grain), function(gr) {
      p <- peg_by_grain[[gr]]
      p <- p[p$coin == i, , drop = FALSE]
      list(grain = gr, start = if (nrow(p) > 0L) .hld_time_chr(min(p$t)) else NA_character_,
           end = if (nrow(p) > 0L) .hld_time_chr(max(p$t)) else NA_character_,
           n = nrow(p), max_span_days = unname(finite(HL_DASH_GRAIN_MAX_SPAN_DAYS[[gr]])))
    })
    list(id = i, grains = g)
  })
  list(max_span_days = as.list(finite(HL_DASH_GRAIN_MAX_SPAN_DAYS)),
       pairs = rows)
}

# The per-pair Metric | Value numbers. `peg_1d`, `peg_15m`: hl_dash_peg() frames; `data_through`: a
# Date. The finest grain is the finest one with bars for the pair.
hl_dash_peg_summary <- function(peg_1d, peg_15m, peg_1h, ids, data_through,
                                limit_bps = HLQ_PEG_LIMIT_BPS, days = HL_DASH_SUMMARY_DAYS) {
  since <- data_through - days
  rows <- lapply(ids, function(i) {
    d <- peg_1d[peg_1d$coin == i & peg_1d$traded, , drop = FALSE]
    y <- d[d$t > since, , drop = FALSE]
    q <- function(v, p) if (length(v) > 0L) unname(stats::quantile(v, p, na.rm = TRUE)) else NA_real_
    f15 <- peg_15m[peg_15m$coin == i, , drop = FALSE]
    f1h <- peg_1h[peg_1h$coin == i, , drop = FALSE]
    fine <- if (nrow(f15) > 0L) list("15m", min(f15$t)) else if (nrow(f1h) > 0L) list("1h", min(f1h$t)) else list("1d", if (nrow(d) > 0L) min(d$t) else NA)
    l15 <- f15[f15$traded & as.Date(f15$t) > since, , drop = FALSE]
    list(id = i,
         med_dev_bps = if (nrow(y) > 0L) round(stats::median(abs(y$dev_close_bps)), 2) else NA_real_,
         p99_dev_bps = round(q(abs(y$dev_close_bps), 0.99), 2),
         share_out = if (nrow(d) > 0L) round(mean(abs(d$dev_max_bps) > limit_bps), 4) else NA_real_,   # every traded day, whole history
         first_bar = if (nrow(d) > 0L) .hld_time_chr(min(d$t)) else NA_character_,
         last_bar = if (nrow(d) > 0L) .hld_time_chr(max(d$t)) else NA_character_,
         n_traded_days = nrow(d),
         finest_grain = fine[[1L]], finest_start = if (is.na(fine[[2L]])) NA_character_ else .hld_time_chr(as.Date(fine[[2L]])),
         vol_est_recent = if (nrow(y) > 0L) round(sum(y$vol_est_quote, na.rm = TRUE)) else NA_real_,
         vol_est_median_day = if (nrow(d) > 0L) round(stats::median(d$vol_est_quote, na.rm = TRUE)) else NA_real_,
         liq_med_bps = if (nrow(l15) > 0L) round(stats::median(l15$range_bps, na.rm = TRUE), 2) else NA_real_)
  })
  rows
}

# Daily median and 90th percentile of the traded 15-minute bars' high-low range: the liquidity proxy.
hl_dash_liquidity <- function(peg_15m, id) {
  p <- peg_15m[peg_15m$coin == id & peg_15m$traded & !is.na(peg_15m$range_bps), , drop = FALSE]
  if (nrow(p) == 0L) return(list(id = id, t = character(), med = numeric(), p90 = numeric(), n = integer()))
  day <- as.Date(p$t)
  ag <- stats::aggregate(p$range_bps, list(day = day), function(v) c(med = stats::median(v), p90 = unname(stats::quantile(v, 0.9)), n = length(v)))
  m <- ag$x
  list(id = id, t = .hld_arr(format(ag$day, "%Y-%m-%d")), med = .hld_arr(round(m[, "med"], 2)),
       p90 = .hld_arr(round(m[, "p90"], 2)), n = .hld_arr(as.integer(m[, "n"])))
}

# ── Quality, depeg days, schema ────────────────────────────────────────────────────────────────
# The check rows of the judged members, worst first (FAIL, INDETERMINATE, NOT RUN, shown, PASS):
# their market-level rows (`level` "market", `id` the market) and the table-level rows of the spot
# tables (`level` "table", `id` ""), which hold for every pair: a failing gate, a NOT RUN, Q9's
# freshness. A table-level row is kept only when its check has NO market-level row on that table:
# where it has, the table row is the worst status across ALL markets, so one market's failure would
# show on every pair (the page draws the kept rows apart, as whole-table checks).
# A status outside the list sorts before FAIL, so an unknown word is never hidden.
hl_dash_quality <- function(qr, ids) {
  own <- qr$level %in% "market" & qr$market %in% ids
  mkt_key <- unique(paste(qr$check_id[qr$row_kind %in% "check" & qr$level %in% "market"],
                          qr$scope[qr$row_kind %in% "check" & qr$level %in% "market"]))
  tbl <- qr$level %in% "table" & qr$market_type %in% "spot" & !(paste(qr$check_id, qr$scope) %in% mkt_key)
  x <- qr[qr$row_kind == "check" & (own | tbl) & !is.na(qr$status), , drop = FALSE]
  if (nrow(x) == 0L) {
    return(data.frame(id = character(), level = character(), check = character(), role = character(),
                      scope = character(), grain = character(), comparison = character(), status = character(),
                      n_problem = integer(), reason = character(), stringsAsFactors = FALSE))
  }
  rank <- match(x$status, HL_DASH_STATUS_ORDER)
  rank[is.na(rank)] <- 0L
  mk <- ifelse(is.na(x$market), "", x$market)
  x <- x[order(rank, mk, x$check_id, x$scope, x$comparison, na.last = TRUE), , drop = FALSE]
  data.frame(id = ifelse(is.na(x$market), "", x$market), level = x$level, check = x$check_id, role = x$role,
             scope = x$scope, grain = x$grain,
             comparison = ifelse(is.na(x$comparison), "", x$comparison), status = x$status,
             n_problem = x$n_problem, reason = ifelse(is.na(x$reason), "", x$reason),
             stringsAsFactors = FALSE)
}

# Q7's days more than the limit from the peg, of the judged members, worst first.
hl_dash_depeg_days <- function(qr, ids) {
  x <- qr[qr$row_kind == "depeg_day" & qr$market %in% ids, , drop = FALSE]
  x <- x[order(-x$value, x$market, x$day), , drop = FALSE]
  data.frame(id = x$market, day = format(x$day, "%Y-%m-%d"), grains = x$grains_out,
             max_dev_bps = round(x$value, 2), class = x$detail_class, stringsAsFactors = FALSE)
}

# One row per column of each table the page draws on, with its share of missing values. The bar
# tables come from the quality results' table_column rows; `trades_schema` (hl_dash_trades_schema())
# supplies spot_trades. A table whose file could not be read keeps its one row with the reason.
hl_dash_schema <- function(qr, trades_schema) {
  tc <- qr[qr$row_kind == "table_column" & qr$scope %in% setdiff(HL_DASH_SCHEMA_TABLES, "spot_trades"), , drop = FALSE]
  pick <- function(x) data.frame(
    table = x$scope, position = x$column_position, column = x$column_name, type = x$column_type,
    n_rows = x$n_rows, first_bar = ifelse(is.na(x$first_bar), NA_character_, format(x$first_bar, "%Y-%m-%d")),
    last_bar = ifelse(is.na(x$last_bar), NA_character_, format(x$last_bar, "%Y-%m-%d")),
    n_null = x$value, reason = ifelse(is.na(x$reason), "", x$reason), stringsAsFactors = FALSE)
  out <- rbind(pick(tc), pick(trades_schema))
  out$share_missing <- ifelse(!is.na(out$n_rows) & out$n_rows > 0, out$n_null / out$n_rows, NA_real_)
  rownames(out) <- NULL
  out
}

# ── Trades ─────────────────────────────────────────────────────────────────────────────────────
# `files`: the day files hyperliquid/spot_trades/date=YYYY-MM-DD/*.parquet. Returns
# list(data, types): every row of every file, and the arrow type name of each column. Aborts when
# a file cannot be read or the columns differ between files.
hl_dash_trades_read <- function(files) {
  if (length(files) == 0L) {
    return(list(data = data.frame(coin = character(), time = numeric(), tid = numeric(), px = numeric(),
                                  sz = numeric(), side = character(), stringsAsFactors = FALSE),
                types = c(coin = "string", time = "double", tid = "double", px = "double", sz = "double", side = "string"),
                days = as.Date(character())))
  }
  parts <- lapply(files, function(f) {
    tab <- tryCatch(arrow::read_parquet(f, as_data_frame = FALSE),
                    error = function(e) .hld_abort("{.file {f}} cannot be read: {conditionMessage(e)}"))
    list(data = as.data.frame(tab), types = vapply(tab$schema$fields, function(fl) fl$type$ToString(), character(1)),
         names = names(tab))
  })
  nm <- parts[[1L]]$names
  if (!all(vapply(parts, function(p) identical(p$names, nm), logical(1)))) {
    .hld_abort("the trade day files do not all have the same columns")
  }
  days <- as.Date(sub("^.*date=([0-9]{4}-[0-9]{2}-[0-9]{2}).*$", "\\1", files))
  list(data = dplyr::bind_rows(lapply(parts, `[[`, "data")),
       types = stats::setNames(parts[[1L]]$types, nm), days = days)
}

# The schema rows of spot_trades, in the shape hl_qr_table_columns() uses, so hl_dash_schema() can
# bind them to the bar tables'. First and last bar = first and last day file.
hl_dash_trades_schema <- function(trades) {
  d <- trades$data
  nms <- names(trades$types)
  days <- trades$days
  first <- last <- as.POSIXct(NA_real_, origin = "1970-01-01", tz = "UTC")
  if (length(days) > 0L) {
    first <- as.POSIXct(format(min(days)), tz = "UTC")
    last <- as.POSIXct(format(max(days)), tz = "UTC")
  }
  data.frame(scope = "spot_trades", column_position = seq_along(nms), column_name = nms,
             column_type = unname(trades$types), n_rows = nrow(d), first_bar = first, last_bar = last,
             value = vapply(nms, function(n) sum(is.na(d[[n]])), numeric(1)),
             reason = NA_character_, stringsAsFactors = FALSE)
}

# The ledger of the collector (one row per stored chunk; spot_trades_runs/date=*/*.parquet).
hl_dash_ledger_read <- function(files) {
  if (length(files) == 0L) .hld_abort("no ledger file: the collector's coverage is unknown")
  l <- dplyr::bind_rows(lapply(files, function(f) {
    tryCatch(as.data.frame(arrow::read_parquet(f, col_select = dplyr::any_of(c("run_time", "final", "dropped", "coins")))),
             error = function(e) .hld_abort("{.file {f}} cannot be read: {conditionMessage(e)}"))
  }))
  hl_q8_check_ledger(l)
  l
}

# When the collector's coverage of each pair starts: the time of its first good slot (the rule of
# Q8, hl_q8_good_slots). A pair with no good slot is absent from the result, never dated.
hl_dash_collection_start <- function(ledger) {
  g <- hl_q8_good_slots(ledger)
  if (nrow(g) == 0L) return(stats::setNames(as.POSIXct(character(), tz = "UTC"), character()))
  first <- tapply(g$slot, g$pair, min)
  stats::setNames(as.POSIXct(as.numeric(first) * HLQ_Q8_SLOT_S, origin = "1970-01-01", tz = "UTC"), names(first))
}

# The state of each 15-minute bar of the judged pairs, with Q8's coverage rule (hl_q8_covered) and
# its counting: "not collected" (the collector was not covering the bar), "incomplete" (fewer
# trades collected than the bar counts; n_missing says how many), "excess" (more), "no trades"
# (none counted, none collected), "complete", or "unknown" (the bar has no trade count).
# `bars_15m`: hl_dash_bars(.., "15m"); `trades`: hl_dash_trades_read()$data; `ledger`: the ledger.
hl_dash_bar_states <- function(bars_15m, trades, ledger, ids) {
  good <- hl_q8_good_slots(ledger)
  good_keys <- sprintf("%s|%.0f", good$pair, good$slot)
  tr <- hl_q8_prepare_trades(trades[trades$coin %in% ids, c("coin", "time", "tid", "px", "sz"), drop = FALSE])
  out <- lapply(ids, function(i) {
    b <- bars_15m[bars_15m$coin == i, , drop = FALSE]
    if (nrow(b) == 0L) return(NULL)
    tsec <- as.numeric(b$t)
    bar_of <- floor(tr$tsec[tr$coin == i] / HLQ_STEP_SECS[["15m"]]) * HLQ_STEP_SECS[["15m"]]
    got <- as.integer(table(factor(bar_of, levels = tsec))[as.character(tsec)])
    got[is.na(got)] <- 0L
    cov <- hl_q8_covered(i, tsec, good_keys)
    npub <- b$n_trades
    state <- ifelse(!cov, "not collected",
             ifelse(is.na(npub), "unknown",
             ifelse(got < npub, "incomplete",
             ifelse(got > npub, "excess",
             ifelse(npub == 0 & got == 0L, "no trades", "complete")))))
    data.frame(coin = i, t = b$t, n_trades = npub, collected = ifelse(cov, got, NA_integer_),
               n_missing = ifelse(cov & !is.na(npub), pmax(npub - got, 0), NA_real_),
               state = state, stringsAsFactors = FALSE)
  })
  do.call(rbind, out) %||% data.frame(coin = character(), t = as.POSIXct(character(), tz = "UTC"),
                                      n_trades = numeric(), collected = integer(), n_missing = numeric(),
                                      state = character(), stringsAsFactors = FALSE)
}

# The trades the page can open: those of the judged pairs at or after each pair's collection
# start (earlier day files hold a snapshot of the last trades, not the collector's full record).
hl_dash_trades_published <- function(trades, starts, ids) {
  d <- trades[trades$coin %in% ids & !is.na(trades$time), , drop = FALSE]
  st <- as.numeric(starts[d$coin]) * 1000
  d <- d[!is.na(st) & d$time >= st, , drop = FALSE]
  d <- d[order(d$coin, d$time, d$tid), c("coin", "time", "tid", "px", "sz", "side"), drop = FALSE]
  rownames(d) <- NULL
  d
}

# ── The page's tooltips and the facts ──────────────────────────────────────────────────────────
hl_dash_hover <- function() {
  list(checks = as.list(HL_DASH_CHECK_HELP), terms = as.list(HL_DASH_TERMS))
}

.hld_fmt_pct <- function(x) sprintf("%.1f%%", 100 * x)

# Every number the page prints in prose, one value each. `meta`: list(qr = the quality results,
# built_at, source_revision). Per-pair collection starts are facts of their own.
hl_dash_facts <- function(members, qr, peg_1d, quality, depeg, trades_pub, bar_states, schema,
                          starts, meta, limit_bps = HLQ_PEG_LIMIT_BPS) {
  ids <- members$id[members$judged]
  data_through <- max(peg_1d$t)
  recent <- peg_1d[peg_1d$traded & peg_1d$t > data_through - 30, , drop = FALSE]
  cls <- bar_states$state[bar_states$state %in% c("complete", "incomplete", "excess")]
  f <- list(
    schema_version = HL_DASH_SCHEMA_VERSION,
    data_through = format(data_through, "%Y-%m-%d"),
    judged_at = format(unique(qr$judged_at)[1L], "%Y-%m-%d %H:%M", tz = "UTC"),
    quality_run_id = unique(qr$run_id)[1L],
    quality_code_revision = substr(unique(qr$code_revision)[1L], 1L, 12L),
    build_run_id = hl_qr_run_id(),
    build_code_revision = substr(hl_qr_code_revision(), 1L, 12L),
    source_revision = substr(meta$source_revision, 1L, 12L),
    built_at = meta$built_at,
    bars_state = unique(qr$bars_state)[1L],
    n_pairs = length(ids),
    n_not_judged = sum(!members$judged),
    n_pairs_traded_30d = length(unique(recent$coin[recent$coin %in% ids])),
    n_checks_fail = sum(quality$status == "FAIL"),
    n_checks_indeterminate = sum(quality$status == "INDETERMINATE"),
    n_depeg_real = sum(depeg$class == "real_depeg"),
    n_depeg_data_error = sum(depeg$class != "real_depeg"),
    n_trades_collected = nrow(trades_pub),
    share_bars_complete = if (length(cls) > 0L) .hld_fmt_pct(mean(cls == "complete")) else "no bar judged",
    n_schema_tables = length(unique(schema$table)),
    peg_limit_bps = limit_bps,
    peg_clip_bps = HL_DASH_PEG_CLIP_BPS,
    default_window_months = HL_DASH_DEFAULT_WINDOW_MONTHS,
    summary_window_days = HL_DASH_SUMMARY_DAYS,
    max_file_bytes = HL_DASH_MAX_FILE_BYTES)
  for (i in ids) {
    s <- unname(starts[i])
    f[[paste0("trade_collection_started__", hl_dash_key(i))]] <- if (length(s) == 1L && !is.na(s)) format(s, "%Y-%m-%d", tz = "UTC") else "not started"
  }
  f
}

# ── The files ──────────────────────────────────────────────────────────────────────────────────
# A column of a series file stays a JSON array even with one element: hl_dash_json() unboxes length-1
# vectors (so that scalars such as `id` are not arrays), and I() is what keeps a column from being
# unboxed. A reader indexes `s.t[i]` and reads `s.t.length`; a scalar would break both.
.hld_arr <- function(x) I(x)

# One series file per pair and grain, as column arrays (about a third the size of row objects).
# `states`: hl_dash_bar_states() for the 15m grain, which adds the trade count, the trades collected,
# the number missing and the state of each bar.
hl_dash_series <- function(peg, id, grain, states = NULL) {
  p <- peg[peg$coin == id, , drop = FALSE]
  s <- list(id = id, grain = grain, t = .hld_arr(.hld_time_chr(p$t)),
            dev_close_bps = .hld_arr(round(p$dev_close_bps, 2)), dev_max_bps = .hld_arr(round(p$dev_max_bps, 2)),
            traded = .hld_arr(p$traded), vol_est_quote = .hld_arr(round(p$vol_est_quote, 0)),
            range_bps = .hld_arr(round(p$range_bps, 2)))
  if (!is.null(states)) {
    st <- states[states$coin == id, , drop = FALSE]
    at <- match(p$t, st$t)
    s$n_trades <- .hld_arr(st$n_trades[at])
    s$collected <- .hld_arr(st$collected[at])
    s$n_missing <- .hld_arr(st$n_missing[at])
    s$state <- .hld_arr(ifelse(is.na(at), "not collected", st$state[at]))
  }
  s
}

# Trades of one pair and month, as column arrays. The trade id is text: it can exceed what a
# reader shows exactly as a number.
hl_dash_trades_file <- function(d, id, month) {
  list(id = id, month = month, time = .hld_arr(d$time), tid = .hld_arr(format(d$tid, scientific = FALSE, trim = TRUE)),
       px = .hld_arr(d$px), sz = .hld_arr(d$sz), side = .hld_arr(d$side))
}

# Every output file of the page, as a named list (file name -> object) for hl_dash_write().
hl_dash_outputs <- function(members, summary, windows, quality, depeg, schema, hover, peg, liq,
                            trades_pub, bar_states) {
  ids <- members$id[members$judged]
  keys <- stats::setNames(hl_dash_key(ids), ids)
  files <- list()
  files[["members.json"]] <- list(
    judged = data.frame(id = ids, key = unname(keys[ids]), pair = members$pair[members$judged],
                        status = members$status[members$judged], n_depeg_real = members$n_depeg_real[members$judged],
                        n_depeg_error = members$n_depeg_error[members$judged], stringsAsFactors = FALSE),
    not_judged = data.frame(id = members$id[!members$judged], pair = members$pair[!members$judged],
                            status = members$status[!members$judged], reason = members$reason[!members$judged],
                            stringsAsFactors = FALSE))
  files[["peg_summary.json"]] <- summary
  files[["grain_windows.json"]] <- windows
  files[["quality.json"]] <- quality
  files[["depeg_days.json"]] <- depeg
  files[["schema.json"]] <- schema
  files[["hover.json"]] <- hover
  for (i in ids) {
    for (gr in HL_DASH_GRAINS) {
      files[[sprintf("peg_%s_%s.json", keys[[i]], gr)]] <-
        hl_dash_series(peg[[gr]], i, gr, if (gr == "15m") bar_states)
    }
    files[[sprintf("liq_%s.json", keys[[i]])]] <- liq[[i]]
    tp <- trades_pub[trades_pub$coin == i, , drop = FALSE]
    mon <- format(as.POSIXct(tp$time / 1000, origin = "1970-01-01", tz = "UTC"), "%Y-%m")
    for (m in sort(unique(mon))) {
      files[[sprintf("trades_%s_%s.json", keys[[i]], m)]] <- hl_dash_trades_file(tp[mon == m, , drop = FALSE], i, m)
    }
  }
  files
}

# ── Writing and validating ─────────────────────────────────────────────────────────────────────
.hld_sha256 <- function(path) {
  tool <- if (nzchar(Sys.which("sha256sum"))) c("sha256sum", character()) else c("shasum", "-a", "256")
  if (!nzchar(Sys.which(tool[[1L]]))) .hld_abort("neither sha256sum nor shasum is available")
  out <- system2(tool[[1L]], c(tool[-1L], shQuote(path)), stdout = TRUE)
  h <- sub("\\s.*$", "", out[[1L]])
  if (!grepl("^[0-9a-f]{64}$", h)) .hld_abort("could not compute the sha256 of {.file {path}}")
  h
}

hl_dash_json <- function(x) {
  as.character(jsonlite::toJSON(x, auto_unbox = TRUE, na = "null", digits = NA, dataframe = "rows", null = "null"))
}

.hld_rows <- function(x) {
  if (is.data.frame(x)) return(nrow(x))
  if (is.list(x) && !is.null(x$t)) return(length(x$t))
  if (is.list(x) && !is.null(x$time)) return(length(x$time))      # a trade file: one row per trade
  if (is.list(x) && !is.null(x$pairs)) return(length(x$pairs))
  length(x)
}

# Writes every element of `files` (a named list: file name -> object) as JSON into `out_dir`, then
# facts.json and manifest.json. The two facts that depend on the written files are added here:
# largest_file_bytes and revisit_c (TRUE when a file exceeds HL_DASH_MAX_FILE_BYTES; a fact, not a
# failure). Returns the paths written, manifest last.
hl_dash_write <- function(files, facts, out_dir) {
  if (is.null(names(files)) || anyDuplicated(names(files)) > 0L || !all(grepl("\\.json$", names(files)))) {
    .hld_abort("`files` must be a named list of distinct .json file names")
  }
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  put <- function(name, obj) {
    p <- file.path(out_dir, name)
    writeLines(hl_dash_json(obj), p, useBytes = TRUE)
    p
  }
  paths <- mapply(put, names(files), files, USE.NAMES = FALSE)
  sizes <- file.size(paths)
  facts$n_files <- length(paths) + 2L
  facts$largest_file_bytes <- max(sizes)
  facts$revisit_c <- max(sizes) > HL_DASH_MAX_FILE_BYTES
  fp <- put("facts.json", facts)
  all_names <- c(names(files), "facts.json")
  all_paths <- c(paths, fp)
  man <- list(schema_version = HL_DASH_SCHEMA_VERSION,
              files = lapply(seq_along(all_names), function(k) {
                obj <- if (all_names[k] == "facts.json") facts else files[[all_names[k]]]
                list(name = all_names[k], rows = .hld_rows(obj), bytes = file.size(all_paths[k]),
                     sha256 = .hld_sha256(all_paths[k]))
              }))
  mp <- put("manifest.json", man)
  c(all_paths, mp)
}

# The one definition of a good output folder. Reads manifest.json; every listed file must exist
# with the listed size and sha256, parse as JSON and have its required shape; the required files
# must be listed; series files need equal-length columns of the right type. Aborts
# (hl_dash_invalid) on the first problem; returns the manifest otherwise.
hl_dash_validate <- function(out_dir) {
  bad <- function(msg) {
    txt <- cli::format_inline(msg, .envir = parent.frame())
    .hld_abort("{txt}", class = "hl_dash_invalid")
  }
  mp <- file.path(out_dir, "manifest.json")
  if (!file.exists(mp)) bad("no manifest.json in {.file {out_dir}}")
  man <- tryCatch(jsonlite::fromJSON(mp, simplifyVector = FALSE), error = function(e) bad("manifest.json is not JSON"))
  if (!identical(as.integer(man$schema_version), HL_DASH_SCHEMA_VERSION)) {
    bad("manifest schema_version is {.val {man$schema_version}}, this code writes {HL_DASH_SCHEMA_VERSION}")
  }
  listed <- vapply(man$files, function(f) f$name, character(1))
  lost <- setdiff(HL_DASH_REQUIRED_FILES, listed)
  if (length(lost) > 0L) bad("the manifest does not list {.file {lost}}")
  for (f in man$files) {
    p <- file.path(out_dir, f$name)
    if (!file.exists(p)) bad("{.file {f$name}} is listed but missing")
    if (file.size(p) != f$bytes) bad("{.file {f$name}} has {file.size(p)} bytes, the manifest says {f$bytes}")
    if (.hld_sha256(p) != f$sha256) bad("{.file {f$name}} does not match its sha256")
    x <- tryCatch(jsonlite::fromJSON(p, simplifyVector = FALSE), error = function(e) bad("{.file {f$name}} is not valid JSON"))
    if (grepl("^(peg_[A-Za-z0-9]+_(1d|1h|15m)|liq_[A-Za-z0-9]+)\\.json$", f$name)) .hld_check_series(f$name, x, bad)
    if (f$name == "facts.json") {
      empty <- names(x)[vapply(x, function(v) is.null(v) || length(v) == 0L || (is.character(v) && !nzchar(v)), logical(1))]
      if (length(empty) > 0L) bad("facts.json has empty fact{?s} {.val {empty}}")
    }
  }
  man
}

.hld_check_series <- function(name, x, bad) {
  cols <- setdiff(names(x), c("id", "grain"))
  n <- length(x$t)
  for (cn in cols) {
    v <- x[[cn]]
    if (length(v) != n) bad("{.file {name}}: column {.field {cn}} has {length(v)} values, {.field t} has {n}")
    kinds <- unique(vapply(v, function(e) if (is.null(e)) "null" else if (is.character(e)) "chr" else if (is.numeric(e)) "num" else if (is.logical(e)) "lgl" else "other", ""))
    want <- if (cn %in% c("t", "state")) "chr" else if (cn == "traded") "lgl" else "num"
    if (any(!kinds %in% c(want, "null")) || (cn %in% c("t", "state") && "null" %in% kinds)) {
      bad("{.file {name}}: column {.field {cn}} must hold {want}, not {paste(kinds, collapse = '/')}")
    }
  }
  invisible(TRUE)
}
