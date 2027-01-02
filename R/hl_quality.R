# Hyperliquid data-quality checks Q1-Q7, Q9 and Q10 (JohnGavin/historical#1099, plan v7 s4).
#
# Pure functions. Each takes bar data frames shaped like the output of
# scripts/fetch_hyperliquid.R (`perp_*.parquet` / `spot_*.parquet`): a `coin`
# column, a `date` (Date; grain "1d") or `time` (POSIXct UTC bar open; every other
# grain) column, and open / high / low / close / volume_base where the check needs
# them. No file access, no network, no target wiring (that is a later step).
#
# Every check returns an `hl_quality_result` (a list) with:
#   check, grain, status (PASS | FAIL | INDETERMINATE), reason,
#   counts (n_markets, n_pass, n_fail, n_indeterminate),
#   per_market (data.frame: market, status, n_problem, reason, ...),
#   details    (data.frame: the offending rows, or NULL).
# Overall status: FAIL if any market fails; else INDETERMINATE if any market could
# not be decided (or there was nothing to check); else PASS. A malformed input
# (a missing column, a wrong type) is a usage error and aborts with class
# `hl_quality_bad_input`; it never shares an outcome with FAIL or INDETERMINATE.
#
# Q10 (pre-listing bars, #1103) and Q8 (trades against bars) are here too. Q8 takes the trade
# collector's published trades and ledger as data frames; reading them is the gate's job.
#
# Limits and tolerances: one home each, chosen before looking at results.

# -- Constants (one home each) ---------------------------------------------------
HLQ_STATUS <- c("PASS", "FAIL", "INDETERMINATE")
HLQ_STEP_SECS <- c("1m" = 60, "5m" = 300, "15m" = 900, "1h" = 3600,
                   "4h" = 14400, "1d" = 86400)
HLQ_VOL_REL_TOL <- 1e-6      # Q4: relative tolerance on summed volume
HLQ_PRICE_REL_TOL <- 1e-9      # Q4: relative tolerance on a high
HLQ_BURNIN_DAYS <- 90          # Q5: a market's first N days set its own run limit
HLQ_STALE_QUANTILE <- 0.99     # Q5: the limit is this quantile of burn-in run lengths
HLQ_PEG_LIMIT_BPS <- 50        # Q7: basis points from the peg beyond which a bar is an outlier
HLQ_PEG <- 1                   # Q7: the peg
HLQ_FRESH_MAX_LAG_STEPS <- 2   # Q9: bars the last bar may trail "data through"
HLQ_Q8_WINDOW_DAYS <- 7        # Q8: whole UTC days judged, ending before the day of the newest ledgered slot
HLQ_PAIR_STALE_MAX_DAYS <- 9   # Q9 pair age: days above which a pair that equals the exchange's last bar is labelled "quiet" (not a fault: #1239)
# Q9P and the exchange's own last bar (#1239). The words the weekly fetch writes in the `outcome`
# column of exchange_last_bar.parquet, one per (market, interval) it was or was not asked for.
HLQ_ASK_OUTCOMES <- c("answered", "empty", "failed", "not_asked")
# A record row older than this versus `now` is not used (treated as not_asked): a local rerun of the
# report against an old data/dist folder must not judge today's tables with an old record.
HLQ_EXCHANGE_ASKED_MAX_HOURS <- 24
# The machine word of a Q9P row (the results file's `detail_class`); the page never parses prose.
HLQ_Q9P_CLASSES <- c("current", "quiet", "behind", "retired", "not_asked", "undecided", "lost",
                     "future")
HLQ_Q8_SLOT_S <- 300          # Q8: the collector's cron period (wrangler.toml); also HL_TCOV_SLOT_S

# -- Helpers ---------------------------------------------------------------------
hl_q_abort <- function(msg, ...) {
  cli::cli_abort(msg, class = "hl_quality_bad_input", ..., .envir = parent.frame())
}

hl_q_check_grain <- function(grain) {
  if (!is.character(grain) || length(grain) != 1L || is.na(grain) ||
        !grain %in% names(HLQ_STEP_SECS)) {
    hl_q_abort(c("x" = "Unsupported grain {.val {grain}}",
                 "i" = "Allowed: {.val {names(HLQ_STEP_SECS)}}"))
  }
  invisible(grain)
}

# Validate `bars` and return market, tsec (bar open, seconds since the epoch) and
# the `need` columns. Market = coin (a builder perp's coin already carries its
# exchange prefix, a spot pair's is the "@NNN" key).
hl_q_prepare <- function(bars, grain, need = character()) {
  hl_q_check_grain(grain)
  if (!is.data.frame(bars)) hl_q_abort(c("x" = "`bars` must be a data frame"))
  tcol <- if (grain == "1d") "date" else "time"
  miss <- setdiff(c("coin", tcol, need), names(bars))
  if (length(miss) > 0L) {
    hl_q_abort(c("x" = "`bars` lacks column(s) {.field {miss}} (grain {.val {grain}})"))
  }
  if (grain == "1d" && !inherits(bars$date, "Date")) {
    hl_q_abort(c("x" = "`date` must be a Date for grain \"1d\""))
  }
  if (grain != "1d" && !inherits(bars$time, "POSIXct")) {
    hl_q_abort(c("x" = "`time` must be POSIXct for grain {.val {grain}}"))
  }
  tsec <- if (grain == "1d") as.numeric(bars$date) * 86400 else as.numeric(bars$time)
  out <- data.frame(market = as.character(bars$coin), tsec = tsec,
                    stringsAsFactors = FALSE)
  for (nm in need) out[[nm]] <- bars[[nm]]
  out
}

hl_q_time_out <- function(tsec, grain) {
  if (grain == "1d") as.Date(tsec / 86400) else
    as.POSIXct(tsec, origin = "1970-01-01", tz = "UTC")
}

hl_q_row <- function(market, status, n_problem = 0L, reason = "", ...) {
  data.frame(market = market, status = status, n_problem = as.integer(n_problem),
             reason = reason, ..., stringsAsFactors = FALSE)
}

hl_q_bind <- function(rows) {
  if (length(rows) == 0L) return(NULL)
  dplyr::bind_rows(rows)
}

# Combine per-market rows into the result. `status` overrides the combined status
# (Q9 judges the table, not each market).
hl_q_result <- function(check, grain, per_market, details = NULL, status = NULL,
                        reason = NULL) {
  if (is.null(per_market) || nrow(per_market) == 0L) {
    per_market <- data.frame(market = character(), status = character(),
                             n_problem = integer(), reason = character(),
                             stringsAsFactors = FALSE)
    st <- "INDETERMINATE"
    why <- reason %||% "no markets or no rows to check"
  } else {
    stopifnot(all(per_market$status %in% HLQ_STATUS))
    st <- if (any(per_market$status == "FAIL")) "FAIL" else
      if (any(per_market$status == "INDETERMINATE")) "INDETERMINATE" else "PASS"
    why <- reason %||% if (st == "PASS") "" else
      sprintf("%d of %d market(s) %s", sum(per_market$status == st),
              nrow(per_market), if (st == "FAIL") "failed" else "undecided")
  }
  if (!is.null(status)) st <- status
  structure(list(
    check = check, grain = grain, status = st, reason = why,
    counts = c(n_markets = nrow(per_market),
               n_pass = sum(per_market$status == "PASS"),
               n_fail = sum(per_market$status == "FAIL"),
               n_indeterminate = sum(per_market$status == "INDETERMINATE")),
    per_market = per_market, details = details
  ), class = "hl_quality_result")
}

`%||%` <- function(a, b) if (is.null(a)) b else a

# -- Q1: gaps against the expected grid -------------------------------------------
# For each market, every bar slot from its first to its last bar must exist.
# FAIL: bars missing (listed as runs with their lengths) or off-grid timestamps.
# INDETERMINATE: a market with fewer than two bars has no span to check.
hl_q1_gaps <- function(bars, grain) {
  d <- hl_q_prepare(bars, grain)
  step <- HLQ_STEP_SECS[[grain]]
  rows <- list(); det <- list()
  for (m in unique(d$market)) {
    t <- sort(unique(d$tsec[d$market == m & !is.na(d$tsec)]))
    if (length(t) < 2L) {
      rows[[m]] <- hl_q_row(m, "INDETERMINATE", 0L, "fewer than 2 bars: no span to check")
      next
    }
    q <- t / step
    n_off <- sum(abs(q - round(q)) > 1e-9)
    idx <- round(q)
    miss <- setdiff(seq(idx[1], idx[length(idx)]), idx)
    if (length(miss) > 0L) {
      brk <- c(TRUE, diff(miss) != 1L)
      run <- cumsum(brk)
      det[[m]] <- data.frame(market = m,
                             gap_start = hl_q_time_out(as.numeric(tapply(miss, run, min)) * step, grain),
                             n_missing = as.integer(tapply(miss, run, length)),
                             stringsAsFactors = FALSE)
    }
    n_prob <- length(miss) + n_off
    rows[[m]] <- hl_q_row(m, if (n_prob > 0L) "FAIL" else "PASS", n_prob,
                          if (n_prob > 0L) sprintf("%d missing bar(s), %d off-grid", length(miss), n_off) else "")
  }
  hl_q_result("Q1 gaps", grain, hl_q_bind(rows), hl_q_bind(det))
}

# -- Q2: duplicate keys (market, bar time) ----------------------------------------
# FAIL: two rows for one bar. INDETERMINATE: a row with no bar time (its key is unknown).
hl_q2_duplicates <- function(bars, grain) {
  d <- hl_q_prepare(bars, grain)
  rows <- list(); det <- list()
  for (m in unique(d$market)) {
    t <- d$tsec[d$market == m]
    n_na <- sum(is.na(t))
    tt <- table(t[!is.na(t)])
    dup <- tt[tt > 1L]
    if (length(dup) > 0L) {
      det[[m]] <- data.frame(market = m,
                             time = hl_q_time_out(as.numeric(names(dup)), grain),
                             n_rows = as.integer(dup), stringsAsFactors = FALSE)
    }
    st <- if (length(dup) > 0L) "FAIL" else if (n_na > 0L) "INDETERMINATE" else "PASS"
    rows[[m]] <- hl_q_row(m, st, length(dup),
                          if (st == "FAIL") sprintf("%d bar(s) with more than one row", length(dup))
                          else if (st == "INDETERMINATE") sprintf("%d row(s) without a bar time", n_na)
                          else "")
  }
  hl_q_result("Q2 duplicates", grain, hl_q_bind(rows), hl_q_bind(det))
}

# -- Q3: bar consistency ------------------------------------------------------------
# low <= min(open, close); high >= max(open, close); low <= high; low > 0;
# volume_base >= 0.
# FAIL: an impossible bar (listed by rule). INDETERMINATE: a rule that cannot be
# evaluated for a bar (a price or volume is NA) and no bar already impossible.
# `exempt_untraded`: a bar with volume_base exactly 0 (not NA) is not judged by the two
# price-ORDER rules against open and close; low <= high, low > 0 and volume >= 0 still apply. per_market$n_exempted counts the
# bars that broke an order rule and were let through.
hl_q3_bar_consistency <- function(bars, grain, exempt_untraded = FALSE) {
  d <- hl_q_prepare(bars, grain, c("open", "high", "low", "close", "volume_base"))
  rules <- list(
    low_above_open_or_close = d$low > pmin(d$open, d$close),
    high_below_open_or_close = d$high < pmax(d$open, d$close),
    low_above_high = d$low > d$high,
    low_not_positive = d$low <= 0,
    volume_negative = d$volume_base < 0
  )
  exempted <- logical(nrow(d))
  if (exempt_untraded) {
    untraded <- d$volume_base %in% 0
    order_rules <- c("low_above_open_or_close", "high_below_open_or_close")
    exempted <- untraded & (rules[[order_rules[1]]] %in% TRUE | rules[[order_rules[2]]] %in% TRUE)
    for (r in order_rules) rules[[r]][untraded] <- FALSE
  }
  rows <- list(); det <- list()
  for (m in unique(d$market)) {
    k <- d$market == m
    n_viol <- 0L; n_und <- 0L
    for (r in names(rules)) {
      v <- rules[[r]][k]
      hit <- which(v %in% TRUE)
      n_viol <- n_viol + length(hit)
      n_und <- n_und + sum(is.na(v))
      if (length(hit) > 0L) {
        det[[paste(m, r)]] <- data.frame(market = m, time = hl_q_time_out(d$tsec[k][hit], grain),
                                         rule = r, stringsAsFactors = FALSE)
      }
    }
    st <- if (n_viol > 0L) "FAIL" else if (n_und > 0L) "INDETERMINATE" else "PASS"
    rows[[m]] <- hl_q_row(m, st, n_viol,
                          if (st == "FAIL") sprintf("%d impossible bar(s)", n_viol)
                          else if (st == "INDETERMINATE") sprintf("%d rule check(s) undecidable: NA values", n_und)
                          else "",
                          n_exempted = sum(exempted[k], na.rm = TRUE))
  }
  hl_q_result("Q3 bar consistency", grain, hl_q_bind(rows), hl_q_bind(det))
}

# -- Q4: grains agree ---------------------------------------------------------------
# Where grains overlap (complete parent buckets only): summed child volume equals
# the parent's volume, and the daily high is the maximum of the hourly highs.
# Tolerances are the HLQ_*_REL_TOL constants. A grain left NULL skips its comparisons.
# INDETERMINATE for a market and comparison with no complete overlapping bucket, or
# an NA that blocks the comparison.
# An untraded bar (volume 0) carries a high no trade made, so the high of a bucket is the
# maximum over its TRADED bars only (n_child still counts every bar, so completeness is
# unchanged). A complete bucket with no traded bar is left out of the high comparison and
# counted (result$untraded: buckets and markets); a market with none left is INDETERMINATE.
# An NA volume leaves the high undecided (NA), never passed.
hl_q_traded_max <- function(high, volume_base) {
  if (anyNA(volume_base)) return(NA_real_)
  tr <- volume_base > 0
  if (!any(tr)) return(NA_real_)
  max(high[tr])
}

hl_q_rollup <- function(child, child_secs, parent_secs) {
  child <- child[!is.na(child$tsec) & !duplicated(child[c("market", "tsec")]), , drop = FALSE]
  child$pt <- floor(child$tsec / parent_secs) * parent_secs
  agg <- dplyr::summarise(dplyr::group_by(child, market, pt),
                          n_child = dplyr::n(), vol = sum(volume_base),
                          hi = hl_q_traded_max(high, volume_base),
                          untraded = !anyNA(volume_base) && !any(volume_base > 0),
                          .groups = "drop")
  agg[agg$n_child == parent_secs / child_secs, , drop = FALSE]
}

hl_q_rel_equal <- function(a, b, tol) {
  abs(a - b) <= tol * pmax(abs(a), abs(b))
}

# The four comparisons of Q4, one home (the quality results file reads their ids and parents).
HLQ_Q4_COMPARISONS <- data.frame(
  id = c("volume 15m -> 1h", "volume 1h -> 1d", "volume 15m -> 1d", "daily high = max hourly high"),
  child = c("15m", "1h", "15m", "1h"),
  parent = c("1h", "1d", "1d", "1d"),
  what = c("vol", "vol", "vol", "hi"),
  stringsAsFactors = FALSE
)

hl_q4_grains <- function(bars_15m = NULL, bars_1h = NULL, bars_1d = NULL) {
  need <- c("high", "volume_base")
  g <- list(`15m` = if (!is.null(bars_15m)) hl_q_prepare(bars_15m, "15m", need),
            `1h` = if (!is.null(bars_1h)) hl_q_prepare(bars_1h, "1h", need),
            `1d` = if (!is.null(bars_1d)) hl_q_prepare(bars_1d, "1d", need))
  comps <- lapply(seq_len(nrow(HLQ_Q4_COMPARISONS)), function(i) as.list(HLQ_Q4_COMPARISONS[i, ]))
  rows <- list(); det <- list()
  unt_buckets <- 0L; unt_markets <- character()
  for (cp in comps) {
    ch <- g[[cp$child]]; pa <- g[[cp$parent]]
    if (is.null(ch) || is.null(pa)) next
    csecs <- HLQ_STEP_SECS[[cp$child]]; psecs <- HLQ_STEP_SECS[[cp$parent]]
    roll <- hl_q_rollup(ch, csecs, psecs)
    pa <- pa[!is.na(pa$tsec) & !duplicated(pa[c("market", "tsec")]), , drop = FALSE]
    j <- merge(pa, roll, by.x = c("market", "tsec"), by.y = c("market", "pt"))
    for (m in unique(pa$market)) {
      jm <- j[j$market == m, , drop = FALSE]
      if (nrow(jm) == 0L) {
        rows[[paste(m, cp$id)]] <- hl_q_row(m, "INDETERMINATE", 0L,
                                            "no complete overlapping bucket", comparison = cp$id)
        next
      }
      if (cp$what == "hi") {
        unt <- jm$untraded
        if (any(unt)) {
          unt_buckets <- unt_buckets + sum(unt)
          unt_markets <- union(unt_markets, m)
        }
        jm <- jm[!unt, , drop = FALSE]
        if (nrow(jm) == 0L) {
          rows[[paste(m, cp$id)]] <- hl_q_row(m, "INDETERMINATE", 0L,
                                              "no traded hour in any complete bucket", comparison = cp$id)
          next
        }
      }
      pv <- if (cp$what == "vol") jm$volume_base else jm$high
      cv <- if (cp$what == "vol") jm$vol else jm$hi
      tol <- if (cp$what == "vol") HLQ_VOL_REL_TOL else HLQ_PRICE_REL_TOL
      ok <- hl_q_rel_equal(pv, cv, tol)
      bad <- which(!ok)                     # NA is not "bad": it is undecided
      n_na <- sum(is.na(ok))
      if (length(bad) > 0L) {
        det[[paste(m, cp$id)]] <- data.frame(
          market = m, comparison = cp$id,
          parent_time = hl_q_time_out(jm$tsec[bad], if (cp$parent == "1d") "1d" else "1h"),
          parent_value = pv[bad], child_value = cv[bad], stringsAsFactors = FALSE)
      }
      st <- if (length(bad) > 0L) "FAIL" else if (n_na > 0L) "INDETERMINATE" else "PASS"
      rows[[paste(m, cp$id)]] <- hl_q_row(
        m, st, length(bad),
        if (st == "FAIL") sprintf("%d of %d bucket(s) disagree", length(bad), nrow(jm))
        else if (st == "INDETERMINATE") sprintf("%d bucket(s) undecidable: NA values", n_na) else "",
        comparison = cp$id)
    }
  }
  res <- hl_q_result("Q4 grains agree", "15m/1h/1d", hl_q_bind(rows), hl_q_bind(det),
                     reason = if (length(rows) == 0L) "fewer than two grains supplied" else NULL)
  res$untraded <- c(buckets = as.integer(unt_buckets), markets = length(unt_markets))
  res
}

# -- Q5: stale prices ---------------------------------------------------------------
# A run is consecutive on-grid bars with the same close and volume_base > 0. Runs
# are SHOWN (details), and fail only against the market's own history: the limit is
# the HLQ_STALE_QUANTILE quantile of the run lengths that start in its first
# `burnin_days` days; those burn-in runs are not judged. INDETERMINATE (burn-in
# incomplete) until `burnin_days` of history exist at this grain.
hl_q5_stale_prices <- function(bars, grain, burnin_days = HLQ_BURNIN_DAYS,
                               quantile = HLQ_STALE_QUANTILE) {
  d <- hl_q_prepare(bars, grain, c("close", "volume_base"))
  step <- HLQ_STEP_SECS[[grain]]
  rows <- list(); det <- list()
  # The market list is taken before any filtering; the de-duplicated, time-ordered frame is
  # built once and split by market (a per-market duplicated() over the whole table is slow).
  markets <- unique(d$market)
  x_all <- d[!is.na(d$tsec) & !duplicated(d[c("market", "tsec")]), , drop = FALSE]
  x_all <- x_all[order(x_all$tsec), , drop = FALSE]
  # Markets are looked up by position, never by name: a list cannot be indexed by "" or NA.
  x_by <- split(x_all, factor(match(x_all$market, markets), levels = seq_along(markets)))
  for (k in seq_along(markets)) {
    m <- markets[k]
    if (is.na(m)) {
      rows[[k]] <- hl_q_row(m, "INDETERMINATE", 0L, "market name is NA: cannot be judged")
      next
    }
    x <- x_by[[k]]
    n <- nrow(x)
    span_days <- if (n > 0L) (max(x$tsec) - min(x$tsec)) / 86400 else 0
    if (span_days < burnin_days) {
      rows[[k]] <- hl_q_row(m, "INDETERMINATE", 0L,
                            sprintf("burn-in incomplete: %.0f of %d days of history", span_days, burnin_days))
      next
    }
    el <- !is.na(x$close) & !is.na(x$volume_base) & x$volume_base > 0
    same <- c(FALSE, el[-1] & el[-n] & diff(x$tsec) == step &
                !is.na(x$close[-1]) & !is.na(x$close[-n]) & x$close[-1] == x$close[-n])
    rid <- cumsum(!same)
    r_id <- rid[el]
    if (length(r_id) == 0L) {
      rows[[k]] <- hl_q_row(m, "INDETERMINATE", 0L, "no bars with non-zero volume")
      next
    }
    len <- as.integer(tapply(rep(1L, length(r_id)), r_id, sum))
    start <- as.numeric(tapply(x$tsec[el], r_id, min))
    burn_end <- min(x$tsec) + burnin_days * 86400
    in_burn <- start < burn_end
    if (!any(in_burn)) {
      rows[[k]] <- hl_q_row(m, "INDETERMINATE", 0L, "no runs in the burn-in window")
      next
    }
    thr <- as.numeric(stats::quantile(len[in_burn], quantile, type = 1, names = FALSE))
    exceeds <- !in_burn & len > thr
    shown <- len >= 2L
    if (any(shown)) {
      det[[k]] <- data.frame(market = m, run_start = hl_q_time_out(start[shown], grain),
                             n_bars = len[shown], limit = thr, in_burnin = in_burn[shown],
                             exceeds = exceeds[shown], stringsAsFactors = FALSE)
    }
    rows[[k]] <- hl_q_row(m, if (any(exceeds)) "FAIL" else "PASS", sum(exceeds),
                          if (any(exceeds)) sprintf("%d run(s) longer than the market's own limit of %g bars", sum(exceeds), thr) else "",
                          limit_bars = thr)
  }
  hl_q_result("Q5 stale prices", grain, hl_q_bind(rows), hl_q_bind(det))
}

# -- Q6: zero-volume bars -----------------------------------------------------------
# SHOWN, not failed: a thin market is not an error. The result is the share of bars
# with volume_base == 0 per market (column share_zero_volume). It is INDETERMINATE
# only when a volume is NA (the share cannot be computed exactly).
hl_q6_zero_volume <- function(bars, grain) {
  d <- hl_q_prepare(bars, grain, "volume_base")
  rows <- list()
  for (m in unique(d$market)) {
    v <- d$volume_base[d$market == m]
    n_na <- sum(is.na(v))
    share <- if (n_na > 0L || length(v) == 0L) NA_real_ else mean(v == 0)
    rows[[m]] <- hl_q_row(m, if (is.na(share)) "INDETERMINATE" else "PASS", 0L,
                          if (is.na(share)) sprintf("%d NA volume(s): share undecidable", n_na) else "",
                          n_bars = length(v), n_zero = sum(v == 0, na.rm = TRUE),
                          share_zero_volume = share)
  }
  hl_q_result("Q6 zero-volume bars", grain, hl_q_bind(rows))
}

# -- Q7: peg outliers (stablecoins) -------------------------------------------------
# `bars_by_grain`: a named list of bar frames ("15m", "1h", "1d"); `markets`: the
# stablecoin pairs to judge (supplied by the caller). A bar is an outlier when its
# high or low is more than `limit_bps` from the peg. Per market and UTC day, over
# the grains that have bars that day: an outlier at every grain is a real depeg
# (shown, PASS); at some grains only is a data error (FAIL); at the only grain
# available it cannot be checked against another (INDETERMINATE).
# `traded_only` (default FALSE): judge only bars with volume_base > 0 (an untraded bar carries
# a price no trade made); a bar with NA volume leaves its market-day undecided, never dropped.
# `max_median_dev` (default NULL): a market whose median close over the bars used (pooled over
# all grains) is further from the peg than this is not a 1:1 pair: INDETERMINATE, not judged.
# per_market$kind: "judged" | "absent" (no bars) | "not_1to1".
hl_q7_peg_outliers <- function(bars_by_grain, markets, limit_bps = HLQ_PEG_LIMIT_BPS,
                               peg = HLQ_PEG, traded_only = FALSE, max_median_dev = NULL) {
  if (!is.list(bars_by_grain) || is.null(names(bars_by_grain)) ||
        is.data.frame(bars_by_grain)) {
    hl_q_abort(c("x" = "`bars_by_grain` must be a named list of bar data frames"))
  }
  if (!is.character(markets) || length(markets) == 0L) {
    hl_q_abort(c("x" = "`markets` must be a non-empty character vector"))
  }
  if (!is.null(max_median_dev) &&
        (!is.numeric(max_median_dev) || length(max_median_dev) != 1L || is.na(max_median_dev))) {
    hl_q_abort(c("x" = "`max_median_dev` must be NULL or one number"))
  }
  need <- c("high", "low", if (traded_only) "volume_base", if (!is.null(max_median_dev)) "close")
  closes <- list()
  per <- lapply(names(bars_by_grain), function(gr) {
    d <- hl_q_prepare(bars_by_grain[[gr]], gr, need)
    d <- d[d$market %in% markets & !is.na(d$tsec), , drop = FALSE]
    d$dev_bps <- pmax(abs(d$high - peg), abs(d$low - peg)) * 1e4
    if (traded_only) {
      d$dev_bps[is.na(d$volume_base)] <- NA_real_      # undecided, kept
      d <- d[is.na(d$volume_base) | d$volume_base > 0, , drop = FALSE]
    }
    d$day <- floor(d$tsec / 86400)
    if (nrow(d) == 0L) return(NULL)
    if (!is.null(max_median_dev)) closes[[gr]] <<- d[c("market", "close")]
    out <- dplyr::summarise(dplyr::group_by(d, market, day),
                            out = any(dev_bps > limit_bps, na.rm = TRUE),
                            undecided = any(is.na(dev_bps)),
                            max_dev_bps = suppressWarnings(max(dev_bps, na.rm = TRUE)),
                            .groups = "drop")
    out$grain <- gr
    out
  })
  all_g <- dplyr::bind_rows(per)
  med <- if (length(closes) > 0L) {
    cl <- dplyr::bind_rows(closes)
    tapply(cl$close, cl$market, stats::median, na.rm = TRUE)
  } else numeric()
  rows <- list(); det <- list()
  for (m in markets) {
    a <- if (is.null(all_g) || nrow(all_g) == 0L) NULL else all_g[all_g$market == m, , drop = FALSE]
    if (is.null(a) || nrow(a) == 0L) {
      rows[[m]] <- hl_q_row(m, "INDETERMINATE", 0L, "no bars for this market", kind = "absent")
      next
    }
    mm <- if (m %in% names(med)) med[[m]] else NA_real_
    if (!is.null(max_median_dev) && !is.na(mm) && abs(mm - peg) > max_median_dev) {
      rows[[m]] <- hl_q_row(m, "INDETERMINATE", 0L,
                            sprintf("not a 1:1 pair (median close %s)", format(mm, digits = 4)),
                            kind = "not_1to1")
      next
    }
    days <- sort(unique(a$day))
    cls <- vapply(days, function(dd) {
      s <- a[a$day == dd, , drop = FALSE]
      if (!any(s$out)) return(if (any(s$undecided)) "undecided" else "ok")
      if (all(s$out) && nrow(s) >= 2L) return("real_depeg")
      if (nrow(s) == 1L) return("single_grain")
      "data_error"
    }, character(1))
    keep <- cls != "ok"
    if (any(keep)) {
      det[[m]] <- data.frame(
        market = m, day = as.Date(days[keep]), class = cls[keep],
        grains_out = vapply(days[keep], function(dd) {
          s <- a[a$day == dd & a$out, , drop = FALSE]; paste(s$grain, collapse = ",")
        }, character(1)),
        max_dev_bps = vapply(days[keep], function(dd) max(a$max_dev_bps[a$day == dd]), numeric(1)),
        stringsAsFactors = FALSE)
    }
    st <- if (any(cls == "data_error")) "FAIL" else
      if (any(cls %in% c("single_grain", "undecided"))) "INDETERMINATE" else "PASS"
    rows[[m]] <- hl_q_row(
      m, st, sum(cls == "data_error"),
      if (st == "FAIL") sprintf("%d day(s) with an outlier at some grains only", sum(cls == "data_error"))
      else if (st == "INDETERMINATE") sprintf("%d day(s) not cross-checkable", sum(cls %in% c("single_grain", "undecided")))
      else "",
      n_real_depeg_days = sum(cls == "real_depeg"), kind = "judged")
  }
  hl_q_result("Q7 peg outliers", paste(names(bars_by_grain), collapse = "/"),
              hl_q_bind(rows), hl_q_bind(det))
}

# -- Q9: freshness ------------------------------------------------------------------
# The table is judged on its newest bar against `data_through`. A Date means "the
# last bar of that UTC day"; a POSIXct is the exact last bar open expected. FAIL
# when the newest bar trails it by more than `max_lag_steps` bars, or lies after it.
# The per-market rows are shown (lag_steps); a single stale market (a delisted
# one) does not fail the table. INDETERMINATE when data_through is NA.
hl_q9_freshness <- function(bars, grain, data_through,
                            max_lag_steps = HLQ_FRESH_MAX_LAG_STEPS) {
  d <- hl_q_prepare(bars, grain)
  if (!inherits(data_through, c("Date", "POSIXct")) || length(data_through) != 1L) {
    hl_q_abort(c("x" = "`data_through` must be one Date or POSIXct"))
  }
  step <- HLQ_STEP_SECS[[grain]]
  d <- d[!is.na(d$tsec), , drop = FALSE]
  if (is.na(data_through) || nrow(d) == 0L) {
    return(hl_q_result("Q9 freshness", grain, NULL,
                       reason = if (is.na(data_through)) "data_through is NA" else "no bars"))
  }
  through <- if (inherits(data_through, "Date")) {
    (as.numeric(data_through) + 1) * 86400 - step
  } else {
    as.numeric(data_through)
  }
  last <- tapply(d$tsec, d$market, max)
  lag <- (through - as.numeric(last)) / step
  pm <- data.frame(market = names(last),
                   status = ifelse(lag > max_lag_steps | lag < 0, "FAIL", "PASS"),
                   n_problem = as.integer(lag > max_lag_steps | lag < 0),
                   reason = ifelse(lag < 0, "last bar is after data_through",
                                   ifelse(lag > max_lag_steps,
                                          sprintf("last bar trails data_through by %.0f bars", lag), "")),
                   last_bar = hl_q_time_out(as.numeric(last), grain),
                   lag_steps = lag, stringsAsFactors = FALSE, row.names = NULL)
  lag_t <- (through - max(d$tsec)) / step
  st <- if (lag_t > max_lag_steps || lag_t < 0) "FAIL" else "PASS"
  hl_q_result("Q9 freshness", grain, pm, status = st,
              reason = if (st == "PASS") "" else
                sprintf("the table's newest bar is %.0f bar(s) from data_through", lag_t))
}

# -- Q9 pair age: how old is the newest bar of each market ----------------------------
# Pair age is defined once: (now - the open time of the market's newest bar) / 86400, the same
# at every grain (a daily bar opens at 00:00 UTC of its date). FAIL only when the newest bar opens
# after `now`; else PASS. An old pair is NOT a fault here: only the exchange can say whether a newer
# bar exists (#1239), so the caller judges freshness against the exchange's own last bar
# (hl_qr_apply_exchange). There are no "steps" and no `through`: the table-level Q9 above keeps its
# own 24-hour rule. per_market adds last_bar, age_days and `stale` (age above `max_age_days`, the
# age above which an up-to-date pair is labelled quiet).
hl_q9_pair_age <- function(bars, grain, now, max_age_days = HLQ_PAIR_STALE_MAX_DAYS) {
  d <- hl_q_prepare(bars, grain)
  if (!inherits(now, "POSIXct") || length(now) != 1L || is.na(now)) {
    hl_q_abort(c("x" = "`now` must be one POSIXct time"))
  }
  d <- d[!is.na(d$tsec) & !is.na(d$market), , drop = FALSE]
  if (nrow(d) == 0L) return(hl_q_result("Q9 pair age", grain, NULL, reason = "no bars"))
  last <- tapply(d$tsec, d$market, max)
  age <- (as.numeric(now) - as.numeric(last)) / 86400
  stale <- age > max_age_days
  future <- age < 0
  pm <- data.frame(market = names(last),
                   status = ifelse(future, "FAIL", "PASS"),
                   n_problem = as.integer(future),
                   reason = ifelse(future, "last bar opens after now", ""),
                   last_bar = hl_q_time_out(as.numeric(last), "15m"),
                   age_days = as.numeric(age), stale = as.vector(stale),
                   stringsAsFactors = FALSE, row.names = NULL)
  hl_q_result("Q9 pair age", grain, pm)
}

# -- Q10: pre-listing bars ----------------------------------------------------------
# A run of zero-volume bars before a market's first trade is pre-listing (#1103). The
# listing boundary is ONE per venue and comes from the DAILY table: the UTC day of the
# market's first daily bar with volume_base > 0 (hl_q_first_traded_day). A bar of any grain
# is pre-listing when it opens before 00:00 UTC of that day AND has volume_base == 0; idle
# bars on or after that day are not pre-listing (an hourly table may open with idle hours
# on the first traded day).
# `first_traded`: data.frame(market, first_traded_day) from hl_q_first_traded_day().
# Per market: FAIL when a bar before that day has volume (the grains contradict each other);
# INDETERMINATE when the market is absent from `first_traded`, its day is NA, or a bar
# before that day has an NA volume; else PASS (n_prelisting may be 0).
# details: one row per market with n_prelisting > 0 (market, first_bar, first_traded_day,
# n_prelisting). hl_q_drop_prelisting() removes exactly the rows labelled pre-listing, only
# for PASS markets (one implementation: hl_q_prelisting_scan).
hl_q_first_traded_day <- function(daily_bars) {
  d <- hl_q_prepare(daily_bars, "1d", "volume_base")
  markets <- unique(d$market)
  ok <- !is.na(d$tsec)
  d <- d[ok, , drop = FALSE]
  d <- d[order(d$tsec), , drop = FALSE]
  by <- split(d, factor(match(d$market, markets), levels = seq_along(markets)))
  day <- vapply(seq_along(markets), function(k) {
    x <- by[[k]]
    if (nrow(x) == 0L) return(NA_real_)
    first <- which(x$volume_base > 0)[1]
    if (is.na(first) || anyNA(x$volume_base[seq_len(first - 1L)])) return(NA_real_)
    x$tsec[first] / 86400
  }, numeric(1))
  data.frame(market = markets, first_traded_day = as.Date(unname(day)),
             stringsAsFactors = FALSE)
}

hl_q_prelisting_scan <- function(bars, grain, first_traded) {
  if (!is.data.frame(first_traded) ||
        !all(c("market", "first_traded_day") %in% names(first_traded)) ||
        !inherits(first_traded$first_traded_day, "Date")) {
    hl_q_abort(c("x" = "`first_traded` must be a data frame with `market` and a Date `first_traded_day`"))
  }
  d <- hl_q_prepare(bars, grain, "volume_base")
  ft <- first_traded$first_traded_day[match(d$market, first_traded$market)]
  before <- !is.na(d$tsec) & !is.na(ft) & d$tsec < as.numeric(ft) * 86400
  pre <- before & d$volume_base %in% 0
  traded_before <- before & !is.na(d$volume_base) & d$volume_base > 0
  na_before <- before & is.na(d$volume_base)
  # By position, never by name (a market may be named "" or be NA); a repeated bar counts once.
  ms <- unique(d$market)
  idx <- split(seq_len(nrow(d)), factor(match(d$market, ms), levels = seq_along(ms)))
  rows <- list(); det <- list(); status <- character(length(ms))
  for (k in seq_along(ms)) {
    m <- ms[k]
    i <- idx[[k]]
    day <- first_traded$first_traded_day[match(m, first_traded$market)]
    n_pre <- length(unique(d$tsec[i][pre[i]])); n_trd <- sum(traded_before[i])
    st <- if (is.na(m)) "INDETERMINATE" else if (n_trd > 0L) "FAIL" else
      if (is.na(day) || any(na_before[i])) "INDETERMINATE" else "PASS"
    why <- if (is.na(m)) "market name is NA: cannot be judged"
    else if (n_trd > 0L) sprintf("%d bar(s) traded before the daily table's first traded day", n_trd)
    else if (is.na(day)) "no first traded day for this market"
    else if (any(na_before[i])) sprintf("%d bar(s) before the first traded day with NA volume", sum(na_before[i]))
    else ""
    status[k] <- st
    rows[[k]] <- hl_q_row(m, st, n_trd, why, n_prelisting = n_pre)
    if (n_pre > 0L) {
      det[[k]] <- data.frame(market = m, first_bar = hl_q_time_out(min(d$tsec[i], na.rm = TRUE), grain),
                             first_traded_day = day, n_prelisting = n_pre,
                             stringsAsFactors = FALSE)
    }
  }
  drop <- pre & (status[match(d$market, ms)] %in% "PASS")
  list(per_market = hl_q_bind(rows), details = hl_q_bind(det), drop = drop)
}

hl_q10_prelisting <- function(bars, grain, first_traded) {
  s <- hl_q_prelisting_scan(bars, grain, first_traded)
  hl_q_result("Q10 pre-listing bars", grain, s$per_market, s$details)
}

hl_q_drop_prelisting <- function(bars, grain, first_traded) {
  s <- hl_q_prelisting_scan(bars, grain, first_traded)
  bars[!s$drop, , drop = FALSE]
}

# -- Q8: collected trades against the published 15-minute bars (#1099, plan v7 s4) ----------
# For each stablecoin pair the trade collector lists, over a bounded recent window, compare the
# trades it collected with the bars: the same count (bar `n_trades`), the same summed size
# (`volume_base`), and every price inside the bar's low and high. Report only, never blocking.
#
# A bar is [open, open + 900 s); a trade exactly at the close belongs to the next bar. Only bars
# the collector's ledger covers are judged (see hl_q8_good_slots); the rest, and trades after a
# pair's last published bar, are counted `not_collected`, never judged. A count that disagrees is
# INDETERMINATE (a shortfall may be a collector gap; an excess means `n_trades` counts something
# else), never FAIL: the check cannot say which side is wrong. FAIL is only a size or a price that
# disagrees where the counts agree.
# Inputs: `bars_15m` (coin, time, high, low, volume_base, n_trades), `trades` (coin, time in ms,
# tid, px, sz), `coverage` (the ledger: run_time, final, dropped, coins), `window`
# (list(start, end), POSIXct, bars opening in [start, end) are judged).

# THE slot rule, one home. A slot is good for a pair when the ledger has a row with `final`,
# `dropped == 0` and the pair in its split `coins`; a corrupt row has no coins and covers nothing.
# It deliberately does NOT require `connected_s` >= 300 as scripts/check_hl_trades_coverage.R:241
# does: run 50492148892 showed 0 of 288 slots held 300 s while every traded pair's count was
# complete, so that field is unexplained (#1167), and requiring it would leave Q8 nothing to
# judge. A short connection that loses trades shows as a shortfall instead. Revisit the two
# rules together; if #1167 shows `connected_s` is measured correctly, add it here and nowhere else.
# Returns data.frame(pair, slot): slot = floor(run_time / HLQ_Q8_SLOT_S).
hl_q8_good_slots <- function(ledger) {
  hl_q8_check_ledger(ledger)
  ok <- !is.na(ledger$run_time) & !is.na(ledger$final) & ledger$final &
    !is.na(ledger$dropped) & ledger$dropped == 0 & !is.na(ledger$coins)
  l <- ledger[ok, , drop = FALSE]
  pairs <- strsplit(l$coins, ";", fixed = TRUE)
  out <- data.frame(pair = as.character(unlist(pairs, use.names = FALSE)),
                    slot = rep(floor(as.numeric(l$run_time) / HLQ_Q8_SLOT_S), lengths(pairs)),
                    stringsAsFactors = FALSE)
  unique(out[nzchar(out$pair), , drop = FALSE])
}

hl_q8_check_ledger <- function(ledger) {
  if (!is.data.frame(ledger)) hl_q_abort(c("x" = "`coverage` must be a data frame"))
  miss <- setdiff(c("run_time", "final", "dropped", "coins"), names(ledger))
  if (length(miss) > 0L) hl_q_abort(c("x" = "`coverage` lacks column(s) {.field {miss}}"))
  if (!inherits(ledger$run_time, "POSIXct") || !is.logical(ledger$final) ||
        !is.numeric(ledger$dropped) || !is.character(ledger$coins)) {
    hl_q_abort(c("x" = "`coverage` needs `run_time` POSIXct, `final` logical, `dropped` numeric and `coins` character"))
  }
  invisible(ledger)
}

hl_q8_check_window <- function(window) {
  ok <- is.list(window) && all(c("start", "end") %in% names(window)) &&
    inherits(window$start, "POSIXct") && inherits(window$end, "POSIXct") &&
    length(window$start) == 1L && length(window$end) == 1L &&
    !is.na(window$start) && !is.na(window$end) && window$start < window$end
  if (!ok) hl_q_abort(c("x" = "`window` must be list(start, end): two POSIXct times, start before end"))
  invisible(window)
}

hl_q8_prepare_bars <- function(bars) {
  b <- hl_q_prepare(bars, "15m", need = c("high", "low", "volume_base", "n_trades"))
  if (!all(vapply(b[c("high", "low", "volume_base", "n_trades")], is.numeric, logical(1)))) {
    hl_q_abort(c("x" = "`bars_15m`: high, low, volume_base and n_trades must be numeric"))
  }
  if (anyNA(b$market) || anyNA(b$tsec)) hl_q_abort(c("x" = "`bars_15m` has a missing coin or time"))
  n_dup <- sum(duplicated(paste(b$market, sprintf("%.0f", b$tsec), sep = "\r")))
  if (n_dup > 0L) {
    hl_q_abort(c("x" = "`bars_15m` has {n_dup} duplicate (coin, time) bar{?s}",
                 "i" = "Q2 reports duplicates; Q8 needs one bar per slot"))
  }
  b
}

# Returns data.frame(coin, tsec (seconds), px, sz).
hl_q8_prepare_trades <- function(trades) {
  if (!is.data.frame(trades)) hl_q_abort(c("x" = "`trades` must be a data frame"))
  miss <- setdiff(c("coin", "time", "tid", "px", "sz"), names(trades))
  if (length(miss) > 0L) hl_q_abort(c("x" = "`trades` lacks column(s) {.field {miss}}"))
  if (!is.character(trades$coin) || !all(vapply(trades[c("time", "tid", "px", "sz")], is.numeric, logical(1)))) {
    hl_q_abort(c("x" = "`trades`: `coin` must be character; time (ms), tid, px and sz numeric"))
  }
  if (anyNA(trades$coin) || anyNA(trades$time) || anyNA(trades$tid)) {
    hl_q_abort(c("x" = "`trades` has a missing coin, time or tid"))
  }
  n_dup <- sum(duplicated(paste(trades$coin, sprintf("%.0f", trades$time), sprintf("%.0f", trades$tid), sep = "\r")))
  if (n_dup > 0L) {
    hl_q_abort(c("x" = "`trades` has {n_dup} duplicate (coin, time, tid) key{?s}",
                 "i" = "the published files hold one row per trade; a duplicate would count twice"))
  }
  data.frame(coin = trades$coin, tsec = trades$time / 1000, px = trades$px, sz = trades$sz,
             stringsAsFactors = FALSE)
}

# THE coverage rule, one home (also used by the dashboard's per-bar state, R/hl_dashboard.R). A
# 15-minute bar starting at `starts` (seconds) is covered for `pair` when its three slots and the
# slot before it are good (a trade reaches the file from the run that was connected when it
# happened, which may have started 5 minutes early). `good_keys`: "pair|slot" of the good slots.
hl_q8_covered <- function(pair, starts, good_keys) {
  c0 <- floor(starts / HLQ_Q8_SLOT_S)
  ok <- rep(TRUE, length(starts))
  for (k in -1:2) ok <- ok & sprintf("%s|%.0f", pair, c0 + k) %in% good_keys
  ok
}

# One pair. `pb` its bars (all of them), `pt` its trades, `good_keys` "pair|slot" of the good
# slots, [w0, w1) the window in seconds. Returns list(row, details).
hl_q8_pair <- function(pair, pb, pt, good_keys, w0, w1) {
  step <- HLQ_STEP_SECS[["15m"]]
  row <- function(status, why, n_problem = 0L, judged = 0L, failed = 0L, shortfall = 0L,
                  excess = 0L, no_trades = 0L, not_collected = 0L) {
    hl_q_row(pair, status, n_problem, why, judged = as.integer(judged), failed = as.integer(failed),
             shortfall = as.integer(shortfall), excess = as.integer(excess),
             no_trades = as.integer(no_trades), not_collected = as.integer(not_collected))
  }
  if (nrow(pb) == 0L) {
    return(list(row = row("INDETERMINATE", "no bars for this pair"), details = NULL))
  }
  covered <- function(starts) hl_q8_covered(pair, starts, good_keys)
  end_p <- min(w1, max(pb$tsec) + step)          # the close of this pair's last published bar
  in_w <- pt$tsec >= w0 & pt$tsec < w1
  late <- in_w & pt$tsec >= end_p
  tj <- pt[in_w & !late, , drop = FALSE]
  tj$bar <- floor(tj$tsec / step) * step
  wb <- pb[pb$tsec >= w0 & pb$tsec < end_p, , drop = FALSE]
  wb_cov <- covered(wb$tsec)
  tj_cov <- covered(tj$bar)
  cb <- wb[wb_cov, , drop = FALSE]
  tc <- tj[tj_cov, , drop = FALSE]
  not_collected <- length(unique(c(wb$tsec[!wb_cov], tj$bar[!tj_cov],
                                   floor(pt$tsec[late] / step) * step)))
  nobar_pos <- unique(tc$bar[!tc$bar %in% wb$tsec])

  nb <- nrow(cb)
  at <- match(tc$bar, cb$tsec)                   # NA: a trade whose bar row is absent
  has <- !is.na(at)
  idx <- at[has]
  px <- tc$px[has]
  sz <- tc$sz[has]
  got <- tabulate(idx, nbins = nb)
  sz_sum <- numeric(nb)
  if (any(has)) {
    s <- rowsum(sz, idx)
    sz_sum[as.integer(rownames(s))] <- s[, 1]
  }
  px_na <- tabulate(idx[is.na(px) | is.na(sz)], nbins = nb)
  lo <- cb$low[idx]; hi <- cb$high[idx]
  outside <- !is.na(px) & !is.na(lo) & !is.na(hi) &
    (px < lo * (1 - HLQ_PRICE_REL_TOL) | px > hi * (1 + HLQ_PRICE_REL_TOL))
  px_out <- tabulate(idx[outside], nbins = nb)
  npub <- cb$n_trades
  unusable <- is.na(sz_sum) | px_na > 0L | is.na(cb$volume_base) | is.na(cb$low) | is.na(cb$high)
  vol_bad <- !unusable & abs(sz_sum - cb$volume_base) > HLQ_VOL_REL_TOL * pmax(abs(sz_sum), abs(cb$volume_base))
  price_bad <- !unusable & px_out > 0L
  kind <- rep("ok", nb)
  kind[unusable] <- "unusable"
  kind[vol_bad & !price_bad] <- "volume"
  kind[!vol_bad & price_bad] <- "price"
  kind[vol_bad & price_bad] <- "volume+price"
  known <- !is.na(npub)
  kind[!known] <- "n_trades_missing"
  kind[known & got < npub] <- "shortfall"
  kind[known & got > npub] <- "excess"
  kind[known & got == npub & npub == 0] <- "no_trades"

  fail_kinds <- c("volume", "price", "volume+price")
  n_fail <- sum(kind %in% fail_kinds)
  judged <- sum(kind %in% c("ok", fail_kinds))
  n_short <- sum(kind == "shortfall")
  n_excess <- sum(kind == "excess")
  n_unusable <- sum(kind %in% c("unusable", "n_trades_missing"))
  n_nobar <- length(nobar_pos)
  n_none <- sum(kind == "no_trades")

  bad <- which(!kind %in% c("ok", "no_trades"))
  det <- list()
  if (length(bad) > 0L) {
    det[[1L]] <- data.frame(market = pair, time = hl_q_time_out(cb$tsec[bad], "15m"), kind = kind[bad],
                            collected = as.integer(got[bad]), published = npub[bad],
                            sz_sum = sz_sum[bad], volume_base = cb$volume_base[bad],
                            stringsAsFactors = FALSE)
  }
  if (n_nobar > 0L) {
    here <- tc[tc$bar %in% nobar_pos, , drop = FALSE]
    det[[length(det) + 1L]] <- data.frame(
      market = pair, time = hl_q_time_out(nobar_pos, "15m"), kind = "trades_without_bar",
      collected = as.integer(vapply(nobar_pos, function(p) sum(here$bar == p), numeric(1))),
      published = NA_real_,
      sz_sum = vapply(nobar_pos, function(p) sum(here$sz[here$bar == p]), numeric(1)),
      volume_base = NA_real_, stringsAsFactors = FALSE)
  }
  details <- hl_q_bind(det)

  counts <- list(judged = judged, failed = n_fail, shortfall = n_short, excess = n_excess,
                 no_trades = n_none, not_collected = not_collected)
  if (n_fail > 0L) {
    why <- sprintf("%d bar(s) differ from the trades: %d in volume, %d with a price outside the bar",
                   n_fail, sum(kind %in% c("volume", "volume+price")), sum(kind %in% c("price", "volume+price")))
    return(list(row = do.call(row, c(list("FAIL", why, n_fail), counts)), details = details))
  }
  why <- character()
  if (n_short > 0L) {
    why <- c(why, sprintf("shortfall (may include collector gaps): %d bar(s), %d trade(s) missing",
                          n_short, sum(npub[kind == "shortfall"] - got[kind == "shortfall"])))
  }
  if (n_excess > 0L) {
    why <- c(why, sprintf("excess: %d bar(s), %d more trade(s) than the bars count: units differ",
                          n_excess, sum(got[kind == "excess"] - npub[kind == "excess"])))
  }
  if (n_unusable > 0L) {
    why <- c(why, sprintf("%d bar(s) with a missing n_trades or an unusable value", n_unusable))
  }
  if (n_nobar > 0L) why <- c(why, sprintf("trades without a bar in %d slot(s)", n_nobar))
  if (length(why) == 0L && judged == 0L) why <- "no trades in the judged bars"
  status <- if (length(why) > 0L) "INDETERMINATE" else "PASS"
  n_problem <- n_short + n_excess + n_unusable + n_nobar
  list(row = do.call(row, c(list(status, paste(why, collapse = "; "), n_problem), counts)),
       details = details)
}

hl_q8_trades_vs_bars <- function(bars_15m, trades, coverage, window) {
  b <- hl_q8_prepare_bars(bars_15m)
  tr <- hl_q8_prepare_trades(trades)
  hl_q8_check_ledger(coverage)
  hl_q8_check_window(window)
  good <- hl_q8_good_slots(coverage)
  good_keys <- sprintf("%s|%.0f", good$pair, good$slot)
  # the pairs are the ledger's (its row headers; their one home is the collector's worker.js)
  pairs <- sort(unique(unlist(strsplit(coverage$coins[!is.na(coverage$coins)], ";", fixed = TRUE))))
  pairs <- pairs[nzchar(pairs)]
  w0 <- as.numeric(window$start)
  w1 <- as.numeric(window$end)
  rows <- list()
  det <- list()
  for (i in seq_along(pairs)) {
    r <- hl_q8_pair(pairs[i], b[b$market == pairs[i], , drop = FALSE],
                    tr[tr$coin == pairs[i], , drop = FALSE], good_keys, w0, w1)
    rows[[i]] <- r$row
    det[[i]] <- r$details
  }
  hl_q_result("Q8 trades vs bars", "15m", hl_q_bind(rows), hl_q_bind(det))
}
