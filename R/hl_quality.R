# Hyperliquid data-quality checks Q1-Q7 and Q9 (JohnGavin/historical#1099, plan v7 s4).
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
# Q8 (trades against bars) and Q10 (pre-listing bars) are NOT here: Q8 needs the
# trade collector's data (G5), which does not exist yet, and Q10 was added later
# by #1103 and is not in the set this step covers.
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

hl_q4_grains <- function(bars_15m = NULL, bars_1h = NULL, bars_1d = NULL) {
  need <- c("high", "volume_base")
  g <- list(`15m` = if (!is.null(bars_15m)) hl_q_prepare(bars_15m, "15m", need),
            `1h` = if (!is.null(bars_1h)) hl_q_prepare(bars_1h, "1h", need),
            `1d` = if (!is.null(bars_1d)) hl_q_prepare(bars_1d, "1d", need))
  comps <- list(
    list(id = "volume 15m -> 1h", child = "15m", parent = "1h", what = "vol"),
    list(id = "volume 1h -> 1d", child = "1h", parent = "1d", what = "vol"),
    list(id = "volume 15m -> 1d", child = "15m", parent = "1d", what = "vol"),
    list(id = "daily high = max hourly high", child = "1h", parent = "1d", what = "hi")
  )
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
  for (m in unique(d$market)) {
    x <- d[d$market == m & !is.na(d$tsec) & !duplicated(d[c("market", "tsec")]), , drop = FALSE]
    x <- x[order(x$tsec), , drop = FALSE]
    n <- nrow(x)
    span_days <- if (n > 0L) (max(x$tsec) - min(x$tsec)) / 86400 else 0
    if (span_days < burnin_days) {
      rows[[m]] <- hl_q_row(m, "INDETERMINATE", 0L,
                            sprintf("burn-in incomplete: %.0f of %d days of history", span_days, burnin_days))
      next
    }
    el <- !is.na(x$close) & !is.na(x$volume_base) & x$volume_base > 0
    same <- c(FALSE, el[-1] & el[-n] & diff(x$tsec) == step &
                !is.na(x$close[-1]) & !is.na(x$close[-n]) & x$close[-1] == x$close[-n])
    rid <- cumsum(!same)
    r_id <- rid[el]
    if (length(r_id) == 0L) {
      rows[[m]] <- hl_q_row(m, "INDETERMINATE", 0L, "no bars with non-zero volume")
      next
    }
    len <- as.integer(tapply(rep(1L, length(r_id)), r_id, sum))
    start <- as.numeric(tapply(x$tsec[el], r_id, min))
    burn_end <- min(x$tsec) + burnin_days * 86400
    in_burn <- start < burn_end
    if (!any(in_burn)) {
      rows[[m]] <- hl_q_row(m, "INDETERMINATE", 0L, "no runs in the burn-in window")
      next
    }
    thr <- as.numeric(stats::quantile(len[in_burn], quantile, type = 1, names = FALSE))
    exceeds <- !in_burn & len > thr
    shown <- len >= 2L
    if (any(shown)) {
      det[[m]] <- data.frame(market = m, run_start = hl_q_time_out(start[shown], grain),
                             n_bars = len[shown], limit = thr, in_burnin = in_burn[shown],
                             exceeds = exceeds[shown], stringsAsFactors = FALSE)
    }
    rows[[m]] <- hl_q_row(m, if (any(exceeds)) "FAIL" else "PASS", sum(exceeds),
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
hl_q7_peg_outliers <- function(bars_by_grain, markets, limit_bps = HLQ_PEG_LIMIT_BPS,
                               peg = HLQ_PEG) {
  if (!is.list(bars_by_grain) || is.null(names(bars_by_grain)) ||
        is.data.frame(bars_by_grain)) {
    hl_q_abort(c("x" = "`bars_by_grain` must be a named list of bar data frames"))
  }
  if (!is.character(markets) || length(markets) == 0L) {
    hl_q_abort(c("x" = "`markets` must be a non-empty character vector"))
  }
  per <- lapply(names(bars_by_grain), function(gr) {
    d <- hl_q_prepare(bars_by_grain[[gr]], gr, c("high", "low"))
    d <- d[d$market %in% markets & !is.na(d$tsec), , drop = FALSE]
    d$dev_bps <- pmax(abs(d$high - peg), abs(d$low - peg)) * 1e4
    d$day <- floor(d$tsec / 86400)
    if (nrow(d) == 0L) return(NULL)
    out <- dplyr::summarise(dplyr::group_by(d, market, day),
                            out = any(dev_bps > limit_bps, na.rm = TRUE),
                            undecided = any(is.na(dev_bps)),
                            max_dev_bps = suppressWarnings(max(dev_bps, na.rm = TRUE)),
                            .groups = "drop")
    out$grain <- gr
    out
  })
  all_g <- dplyr::bind_rows(per)
  rows <- list(); det <- list()
  for (m in markets) {
    a <- if (is.null(all_g)) NULL else all_g[all_g$market == m, , drop = FALSE]
    if (is.null(a) || nrow(a) == 0L) {
      rows[[m]] <- hl_q_row(m, "INDETERMINATE", 0L, "no bars for this market")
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
      n_real_depeg_days = sum(cls == "real_depeg"))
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
