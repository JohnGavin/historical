# Closed-market hourly test for xyz stock perps (#1080 step 1; #1090 shares the
# market list). Pre-registered in docs/prereg/closed-market-hourly-1080.md.
#
# Question: does the hourly funding `premium` (perp over oracle) predict the next
# hour's perp return more strongly when the NYSE regular session is shut?
#
# This file holds only pure functions. It is tested on SYNTHETIC fixtures
# (tests/testthat/test-hl-closed-market.R). It is NOT wired into any target:
# running it on real Hyperliquid data is a separate, owner-visible step (L2).
#
# Every number the pre-registration fixes lives in `cm_prereg()`, once.

#' The pre-registered constants (one home)
#'
#' @return A named list. Changing any value after the real-data run is a
#'   protocol deviation and must be recorded as one.
#' @noRd
cm_prereg <- function() {
  list(
    t_bar            = 3,      # |t| bar for the headline interaction
    t_bar_side       = 2,      # |t| bar for halves, liquid third, skip-one-bar
    power            = 0.8,    # power used for the smallest-detectable-effect
    target_effect    = 0.02,   # closed-minus-open rank IC the post implies (4% - 2%)
    min_trades       = 20L,    # minimum trades in the RETURN bar
    min_closed_bars  = 2000L,  # minimum usable closed-session bars
    min_clusters     = 200L,   # minimum distinct closed hours
    premium_window_h = 24L,    # signal = premium minus mean of the prior 24 hours
    premium_min_n    = 12L,    # ... needing at least 12 of those 24 present
    conv_min_rows    = 500L,   # funding-hour convention check: hourly rows needed to decide
    conv_min_slots   = 9L,     # ... of the 12 five-minute slots in each window
    conv_margin      = 0.9     # ... smaller mean abs difference must be below 0.9 x the larger
  )
}

#' The pre-registered constants for the 5-minute test (#1090; one home)
#'
#' Two signals (S1 premium-to-oracle, S2 own 15-minute return). The XYZ100 lead
#' signal (the former S3) is dropped: it is the same number for every market in
#' a slot, so a per-slot cross-market rank correlation is undefined for it and a
#' shuffle across markets changes nothing.
#'
#' @return A named list. `tail` is the one-sided tail probability applied to
#'   every null-based test of the family: `alpha / n_signals`.
#' @noRd
cm_prereg_1090 <- function() {
  p <- list(
    alpha            = 0.01,   # family-wise level over the signals
    n_signals        = 2L,     # S1 and S2
    ic_closed_min    = 0.03,   # closed-session rank IC, at least
    ic_gap_min       = 0.02,   # closed minus regular rank IC, at least
    min_weeks        = 8L,     # weeks of data before a verdict
    min_weekend_blocks = 8L,   # complete weekend blocks before a verdict
    min_coverage     = 0.9,    # slot coverage in the closed blocks
    n_shuffles       = 2000L   # shuffles of the signal across markets within a slot
  )
  p$tail <- p$alpha / p$n_signals
  p
}

#' A percentile as text without trailing zeros (for sealed text and the document)
#' @param x Fraction in (0, 1).
#' @return e.g. `"99.5th"`.
#' @noRd
cm_pct_label <- function(x) paste0(format(100 * x, digits = 6, trim = TRUE), "th")

# ---- 1. Which xyz markets are US-listed ------------------------------------

#' Classify xyz markets as US-listed from `perp_markets` (machine-readable)
#'
#' The rule is applied to the committed `perp_markets` table, whose `long_name`
#' ends in the listing venue (for example `(Nasdaq: AAPL)`), whose `category` is
#' stock / etf / index / fx / commodity, and whose `definition` names the index.
#' Nothing is typed by hand: a market none of the rules can place gets
#' `us_class = NA` and `source = "# MANUAL: no source"`, and is OUT of scope
#' until a machine-readable source classifies it.
#'
#' @param long_name,category,definition Character vectors, same length
#'   (rows of `perp_markets`).
#' @return A data frame: `us_class` (one of `us_stock_or_etf`, `us_index`,
#'   `non_us_listed`, `non_us_index`, `not_equity`, or NA), `in_scope`
#'   (logical, NA when unclassified) and `source`.
#' @export
hl_us_listing_class <- function(long_name, category, definition) {
  n <- length(long_name)
  if (length(category) != n || length(definition) != n) {
    cli::cli_abort(c("x" = "{.arg long_name}, {.arg category} and {.arg definition} must have equal length."))
  }
  us_venue  <- grepl("\\((Nasdaq|NYSE Arca|NYSE|Cboe BZX): [^)]+\\)\\s*$", long_name)
  any_venue <- grepl("\\([A-Za-z0-9 ]+: [^)]+\\)\\s*$", long_name)
  us_class <- rep(NA_character_, n)
  src <- rep("# MANUAL: no source", n)
  set <- function(idx, cls, s) {
    idx <- idx & is.na(us_class)
    us_class[idx] <<- cls
    src[idx] <<- s
  }
  set(us_venue,  "us_stock_or_etf", "perp_markets.long_name listing venue")
  set(any_venue, "non_us_listed",   "perp_markets.long_name listing venue")
  cat_ok <- !is.na(category)
  set(cat_ok & category %in% c("commodity", "fx"), "not_equity", "perp_markets.category")
  us_def <- !is.na(definition) & grepl("U\\.S\\.", definition)
  set(cat_ok & category == "index" & us_def,  "us_index",     "perp_markets.definition")
  set(cat_ok & category == "index" & !us_def, "non_us_index", "perp_markets.definition")
  in_scope <- ifelse(is.na(us_class), NA, us_class %in% c("us_stock_or_etf", "us_index"))
  data.frame(us_class = us_class, in_scope = in_scope, source = src,
             stringsAsFactors = FALSE)
}

# ---- 2. The panel: signal strictly before return ---------------------------

.cm_prior_mean <- function(p, w, min_n) {
  n <- length(p)
  ok <- !is.na(p)
  cs <- c(0, cumsum(ifelse(ok, p, 0)))
  cn <- c(0, cumsum(ok))
  idx <- seq_len(n)
  lo <- pmax(idx - w, 1L)
  s <- cs[idx] - cs[lo]
  k <- cn[idx] - cn[lo]
  ifelse(k >= min_n, s / k, NA_real_)
}

#' Build the hourly signal / return panel
#'
#' Convention (see the pre-registration): a funding row stamped T describes the
#' hour ENDING at T (the premium is averaged over the hour, then paid at T). It
#' is therefore known at T. The return bar opens at `T + skip` hours, so with
#' `skip = 0` the signal is strictly before the bar it predicts; `skip = 1` is
#' the leak guard (one bar between signal and return).
#'
#' `y` is the long perp's return over the bar, `log(close / open)`, minus the
#' funding the long pays over that bar (the funding row stamped at the bar's
#' close). `z` is the premium minus its mean over the prior 24 hourly slots.
#' A bar is dropped when it has fewer than `min_trades` trades, is untraded,
#' or when the return bar or the signal hour straddles 09:30 New York on a
#' trading day (a weekend or holiday has no open, so nothing is dropped).
#'
#' @param funding Data frame: `coin`, `time` (POSIXct), `premium`, `funding_rate`.
#' @param bars Data frame: `coin`, `time` (POSIXct bar open), `open`, `close`,
#'   `n_trades`, `traded`. One-hour bars.
#' @param skip Integer >= 0: whole bars between the signal stamp and the return bar.
#' @param min_trades Minimum `n_trades` in the return bar.
#' @param sessions Function mapping a POSIXct vector to the NYSE session factor
#'   (default `nyse_session`).
#' @param straddles Function `(bar_open, minutes)` -> logical (default
#'   `nyse_straddles_open`).
#' @return A data frame: `coin`, `signal_time`, `bar_open`, `z`, `y`, `n_trades`,
#'   `session`, `closed` (TRUE when the session is not `regular`).
#' @export
cm_build_panel <- function(funding, bars, skip = 0L,
                           min_trades = cm_prereg()$min_trades,
                           sessions = nyse_session,
                           straddles = nyse_straddles_open) {
  p <- cm_prereg()
  need_f <- c("coin", "time", "premium", "funding_rate")
  need_b <- c("coin", "time", "open", "close", "n_trades", "traded")
  if (!all(need_f %in% names(funding)) || !all(need_b %in% names(bars))) {
    cli::cli_abort(c("x" = "Missing columns.",
                     "i" = "funding needs {.field {need_f}}; bars need {.field {need_b}}."))
  }
  if (!is.numeric(skip) || length(skip) != 1L || is.na(skip) || skip < 0 || skip != round(skip)) {
    cli::cli_abort("{.arg skip} must be a single whole number >= 0.")
  }
  H <- 3600
  hr <- function(x) round(as.numeric(x) / H) * H
  f <- data.frame(coin = funding$coin, t = hr(funding$time),
                  premium = funding$premium, rate = funding$funding_rate,
                  stringsAsFactors = FALSE)
  if (anyDuplicated(f[c("coin", "t")]) > 0L) {
    cli::cli_abort("Duplicate (coin, hour) funding rows: the join would be ambiguous.")
  }
  b <- data.frame(coin = bars$coin, t = hr(bars$time), open = bars$open,
                  close = bars$close, n_trades = bars$n_trades,
                  traded = bars$traded, stringsAsFactors = FALSE)
  if (anyDuplicated(b[c("coin", "t")]) > 0L) {
    cli::cli_abort("Duplicate (coin, hour) bars: the join would be ambiguous.")
  }

  # z: premium minus its prior-24-slot mean, on a complete hourly grid per coin
  f$z <- NA_real_
  for (cn in unique(f$coin)) {
    i <- which(f$coin == cn)
    grid <- seq(min(f$t[i]), max(f$t[i]), by = H)
    pv <- rep(NA_real_, length(grid))
    pv[match(f$t[i], grid)] <- f$premium[i]
    pm <- .cm_prior_mean(pv, p$premium_window_h, p$premium_min_n)
    f$z[i] <- (pv - pm)[match(f$t[i], grid)]
  }

  out <- f[!is.na(f$z), c("coin", "t", "z")]
  names(out)[2] <- "signal_time"
  out$bar_open <- out$signal_time + skip * H
  key <- function(coin, t) paste(coin, t, sep = "|")
  kb <- match(key(out$coin, out$bar_open), key(b$coin, b$t))
  kf <- match(key(out$coin, out$bar_open + H), key(f$coin, f$t))
  out$open <- b$open[kb]; out$close <- b$close[kb]
  out$n_trades <- b$n_trades[kb]; out$traded <- b$traded[kb]
  out$paid <- f$rate[kf]
  out$y <- log(out$close / out$open) - out$paid

  bar_ct <- as.POSIXct(out$bar_open, origin = "1970-01-01", tz = "UTC")
  sig_hour_ct <- as.POSIXct(out$signal_time - H, origin = "1970-01-01", tz = "UTC")
  # A bar that spans 09:30 mixes two sessions, but only on a trading day: the
  # clock check alone would also drop the 09:00 bar of every weekend day, where
  # no open happens. `closed` (weekend or holiday) days are therefore exempt.
  mixes <- function(ct) straddles(ct, 60) & as.character(sessions(ct)) != "closed"
  keep <- !is.na(out$y) & is.finite(out$y) & !is.na(out$n_trades) &
    out$n_trades >= min_trades & out$traded %in% TRUE &
    !mixes(bar_ct) & !mixes(sig_hour_ct)
  out <- out[keep, , drop = FALSE]
  bar_ct <- bar_ct[keep]
  out$session <- sessions(bar_ct)
  out$closed <- out$session != "regular"
  out$bar_open <- bar_ct
  out$signal_time <- as.POSIXct(out$signal_time, origin = "1970-01-01", tz = "UTC")
  rownames(out) <- NULL
  out[c("coin", "signal_time", "bar_open", "z", "y", "n_trades", "session", "closed")]
}

# ---- 3. The statistic -------------------------------------------------------

.cm_block_id <- function(bar_open, closed) {
  h <- as.numeric(bar_open)
  u <- sort(unique(h))
  cl <- as.logical(closed)[match(u, h)]
  new <- c(TRUE, diff(u) > 3600 | cl[-1] != cl[-length(cl)])
  cumsum(new)[match(h, u)]
}

#' The time-half cut: the median of the distinct closed bar-open hours
#'
#' Fixed by the sample (hours, not values). The SAME cut splits open and closed
#' bars: half 1 is `bar_open <= cut`, half 2 is `bar_open > cut`.
#' @param panel Needs `bar_open`, `closed`.
#' @return Numeric (seconds since epoch), `NA` if no closed bar.
#' @export
cm_half_cut <- function(panel) {
  hrs <- sort(unique(as.numeric(panel$bar_open[panel$closed %in% TRUE])))
  if (!length(hrs)) NA_real_ else stats::median(hrs)
}

#' The most liquid third of markets
#'
#' Rank by the median number of trades per hourly bar over ALL of a market's
#' bars in the sample, BEFORE the minimum-trades filter and before the 09:30
#' drop, an untraded or missing `n_trades` counting as 0. The third is
#' `ceiling(n_markets / 3)` markets; ties in the median break by coin name
#' (ascending), so the set is deterministic.
#' @param bars Data frame with `coin`, `n_trades`.
#' @return Character vector of coins.
#' @export
cm_liquid_markets <- function(bars) {
  nt <- ifelse(is.na(bars$n_trades), 0, bars$n_trades)
  med <- tapply(nt, bars$coin, stats::median)
  coins <- names(med)
  k <- ceiling(length(coins) / 3)
  ord <- order(-as.numeric(med), coins, method = "radix")
  coins[ord][seq_len(k)]
}

#' The five fits of the verdict, as sub-panels
#' @param panel Output of [cm_build_panel()] at skip 0.
#' @param liquid Coins from [cm_liquid_markets()].
#' @return Named list `all`, `half1`, `half2`, `liquid` of data frames.
#' @export
cm_subsets <- function(panel, liquid) {
  cut <- cm_half_cut(panel)
  b <- as.numeric(panel$bar_open)
  list(all = panel, half1 = panel[b <= cut, , drop = FALSE],
       half2 = panel[b > cut, , drop = FALSE],
       liquid = panel[panel$coin %in% liquid, , drop = FALSE])
}

#' Interaction of premium and the closed-session flag
#'
#' Fits `y ~ z + z:closed + closed` with a separate intercept per market
#' (within-market demeaning) and returns the coefficient on `z:closed` with a
#' standard error clustered by return-bar hour (markets move together, so the
#' independent unit is the hour). The prediction is NEGATIVE: a high premium is
#' followed by a fall, more so when the cash market is shut.
#'
#' `cluster = "block"` clusters instead by run of consecutive hours with the same
#' closed flag (a weeknight, a weekend, an open session). It is a NON-BINDING
#' reported check: the verdict uses the hour-clustered fit only.
#'
#' @param panel Output of [cm_build_panel()] (needs `coin`, `bar_open`, `z`, `y`,
#'   `closed`).
#' @param cluster `"hour"` (binding) or `"block"` (reported check).
#' @return One-row data frame: `estimate`, `se`, `t`, `n`, `n_clusters`,
#'   `z_main_estimate`, `z_main_t`.
#' @export
cm_interaction <- function(panel, cluster = c("hour", "block")) {
  cluster <- match.arg(cluster)
  need <- c("coin", "bar_open", "z", "y", "closed")
  if (!all(need %in% names(panel))) {
    cli::cli_abort(c("x" = "{.arg panel} needs columns {.field {need}}."))
  }
  d <- panel[stats::complete.cases(panel[need]), , drop = FALSE]
  na_row <- data.frame(estimate = NA_real_, se = NA_real_, t = NA_real_,
                       n = nrow(d), n_clusters = NA_integer_,
                       z_main_estimate = NA_real_, z_main_t = NA_real_)
  cl <- if (cluster == "hour") as.numeric(d$bar_open) else
    .cm_block_id(d$bar_open, d$closed)
  g <- length(unique(cl))
  if (nrow(d) < 10L || g < 3L || !any(d$closed) || all(d$closed)) return(na_row)
  X <- cbind(z = d$z, zc = d$z * d$closed, c = as.numeric(d$closed))
  dm <- function(v) v - stats::ave(v, d$coin)
  Xd <- apply(X, 2, dm)
  yd <- dm(d$y)
  xtx <- crossprod(Xd)
  if (qr(xtx)$rank < ncol(Xd)) return(na_row)
  bread <- solve(xtx)
  beta <- as.numeric(bread %*% crossprod(Xd, yd))
  e <- as.numeric(yd - Xd %*% beta)
  sc <- rowsum(Xd * e, group = cl)            # one row of X'e per cluster
  meat <- crossprod(sc)
  V <- (g / (g - 1)) * bread %*% meat %*% bread
  se <- sqrt(diag(V))
  data.frame(estimate = beta[2], se = se[2], t = beta[2] / se[2], n = nrow(d),
             n_clusters = g, z_main_estimate = beta[1], z_main_t = beta[1] / se[1])
}

# ---- 4. Power: counts only --------------------------------------------------

#' Smallest standardised effect the sample can detect
#'
#' With a standardised predictor and outcome, the standard error of a slope is
#' about `1 / sqrt(n_eff)`. To reach `|t| >= t_bar` with the stated power the
#' true standardised effect must be at least `(t_bar + z_power) / sqrt(n_eff)`.
#' Uses only the number of independent units, never a value of premium or return.
#'
#' @param n_eff Effective number of independent units (positive).
#' @param t_bar The |t| bar (default the pre-registered one).
#' @param power Power in (0.5, 1).
#' @return Numeric vector, same length as `n_eff`.
#' @export
cm_min_detectable_effect <- function(n_eff, t_bar = cm_prereg()$t_bar,
                                     power = cm_prereg()$power) {
  if (!is.numeric(n_eff) || anyNA(n_eff) || any(n_eff <= 0)) {
    cli::cli_abort("{.arg n_eff} must be positive numbers.")
  }
  if (!is.numeric(power) || length(power) != 1L || power <= 0.5 || power >= 1) {
    cli::cli_abort("{.arg power} must be a single number in (0.5, 1).")
  }
  (t_bar + stats::qnorm(power)) / sqrt(n_eff)
}

#' Sample-size counts for the power calculation (no premium or return values)
#'
#' Runs [cm_build_panel()] on COPIES of the inputs in which every premium,
#' funding rate and price is replaced by a constant wherever it is present, so
#' only availability, trade counts, session labels and timestamps enter. The
#' result cannot depend on any premium or return value.
#'
#' @inheritParams cm_build_panel
#' @return A one-row data frame: `n_markets`, `n_bars`, `n_closed_bars`,
#'   `n_closed_hours` and `n_open_hours` (distinct hours), `n_closed_blocks`
#'   (runs of consecutive closed hours; `n_long_blocks` of 24 hours or more are
#'   weekends and holidays, `n_short_blocks` weeknights), the closed hours in
#'   each time half, `first`, `last`.
#' @export
cm_sample_counts <- function(funding, bars, skip = 0L,
                             min_trades = cm_prereg()$min_trades, ...) {
  f <- funding
  f$premium <- ifelse(is.na(f$premium), NA_real_, 1)
  f$funding_rate <- ifelse(is.na(f$funding_rate), NA_real_, 0)
  b <- bars
  b$open <- ifelse(is.na(b$open), NA_real_, 1)
  b$close <- ifelse(is.na(b$close), NA_real_, 1)
  pn <- cm_build_panel(f, b, skip = skip, min_trades = min_trades, ...)
  cl <- pn[pn$closed, , drop = FALSE]
  hrs <- sort(unique(as.numeric(cl$bar_open)))
  run_len <- if (length(hrs)) as.numeric(table(cumsum(c(TRUE, diff(hrs) > 3600)))) else numeric()
  mid <- cm_half_cut(pn)
  per_mkt <- as.numeric(table(cl$coin))
  data.frame(
    n_markets = length(unique(pn$coin)), n_bars = nrow(pn),
    n_closed_bars = nrow(cl), n_closed_hours = length(hrs),
    n_open_hours = length(unique(as.numeric(pn$bar_open[!pn$closed]))),
    n_closed_blocks = length(run_len),
    n_long_blocks = sum(run_len >= 24),     # weekends and holidays
    n_short_blocks = sum(run_len < 24),     # weeknights
    n_closed_hours_half1 = sum(hrs <= mid), n_closed_hours_half2 = sum(hrs > mid),
    closed_bars_per_market_min = if (length(per_mkt)) min(per_mkt) else NA_real_,
    closed_bars_per_market_median = if (length(per_mkt)) stats::median(per_mkt) else NA_real_,
    first = if (nrow(pn)) min(pn$bar_open) else as.POSIXct(NA),
    last  = if (nrow(pn)) max(pn$bar_open) else as.POSIXct(NA)
  )
}

#' Effective number of independent hours for the INTERACTION
#'
#' The interaction compares the slope in closed hours with the slope in open
#' hours, so its information is `n * p * (1 - p)` with `p` the closed share of
#' hours, which is `n_closed * n_open / (n_closed + n_open)`. Counts only.
#'
#' @param n_closed_hours,n_open_hours Distinct hours with a usable bar.
#' @return Numeric.
#' @export
cm_n_eff_interaction <- function(n_closed_hours, n_open_hours) {
  both <- c(n_closed_hours, n_open_hours)
  if (!is.numeric(both) || anyNA(both) || any(both <= 0)) {
    cli::cli_abort("Hour counts must be positive numbers.")
  }
  n_closed_hours * n_open_hours / (n_closed_hours + n_open_hours)
}

# ---- 5. PASS / FAIL / INDETERMINATE ----------------------------------------

#' The pre-registered verdict
#'
#' @param main,skip1,half1,half2,liquid Outputs of [cm_interaction()] for the
#'   full sample, the skip-one-bar variant, the two time halves and the most
#'   liquid third of markets.
#' @param n_closed_bars,n_closed_hours Counts from [cm_sample_counts()].
#' @param mde Smallest detectable standardised effect ([cm_min_detectable_effect()]
#'   at [cm_n_eff_interaction()]).
#' @param oracle_known Logical: TRUE only when the oracle's closed-hours
#'   behaviour has been determined and recorded before the run.
#' @param convention Outcome of [cm_convention_check()]: `"ending"` or
#'   `"starting"`. Anything else (including `"could_not_decide"`) is INDETERMINATE.
#' @return A list: `verdict` (PASS / FAIL / INDETERMINATE), `reason` and
#'   `caveats` (character, possibly empty).
#' @export
cm_verdict <- function(main, skip1, half1, half2, liquid,
                       n_closed_bars, n_closed_hours, mde, oracle_known,
                       convention = NA_character_) {
  p <- cm_prereg()
  out <- function(v, r, caveats = character()) {
    list(verdict = v, reason = r, caveats = caveats)
  }
  if (!isTRUE(oracle_known)) {
    return(out("INDETERMINATE", "oracle behaviour in closed hours is unknown"))
  }
  if (!(length(convention) == 1L && convention %in% c("ending", "starting"))) {
    return(out("INDETERMINATE", "the funding-hour convention could not be decided"))
  }
  if (is.na(n_closed_bars) || n_closed_bars < p$min_closed_bars) {
    return(out("INDETERMINATE", "fewer closed-session bars than the minimum"))
  }
  if (is.na(n_closed_hours) || n_closed_hours < p$min_clusters) {
    return(out("INDETERMINATE", "fewer distinct closed hours than the minimum"))
  }
  tt <- c(main$t, skip1$t, half1$t, half2$t, liquid$t)
  est <- c(main$estimate, skip1$estimate, half1$estimate, half2$estimate, liquid$estimate)
  if (anyNA(tt) || anyNA(est)) {
    return(out("INDETERMINATE", "an estimate could not be computed"))
  }
  neg <- function(x) x$estimate < 0
  # Pre-registered refutation branch: the wrong sign at or beyond the bar is a
  # FAIL whatever the power. Without it FAIL is unreachable on this sample.
  if (!neg(main) && main$t >= p$t_bar) {
    return(out("FAIL", "refuted: the interaction is at or beyond the bar in the wrong sign"))
  }
  pass <- neg(main) && main$t <= -p$t_bar &&
    all(vapply(list(skip1, half1, half2, liquid),
               function(x) neg(x) && x$t <= -p$t_bar_side, logical(1)))
  if (pass) {
    return(out("PASS", "all pre-registered conditions met",
               caveats = "survivor_only_population"))
  }
  if (is.na(mde) || mde > p$target_effect) {
    return(out("INDETERMINATE",
               "underpowered: the smallest detectable effect exceeds the target effect, so a miss is not a refutation"))
  }
  out("FAIL", "adequately powered and a pre-registered condition was not met")
}

# ---- 6. Funding-hour convention check (compares premium with premium) ------

#' Which hour does a funding row describe? (pre-registered decision rule)
#'
#' For each hourly funding row stamped `T`, compare its premium with the mean
#' 5-minute premium over `[T - 1h, T)` ("ending", the pre-registered convention)
#' and over `[T, T + 1h)` ("starting"). A window counts only with at least
#' `conv_min_slots` of its 12 slots present. Uses premium only, never a return.
#'
#' Outcome: `"ending"` or `"starting"` when at least `conv_min_rows` rows have
#' both windows and the smaller mean absolute difference is below
#' `conv_margin` times the larger; otherwise `"could_not_decide"` (too few rows,
#' a tie, or a gap inside the margin). `could_not_decide` makes the verdict
#' INDETERMINATE ([cm_verdict()]).
#'
#' @param hourly Data frame `coin`, `time` (POSIXct), `premium`.
#' @param five Data frame `coin`, `time` (POSIXct slot start), `premium`.
#' @return A one-row data frame: `outcome`, `n_rows`, `mad_ending`,
#'   `mad_starting`.
#' @export
cm_convention_check <- function(hourly, five) {
  p <- cm_prereg()
  H <- 3600
  need <- c("coin", "time", "premium")
  if (!all(need %in% names(hourly)) || !all(need %in% names(five))) {
    cli::cli_abort(c("x" = "Both inputs need columns {.field {need}}."))
  }
  hs <- round(as.numeric(hourly$time) / H) * H
  bucket <- floor(as.numeric(five$time) / H) * H     # the hour a slot starts in
  key <- paste(five$coin, bucket, sep = "|")
  ok <- !is.na(five$premium)
  cnt <- tapply(ok, key, sum)
  sm <- tapply(ifelse(ok, five$premium, 0), key, sum)
  win <- function(coin, start) {
    k <- paste(coin, start, sep = "|")
    n <- as.numeric(cnt[k]); s <- as.numeric(sm[k])
    ifelse(!is.na(n) & n >= p$conv_min_slots, s / n, NA_real_)
  }
  m_end   <- win(hourly$coin, hs - H)   # [T-1h, T)
  m_start <- win(hourly$coin, hs)       # [T, T+1h)
  use <- !is.na(hourly$premium) & !is.na(m_end) & !is.na(m_start)
  n <- sum(use)
  if (n == 0L) {
    return(data.frame(outcome = "could_not_decide", n_rows = 0L,
                      mad_ending = NA_real_, mad_starting = NA_real_,
                      stringsAsFactors = FALSE))
  }
  mad_e <- mean(abs(hourly$premium[use] - m_end[use]))
  mad_s <- mean(abs(hourly$premium[use] - m_start[use]))
  outcome <- "could_not_decide"
  if (n >= p$conv_min_rows) {
    if (mad_e < p$conv_margin * mad_s) outcome <- "ending"
    if (mad_s < p$conv_margin * mad_e) outcome <- "starting"
  }
  data.frame(outcome = outcome, n_rows = n, mad_ending = mad_e,
             mad_starting = mad_s, stringsAsFactors = FALSE)
}

# ---- 7. Figures in the pre-registration document (generated, then checked) --

#' Every derived figure the pre-registration states, from the committed inputs
#'
#' The document marks each such figure as `<!--fig:KEY-->value<!--/fig-->`;
#' [cm_check_doc_figures()] compares them with this function, so a figure cannot
#' drift from its source or be typed by hand.
#'
#' @param population Data frame read from `data/hl_xyz_us_markets.csv`.
#' @param counts Data frame `key`, `value` read from
#'   `data/hl_closed_market_counts.csv` (written by
#'   `scripts/closed_market_sample_counts.R`; counts only).
#' @param population_file Path of the population CSV (for its sha256).
#' @return Named character vector.
#' @export
cm_doc_figures <- function(population, counts, population_file) {
  p <- cm_prereg(); q <- cm_prereg_1090()
  fmt <- function(x) format(x, big.mark = ",", scientific = FALSE, trim = TRUE)
  cn <- stats::setNames(as.character(counts$value), counts$key)
  num <- function(k) as.numeric(cn[[k]])
  inscope <- population$in_scope %in% TRUE
  delisted <- population$is_delisted %in% TRUE
  n_eff <- cm_n_eff_interaction(num("closed_hours"), num("open_hours"))
  mde <- cm_min_detectable_effect(n_eff)
  open_bars <- num("usable_bars") - num("closed_bars")
  n_eff_bars <- cm_n_eff_interaction(num("closed_bars"), open_bars)
  need <- ((p$t_bar + stats::qnorm(p$power)) / p$target_effect)^2
  w1090 <- ((p$t_bar + stats::qnorm(p$power)) / q$ic_closed_min)^2
  const <- function(x, prefix) {
    v <- vapply(x, function(e) format(e, big.mark = ",", trim = TRUE), character(1))
    stats::setNames(v, paste0(prefix, names(x)))
  }
  c(
    const(p, "c_"), const(q, "c1090_"),
    n_xyz = fmt(nrow(population)),
    n_in_scope = fmt(sum(inscope)),
    n_us_stock_etf = fmt(sum(population$us_class %in% "us_stock_or_etf")),
    n_us_index = fmt(sum(population$us_class %in% "us_index")),
    n_out_scope = fmt(sum(population$in_scope %in% FALSE)),
    n_unclassified = fmt(sum(is.na(population$in_scope))),
    n_delisted = fmt(sum(delisted)),
    n_delisted_unclassified = fmt(sum(delisted & is.na(population$in_scope))),
    n_delisted_in_scope = fmt(sum(delisted & inscope)),
    population_sha256 = digest::digest(file = population_file, algo = "sha256"),
    data_end = cn[["data_end"]],
    funding_first = cn[["funding_first"]],
    funding_rows = fmt(num("funding_rows")),
    bars_first = cn[["bars_first"]],
    hourly_bars = fmt(num("hourly_bars")),
    untraded_bars = fmt(num("untraded_bars")),
    usable_bars = fmt(num("usable_bars")),
    n_markets = fmt(num("markets")),
    closed_bars = fmt(num("closed_bars")),
    closed_hours = fmt(num("closed_hours")),
    closed_hours_half = fmt(num("closed_hours_half1")),
    open_hours = fmt(num("open_hours")),
    closed_blocks = fmt(num("closed_blocks")),
    long_blocks = fmt(num("long_blocks")),
    short_blocks = fmt(num("short_blocks")),
    per_market_min = fmt(num("closed_per_market_min")),
    per_market_median = fmt(num("closed_per_market_median")),
    closed_bars_skip1 = fmt(num("closed_bars_skip1")),
    closed_bars_skip2 = fmt(num("closed_bars_skip2")),
    closed_bars_mt10 = fmt(num("closed_bars_mt10")),
    closed_bars_mt50 = fmt(num("closed_bars_mt50")),
    n_eff = fmt(round(n_eff)),
    mde = sprintf("%.3f", mde),
    mde_bars = sprintf("%.4f", cm_min_detectable_effect(n_eff_bars)),
    n_eff_needed = fmt(round(need)),
    ratio_n = fmt(round(need / n_eff)),
    ratio_effect = sprintf("%.1f", mde / p$target_effect),
    shuffle_pct = cm_pct_label(1 - q$tail),
    boot_pct = cm_pct_label(q$tail),
    windows_1090 = fmt(round(w1090)),
    slots_1090 = fmt(round(3 * w1090))
  )
}

#' Compare the marked figures in the document with the generated ones
#'
#' @param doc_text Character vector (lines of the document).
#' @param figures Output of [cm_doc_figures()].
#' @return A data frame `key`, `problem` (`"differs"`, `"unknown key"` or
#'   `"not in document"`) with one row per problem; zero rows means they agree.
#' @export
cm_check_doc_figures <- function(doc_text, figures) {
  txt <- paste(doc_text, collapse = "\n")
  m <- gregexpr("<!--fig:([a-z0-9_]+)-->(.*?)<!--/fig-->", txt, perl = TRUE)[[1]]
  keys <- character(); vals <- character()
  if (m[1] != -1L) {
    hits <- regmatches(txt, list(m))[[1]]
    keys <- sub("^<!--fig:([a-z0-9_]+)-->.*$", "\\1", hits, perl = TRUE)
    vals <- sub("^<!--fig:[a-z0-9_]+-->(.*?)<!--/fig-->$", "\\1", hits, perl = TRUE)
  }
  bad <- data.frame(key = character(), problem = character(), stringsAsFactors = FALSE)
  add <- function(k, pr) bad[nrow(bad) + 1L, ] <<- list(k, pr)
  for (i in seq_along(keys)) {
    if (!keys[i] %in% names(figures)) add(keys[i], "unknown key")
    else if (!identical(vals[i], unname(figures[[keys[i]]]))) add(keys[i], "differs")
  }
  for (k in setdiff(names(figures), keys)) add(k, "not in document")
  bad
}
