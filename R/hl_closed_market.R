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
    premium_min_n    = 12L     # ... needing at least 12 of those 24 present
  )
}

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

#' Interaction of premium and the closed-session flag
#'
#' Fits `y ~ z + z:closed + closed` with a separate intercept per market
#' (within-market demeaning) and returns the coefficient on `z:closed` with a
#' standard error clustered by return-bar hour (markets move together, so the
#' independent unit is the hour). The prediction is NEGATIVE: a high premium is
#' followed by a fall, more so when the cash market is shut.
#'
#' @param panel Output of [cm_build_panel()] (needs `coin`, `bar_open`, `z`, `y`,
#'   `closed`).
#' @return One-row data frame: `estimate`, `se`, `t`, `n`, `n_clusters`,
#'   `z_main_estimate`, `z_main_t`.
#' @export
cm_interaction <- function(panel) {
  need <- c("coin", "bar_open", "z", "y", "closed")
  if (!all(need %in% names(panel))) {
    cli::cli_abort(c("x" = "{.arg panel} needs columns {.field {need}}."))
  }
  d <- panel[stats::complete.cases(panel[need]), , drop = FALSE]
  na_row <- data.frame(estimate = NA_real_, se = NA_real_, t = NA_real_,
                       n = nrow(d), n_clusters = NA_integer_,
                       z_main_estimate = NA_real_, z_main_t = NA_real_)
  cl <- as.numeric(d$bar_open)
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
  mid <- if (length(hrs)) stats::median(hrs) else NA_real_
  data.frame(
    n_markets = length(unique(pn$coin)), n_bars = nrow(pn),
    n_closed_bars = nrow(cl), n_closed_hours = length(hrs),
    n_open_hours = length(unique(as.numeric(pn$bar_open[!pn$closed]))),
    n_closed_blocks = length(run_len),
    n_long_blocks = sum(run_len >= 24),     # weekends and holidays
    n_short_blocks = sum(run_len < 24),     # weeknights
    n_closed_hours_half1 = sum(hrs <= mid), n_closed_hours_half2 = sum(hrs > mid),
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
#' @return A list: `verdict` (PASS / FAIL / INDETERMINATE) and `reason`.
#' @export
cm_verdict <- function(main, skip1, half1, half2, liquid,
                       n_closed_bars, n_closed_hours, mde, oracle_known) {
  p <- cm_prereg()
  out <- function(v, r) list(verdict = v, reason = r)
  if (!isTRUE(oracle_known)) {
    return(out("INDETERMINATE", "oracle behaviour in closed hours is unknown"))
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
  pass <- neg(main) && main$t <= -p$t_bar &&
    all(vapply(list(skip1, half1, half2, liquid),
               function(x) neg(x) && x$t <= -p$t_bar_side, logical(1)))
  if (pass) return(out("PASS", "all pre-registered conditions met"))
  if (is.na(mde) || mde > p$target_effect) {
    return(out("INDETERMINATE",
               "underpowered: the smallest detectable effect exceeds the target effect, so a miss is not a refutation"))
  }
  out("FAIL", "adequately powered and a pre-registered condition was not met")
}
