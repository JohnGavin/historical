# Kalshi release distributions as a sizing input (#1215, Step 2)
#
# The one pre-registered pooled test (plan "Step 2", with "Revision 1 to the Step 1 gate"):
# does the percentile u of the Kalshi implied standard deviation s, among earlier events of the
# same type, predict the size of the release-day move, and does halving a stated basket on
# above-median days leave its Sharpe ratio, after cost, at or above the unmanaged one?
#
# Everything here is pure: the functions take data frames and return data frames, so each is
# tested with hand-built fixtures. The orchestrator hd_kalshi_step2() is the only entry point
# the pipeline needs. Nothing is tuned: every constant is a pre-registered default argument.
#
# Chain, in this order:
#   1. u and the event days (one row per release date);
#   2. the outcomes (normalised absolute close-to-close moves);
#   3. the regression with month-clustered (CR1) standard errors, and its robustness variants;
#   4. the decision rule on the equal-risk basket;
#   5. hd_kalshi_step2(): all of it, plus the pass rule.

# -- 1. u and the event days ------------------------------------------------------------

#' Percentile u of s among strictly earlier events of one type
#'
#' `s` is rounded to `digits` (0.01 of the series unit). For each event the percentile is
#' taken among the events of the same series with a strictly earlier date: the share of those
#' priors with a smaller rounded `s`, plus half the share tied with it (mid-ranks). It is
#' `NA` when the event has fewer than `prior_min` priors. Expanding window, no look-ahead.
#'
#' @param s Numeric values of one series (one release type). `NA` is an error: drop
#'   unusable events first.
#' @param date Dates, same length as `s`.
#' @param prior_min Minimum number of priors. Default 8.
#' @param digits Rounding digits. Default 2.
#' @return Numeric vector in `[0, 1]`, same length and order as `s`.
#' @family kalshi
#' @export
#' @examples
#' hd_kalshi_u(c(1, 2, 3, 2), as.Date("2024-01-01") + 0:3, prior_min = 2L)
hd_kalshi_u <- function(s, date, prior_min = 8L, digits = 2L) {
  if (!is.numeric(s) || anyNA(s) || length(date) != length(s) || anyNA(date)) {
    cli::cli_abort(c("x" = "{.arg s} must be numeric without {.code NA}, and {.arg date} the same length without {.code NA}."),
                   class = "hd_kalshi_bad_value")
  }
  r <- round(s, digits)
  vapply(seq_along(r), function(i) {
    pri <- r[date < date[i]]
    m <- length(pri)
    if (m < prior_min || m == 0L) return(NA_real_)
    (sum(pri < r[i] - 1e-9) + 0.5 * sum(abs(pri - r[i]) < 1e-9)) / m
  }, numeric(1))
}

#' One row per release date: u, the halve flag and the event type
#'
#' Takes the usable events of the given release types, computes `u` ([hd_kalshi_u()]) and the
#' prior median ([hd_kalshi_prior_median()]) per type, keeps the events that have both (at
#' least `prior_min` priors), and collapses to one row per release date. On a date shared by
#' two types the larger `u` is used (and its type is the event type of the day). The day is a
#' halve day when ANY type on it has rounded `s` strictly above its own type's prior median.
#' `is_fed` is `TRUE` when the events table has a Fed rate event on that date, usable or not.
#'
#' @param events Tibble with `type`, `usable`, `release_date` and the column named by `s_col`.
#' @param types Release types to keep (those that passed the gate).
#' @param s_col Column holding the measure: `"s"` (primary), `"s_5_95"` or `"s_halfwidth"`.
#' @param prior_min Minimum priors. Default 8.
#' @param digits Rounding digits. Default 2.
#' @return A tibble: `release_date`, `type`, `u`, `halve`, `is_fed`, `n_types`, sorted by date.
#' @family kalshi
#' @export
hd_kalshi_event_days <- function(events, types, s_col = "s", prior_min = 8L, digits = 2L) {
  .kalshi_check_events(events, c("type", "usable", "release_date", s_col))
  if (length(types) == 0L) {
    cli::cli_abort(c("x" = "No release type to build event days from."), class = "hd_kalshi_bad_value")
  }
  fed_dates <- unique(events$release_date[events$type == "fed"])
  rows <- lapply(types, function(ty) {
    e <- events[events$type == ty & events$usable & !is.na(events[[s_col]]), , drop = FALSE]
    if (nrow(e) == 0L) return(NULL)
    s <- e[[s_col]]
    pm <- hd_kalshi_prior_median(s, e$release_date, prior_min = prior_min, digits = digits)
    u <- hd_kalshi_u(s, e$release_date, prior_min = prior_min, digits = digits)
    keep <- !is.na(u) & !is.na(pm)
    tibble::tibble(release_date = e$release_date[keep], type = ty, u = u[keep],
                   above = round(s[keep], digits) > pm[keep] + 1e-9)
  })
  rows <- dplyr::bind_rows(rows)
  if (nrow(rows) == 0L) {
    cli::cli_abort(c("x" = "No event has {prior_min} prior usable events of its type."),
                   class = "hd_kalshi_bad_value")
  }
  days <- sort(unique(rows$release_date))
  out <- lapply(days, function(d) {
    r <- rows[rows$release_date == d, , drop = FALSE]
    top <- which.max(r$u)
    tibble::tibble(release_date = d, type = r$type[top], u = r$u[top],
                   halve = any(r$above), is_fed = d %in% fed_dates, n_types = nrow(r))
  })
  dplyr::bind_rows(out)
}

#' Events up to the frozen end of the Step 2 sample
#'
#' The Step 2 result is recorded on the events up to `sample_end`; later events are monitoring
#' only. `u` looks at strictly earlier events only, so dropping later ones changes no kept row.
#'
#' @param events Tibble with `release_date`.
#' @param sample_end A Date: the last release date kept.
#' @return `events` without the rows dated after `sample_end`.
#' @noRd
.kalshi_freeze <- function(events, sample_end) {
  .kalshi_check_events(events, "release_date")
  if (!inherits(sample_end, "Date") || length(sample_end) != 1L || is.na(sample_end)) {
    cli::cli_abort(c("x" = "{.arg sample_end} must be one {.cls Date}."), class = "hd_kalshi_bad_value")
  }
  events[events$release_date <= sample_end, , drop = FALSE]
}

# -- 2. Outcomes -------------------------------------------------------------------------

.kalshi_as_date <- function(x) {
  if (inherits(x, "POSIXct")) as.Date(x, tz = "UTC") else as.Date(x)
}

.kalshi_clean_series <- function(x, what) {
  if (!all(c("date", "value") %in% names(x))) {
    cli::cli_abort(c("x" = "Series {.val {what}} needs columns {.field date} and {.field value}."),
                   class = "hd_kalshi_bad_value")
  }
  x <- tibble::tibble(date = .kalshi_as_date(x$date), value = as.numeric(x$value))
  x <- x[!is.na(x$date) & !is.na(x$value), , drop = FALSE]
  if (anyDuplicated(x$date) > 0L) {
    cli::cli_abort(c("x" = "Series {.val {what}} has more than one value on a date."),
                   class = "hd_kalshi_bad_value")
  }
  x[order(x$date), , drop = FALSE]
}

#' Normalised absolute close-to-close move on release days
#'
#' For each release date `d`, the move is taken on the first observation date `t >= d` (the
#' next available close when `d` is a market holiday, flagged in `holiday`). It is the
#' absolute log return (`kind = "log"`) or absolute change (`kind = "diff"`, for yields)
#' between `t` and the previous observation, divided by the mean absolute move over the
#' `window` observations before `t`. A move is `NA` when fewer than `window` earlier moves
#' exist, any of them is missing, the mean is zero, or no observation lies within
#' `max_gap_days` after `d` (a data gap, not a holiday).
#'
#' @param x Tibble with `date` (Date or POSIXct) and `value`.
#' @param release_dates Dates.
#' @param kind `"log"` or `"diff"`.
#' @param window Trailing window in observations. Default 30.
#' @param max_gap_days Largest gap from `d` to `t` accepted. Default 7.
#' @return A tibble: `release_date`, `obs_date`, `holiday`, `move` (absolute), `scale`, `y`.
#' @family kalshi
#' @export
hd_kalshi_move <- function(x, release_dates, kind = c("log", "diff"), window = 30L, max_gap_days = 7L) {
  kind <- match.arg(kind)
  x <- .kalshi_clean_series(x, "x")
  n <- nrow(x)
  mv <- rep(NA_real_, n)
  if (n >= 2L) {
    if (kind == "log") {
      ok <- x$value[-1L] > 0 & x$value[-n] > 0
      mv[-1L][ok] <- abs(log(x$value[-1L][ok] / x$value[-n][ok]))
    } else {
      mv[-1L] <- abs(diff(x$value))
    }
  }
  rows <- lapply(release_dates, function(d) {
    t <- which(x$date >= d)[1]
    if (is.na(t) || as.numeric(x$date[t] - d) > max_gap_days) {
      return(tibble::tibble(release_date = d, obs_date = as.Date(NA), holiday = NA,
                            move = NA_real_, scale = NA_real_, y = NA_real_))
    }
    sc <- if (t - window >= 2L) mean(mv[(t - window):(t - 1L)]) else NA_real_
    y <- if (is.na(sc) || sc <= 0) NA_real_ else mv[t] / sc
    tibble::tibble(release_date = d, obs_date = x$date[t], holiday = x$date[t] != d,
                   move = mv[t], scale = sc, y = y)
  })
  dplyr::bind_rows(rows)
}

#' The six release-day outcomes for a set of release dates
#'
#' Stacks [hd_kalshi_move()] over the named series. Oil and the dollar index are set to `NA`
#' on Fed days (`drop_on_fed`) because their daily observation may be taken before the 14:00
#' Eastern announcement and a committed source for the observation time does not exist. Aborts
#' when a series yields no usable move at all (an empty join), naming it.
#'
#' @param release_dates Dates.
#' @param is_fed Logical, same length: the date is a Fed rate decision day.
#' @param series Named list of tibbles (`date`, `value`), one per outcome.
#' @param kinds Named character vector, `"log"` or `"diff"`, same names as `series`.
#' @param drop_on_fed Names of outcomes dropped on Fed days.
#' @param window Trailing window. Default 30.
#' @return A tibble: `release_date`, `outcome`, `obs_date`, `holiday`, `y`, `dropped_fed`.
#' @family kalshi
#' @export
hd_kalshi_outcomes <- function(release_dates, is_fed, series, kinds,
                               drop_on_fed = c("DCOILWTICO", "DTWEXBGS"), window = 30L) {
  if (length(release_dates) != length(is_fed) || !setequal(names(series), names(kinds))) {
    cli::cli_abort(c("x" = "{.arg release_dates} and {.arg is_fed} need one length, {.arg series} and {.arg kinds} the same names."),
                   class = "hd_kalshi_bad_value")
  }
  out <- lapply(names(series), function(nm) {
    m <- hd_kalshi_move(series[[nm]], release_dates, kind = kinds[[nm]], window = window)
    if (all(is.na(m$y))) {
      cli::cli_abort(c("x" = "Outcome {.val {nm}} has no usable move on any of the {length(release_dates)} release dates.",
                       "i" = "Check the date type and the date range of the series."),
                     class = "hd_kalshi_empty_join")
    }
    dropped <- nm %in% drop_on_fed & is_fed
    m$y[dropped] <- NA_real_
    tibble::tibble(release_date = m$release_date, outcome = nm, obs_date = m$obs_date,
                   holiday = m$holiday, y = m$y, dropped_fed = dropped)
  })
  dplyr::bind_rows(out)
}

# -- 3. Regression with cluster-robust standard errors ------------------------------------

#' OLS with cluster-robust (CR1) standard errors
#'
#' Coefficients by least squares; variance
#' `G / (G - 1) * (N - 1) / (N - K) * (X'X)^-1 (sum_g X_g' e_g e_g' X_g) (X'X)^-1`,
#' the small-sample form of Stata's `vce(cluster)` and of `sandwich::vcovCL(type = "HC1")`.
#' Implemented here, not imported, and tested against a hand-computed case.
#'
#' @param x Numeric design matrix with an intercept column, full column rank.
#' @param y Numeric response.
#' @param cluster Cluster labels, one per row.
#' @return A list: `coef`, `se`, `vcov`, `n`, `k`, `n_clusters`.
#' @family kalshi
#' @export
hd_kalshi_cr1 <- function(x, y, cluster) {
  x <- as.matrix(x)
  n <- nrow(x)
  k <- ncol(x)
  if (length(y) != n || length(cluster) != n || anyNA(x) || anyNA(y) || anyNA(cluster)) {
    cli::cli_abort(c("x" = "{.arg x}, {.arg y} and {.arg cluster} must have one length and no {.code NA}."),
                   class = "hd_kalshi_bad_value")
  }
  g <- length(unique(cluster))
  if (g < 2L || n <= k) {
    cli::cli_abort(c("x" = "Need at least 2 clusters and more rows than columns; got {g} cluster{?s}, {n} row{?s}, {k} column{?s}."),
                   class = "hd_kalshi_bad_value")
  }
  xtx <- crossprod(x)
  bread <- tryCatch(solve(xtx), error = function(e) {
    cli::cli_abort(c("x" = "The design matrix is rank deficient."), class = "hd_kalshi_bad_value")
  })
  beta <- as.numeric(bread %*% crossprod(x, y))
  res <- as.numeric(y - x %*% beta)
  scores <- rowsum(x * res, group = as.character(cluster), reorder = FALSE)
  meat <- crossprod(scores)
  v <- bread %*% meat %*% bread * (g / (g - 1)) * ((n - 1) / (n - k))
  names(beta) <- colnames(x)
  list(coef = beta, se = sqrt(diag(v)), vcov = v, n = n, k = k, n_clusters = g)
}

.kalshi_design <- function(d) {
  d$type <- droplevels(factor(d$type))
  if (nlevels(d$type) > 1L) stats::model.matrix(~ u + type, data = d) else stats::model.matrix(~ u, data = d)
}

#' One-sided test of the u coefficient
#'
#' Regresses `y` on `u` with event-type fixed effects (the pooled model) and reports the `u`
#' coefficient with cluster-robust (CR1) standard errors, clustered by calendar month
#' (`cluster = "month"`, primary) or by release date (`"day"`, a robustness line). The test is
#' one-sided, H1: coefficient > 0, with a t distribution on clusters minus one degrees of freedom.
#'
#' @param d Tibble with `y`, `u`, `type`, `release_date` (one row per event day and outcome;
#'   rows with `NA` `y` must already be removed).
#' @param cluster `"month"` or `"day"`.
#' @return A one-row tibble: `coef`, `se`, `t`, `df`, `p_one_sided`, `n_obs`, `n_event_days`,
#'   `n_clusters`.
#' @family kalshi
#' @export
hd_kalshi_u_test <- function(d, cluster = c("month", "day")) {
  cluster <- match.arg(cluster)
  .kalshi_check_events(d, c("y", "u", "type", "release_date"))
  cl <- if (cluster == "month") format(d$release_date, "%Y-%m") else as.character(d$release_date)
  fit <- hd_kalshi_cr1(.kalshi_design(d), d$y, cl)
  b <- unname(fit$coef["u"])
  se <- unname(fit$se["u"])
  tt <- b / se
  df <- fit$n_clusters - 1L
  tibble::tibble(coef = b, se = se, t = tt, df = df,
                 p_one_sided = stats::pt(tt, df = df, lower.tail = FALSE),
                 n_obs = fit$n, n_event_days = length(unique(d$release_date)),
                 n_clusters = fit$n_clusters)
}

#' Event-level bootstrap of the u coefficient
#'
#' Resamples whole event days with replacement (all outcome rows of a day travel together),
#' refits the pooled model and collects the `u` coefficient. A replicate whose design loses a
#' column (an event type absent from the draw) is skipped and counted. The one-sided p value is
#' the share of replicates with a coefficient at or below zero.
#'
#' @param d As for [hd_kalshi_u_test()].
#' @param n_boot Number of replicates. Default 2000.
#' @param seed Integer seed; the global random state is restored afterwards. Default 1215.
#' @return A one-row tibble: `coef` (point estimate), `se` (bootstrap), `p_one_sided`,
#'   `n_boot`, `n_skipped`.
#' @family kalshi
#' @export
hd_kalshi_u_boot <- function(d, n_boot = 2000L, seed = 1215L) {
  rlang::check_installed("withr", reason = "to seed the bootstrap without touching the global seed.")
  .kalshi_check_events(d, c("y", "u", "type", "release_date"))
  x <- .kalshi_design(d)
  y <- d$y
  rows_by_day <- split(seq_len(nrow(d)), as.character(d$release_date))
  est <- stats::lm.fit(x, y)$coefficients[["u"]]
  draws <- withr::with_seed(seed, {
    vapply(seq_len(n_boot), function(i) {
      pick <- sample.int(length(rows_by_day), replace = TRUE)
      idx <- unlist(rows_by_day[pick], use.names = FALSE)
      f <- stats::lm.fit(x[idx, , drop = FALSE], y[idx])
      if (f$rank < ncol(x)) NA_real_ else f$coefficients[["u"]]
    }, numeric(1))
  })
  ok <- draws[!is.na(draws)]
  tibble::tibble(coef = est, se = stats::sd(ok), p_one_sided = mean(ok <= 0),
                 n_boot = length(ok), n_skipped = n_boot - length(ok))
}

# -- 4. The decision rule on the stated book ----------------------------------------------

#' Daily prices of the basket legs on their common dates
#'
#' Keeps the dates every leg has (Date-coerced, so a POSIXct date cannot silently give zero
#' matches) and aborts when no date is shared.
#'
#' @param legs Named list of tibbles (`date`, `value`), one per leg.
#' @return A tibble: `date` and one column per leg.
#' @family kalshi
#' @export
hd_kalshi_book_prices <- function(legs) {
  cleaned <- lapply(names(legs), function(nm) {
    x <- .kalshi_clean_series(legs[[nm]], nm)
    names(x)[2] <- nm
    x
  })
  # merge() on date keeps the dates every leg has; an empty result aborts just below
  out <- tibble::as_tibble(Reduce(function(a, b) merge(a, b, by = "date"), cleaned))
  if (nrow(out) == 0L) {
    cli::cli_abort(c("x" = "The basket legs {.val {names(legs)}} share no date."), class = "hd_kalshi_empty_join")
  }
  out[order(out$date), , drop = FALSE]
}

#' Equal-risk basket return
#'
#' Simple returns of each leg between consecutive rows of `prices`. The weight of a leg on
#' day t is proportional to the inverse of the standard deviation of its returns over the
#' `vol_window` days BEFORE t, and the weights sum to 1 (no leverage). `NA` until a full window
#' exists.
#'
#' @param prices Tibble from [hd_kalshi_book_prices()].
#' @param vol_window Trailing volatility window. Default 60.
#' @return A tibble: `date`, `ret` (basket return), `n_legs`.
#' @family kalshi
#' @export
hd_kalshi_basket <- function(prices, vol_window = 60L) {
  legs <- setdiff(names(prices), "date")
  n <- nrow(prices)
  r <- vapply(legs, function(l) c(NA_real_, prices[[l]][-1L] / prices[[l]][-n] - 1), numeric(n))
  if (!is.matrix(r)) r <- matrix(r, nrow = n, dimnames = list(NULL, legs))
  ret <- rep(NA_real_, n)
  for (t in seq_len(n)) {
    if (t - vol_window < 2L) next
    past <- r[(t - vol_window):(t - 1L), , drop = FALSE]
    sdv <- apply(past, 2L, stats::sd)
    if (anyNA(sdv) || any(sdv <= 0)) next
    w <- (1 / sdv) / sum(1 / sdv)
    ret[t] <- sum(w * r[t, ])
  }
  tibble::tibble(date = prices$date, ret = ret, n_legs = length(legs))
}

#' Sharpe ratio of a daily return series
#'
#' Mean over standard deviation, annualised by the square root of `periods`. No risk-free rate
#' is deducted (the plan names none); the comparison managed versus unmanaged is unaffected.
#'
#' @param ret Numeric daily returns, no `NA`.
#' @param periods Periods per year. Default 252.
#' @return A number.
#' @family kalshi
#' @export
hd_kalshi_sharpe <- function(ret, periods = 252) {
  if (anyNA(ret) || length(ret) < 3L) {
    cli::cli_abort(c("x" = "Need at least 3 returns without {.code NA}."), class = "hd_kalshi_bad_value")
  }
  mean(ret) / stats::sd(ret) * sqrt(periods)
}

#' Managed against unmanaged basket
#'
#' Over every basket day from the first to the last event day: the unmanaged return is the
#' basket return; on a halve day the managed book holds `halve_scale` of it across the day and
#' pays `cost` (a fraction of the book) for the halve-and-restore round trip. A halve date
#' that is not a basket day moves to the next basket day within `max_gap_days` (the holiday
#' rule of the outcomes). Also reports the mean unmanaged return on halve days against the
#' other event days.
#'
#' @param basket Tibble from [hd_kalshi_basket()].
#' @param event_days Tibble from [hd_kalshi_event_days()] (`release_date`, `halve`).
#' @param halve_scale Share held on a halve day. Default 0.5.
#' @param cost Cost per round trip, as a fraction (10 basis points = 0.001). Default 0.001.
#' @param max_gap_days Largest gap from an event date to its basket day. Default 7.
#' @return A one-row tibble: `n_days`, `n_halve`, `n_other_event_days`, `sharpe_managed`,
#'   `sharpe_unmanaged`, `mean_ret_halve`, `mean_ret_other`, `from`, `to`, `cost`.
#' @family kalshi
#' @export
hd_kalshi_book <- function(basket, event_days, halve_scale = 0.5, cost = 0.001, max_gap_days = 7L) {
  .kalshi_check_events(basket, c("date", "ret"))
  .kalshi_check_events(event_days, c("release_date", "halve"))
  from <- min(event_days$release_date)
  to <- max(event_days$release_date)
  b <- basket[!is.na(basket$ret) & basket$date >= from & basket$date <= to, , drop = FALSE]
  if (nrow(b) < 3L) {
    cli::cli_abort(c("x" = "Fewer than 3 basket days between the first and last event day."),
                   class = "hd_kalshi_empty_join")
  }
  map_day <- function(d) {
    t <- which(b$date >= d)[1]
    if (is.na(t) || as.numeric(b$date[t] - d) > max_gap_days) NA_integer_ else t
  }
  pos <- vapply(event_days$release_date, map_day, integer(1))
  halve_pos <- unique(pos[event_days$halve & !is.na(pos)])
  other_pos <- setdiff(unique(pos[!event_days$halve & !is.na(pos)]), halve_pos)
  is_halve <- seq_len(nrow(b)) %in% halve_pos
  managed <- ifelse(is_halve, halve_scale * b$ret - cost, b$ret)
  tibble::tibble(
    n_days = nrow(b), n_halve = length(halve_pos), n_other_event_days = length(other_pos),
    sharpe_managed = hd_kalshi_sharpe(managed), sharpe_unmanaged = hd_kalshi_sharpe(b$ret),
    mean_ret_halve = if (length(halve_pos) > 0L) mean(b$ret[halve_pos]) else NA_real_,
    mean_ret_other = if (length(other_pos) > 0L) mean(b$ret[other_pos]) else NA_real_,
    from = from, to = to, cost = cost
  )
}

# -- 5. The whole test ---------------------------------------------------------------------

.kalshi_step2_kinds <- c(SP500 = "log", DGS2 = "diff", DGS10 = "diff",
                         DCOILWTICO = "log", DTWEXBGS = "log", BTC = "log")

.kalshi_robust_row <- function(line, t, note = "") {
  tibble::tibble(line = line, coef = t$coef, se = t$se, p_one_sided = t$p_one_sided,
                 n_event_days = t$n_event_days, n_clusters = t$n_clusters, note = note)
}

.kalshi_robust_na <- function(line, note) {
  tibble::tibble(line = line, coef = NA_real_, se = NA_real_, p_one_sided = NA_real_,
                 n_event_days = NA_integer_, n_clusters = NA_integer_, note = note)
}

# One outcome frame for a given set of event days (rows with a missing outcome removed).
.kalshi_step2_frame <- function(ed, outcomes) {
  i <- match(outcomes$release_date, ed$release_date)
  d <- tibble::tibble(release_date = outcomes$release_date, type = ed$type[i], u = ed$u[i],
                      outcome = outcomes$outcome, y = outcomes$y)
  d[!is.na(i) & !is.na(d$y), , drop = FALSE]
}

#' The pre-registered Step 2 test of #1215
#'
#' Runs the whole pooled test once on the data it is given. Event days come from the types in
#' `gate` that passed ([hd_kalshi_event_days()]); outcomes from FRED series (`SP500`, `DGS2`,
#' `DGS10` as changes, `DCOILWTICO`, `DTWEXBGS`) and `BTC`; the model is
#' [hd_kalshi_u_test()] (month-clustered, primary); the decision rule is [hd_kalshi_book()].
#' PASS needs the `u` coefficient positive at `alpha` (one-sided, month-clustered) AND the
#' managed Sharpe ratio after cost at or above the unmanaged one, both on the primary `s`.
#' The robustness lines (by-day clustering, event-level bootstrap, `s_5_95`, `s_halfwidth`,
#' week-before snapshot only if the table has such a column, first against second half) are
#' reported and never change the verdict.
#'
#' @param events Tibble from [hd_kalshi_events_read()].
#' @param gate Tibble from [hd_kalshi_gate()].
#' @param macro Long tibble of FRED series: `series_id`, `date`, `value`.
#' @param btc Tibble with `date` and `close` for BTC.
#' @param prior_min,digits,window,vol_window,halve_scale,cost,alpha,n_boot,seed Pre-registered
#'   constants (see the plan); do not change them.
#' @return A list: `verdict` (tibble: `pass`, `coef_ok`, `sharpe_ok`), `model` (primary
#'   [hd_kalshi_u_test()] row), `book` ([hd_kalshi_book()] row), `robustness` (tibble),
#'   `event_days`, `counts` (list of the numbers that describe the sample), `fed_drop_reason`.
#' @family kalshi
#' @export
hd_kalshi_step2 <- function(events, gate, macro, btc, prior_min = 8L, digits = 2L, window = 30L,
                            vol_window = 60L, halve_scale = 0.5, cost = 0.001, alpha = 0.05,
                            n_boot = 2000L, seed = 1215L) {
  .kalshi_check_events(gate, c("type", "pass"))
  .kalshi_check_events(macro, c("series_id", "date", "value"))
  .kalshi_check_events(btc, c("date", "close"))
  types <- gate$type[gate$pass]
  ed <- hd_kalshi_event_days(events, types, "s", prior_min, digits)

  fred_ids <- c("SP500", "DGS2", "DGS10", "DCOILWTICO", "DTWEXBGS")
  miss <- setdiff(fred_ids, unique(macro$series_id))
  if (length(miss) > 0L) {
    cli::cli_abort(c("x" = "The macro table lacks series {.val {miss}}."), class = "hd_kalshi_empty_join")
  }
  series <- lapply(stats::setNames(fred_ids, fred_ids), function(id) {
    m <- macro[macro$series_id == id, , drop = FALSE]
    tibble::tibble(date = m$date, value = m$value)
  })
  series$BTC <- tibble::tibble(date = btc$date, value = btc$close)

  # Outcomes depend only on the dates, so they are computed once for every date any variant uses.
  variants <- list(s = "s", s_5_95 = "s_5_95", s_halfwidth = "s_halfwidth")
  eds <- lapply(variants, function(col) {
    if (col == "s") ed else hd_kalshi_event_days(events, types, col, prior_min, digits)
  })
  all_days <- sort(unique(do.call(c, lapply(eds, function(e) e$release_date))))
  fed_flag <- all_days %in% unique(events$release_date[events$type == "fed"])
  outcomes <- hd_kalshi_outcomes(all_days, fed_flag, series, .kalshi_step2_kinds[names(series)], window = window)

  d <- .kalshi_step2_frame(ed, outcomes)
  model <- hd_kalshi_u_test(d, "month")

  legs <- series[c("SP500", "DCOILWTICO", "DTWEXBGS", "BTC")]
  basket <- hd_kalshi_basket(hd_kalshi_book_prices(legs), vol_window)
  book <- hd_kalshi_book(basket, ed, halve_scale, cost)

  coef_ok <- model$coef > 0 && model$p_one_sided < alpha
  sharpe_ok <- book$sharpe_managed >= book$sharpe_unmanaged
  verdict <- tibble::tibble(pass = coef_ok && sharpe_ok, coef_ok = coef_ok, sharpe_ok = sharpe_ok)

  # Robustness lines: reported, never a second test.
  rob <- list(
    .kalshi_robust_row("by-day clustering", hd_kalshi_u_test(d, "day")),
    {
      b <- hd_kalshi_u_boot(d, n_boot, seed)
      tibble::tibble(line = "event-level bootstrap", coef = b$coef, se = b$se, p_one_sided = b$p_one_sided,
                     n_event_days = model$n_event_days, n_clusters = NA_integer_,
                     note = sprintf("%d replicates, %d skipped, seed %d", b$n_boot, b$n_skipped, seed))
    }
  )
  for (nm in c("s_5_95", "s_halfwidth")) {
    dv <- .kalshi_step2_frame(eds[[nm]], outcomes)
    rob[[length(rob) + 1L]] <- .kalshi_robust_row(sprintf("u from %s", nm), hd_kalshi_u_test(dv, "month"),
                                                  note = "month-clustered")
  }
  rob[[length(rob) + 1L]] <- if ("s_week_before" %in% names(events)) {
    .kalshi_robust_na("snapshot a week before", "column present but not specified by the plan: not run")
  } else {
    .kalshi_robust_na("snapshot a week before", "not available: the published table has no such column")
  }
  days <- sort(unique(d$release_date))
  half <- ceiling(length(days) / 2)
  for (h in c("first", "second")) {
    keep_days <- if (h == "first") days[seq_len(half)] else days[-seq_len(half)]
    dh <- d[d$release_date %in% keep_days, , drop = FALSE]
    rob[[length(rob) + 1L]] <- tryCatch(
      .kalshi_robust_row(sprintf("%s half of the sample", h), hd_kalshi_u_test(dh, "month"),
                         note = sprintf("%s to %s", format(min(keep_days)), format(max(keep_days)))),
      error = function(e) .kalshi_robust_na(sprintf("%s half of the sample", h), conditionMessage(e)))
  }

  counts <- list(
    n_events_by_type = table(ed$type),
    n_event_days = nrow(ed), n_shared_days = sum(ed$n_types > 1L),
    n_fed_days = sum(ed$is_fed), n_halve_days = sum(ed$halve),
    n_obs = nrow(d), n_months = length(unique(format(d$release_date, "%Y-%m"))),
    n_holiday = sum(outcomes$holiday & outcomes$release_date %in% ed$release_date & !is.na(outcomes$y), na.rm = TRUE),
    n_dropped_fed = sum(outcomes$dropped_fed & outcomes$release_date %in% ed$release_date),
    n_missing_by_outcome = table(outcomes$outcome[is.na(outcomes$y) & !outcomes$dropped_fed &
                                                    outcomes$release_date %in% ed$release_date]),
    types = types, first_day = min(ed$release_date), last_day = max(ed$release_date)
  )
  list(verdict = verdict, model = model, book = book, robustness = dplyr::bind_rows(rob),
       event_days = ed, counts = counts,
       fed_drop_reason = paste("DCOILWTICO and DTWEXBGS are dropped on Fed days: no committed source",
                               "confirms their observation time is after the 14:00 Eastern announcement."))
}
