# Tests for the pre-registered Step 2 test of #1215 (kalshi_step2.R).
# Hand-built fixtures only: no network, no real data.

d0 <- function(n, by = 1L, from = "2024-01-01") as.Date(from) + (seq_len(n) - 1L) * by

# -- u -------------------------------------------------------------------------------------

test_that("u is the mid-rank percentile among strictly earlier events, NA below prior_min", {
  u <- hd_kalshi_u(c(1, 2, 3, 2), d0(4), prior_min = 2L)
  expect_equal(u, c(NA, NA, 1, 0.5))
})

test_that("u rounds s to 0.01 before ranking, so near-equal values tie", {
  u <- hd_kalshi_u(c(0.10, 0.20, 0.301, 0.304), d0(4), prior_min = 2L)
  # 0.301 and 0.304 both round to 0.30; the fourth ties nothing earlier, the third is above both priors
  expect_equal(u[3], 1)
  expect_equal(u[4], (2 + 0.5) / 3)
})

test_that("u uses only strictly earlier DATES: two events on one date are not priors of each other", {
  u <- hd_kalshi_u(c(1, 2, 5, 3), as.Date(c("2024-01-01", "2024-01-02", "2024-01-03", "2024-01-03")),
                   prior_min = 2L)
  expect_equal(u[3], 1)
  expect_equal(u[4], 1)
})

test_that("u aborts on NA or mismatched dates", {
  expect_error(hd_kalshi_u(c(1, NA), d0(2)), class = "hd_kalshi_bad_value")
  expect_error(hd_kalshi_u(c(1, 2), d0(3)), class = "hd_kalshi_bad_value")
})

# -- Event days ----------------------------------------------------------------------------

fx_events <- function() {
  cpi <- tibble::tibble(type = "cpi", usable = TRUE, release_date = d0(6, 30L),
                        s = c(2, 4, 3, 1, 5, 3))
  gdp <- tibble::tibble(type = "gdp", usable = TRUE,
                        release_date = c(d0(3, 30L, "2023-06-01"), cpi$release_date[6]),
                        s = c(1, 2, 3, 10))
  fed <- tibble::tibble(type = "fed", usable = FALSE, release_date = cpi$release_date[4], s = NA_real_)
  bad <- tibble::tibble(type = "cpi", usable = FALSE, release_date = d0(1, 1L, "2023-01-01"), s = 99)
  dplyr::bind_rows(cpi, gdp, fed, bad)
}

test_that("event days: u, halve flag (strictly above the prior median), shared day, Fed flag", {
  ed <- hd_kalshi_event_days(fx_events(), c("cpi", "gdp"), prior_min = 3L)
  expect_equal(nrow(ed), 3L)   # cpi events 4, 5, 6; the gdp event shares the day of cpi event 6
  expect_equal(ed$release_date, sort(ed$release_date))
  e <- fx_events()
  # cpi event 4: s 1, priors 2 4 3 -> median 3, not above -> no halve, u 0
  r4 <- ed[ed$release_date == e$release_date[4], ]
  expect_equal(r4$u, 0)
  expect_false(r4$halve)
  expect_true(r4$is_fed)
  # cpi event 5: s 5, priors 1..4 -> lower-middle median 2, above; u 1
  r5 <- ed[ed$release_date == e$release_date[5], ]
  expect_equal(r5$u, 1)
  expect_true(r5$halve)
  expect_false(r5$is_fed)
  # cpi event 6 (s 3 equals the median 3: not above, u 0.5) shares its day with the gdp event
  # (s 10 above its prior median 2, u 1): larger u, halve because gdp is above, type gdp
  r6 <- ed[ed$release_date == e$release_date[6], ]
  expect_equal(r6$u, 1)
  expect_true(r6$halve)
  expect_equal(r6$type, "gdp")
  expect_equal(r6$n_types, 2L)
})

test_that("event days: an unusable event is never a prior, and a type with too few events aborts", {
  ed <- hd_kalshi_event_days(fx_events(), "cpi", prior_min = 3L)
  expect_equal(nrow(ed), 3L)   # the unusable s = 99 event (the earliest) did not become a prior
  expect_equal(ed$u[ed$release_date == fx_events()$release_date[5]], 1)
  expect_error(hd_kalshi_event_days(fx_events(), "gdp", prior_min = 8L), class = "hd_kalshi_bad_value")
  expect_error(hd_kalshi_event_days(fx_events(), character(), prior_min = 3L), class = "hd_kalshi_bad_value")
  expect_error(hd_kalshi_event_days(fx_events()[, c("type", "usable", "release_date")], "cpi"),
               class = "hd_kalshi_bad_value")
})

# -- Outcomes ------------------------------------------------------------------------------

test_that("a diff move is the day's absolute change over the trailing 30-move mean", {
  v <- cumsum(c(0, rep(1, 39)))
  v[35:40] <- v[35:40] + 2          # the move into day 35 is 3, all other moves 1
  x <- tibble::tibble(date = d0(40), value = v)
  m <- hd_kalshi_move(x, d0(1, 1L, "2024-02-04"), kind = "diff", window = 30L)   # day 35
  expect_equal(m$obs_date, as.Date("2024-02-04"))
  expect_equal(m$scale, 1)
  expect_equal(m$y, 3)
  expect_false(m$holiday)
})

test_that("a log move is |log return| over the trailing mean |log return|", {
  v <- 100 * 1.01^(0:39)
  v[36:40] <- v[36:40] * 1.05
  m <- hd_kalshi_move(tibble::tibble(date = d0(40), value = v), as.Date("2024-02-05"), kind = "log")
  expect_equal(m$y, (log(1.01) + log(1.05)) / log(1.01), tolerance = 1e-9)
})

test_that("a release on a missing day uses the next close and is flagged", {
  x <- tibble::tibble(date = d0(40), value = cumsum(c(0, rep(1, 39))))
  x <- x[-36, ]
  m <- hd_kalshi_move(x, as.Date("2024-02-05"), kind = "diff")   # day 36 is absent
  expect_equal(m$obs_date, as.Date("2024-02-06"))
  expect_true(m$holiday)
  expect_equal(m$move, 2)
})

test_that("too little history, a data gap and a zero scale give NA, never a number", {
  x <- tibble::tibble(date = d0(40), value = cumsum(c(0, rep(1, 39))))
  expect_true(is.na(hd_kalshi_move(x, d0(1, 1L, "2024-01-10"), kind = "diff")$y))   # day 10: no 30 moves
  expect_true(is.na(hd_kalshi_move(x, as.Date("2024-03-30"), kind = "diff")$y))     # beyond the data
  flat <- tibble::tibble(date = d0(40), value = rep(5, 40))
  expect_true(is.na(hd_kalshi_move(flat, as.Date("2024-02-05"), kind = "diff")$y))  # scale 0
})

test_that("POSIXct dates are coerced to Date and a non-positive level gives NA for a log move", {
  v <- 100 * 1.01^(0:39)
  x <- tibble::tibble(date = as.POSIXct(d0(40), tz = "UTC"), value = v)
  expect_equal(hd_kalshi_move(x, as.Date("2024-02-05"), kind = "log")$obs_date, as.Date("2024-02-05"))
  v[20] <- -1
  expect_true(is.na(hd_kalshi_move(tibble::tibble(date = d0(40), value = v), as.Date("2024-02-05"),
                                   kind = "log")$y))
  expect_error(hd_kalshi_move(tibble::tibble(date = c(d0(2), d0(1)), value = 1:3), d0(1)),
               class = "hd_kalshi_bad_value")
})

test_that("outcomes drop oil and the dollar on Fed days only, and abort on an empty join", {
  rd <- d0(2, 1L, "2024-02-05")
  mk <- function() tibble::tibble(date = d0(40), value = 100 * 1.01^(0:39) * (1 + 0.001 * (seq_len(40) %% 3)))
  series <- list(SP500 = mk(), DCOILWTICO = mk())
  kinds <- c(SP500 = "log", DCOILWTICO = "log")
  o <- hd_kalshi_outcomes(rd, c(TRUE, FALSE), series, kinds)
  expect_equal(nrow(o), 4L)
  expect_true(is.na(o$y[o$outcome == "DCOILWTICO" & o$release_date == rd[1]]))
  expect_false(is.na(o$y[o$outcome == "DCOILWTICO" & o$release_date == rd[2]]))
  expect_false(is.na(o$y[o$outcome == "SP500" & o$release_date == rd[1]]))
  expect_equal(o$dropped_fed, c(FALSE, FALSE, TRUE, FALSE))
  series$BTC <- tibble::tibble(date = d0(40, 1L, "2020-01-01"), value = 1 + (1:40) / 10)
  expect_error(hd_kalshi_outcomes(rd, c(TRUE, FALSE), series, c(kinds, BTC = "log")),
               class = "hd_kalshi_empty_join")
  expect_error(hd_kalshi_outcomes(rd, TRUE, series, c(kinds, BTC = "log")), class = "hd_kalshi_bad_value")
})

# -- Cluster-robust regression ---------------------------------------------------------------

test_that("CR1 matches a hand-computed case: 3 clusters of 2, binary regressor", {
  # beta = 4 - 2 = 2; unscaled sandwich variance of beta = 2/9; CR1 factor (3/2)(5/4) = 15/8
  # -> variance 5/12
  u <- c(0, 1, 0, 1, 0, 1)
  y <- c(1, 3, 2, 5, 3, 4)
  fit <- hd_kalshi_cr1(cbind(`(Intercept)` = 1, u = u), y, c("a", "a", "b", "b", "c", "c"))
  expect_equal(unname(fit$coef["u"]), 2)
  expect_equal(unname(fit$coef["(Intercept)"]), 2)
  expect_equal(unname(fit$se["u"]), sqrt(5 / 12), tolerance = 1e-12)
  expect_equal(fit$n_clusters, 3L)
})

test_that("CR1 agrees with sandwich::vcovCL(type = 'HC1') when sandwich is available", {
  skip_if_not_installed("sandwich")
  withr::local_seed(11)
  n <- 60
  g <- rep(1:12, each = 5)
  x <- rnorm(n)
  y <- 1 + 0.5 * x + rnorm(12)[g] + rnorm(n)
  fit <- hd_kalshi_cr1(cbind(1, x), y, g)
  ref <- sandwich::vcovCL(stats::lm(y ~ x), cluster = g, type = "HC1")
  expect_equal(unname(fit$se), unname(sqrt(diag(ref))), tolerance = 1e-10)
})

test_that("CR1 aborts on a rank-deficient design, one cluster, or NA", {
  expect_error(hd_kalshi_cr1(cbind(1, c(1, 1, 1, 1)), c(1, 2, 3, 4), c(1, 1, 2, 2)), class = "hd_kalshi_bad_value")
  expect_error(hd_kalshi_cr1(cbind(1, c(1, 2, 3, 4)), c(1, 2, 3, 4), rep(1, 4)), class = "hd_kalshi_bad_value")
  expect_error(hd_kalshi_cr1(cbind(1, c(1, 2, 3, NA)), c(1, 2, 3, 4), c(1, 1, 2, 2)), class = "hd_kalshi_bad_value")
})

fx_frame <- function(slope = 1, seed = 5) {
  withr::local_seed(seed, .local_envir = parent.frame())
  days <- d0(60, 11L, "2022-01-03")
  rows <- expand.grid(i = seq_along(days), o = 1:3)
  tibble::tibble(release_date = days[rows$i],
                 type = c("cpi", "unemployment", "gdp")[(rows$i %% 3) + 1],
                 u = ((rows$i * 7) %% 60) / 59,
                 y = 1 + slope * ((rows$i * 7) %% 60) / 59 + rnorm(nrow(rows), sd = 0.3))
}

test_that("the u test gives the type-effect OLS coefficient, one-sided p on clusters - 1 df", {
  d <- fx_frame()
  r <- hd_kalshi_u_test(d, "month")
  expect_equal(r$coef, unname(stats::coef(stats::lm(y ~ u + type, d))["u"]))
  expect_equal(r$df, r$n_clusters - 1L)
  expect_equal(r$p_one_sided, stats::pt(r$coef / r$se, r$df, lower.tail = FALSE))
  expect_equal(r$n_event_days, 60L)
  expect_equal(r$n_obs, nrow(d))
  expect_equal(r$n_clusters, length(unique(format(d$release_date, "%Y-%m"))))
  expect_lt(r$p_one_sided, 0.05)
  by_day <- hd_kalshi_u_test(d, "day")
  expect_equal(by_day$n_clusters, 60L)
  expect_equal(by_day$coef, r$coef)
})

test_that("a null slope is not significant, and a negative slope has a one-sided p above 0.5", {
  expect_gt(hd_kalshi_u_test(fx_frame(slope = 0), "month")$p_one_sided, 0.05)
  expect_gt(hd_kalshi_u_test(fx_frame(slope = -1), "month")$p_one_sided, 0.5)
})

test_that("a single event type is fitted without a type effect", {
  d <- fx_frame()
  d$type <- "cpi"
  expect_equal(hd_kalshi_u_test(d, "month")$coef, unname(stats::coef(stats::lm(y ~ u, d))["u"]))
})

test_that("the bootstrap is seeded, leaves the global seed alone and resamples whole days", {
  skip_if_not_installed("withr")
  d <- fx_frame()
  set.seed(99); before <- runif(1); set.seed(99)
  a <- hd_kalshi_u_boot(d, n_boot = 60L, seed = 3L)
  expect_equal(runif(1), before)                       # the global stream is untouched
  b <- hd_kalshi_u_boot(d, n_boot = 60L, seed = 3L)
  expect_equal(a, b)
  expect_equal(a$n_boot + a$n_skipped, 60L)
  expect_gt(a$se, 0)
  exact <- d
  exact$y <- 2 * exact$u + 1
  e <- hd_kalshi_u_boot(exact, n_boot = 30L)
  expect_equal(e$coef, 2)
  expect_lt(e$se, 1e-8)
  expect_equal(e$p_one_sided, 0)
})

# -- The book ------------------------------------------------------------------------------

test_that("the Sharpe ratio is mean over sd times sqrt(periods)", {
  expect_equal(hd_kalshi_sharpe(c(1, 2, 3)), 2 * sqrt(252))
  expect_equal(hd_kalshi_sharpe(c(1, 2, 3), periods = 1), 2)
  expect_error(hd_kalshi_sharpe(c(1, NA, 3)), class = "hd_kalshi_bad_value")
  expect_error(hd_kalshi_sharpe(c(1, 2)), class = "hd_kalshi_bad_value")
})

test_that("book prices join legs on Date and abort on an empty join", {
  a <- tibble::tibble(date = d0(5), value = 1:5)
  b <- tibble::tibble(date = as.POSIXct(d0(5), tz = "UTC"), value = 11:15)
  p <- hd_kalshi_book_prices(list(A = a, B = b))
  expect_equal(nrow(p), 5L)
  expect_equal(names(p), c("date", "A", "B"))
  far <- tibble::tibble(date = d0(5, 1L, "2030-01-01"), value = 1:5)
  expect_error(hd_kalshi_book_prices(list(A = a, B = far)), class = "hd_kalshi_empty_join")
})

test_that("basket weights are inverse to trailing volatility and sum to one", {
  r_a <- c(NA, rep(c(0.01, -0.01), length.out = 8))
  px <- function(r, k) 100 * cumprod(1 + k * ifelse(is.na(r), 0, r))
  prices <- tibble::tibble(date = d0(9), A = px(r_a, 1), B = px(r_a, 2))
  bk <- hd_kalshi_basket(prices, vol_window = 3L)
  expect_true(all(is.na(bk$ret[1:4])))
  # leg B has twice the volatility of leg A: weights 2/3 and 1/3, so the basket return is
  # 2/3 * r_a + 1/3 * 2 * r_a = 4/3 * r_a on every day with a full window (r_a is -0.01 on day 5)
  expect_equal(bk$ret[5], 4 / 3 * -0.01, tolerance = 1e-6)
  expect_equal(bk$ret[6], 4 / 3 * 0.01, tolerance = 1e-6)
})

test_that("the managed book halves a halve day, charges 10 bp, and reports the split", {
  dates <- d0(10)
  rets <- c(0.01, -0.02, 0.03, 0.01, -0.01, 0.02, -0.03, 0.01, 0.02, -0.01)
  basket <- tibble::tibble(date = dates, ret = rets, n_legs = 4L)
  ev <- tibble::tibble(release_date = dates[c(2, 5, 9)], halve = c(TRUE, FALSE, TRUE))
  b <- hd_kalshi_book(basket, ev)
  expect_equal(b$from, dates[2])
  expect_equal(b$to, dates[9])
  expect_equal(b$n_days, 8L)
  expect_equal(b$n_halve, 2L)
  expect_equal(b$n_other_event_days, 1L)
  window <- rets[2:9]
  man <- window
  man[c(1, 8)] <- 0.5 * window[c(1, 8)] - 0.001
  expect_equal(b$sharpe_managed, hd_kalshi_sharpe(man))
  expect_equal(b$sharpe_unmanaged, hd_kalshi_sharpe(window))
  expect_equal(b$mean_ret_halve, mean(rets[c(2, 9)]))
  expect_equal(b$mean_ret_other, rets[5])
  expect_equal(b$cost, 0.001)
})

test_that("an event date that is not a basket day moves to the next one, within the gap limit", {
  dates <- d0(10)[-4]
  basket <- tibble::tibble(date = dates, ret = c(0.01, -0.02, 0.03, 0.01, -0.01, 0.02, -0.03, 0.01, 0.02),
                           n_legs = 4L)
  ev <- tibble::tibble(release_date = c(d0(1, 1L, "2024-01-02"), d0(1, 1L, "2024-01-04"), d0(1, 1L, "2024-01-09")),
                       halve = c(FALSE, TRUE, FALSE))
  b <- hd_kalshi_book(basket, ev)
  expect_equal(b$n_halve, 1L)
  expect_equal(b$from, as.Date("2024-01-02"))
  expect_error(hd_kalshi_book(basket[1:2, ], ev), class = "hd_kalshi_empty_join")
})

# -- The whole test ------------------------------------------------------------------------

fx_world <- function(planted = 2, seed = 21) {
  withr::local_seed(seed, .local_envir = parent.frame())
  days <- seq(as.Date("2021-01-04"), by = "day", length.out = 1500)
  days <- days[!format(days, "%u") %in% c("6", "7")]
  mk_events <- function(type, idx) {
    tibble::tibble(type = type, usable = TRUE, release_date = days[idx],
                   s = round(runif(length(idx), 0.1, 0.6), 3))
  }
  ev <- dplyr::bind_rows(
    mk_events("cpi", seq(300, 1000, by = 18)),
    mk_events("unemployment", seq(304, 1000, by = 18)),
    mk_events("fed", seq(310, 1000, by = 36)),
    mk_events("gdp", seq(320, 1000, by = 60))
  )
  ev$s_5_95 <- ev$s * runif(nrow(ev), 0.9, 1)
  ev$s_halfwidth <- ev$s * runif(nrow(ev), 0.9, 1)
  ed <- hd_kalshi_event_days(ev, c("cpi", "unemployment", "fed", "gdp"))
  shock <- function(base_sd) {
    r <- rnorm(length(days), sd = base_sd)
    hit <- match(ed$release_date, days)
    r[hit] <- r[hit] * (1 + planted * ed$u)
    r
  }
  lvl <- function(start, sd) tibble::tibble(date = days, value = start * exp(cumsum(shock(sd))))
  yld <- function(start) tibble::tibble(date = days, value = start + cumsum(shock(0.02)))
  macro <- dplyr::bind_rows(
    dplyr::mutate(lvl(3000, 0.01), series_id = "SP500"),
    dplyr::mutate(yld(2), series_id = "DGS2"),
    dplyr::mutate(yld(3), series_id = "DGS10"),
    dplyr::mutate(lvl(60, 0.02), series_id = "DCOILWTICO"),
    dplyr::mutate(lvl(110, 0.004), series_id = "DTWEXBGS")
  )
  btc <- lvl(20000, 0.03)
  names(btc)[2] <- "close"
  list(events = ev, gate = tibble::tibble(type = c("cpi", "unemployment", "fed", "gdp"), pass = TRUE),
       macro = macro, btc = btc)
}

test_that("the full test runs end to end, finds a planted effect, and reports every line", {
  w <- fx_world()
  r <- hd_kalshi_step2(w$events, w$gate, w$macro, w$btc, n_boot = 40L)
  expect_named(r, c("verdict", "model", "book", "robustness", "event_days", "counts", "fed_drop_reason"))
  expect_true(r$model$coef > 0)
  expect_lt(r$model$p_one_sided, 0.05)
  expect_equal(r$verdict$coef_ok, TRUE)
  expect_equal(r$verdict$pass, r$verdict$coef_ok && r$verdict$sharpe_ok)
  expect_equal(r$verdict$sharpe_ok, r$book$sharpe_managed >= r$book$sharpe_unmanaged)
  expect_equal(r$robustness$line,
               c("by-day clustering", "event-level bootstrap", "u from s_5_95", "u from s_halfwidth",
                 "snapshot a week before", "first half of the sample", "second half of the sample"))
  expect_true(is.na(r$robustness$coef[r$robustness$line == "snapshot a week before"]))
  expect_match(r$robustness$note[r$robustness$line == "snapshot a week before"], "not available")
  expect_equal(r$counts$n_event_days, nrow(r$event_days))
  expect_gt(r$counts$n_dropped_fed, 0L)
  expect_equal(r$counts$n_dropped_fed, 2L * sum(r$event_days$is_fed))   # oil and dollar, once per Fed day
  expect_equal(r$model$n_event_days, nrow(r$event_days))
  # six outcomes per day, minus oil and dollar on Fed days
  expect_equal(r$model$n_obs, 6L * nrow(r$event_days) - r$counts$n_dropped_fed)
  expect_equal(r$counts$types, c("cpi", "unemployment", "fed", "gdp"))
})

test_that("the full test aborts on a missing macro series and on a BTC join that matches no date", {
  w <- fx_world()
  expect_error(hd_kalshi_step2(w$events, w$gate, w$macro[w$macro$series_id != "DGS2", ], w$btc, n_boot = 10L),
               class = "hd_kalshi_empty_join")
  far <- w$btc
  far$date <- far$date + 3650
  expect_error(hd_kalshi_step2(w$events, w$gate, w$macro, far, n_boot = 10L), class = "hd_kalshi_empty_join")
  expect_error(hd_kalshi_step2(w$events, dplyr::mutate(w$gate, pass = FALSE), w$macro, w$btc, n_boot = 10L),
               class = "hd_kalshi_bad_value")
})

test_that("an event after the frozen sample end does not change the Step 2 result", {
  w <- fx_world()
  cutoff <- max(w$events$release_date)
  late <- w$events[w$events$type == "cpi", ][1:3, ]
  late$release_date <- cutoff + c(30, 60, 90)
  late$s <- c(0.55, 0.58, 0.6)
  ev_plus <- dplyr::bind_rows(w$events, late)
  expect_gt(nrow(.kalshi_freeze(ev_plus, cutoff + 90)), nrow(.kalshi_freeze(ev_plus, cutoff)))
  frozen <- .kalshi_freeze(ev_plus, cutoff)
  expect_equal(nrow(frozen), nrow(w$events))
  base <- hd_kalshi_step2(w$events, w$gate, w$macro, w$btc, n_boot = 40L)
  with_late <- hd_kalshi_step2(frozen, w$gate, w$macro, w$btc, n_boot = 40L)
  expect_equal(with_late$model, base$model)
  expect_equal(with_late$book, base$book)
  expect_equal(with_late$counts$n_event_days, base$counts$n_event_days)
  # without the freeze the late events would add event days: the cutoff is what keeps the result fixed
  unfrozen <- hd_kalshi_step2(ev_plus, w$gate, w$macro, w$btc, n_boot = 40L)
  expect_gt(unfrozen$counts$n_event_days, base$counts$n_event_days)
  expect_error(.kalshi_freeze(ev_plus, "2026-12-10"), class = "hd_kalshi_bad_value")
})
