testthat::local_edition(3)
# The CISS overlay must trade on a PUBLISHED reading, with cut-offs fixed before
# the test window opens. Until 2026-12 it traded on the same day's reading and
# took its cut-offs from the whole sample, which no investor could have done
# (the ECB publishes CISS several trading days late). These tests fail on a
# same-day signal and on full-sample cut-offs. All data are synthetic (hermetic).

pkg_path <- if (dir.exists(here::here("packages/historicaldata"))) {
  here::here("packages/historicaldata")
} else {
  file.path(dirname(here::here()), "packages/historicaldata")
}
suppressMessages(pkgload::load_all(pkg_path, quiet = TRUE))
source(here::here("R/plan_european_overlay.R"))

.target_command <- function(target_list, name) {
  hit <- vapply(target_list, function(t) identical(t$settings$name, name), logical(1))
  if (sum(hit) != 1L) stop("target '", name, "' not found (or not unique)")
  target_list[[which(hit)]]$command$expr[[1]]
}
.run <- function(cmd, ...) {
  env <- list2env(list(...), envir = new.env(parent = globalenv()))
  eval(cmd, envir = env)
}

.weekdays_from <- function(start, n) {
  d <- seq(as.Date(start), by = "day", length.out = n * 2L)
  d[!format(d, "%u") %in% c("6", "7")][seq_len(n)]
}

.params <- function(dates, oos_row, end_row, delay = 6L, cost = 0.0005) {
  list(
    eu_tickers = "VGK", eu_ticker_labels = c(VGK = "FTSE Europe"),
    exposure_benign = 1, exposure_cautious = 0.5, exposure_hostile = 0.1,
    oos_start = dates[oos_row], test_end = dates[end_row],
    signal_delay_days = delay, switch_cost = cost
  )
}

.ecb <- function(dates, values) {
  tibble::tibble(date = dates, series_name = "ciss_equity", value = values)
}

# One calm series with a single one-day stress spike at row S inside the window.
.spike_toy <- function(delay = 6L) {
  n <- 300L; S <- 200L
  dates <- .weekdays_from("2018-01-01", n)
  vals <- rep(0.01, n); vals[S] <- 0.9
  list(dates = dates, S = S, ecb = .ecb(dates, vals),
       params = .params(dates, oos_row = 150L, end_row = 280L, delay = delay))
}

test_that("the CISS overlay does not react on the day of the stress reading", {
  toy <- .spike_toy(delay = 6L)
  reg <- .run(.target_command(plan_european_overlay(), "eur_ciss_regime"),
              eur_params = toy$params, ecb_raw = toy$ecb)
  expo <- function(row) reg$ciss_exposure[reg$date == toy$dates[row]]
  # same-day signal would already be hostile (0.1) on the spike date
  expect_equal(expo(toy$S), toy$params$exposure_benign)
  expect_equal(expo(toy$S + 5L), toy$params$exposure_benign)
  # six trading days later the reading is published and the overlay cuts exposure
  expect_equal(expo(toy$S + 6L), toy$params$exposure_hostile)
  expect_equal(expo(toy$S + 7L), toy$params$exposure_benign)
})

test_that("the delay is read from one named parameter", {
  toy <- .spike_toy(delay = 2L)
  reg <- .run(.target_command(plan_european_overlay(), "eur_ciss_regime"),
              eur_params = toy$params, ecb_raw = toy$ecb)
  expo <- function(row) reg$ciss_exposure[reg$date == toy$dates[row]]
  expect_equal(expo(toy$S + 1L), toy$params$exposure_benign)
  expect_equal(expo(toy$S + 2L), toy$params$exposure_hostile)
})

test_that("cut-offs use only readings dated before the test window opens", {
  n <- 400L
  dates <- .weekdays_from("2018-01-01", n)
  set.seed(1)
  vals <- c(stats::runif(200L, 0.02, 0.12), rep(0.5, 200L))   # test years far more stressed
  params <- .params(dates, oos_row = 201L, end_row = 380L, delay = 6L)
  reg <- .run(.target_command(plan_european_overlay(), "eur_ciss_regime"),
              eur_params = params, ecb_raw = .ecb(dates, vals))
  # Pre-window cut-offs: 0.5 is far above the 67th percentile of calm history, so
  # hostile. Full-sample cut-offs would put 0.5 at the 67th percentile: cautious.
  expect_equal(reg$ciss_exposure[reg$date == dates[300L]], params$exposure_hostile)
  expect_equal(reg$ciss_regime[reg$date == dates[300L]], "hostile")
})

test_that("a stress spike that coincides with a crash is NOT avoided by the delayed overlay", {
  toy <- .spike_toy(delay = 6L)
  n <- length(toy$dates)
  reg <- .run(.target_command(plan_european_overlay(), "eur_ciss_regime"),
              eur_params = toy$params, ecb_raw = toy$ecb)
  ret <- rep(0.0004, n); ret[toy$S] <- -0.10
  daily <- tibble::tibble(date = toy$dates, ticker = "VGK", label = "FTSE Europe",
                          eu_ret = ret, regime = "benign", exposure = 1,
                          rf_lag = rep(0.0001, n))
  out <- .run(.target_command(plan_european_overlay(), "eur_ciss_results"),
              eur_params = toy$params, eur_daily = daily, eur_ciss_regime = reg)
  ov <- out[out$strategy == "CISS Overlay", ]
  # fully invested through the crash day: about -10% drawdown (same-day signal: about -1%)
  expect_lt(ov$max_dd, -9)
})

test_that("a switch of exposure costs money (the US overlay's switching cost)", {
  toy <- .spike_toy(delay = 6L)
  n <- length(toy$dates)
  reg <- .run(.target_command(plan_european_overlay(), "eur_ciss_regime"),
              eur_params = toy$params, ecb_raw = toy$ecb)
  flat <- tibble::tibble(date = toy$dates, ticker = "VGK", label = "FTSE Europe",
                         eu_ret = rep(0, n), regime = "benign", exposure = 1,
                         rf_lag = rep(0, n))
  out <- .run(.target_command(plan_european_overlay(), "eur_ciss_results"),
              eur_params = toy$params, eur_daily = flat, eur_ciss_regime = reg)
  expect_equal(out$cagr[out$strategy == "Buy & Hold"], 0)
  expect_lt(out$cagr[out$strategy == "CISS Overlay"], 0)
})

# -- Sensitivity target -------------------------------------------------------

.sens_toy <- function() {
  toy <- .spike_toy(delay = 6L)
  n <- length(toy$dates)
  set.seed(42)
  toy$params$sensitivity_delays <- c(1L, 2L, 5L, 6L, 7L, 10L, 15L)
  toy$daily <- tibble::tibble(
    date = toy$dates, ticker = "VGK", label = "FTSE Europe",
    eu_ret = stats::rnorm(n, 0.0004, 0.01), regime = "benign", exposure = 1,
    rf_lag = rep(0.0001, n)
  )
  toy$reg <- .run(.target_command(plan_european_overlay(), "eur_ciss_regime"),
                  eur_params = toy$params, ecb_raw = toy$ecb)
  toy
}

test_that("the sensitivity table has one row per fund and delay, in the delays asked for", {
  toy <- .sens_toy()
  out <- .run(.target_command(plan_european_overlay(), "eur_ciss_sensitivity"),
              eur_params = toy$params, eur_daily = toy$daily, eur_ciss_regime = toy$reg)
  expect_equal(sort(out$delay_days), sort(toy$params$sensitivity_delays))
  expect_identical(out$below_buyhold, out$sharpe_overlay < out$sharpe_buyhold)
})

test_that("the sensitivity row at the main delay equals the published CISS result", {
  toy <- .sens_toy()
  sens <- .run(.target_command(plan_european_overlay(), "eur_ciss_sensitivity"),
               eur_params = toy$params, eur_daily = toy$daily, eur_ciss_regime = toy$reg)
  res <- .run(.target_command(plan_european_overlay(), "eur_ciss_results"),
              eur_params = toy$params, eur_daily = toy$daily, eur_ciss_regime = toy$reg)
  main <- sens[sens$delay_days == toy$params$signal_delay_days, ]
  expect_equal(main$sharpe_overlay, res$hac_sharpe[res$strategy == "CISS Overlay"])
  expect_equal(main$sharpe_buyhold, res$hac_sharpe[res$strategy == "Buy & Hold"])
})

test_that("a delay below one trading day is refused", {
  ciss <- tibble::tibble(date = .weekdays_from("2018-01-01", 5L), ciss_equity = rep(0.1, 5L))
  expect_error(eur_ciss_exposure(ciss, c(0.05, 0.08), .params(ciss$date, 1L, 5L), 0L),
               "at least 1")
  expect_error(eur_ciss_exposure(ciss, c(0.05, 0.08), .params(ciss$date, 1L, 5L), 1.5),
               "at least 1")
})

test_that("cut-offs refuse a thin pre-window history", {
  ciss <- tibble::tibble(date = .weekdays_from("2018-01-01", 150L),
                         ciss_equity = rep(0.1, 150L))
  expect_error(eur_ciss_cutoffs(ciss, ciss$date[50L]), "at least 100")
})
