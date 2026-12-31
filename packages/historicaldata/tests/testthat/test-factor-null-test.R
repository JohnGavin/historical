# Tests for hd_factor_null_test() row-count columns (#1288 item 2).
#
# The function inner-joins strategy returns to the risk-free series and to the
# factor panel, then drops rows with an NA return or rf. Before #1288 the output
# carried no row count, so a partial join (dates missing from rf, from the factors,
# or from ONE factor) fitted on fewer rows with no trace. n_obs is the number of
# rows the regression actually used (stats::nobs of the fit); n_dropped is
# nrow(strategy_daily) - n_obs.

testthat::local_edition(3)

.fnt_fixture <- function(n = 60L) {
  set.seed(42L)
  dates <- seq(as.Date("2021-01-04"), by = "day", length.out = n)
  dates <- dates[!format(dates, "%u") %in% c("6", "7")]
  n <- length(dates)
  fac <- data.frame(
    date = dates,
    `Mkt-RF` = rnorm(n, 0, 0.01),
    SMB = rnorm(n, 0, 0.005),
    HML = rnorm(n, 0, 0.005),
    check.names = FALSE
  )
  factors_long <- tidyr::pivot_longer(fac, -"date", names_to = "factor_name", values_to = "value")
  list(
    strategy = data.frame(date = dates,
                          strategy_ret = 0.0002 + 0.6 * fac[["Mkt-RF"]] + rnorm(n, 0, 0.004)),
    rf = data.frame(date = dates, rf = 0.00005),
    factors = factors_long,
    dates = dates
  )
}

test_that("a complete join reports every row used and none dropped", {
  fx <- .fnt_fixture()
  res <- hd_factor_null_test(fx$strategy, fx$rf, fx$factors)
  expect_identical(res$n_obs, nrow(fx$strategy))
  expect_identical(res$n_dropped, 0L)
})

test_that("names of the result are stable: n_obs and n_dropped before the beta_* block", {
  fx <- .fnt_fixture()
  res <- hd_factor_null_test(fx$strategy, fx$rf, fx$factors)
  expect_snapshot(names(res))
})

test_that("dates missing from rf, from all factors, and from ONE factor are all counted as dropped", {
  fx <- .fnt_fixture()
  d <- fx$dates
  # 2 dates missing from rf, 1 date missing from every factor, 2 dates NA in HML only.
  rf <- fx$rf[!fx$rf$date %in% d[c(5, 6)], ]
  fac <- fx$factors[!fx$factors$date %in% d[10], ]
  hit <- fac$factor_name == "HML" & fac$date %in% d[c(20, 21)]
  fac$value[hit] <- NA_real_
  res <- hd_factor_null_test(fx$strategy, rf, fac)
  expect_identical(res$n_dropped, 5L)
  expect_identical(res$n_obs, nrow(fx$strategy) - 5L)
})

test_that("a single factor missing on some dates alone drops those rows (the nobs 55-of-60 shape)", {
  fx <- .fnt_fixture()
  d <- fx$dates
  fac <- fx$factors
  hit <- fac$factor_name == "SMB" & fac$date %in% d[c(3, 9, 15, 27, 33)]
  fac$value[hit] <- NA_real_
  res <- hd_factor_null_test(fx$strategy, fx$rf, fac)
  expect_identical(res$n_dropped, 5L)
  expect_identical(res$n_obs, nrow(fx$strategy) - 5L)
})

test_that("an NA strategy return is counted as dropped", {
  fx <- .fnt_fixture()
  fx$strategy$strategy_ret[7] <- NA_real_
  res <- hd_factor_null_test(fx$strategy, fx$rf, fx$factors)
  expect_identical(res$n_dropped, 1L)
})

test_that("duplicated dates in strategy_daily or rf_daily abort before the joins", {
  fx <- .fnt_fixture()
  dup_strategy <- rbind(fx$strategy, fx$strategy[3, ])
  expect_snapshot(hd_factor_null_test(dup_strategy, fx$rf, fx$factors), error = TRUE)
  dup_rf <- rbind(fx$rf, fx$rf[3, ])
  expect_snapshot(hd_factor_null_test(fx$strategy, dup_rf, fx$factors), error = TRUE)
})
