testthat::local_edition(3)

# Refs #1196 (owner decision 2026-12-21): crypto returns are one row per
# calendar day, so the momentum lookback, beta window and rolling-Sharpe window
# are counted in calendar-day rows (365 / 365 / 1,095), not 252 / 252 / 756.

source(here::here("R/crypto_momentum.R"), local = TRUE)
source(here::here("R/crypto_momentum_helpers.R"), local = TRUE)
source(here::here("R/plan_crypto_momentum.R"), local = TRUE)

plan <- plan_crypto_momentum()
target_by_name <- function(nm) {
  hit <- Filter(function(t) identical(t$settings$name, nm), plan)
  if (length(hit) != 1L) stop("target not found exactly once: ", nm)
  hit[[1L]]
}

test_that("crypto_mom_params windows are calendar-day rows", {
  cmd <- target_by_name("crypto_mom_params")$command$expr
  env <- new.env(parent = globalenv())
  env$CRYPTO_PERIODS_PER_YEAR <- CRYPTO_PERIODS_PER_YEAR
  p <- eval(cmd, env)
  expect_equal(CRYPTO_PERIODS_PER_YEAR, 365L)
  expect_equal(p$lookback, 365L)
  expect_equal(p$sharpe_window, 1095L)
  expect_equal(p$beta_window, p$lookback)
})

test_that("rolling-Sharpe target reads sharpe_window, with no literal window", {
  code <- paste(deparse(target_by_name("crypto_rolling_sharpe_plot")$command$expr),
                collapse = "\n")
  expect_match(code, "crypto_mom_params$sharpe_window", fixed = TRUE)
  expect_no_match(code, "\\b(756|1095)\\b")
})

test_that("function defaults equal CRYPTO_PERIODS_PER_YEAR", {
  expect_equal(eval(formals(calculate_btc_beta)$lookback), CRYPTO_PERIODS_PER_YEAR)
  expect_equal(eval(formals(build_crypto_signals)$lookback), CRYPTO_PERIODS_PER_YEAR)
})
