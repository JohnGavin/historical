testthat::local_edition(3)

# Follow-up to #1105: the "residual" crypto momentum signal was a stub
# (mom_residual = mom_btc_adj), and four functions were defined in both
# R/crypto_momentum.R and R/crypto_momentum_helpers.R. These tests keep both
# defects from coming back.

top_level_function_names <- function(path) {
  exprs <- parse(path, keep.source = FALSE)
  out <- character(0)
  for (e in exprs) {
    if (is.call(e) && (identical(e[[1]], as.name("<-")) || identical(e[[1]], as.name("="))) &&
          is.name(e[[2]])) {
      out <- c(out, as.character(e[[2]]))
    }
  }
  out
}

test_that("no function is defined in both crypto_momentum.R and crypto_momentum_helpers.R", {
  main_names <- top_level_function_names(here::here("R/crypto_momentum.R"))
  helper_names <- top_level_function_names(here::here("R/crypto_momentum_helpers.R"))

  # Guard against a vacuous pass: both files must yield names.
  expect_gt(length(main_names), 0L)
  expect_gt(length(helper_names), 0L)

  expect_equal(intersect(main_names, helper_names), character(0))
})

test_that("backtest_weekly_momentum stays in the helpers file", {
  helper_names <- top_level_function_names(here::here("R/crypto_momentum_helpers.R"))
  expect_true("backtest_weekly_momentum" %in% helper_names)
})

test_that("mom_residual does not appear anywhere under R/", {
  r_files <- list.files(here::here("R"), pattern = "\\.[Rr]$", full.names = TRUE)
  expect_gt(length(r_files), 0L)
  hits <- Filter(
    function(f) any(grepl("mom_residual", readLines(f, warn = FALSE), fixed = TRUE)),
    r_files
  )
  expect_equal(basename(unlist(hits)), character(0))
})

test_that("crypto and solana plans return target lists without residual targets", {
  testthat::skip_if_not_installed("targets")
  library(targets)
  source(here::here("R/plan_crypto_momentum.R"), local = TRUE)
  source(here::here("R/plan_solana_momentum.R"), local = TRUE)

  nm <- function(plan) vapply(plan, function(t) t$settings$name, character(1))
  crypto_names <- nm(plan_crypto_momentum())
  solana_names <- nm(plan_solana_momentum())

  # Non-vacuous: the plans still contain their other targets.
  expect_true(all(c("crypto_bt_baseline", "crypto_bt_btc_adj",
                    "crypto_performance_summary") %in% crypto_names))
  expect_true(all(c("sol_bt_monthly_btc_adj", "sol_bt_weekly_btc_adj",
                    "sol_performance_summary", "sol_cumulative_plot") %in% solana_names))

  expect_false(any(grepl("residual", c(crypto_names, solana_names))))
})
