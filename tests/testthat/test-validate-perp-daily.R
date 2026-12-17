testthat::local_edition(3)
# validate_perp_daily() (#870): a planted fault in each check must go red.

source(here::here("R/validate_perp_daily.R"))

today <- as.Date("2026-11-30")
d0 <- today - 5L

good <- function() {
  data.frame(
    dex = c("xyz", "xyz", "", ""),
    coin = c("xyz:GOLD", "xyz:GOLD", "SOL", "SOL"),
    date = d0 + c(0L, 1L, 0L, 1L),
    open = c(10, 11, 20, 21), high = c(12, 13, 22, 23),
    low = c(9, 10, 19, 20), close = c(11, 12, 21, 22),
    volume_base = c(5, 0, 7, 8),
    instrument_type = "perp",
    stringsAsFactors = FALSE
  )
}

test_that("a clean table passes and is returned unchanged", {
  expect_identical(validate_perp_daily(good(), today = today), good())
})

test_that("a duplicate (dex, coin, date) key fails", {
  d <- good(); d[2, c("coin", "date")] <- d[1, c("coin", "date")]
  expect_error(validate_perp_daily(d, today = today), class = "perp_daily_invalid")
})

test_that("each OHLC ordering break fails", {
  d <- good(); d$high[1] <- 8          # high below open and close
  expect_error(validate_perp_daily(d, today = today), class = "perp_daily_invalid")
  d <- good(); d$low[1] <- 10.5        # low above open
  expect_error(validate_perp_daily(d, today = today), class = "perp_daily_invalid")
  d <- good(); d$low[2] <- 11.5        # low above close only
  d$open[2] <- 12; d$close[2] <- 11
  d$volume_base[2] <- 5                # a traded bar (an untraded one is exempt)
  expect_error(validate_perp_daily(d, today = today), class = "perp_daily_invalid")
})

test_that("an untraded bar (volume exactly 0) is exempt from the price-order rules only", {
  d <- good(); d$high[2] <- 8; d$low[2] <- 11.5      # row 2 has volume 0
  expect_no_error(validate_perp_daily(d, today = today))
  d$volume_base <- 0; d$high[1] <- 8                 # every bar untraded
  expect_no_error(validate_perp_daily(d, today = today))
  d$volume_base[1] <- NA                             # NA volume is not exempt
  expect_error(validate_perp_daily(d, today = today), class = "perp_daily_invalid")
  d <- good(); d$high[2] <- 8; d$date[2] <- today + 1L    # other rules still apply
  expect_error(validate_perp_daily(d, today = today), class = "perp_daily_invalid")
})

test_that("negative volume fails", {
  d <- good(); d$volume_base[3] <- -1
  expect_error(validate_perp_daily(d, today = today), class = "perp_daily_invalid")
})

test_that("a future date fails", {
  d <- good(); d$date[2] <- today + 1L
  expect_error(validate_perp_daily(d, today = today), class = "perp_daily_invalid")
})

test_that("a missing required column fails, naming it", {
  d <- good(); d$volume_base <- NULL
  expect_error(validate_perp_daily(d, today = today), "volume_base", class = "perp_daily_invalid")
})

test_that("a missing key value fails", {
  d <- good(); d$coin[1] <- NA
  expect_error(validate_perp_daily(d, today = today), class = "perp_daily_invalid")
})

test_that("a zero-row table is INDETERMINATE, not a pass and not a fail", {
  expect_error(validate_perp_daily(good()[0, ], today = today), class = "perp_daily_indeterminate")
})

test_that("a missing price value passes (pre-launch bars are kept)", {
  d <- good(); d$open[1] <- NA
  expect_no_error(validate_perp_daily(d, today = today))
})
