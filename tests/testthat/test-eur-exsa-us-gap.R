testthat::local_edition(3)
# #1288 item 1: how many EXSA.DE return days fall on a date with no US fund price?
#
# EXSA.DE trades in Frankfurt; the regime table used by the inner join in
# eur_daily_from_prices() is built on US trading days. A return day of EXSA.DE on a date
# on which none of the four US-listed funds (EWG, EWQ, FEZ, VGK) has a price cannot match
# a US-calendar regime row. eur_exsa_non_us_days() counts those days from the committed
# price file alone. Fixtures are synthetic.

source(here::here("R/eur_etf_frozen.R"))

.px <- function(ticker, dates) {
  tibble::tibble(date = as.Date(dates), ticker = ticker, adj_close = 100)
}

.fixture <- function(exsa) {
  dplyr::bind_rows(
    .px("EXSA.DE", exsa),
    .px("EWG", c("2020-01-02", "2020-01-06")),
    .px("EWQ", c("2020-01-02", "2020-01-06")),
    .px("FEZ", c("2020-01-02", "2020-01-06", "2020-01-08")),  # 01-08 on FEZ only
    .px("VGK", c("2020-01-02", "2020-01-06"))
  )
}

exsa_dates <- c("2019-12-31", "2020-01-02", "2020-01-03", "2020-01-06",
                "2020-01-07", "2020-01-08", "2020-01-20")
regime_end <- as.Date("2020-01-10")

test_that("a day on none of the four US fund dates is counted, one on a US fund date is not", {
  r <- eur_exsa_non_us_days(.fixture(exsa_dates), regime_end,
                            as.Date("2020-01-01"), as.Date("2020-01-05"))
  # 01-03 is on no US fund date (counted); 01-02 is on all four (not counted).
  expect_identical(r$n_to_regime_end, 2L)  # 01-03 and 01-07
  expect_identical(r$n_in_window, 1L)      # 01-03 only
})

test_that("a day present on just one US fund (FEZ) is a US date and is not counted", {
  r <- eur_exsa_non_us_days(.fixture(c("2019-12-31", "2020-01-08")), regime_end,
                            as.Date("2020-01-01"), as.Date("2020-01-10"))
  expect_identical(r$n_to_regime_end, 0L)
})

test_that("a day after the regime end is not counted", {
  r <- eur_exsa_non_us_days(.fixture(c("2019-12-31", "2020-01-07", "2020-01-20")), regime_end,
                            as.Date("2020-01-01"), as.Date("2020-01-31"))
  expect_identical(r$n_to_regime_end, 1L)  # 01-07 only; 01-20 is after 2020-01-10
  expect_identical(r$n_in_window, 1L)
})

test_that("the first EXSA.DE row has no return and is not counted", {
  r <- eur_exsa_non_us_days(.fixture(c("2019-12-31", "2020-01-02")), regime_end,
                            as.Date("2019-12-01"), as.Date("2020-01-10"))
  expect_identical(r$n_to_regime_end, 0L)
  expect_identical(r$n_in_window, 0L)
})

test_that("a missing fund aborts rather than counting against an empty US calendar", {
  px <- .fixture(exsa_dates)
  px <- px[px$ticker != "VGK", ]
  expect_error(eur_exsa_non_us_days(px, regime_end, as.Date("2020-01-01"), as.Date("2020-01-05")),
               class = "eur_etf_missing_ticker")
  expect_snapshot(
    eur_exsa_non_us_days(px, regime_end, as.Date("2020-01-01"), as.Date("2020-01-05")),
    error = TRUE
  )
})

test_that("on the committed file: the measured count and the report message", {
  skip_if_not_installed("arrow")
  prices <- eur_read_frozen_etf(
    here::here("data/raw/eur_etf.parquet"),
    c("EXSA.DE", "FEZ", "VGK", "EWG", "EWQ")
  )
  # Regime end 2026-04-10: the last date of regime_daily (docs/_targets.R, read-only store
  # measurement 2026-12-31, see tests/testthat/inner_join_allowlist.tsv row for
  # R/eur_etf_frozen.R). Test window: the eur_params OOS window, 2020-01-02..2023-12-29.
  r <- eur_exsa_non_us_days(prices, as.Date("2026-04-10"),
                            as.Date("2020-01-02"), as.Date("2023-12-29"))
  expect_identical(r$n_to_regime_end, 121L)
  expect_identical(r$n_in_window, 27L)
  expect_snapshot(cat(eur_exsa_non_us_days_message(r), "\n"))
})
