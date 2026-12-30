#!/usr/bin/env Rscript
# One-off: write data/raw/eur_etf.parquet, the frozen adjusted closes of the five
# European funds the retired European overlay page used (#1246).
#
# The overlay's test window ends at eur_params$test_end (2023-12-31) and its
# regime data ends in April 2026, so a newer price is never used. The file is
# therefore written once, from Yahoo's public chart endpoint (the address and the
# parsing the old eur_daily target used), and committed. The target reads the
# file; nothing downloads during a build.
#
# Usage (repo root): Rscript data-raw/fetch_eur_etf.R
# Refuses to write when a fund returns fewer than MIN_ROWS prices, when the
# timestamp list and the adjusted-close list of a reply differ in length, or when
# the checked table fails eur_validate_etf_prices().

suppressPackageStartupMessages({
  library(dplyr)
})
source(here::here("R/eur_etf_frozen.R"))

MIN_ROWS <- 1000L
FROM <- "2000-01-01"
out_path <- here::here("data", "raw", "eur_etf.parquet")

fetch_one <- function(tkr) {
  from_ts <- as.integer(as.POSIXct(FROM, tz = "UTC"))
  to_ts <- as.integer(Sys.time())
  url <- sprintf(
    "https://query1.finance.yahoo.com/v8/finance/chart/%s?period1=%d&period2=%d&interval=1d",
    utils::URLencode(tkr), from_ts, to_ts
  )
  resp <- jsonlite::fromJSON(url, simplifyVector = FALSE)
  result <- resp$chart$result[[1]]
  n_ts <- length(result$timestamp)
  n_adj <- length(result$indicators$adjclose[[1]]$adjclose)
  if (n_ts != n_adj) {
    cli::cli_abort(c(
      "x" = "{tkr}: the reply has {n_ts} timestamps but {n_adj} adjusted close entries.",
      "i" = "The dates would be misaligned with the prices; nothing is written."
    ))
  }
  n_null <- sum(vapply(result$indicators$adjclose[[1]]$adjclose, is.null, logical(1)))
  if (n_null > 0L) {
    # eur_parse_yahoo_chart() keeps the parsing the old eur_daily target used:
    # a null close is dropped WITHOUT its date, so every later date is paired
    # with the next price. The published results were computed that way, and the
    # frozen file keeps them reproducible. See docs/DATA_SOURCES.md (#1246).
    cli::cli_warn(c(
      "!" = "{tkr}: {n_null} null adjusted close{?s} in the reply.",
      "i" = "Parsed as the old target did (dates after the first null are shifted); see docs/DATA_SOURCES.md."
    ))
  }
  px <- eur_parse_yahoo_chart(resp)
  if (is.null(px) || nrow(px) < MIN_ROWS) {
    cli::cli_abort(c(
      "x" = "{tkr}: {if (is.null(px)) 0L else nrow(px)} usable price{?s}, fewer than {MIN_ROWS}.",
      "i" = "Nothing is written."
    ))
  }
  px |>
    transmute(date = date, ticker = tkr, adj_close = close)
}

fetched <- lapply(EUR_ETF_TICKERS, function(tkr) {
  Sys.sleep(1)  # rate limit
  cli::cli_inform("Fetching {tkr}")
  fetch_one(tkr)
})
prices <- bind_rows(fetched) |>
  # Yahoo can repeat the latest day (a part-day bar); keep the last of each date.
  group_by(ticker, date) |>
  slice_tail(n = 1L) |>
  ungroup()
prices <- eur_validate_etf_prices(as.data.frame(prices), EUR_ETF_TICKERS)
arrow::write_parquet(prices, out_path)
cli::cli_inform(c(
  "v" = "Wrote {nrow(prices)} rows to {.file {out_path}}.",
  "i" = "{.val {EUR_ETF_TICKERS}}: first date {format(min(prices$date))}, last {format(max(prices$date))}."
))
