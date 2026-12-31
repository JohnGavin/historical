#!/usr/bin/env Rscript
# One-off: write data/raw/eur_etf.parquet, the frozen adjusted closes of the five
# European funds the retired European overlay page used (#1246).
#
# The overlay's test window ends at eur_params$test_end (2023-12-31) and its
# regime data ends in April 2026, so a newer price is never used. The file is
# therefore written by hand, from Yahoo's public chart endpoint, and committed.
# The target reads the file; nothing downloads during a build. Last run
# 2026-12-31 (#1291), with each reply kept as received under
# data/raw/yahoo/<UTC date>/ (git-ignored; sha256 values in docs/DATA_SOURCES.md).
# Run it with the working directory inside the checkout you want to write to.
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
raw_dir <- here::here("data", "raw", "yahoo", format(Sys.time(), "%Y-%m-%d", tz = "UTC"))

fetch_one <- function(tkr) {
  from_ts <- as.integer(as.POSIXct(FROM, tz = "UTC"))
  to_ts <- as.integer(Sys.time())
  url <- sprintf(
    "https://query1.finance.yahoo.com/v8/finance/chart/%s?period1=%d&period2=%d&interval=1d",
    utils::URLencode(tkr), from_ts, to_ts
  )
  # Keep the reply exactly as received (#1291): data/raw/yahoo/<UTC date>/<ticker>.json
  # (git-ignored; the sha256 of each is recorded in docs/DATA_SOURCES.md).
  body <- readLines(url, warn = FALSE, encoding = "UTF-8")
  dir.create(raw_dir, recursive = TRUE, showWarnings = FALSE)
  raw_path <- file.path(raw_dir, paste0(tkr, ".json"))
  writeLines(body, raw_path, useBytes = TRUE)
  resp <- jsonlite::fromJSON(paste(body, collapse = "\n"), simplifyVector = FALSE)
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
    # eur_parse_yahoo_chart() drops a null close TOGETHER with its date, so every
    # later date keeps its own price (#1291; the old parse shifted them).
    cli::cli_inform(c(
      "i" = "{tkr}: {n_null} null adjusted close{?s} in the reply, each dropped with its date."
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
raw_files <- list.files(raw_dir, full.names = TRUE)
shas <- vapply(raw_files, digest::digest, character(1), algo = "sha256", file = TRUE)
cli::cli_inform(c("i" = "sha256 {basename(raw_files)}: {unname(shas)}"))
cli::cli_inform(c(
  "v" = "Wrote {nrow(prices)} rows to {.file {out_path}}.",
  "i" = "{.val {EUR_ETF_TICKERS}}: first date {format(min(prices$date))}, last {format(max(prices$date))}."
))
