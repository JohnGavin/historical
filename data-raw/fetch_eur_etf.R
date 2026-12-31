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
#   Rscript data-raw/fetch_eur_etf.R --from-saved[=<folder>]
# The first form fetches and saves the replies; it REFUSES to start when a saved
# reply of today already exists (they stand behind the committed file and are
# never overwritten). --from-saved re-parses the saved replies (default folder:
# today's, or give one such as data/raw/yahoo/2026-12-31); no network access.
# A bar whose session had not ended when the reply was current is an intraday
# price and is dropped: the fetch time is the reference when fetching, and the
# latest regularMarketTime of the saved replies when re-parsing.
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
args <- commandArgs(trailingOnly = TRUE)
saved_arg <- grep("^--from-saved(=|$)", args, value = TRUE)
from_saved <- length(saved_arg) > 0L
if (from_saved && grepl("=", saved_arg[1L], fixed = TRUE)) {
  raw_dir <- normalizePath(sub("^--from-saved=", "", saved_arg[1L]), mustWork = TRUE)
}

# The reply of one fund as a parsed list, and the time it was current.
get_reply <- function(tkr) {
  raw_path <- file.path(raw_dir, paste0(tkr, ".json"))
  if (from_saved) {
    body <- readLines(raw_path, warn = FALSE, encoding = "UTF-8")
  } else {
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
    writeLines(body, raw_path, useBytes = TRUE)
  }
  jsonlite::fromJSON(paste(body, collapse = "\n"), simplifyVector = FALSE)
}

to_prices <- function(resp, tkr, as_of) {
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
  px <- eur_parse_yahoo_chart(resp, as_of = as_of)
  dropped <- attr(px, "dropped_unfinished")
  if (length(dropped) > 0L) {
    cli::cli_inform(c(
      "i" = "{tkr}: dropped {length(dropped)} bar{?s} whose session had not ended: {format(dropped)}."
    ))
  }
  if (is.null(px) || nrow(px) < MIN_ROWS) {
    cli::cli_abort(c(
      "x" = "{tkr}: {if (is.null(px)) 0L else nrow(px)} usable price{?s}, fewer than {MIN_ROWS}.",
      "i" = "Nothing is written."
    ))
  }
  px |>
    transmute(date = date, ticker = tkr, adj_close = close)
}

if (from_saved) {
  cli::cli_inform("Re-parsing the saved replies in {.path {raw_dir}} (no network).")
  resps <- setNames(lapply(EUR_ETF_TICKERS, get_reply), EUR_ETF_TICKERS)
  as_of <- eur_latest_quote_time(resps)
  fetched <- lapply(EUR_ETF_TICKERS, function(tkr) to_prices(resps[[tkr]], tkr, as_of))
} else {
  eur_refuse_existing_raw(raw_dir, EUR_ETF_TICKERS)  # before any request
  fetched <- lapply(EUR_ETF_TICKERS, function(tkr) {
    Sys.sleep(1)  # rate limit
    cli::cli_inform("Fetching {tkr}")
    resp <- get_reply(tkr)
    to_prices(resp, tkr, as_of = as.numeric(Sys.time()))
  })
}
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
