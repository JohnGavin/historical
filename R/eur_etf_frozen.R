# Frozen European fund prices (#1246).
#
# The European overlay page is retired. Its test window ends at
# eur_params$test_end and the regime data it is joined with ends in April 2026,
# so a newer price can never be used. The five adjusted-close series are
# therefore read from one committed file, data/raw/eur_etf.parquet, written once
# by data-raw/fetch_eur_etf.R, instead of being downloaded again on every build
# (a failed download used to drop a fund with a warning, so two builds could use
# different funds).
#
# This file holds the pure parts: parse a Yahoo chart reply, check the table,
# and turn the table into the returns the targets use. No network access.

EUR_ETF_COLS <- c("date", "ticker", "adj_close")
# The five funds (one home; eur_params$eu_tickers reads it).
EUR_ETF_TICKERS <- c("EXSA.DE", "FEZ", "VGK", "EWG", "EWQ")

#' Parse one Yahoo chart reply into dates and adjusted closes
#'
#' @param resp The reply parsed with `jsonlite::fromJSON(simplifyVector = FALSE)`.
#' @return A tibble (`date`, `close`) without missing closes, or `NULL` when the
#'   reply has no result or no usable price. Falls back to the unadjusted close
#'   when the reply has no adjusted close at all (as the old target did).
#' @noRd
eur_parse_yahoo_chart <- function(resp) {
  result <- tryCatch(resp$chart$result[[1]], error = function(e) NULL)
  if (is.null(result)) return(NULL)
  ts_data <- unlist(result$timestamp)
  adj <- result$indicators$adjclose[[1]]$adjclose
  adj_close <- as.numeric(unlist(adj))
  if (length(adj_close) == 0L || all(is.na(adj_close))) {
    # Fall back to the regular close, as the old target did.
    adj_close <- as.numeric(unlist(result$indicators$quote[[1]]$close))
    if (length(adj_close) == 0L) return(NULL)
  }
  if (is.null(ts_data)) return(NULL)
  # Yahoo may return mismatched lengths: truncate to the shorter (the old
  # behaviour; data-raw/fetch_eur_etf.R refuses a reply where they differ).
  n <- min(length(ts_data), length(adj_close))
  tibble::tibble(
    date  = as.Date(as.POSIXct(ts_data[seq_len(n)], origin = "1970-01-01", tz = "UTC")),
    close = as.numeric(adj_close[seq_len(n)])
  ) |>
    dplyr::filter(!is.na(close))
}

#' Check the frozen price table; abort on anything unexpected
#'
#' Aborts when a column is missing or has the wrong type, a ticker of
#' `tickers` has no row, a ticker outside `tickers` is present, a
#' (ticker, date) pair is repeated, or a price is not finite and positive.
#'
#' @param prices Table with `date` (Date), `ticker` (text), `adj_close` (number).
#' @param tickers The tickers that must all be present.
#' @return `prices` as a plain tibble, sorted by ticker and date.
#' @noRd
eur_validate_etf_prices <- function(prices, tickers) {
  if (!is.data.frame(prices) || !all(EUR_ETF_COLS %in% names(prices))) {
    cli::cli_abort(c(
      "x" = "The frozen European fund prices lack required column(s).",
      "i" = "Need: {.field {EUR_ETF_COLS}}."
    ), class = "eur_etf_bad_table")
  }
  if (!inherits(prices$date, "Date") || !is.character(prices$ticker) ||
      !is.numeric(prices$adj_close)) {
    cli::cli_abort(c(
      "x" = "The frozen European fund prices have a column of the wrong type.",
      "i" = "Expected date: Date, ticker: text, adj_close: number."
    ), class = "eur_etf_bad_table")
  }
  prices <- tibble::as_tibble(prices[EUR_ETF_COLS])
  missing_tkr <- setdiff(tickers, unique(prices$ticker))
  if (length(missing_tkr) > 0L) {
    cli::cli_abort(c(
      "x" = "The frozen European fund prices have no rows for: {.val {missing_tkr}}.",
      "i" = "Rebuild the file with data-raw/fetch_eur_etf.R; a fund is never dropped silently."
    ), class = "eur_etf_missing_ticker")
  }
  extra <- setdiff(unique(prices$ticker), tickers)
  if (length(extra) > 0L) {
    cli::cli_abort(c(
      "x" = "The frozen European fund prices hold unexpected ticker(s): {.val {extra}}.",
      "i" = "Allowed: {.val {tickers}}."
    ), class = "eur_etf_unexpected_ticker")
  }
  if (anyNA(prices$date) || anyNA(prices$ticker)) {
    cli::cli_abort(c("x" = "The frozen European fund prices have a missing date or ticker."),
                   class = "eur_etf_bad_table")
  }
  dup <- duplicated(prices[c("ticker", "date")])
  if (any(dup)) {
    cli::cli_abort(c(
      "x" = "The frozen European fund prices repeat {sum(dup)} (ticker, date) pair{?s}.",
      "i" = "First: {.val {prices$ticker[dup][1]}} on {.val {format(prices$date[dup][1])}}."
    ), class = "eur_etf_duplicate_date")
  }
  bad <- !is.finite(prices$adj_close) | prices$adj_close <= 0
  if (any(bad)) {
    cli::cli_abort(c(
      "x" = "The frozen European fund prices have {sum(bad)} value{?s} that {?is/are} not finite and positive.",
      "i" = "First: {.val {prices$ticker[bad][1]}} on {.val {format(prices$date[bad][1])}}."
    ), class = "eur_etf_bad_value")
  }
  prices[order(prices$ticker, prices$date), , drop = FALSE]
}

#' Read and check the frozen price file
#' @param path Path to data/raw/eur_etf.parquet.
#' @param tickers Tickers that must be present.
#' @noRd
eur_read_frozen_etf <- function(path, tickers) {
  if (!is.character(path) || length(path) != 1L || !file.exists(path)) {
    cli::cli_abort(c(
      "x" = "The frozen European fund price file was not found.",
      "i" = "Expected data/raw/eur_etf.parquet; got {.val {path}}."
    ), class = "eur_etf_no_file")
  }
  d <- as.data.frame(arrow::read_parquet(path))
  d$date <- as.Date(d$date)
  eur_validate_etf_prices(d, tickers)
}

#' Daily fund returns joined with the regime, as `eur_daily`
#'
#' Same computation as the old download target: per ticker, `eu_ret` is the
#' day-over-day change of the adjusted close, the first day is dropped, and the
#' result is inner-joined with the regime table on date.
#'
#' @param prices Output of [eur_validate_etf_prices()].
#' @param regime_daily Table with `date`, `regime`, `exposure`, `rf_lag`.
#' @param tickers,labels Ticker vector and its named label vector.
#' @return Tibble: date, ticker, label, eu_ret, regime, exposure, rf_lag.
#' @noRd
eur_daily_from_prices <- function(prices, regime_daily, tickers, labels) {
  purrr::map_dfr(tickers, function(tkr) {
    prices[prices$ticker == tkr, , drop = FALSE] |>
      dplyr::arrange(date) |>
      dplyr::mutate(
        eu_ret = adj_close / dplyr::lag(adj_close) - 1,
        ticker = tkr,
        label  = unname(labels[tkr])
      ) |>
      dplyr::filter(!is.na(eu_ret)) |>
      dplyr::select(date, ticker, label, eu_ret) |>
      dplyr::inner_join(regime_daily, by = "date")
  })
}
