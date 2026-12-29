utils::globalVariables(c(
  "dd", "date", "ticker", "close", "prev_close", "prev_date", "log_ret",
  "gap_days", "pct_change", "n_jumps", "max_abs_log_ret"
))

#' Detect price jumps across all tickers in a dataset
#'
#' Finds dates where the absolute log return exceeds a threshold.
#' Large jumps may indicate: missing split adjustments, share consolidations,
#' currency redenominations, or genuine market events.
#'
#' @param dataset Dataset name (default "equity_daily")
#' @param threshold Minimum absolute log return to flag (default 0.4 = ~50%)
#' @param n Maximum number of jumps to return (default 100)
#' @return Tibble with: ticker, date, prev_close, close, log_ret, pct_change
#' @family quality-audit
#' @export
#' @examplesIf interactive()
#' hd_jumps("equity_daily", threshold = 0.5, n = 20)
hd_jumps <- function(dataset = "equity_daily", threshold = 0.4, n = 100) {
  ds <- hd_datasets()[[dataset]]
  if (is.null(ds)) cli::cli_abort("Unknown dataset: {dataset}")

  price_col <- if ("adjusted_close" %in% ds$schema) "adjusted_close" else "close"
  # The SQL this replaced printed the threshold with six decimals and the
  # limit as an integer; keep exactly that.
  threshold <- as.numeric(sprintf("%f", threshold))
  n <- as.integer(n)

  # dd$ln() is DuckDB's own LN, which (as the SQL did) stops with an error on a
  # zero or negative price rather than returning -Inf or NaN.
  # One lazy duckplyr pipeline over the parquet file; nothing but the (at most
  # n) flagged rows leaves DuckDB. The log return and the sort use the
  # unrounded value, the output the rounded one, as before.
  out <- duckplyr::read_parquet_duckdb(hd_dataset_source(dataset)) |>
    dplyr::mutate(close = !!rlang::sym(price_col)) |>
    dplyr::mutate(prev_close = dplyr::lag(close, order_by = date), .by = ticker) |>
    dplyr::mutate(log_ret = dd$ln(close / dplyr::if_else(prev_close == 0, NA_real_, prev_close))) |>
    dplyr::filter(abs(log_ret) > !!threshold) |>
    dplyr::arrange(dplyr::desc(abs(log_ret))) |>
    utils::head(n) |>
    dplyr::mutate(
      log_ret = round(log_ret, 4),
      pct_change = round((close / prev_close - 1) * 100, 1)
    ) |>
    dplyr::select(ticker, date, prev_close, close, log_ret, pct_change) |>
    dplyr::collect()

  # A TIMESTAMP date becomes a Date here (as.Date is not a DuckDB function).
  out$date <- as.Date(out$date)
  dplyr::as_tibble(out)
}

#' Summary of data quality per ticker
#'
#' Returns per-ticker stats: row count, date range, number of jumps,
#' max absolute jump, number of gaps > 5 days.
#'
#' @param dataset Dataset name (default "equity_daily")
#' @param jump_threshold Log return threshold for counting jumps (default 0.4)
#' @return Tibble with quality metrics per ticker
#' @family quality-audit
#' @export
hd_quality <- function(dataset = "equity_daily", jump_threshold = 0.4) {
  ds <- hd_datasets()[[dataset]]
  if (is.null(ds)) cli::cli_abort("Unknown dataset: {dataset}")

  price_col <- if ("adjusted_close" %in% ds$schema) "adjusted_close" else "close"
  jump_threshold <- as.numeric(sprintf("%f", jump_threshold))   # six decimals, as the SQL did

  out <- duckplyr::read_parquet_duckdb(hd_dataset_source(dataset)) |>
    dplyr::mutate(close = !!rlang::sym(price_col)) |>
    dplyr::mutate(
      prev_close = dplyr::lag(close, order_by = date),
      prev_date = dplyr::lag(date, order_by = date),
      .by = ticker
    ) |>
    dplyr::filter(!is.na(prev_close)) |>
    dplyr::mutate(
      log_ret = dd$ln(close / dplyr::if_else(prev_close == 0, NA_real_, prev_close)),
      gap_days = dd$datediff("day", prev_date, date)
    ) |>
    dplyr::summarise(
      n_obs = dplyr::n(),
      first_date = min(date),
      last_date = max(date),
      n_jumps = sum(dplyr::if_else(dplyr::coalesce(abs(log_ret) > !!jump_threshold, FALSE), 1L, 0L), na.rm = TRUE),
      max_abs_log_ret = round(max(abs(log_ret), na.rm = TRUE), 3),
      n_gaps_5d = sum(dplyr::if_else(dplyr::coalesce(gap_days > 5L, FALSE), 1L, 0L), na.rm = TRUE),
      .by = ticker
    ) |>
    dplyr::arrange(dplyr::desc(n_jumps), dplyr::desc(max_abs_log_ret)) |>
    dplyr::collect()

  # Counts were doubles before; the dates are text, as DuckDB printed them
  # (a TIMESTAMP with its time of day, a DATE without).
  out$n_obs <- as.numeric(out$n_obs)
  out$first_date <- hd_date_text(out$first_date)
  out$last_date <- hd_date_text(out$last_date)
  dplyr::as_tibble(out)
}

# Text form of a date column: "2020-01-02 00:00:00" for a timestamp, "2020-01-02"
# for a Date (what DuckDB's cast to VARCHAR printed).
hd_date_text <- function(x) {
  if (inherits(x, "POSIXct")) format(x, "%Y-%m-%d %H:%M:%S", tz = "UTC") else format(x)
}
