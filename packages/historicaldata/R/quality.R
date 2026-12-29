utils::globalVariables(c(
  "dd", "date", "ticker", "close", "prev_close", "prev_date", "log_ret",
  "gap_days", "pct_change", "n_jumps", "max_abs_log_ret", "n_nonpositive",
  "nonpositive"
))

# Lazy frame over the dataset file with a `close` column holding the price the
# audit uses: adjusted_close where the registry schema has it (the legacy
# `adjusted` column is aliased at read time, as hd_ohlcv() does), else close.
# Stops with a clear error when the file has neither the expected column.
.hd_priced_lazy <- function(dataset, ds, call = rlang::caller_env()) {
  price_col <- if ("adjusted_close" %in% ds$schema) "adjusted_close" else "close"
  lf <- duckplyr::read_parquet_duckdb(hd_dataset_source(dataset))
  aliased <- .hd_alias_adjusted_close(lf, lf |> utils::head(0) |> dplyr::collect() |> names())
  if (!price_col %in% aliased$col_names) {
    cli::cli_abort(
      c(
        "x" = "{.val {dataset}} has no {.val {price_col}} column to audit.",
        "i" = "Columns present: {.val {aliased$col_names}}."
      ),
      class = "hd_price_column_missing",
      call = call
    )
  }
  aliased$lf |> dplyr::mutate(close = !!rlang::sym(price_col))
}

#' Detect price jumps across all tickers in a dataset
#'
#' Finds dates where the absolute log return exceeds a threshold.
#' Large jumps may indicate: missing split adjustments, share consolidations,
#' currency redenominations, or genuine market events.
#'
#' @param dataset Dataset name (default "equity_daily")
#' @param threshold Minimum absolute log return to flag (default 0.4 = ~50%)
#' @param n Maximum number of jumps to return (default 100)
#'
#' @details
#' A return is undefined (and so never flagged) when either of its two prices is
#' zero or negative: back-adjusting for dividends can push an old price to or
#' below zero. Those rows are skipped, so the function warns, with class
#' `hd_nonpositive_prices`, when the file holds any such price, naming the
#' number of prices and of tickers; [hd_quality()] gives the count per ticker in
#' its `n_nonpositive` column. A file with only positive prices gives no warning.
#' @return Tibble with: ticker, date, prev_close, close, log_ret, pct_change
#' @family quality-audit
#' @export
#' @examplesIf interactive()
#' hd_jumps("equity_daily", threshold = 0.5, n = 20)
hd_jumps <- function(dataset = "equity_daily", threshold = 0.4, n = 100) {
  ds <- hd_datasets()[[dataset]]
  if (is.null(ds)) cli::cli_abort("Unknown dataset: {dataset}")

  # The SQL this replaced printed the threshold with six decimals and the
  # limit as an integer; keep exactly that.
  threshold <- as.numeric(sprintf("%f", threshold))
  n <- as.integer(n)

  # dd$ln() is DuckDB's own LN, which stops with an error on a zero or negative
  # argument. The real equity_daily file holds non-positive back-adjusted prices
  # (dividend adjustment can push an old price below zero), so the return is
  # left undefined (NA) when either price is not positive, as it already was
  # for a zero previous close; such a row is never flagged.
  #
  # One lazy duckplyr pipeline over the parquet file; nothing but the (at most
  # n) flagged rows leaves DuckDB. The log return and the sort use the
  # unrounded value, the output the rounded one, as before.
  priced <- .hd_priced_lazy(dataset, ds)
  out <- priced |>
    dplyr::mutate(prev_close = dplyr::lag(close, order_by = date), .by = ticker) |>
    dplyr::mutate(log_ret = dd$ln(dplyr::if_else(close > 0 & prev_close > 0, close / prev_close, NA_real_))) |>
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

  # Returns next to a non-positive price were skipped above without a trace;
  # say so. One small lazy summarise: only two numbers leave DuckDB.
  bad <- priced |>
    dplyr::filter(dplyr::coalesce(close <= 0, FALSE)) |>
    dplyr::summarise(n_prices = dplyr::n(), n_tickers = dplyr::n_distinct(ticker)) |>
    dplyr::collect()
  n_prices <- as.numeric(bad$n_prices)
  if (n_prices > 0) {
    n_tickers <- as.numeric(bad$n_tickers)
    cli::cli_warn(
      c(
        "!" = "{.val {dataset}} holds {n_prices} price{?s} at or below zero in {n_tickers} ticker{?s}.",
        "i" = "Returns next to them are undefined and are skipped, so no jump is reported there.",
        "i" = "See the {.field n_nonpositive} column of {.fn hd_quality} for the count per ticker."
      ),
      class = "hd_nonpositive_prices"
    )
  }
  dplyr::as_tibble(out)
}

#' Summary of data quality per ticker
#'
#' Returns per-ticker stats: row count, date range, number of jumps,
#' max absolute jump, number of gaps > 5 days, and the number of prices at or
#' below zero.
#'
#' `n_nonpositive` (the last column) counts every row of the ticker whose price
#' is zero or negative, the first row included, although the first row has no
#' return and is not part of `n_obs`. Returns next to such a price are undefined
#' and are skipped, so a ticker with a non-zero count may have jumps that no
#' column here shows. [hd_jumps()] warns when the file has any.
#'
#' A ticker with a single row has no return and is omitted from the result, so
#' a non-positive price on such a ticker appears only in the total that
#' [hd_jumps()] reports.
#'
#' @param dataset Dataset name (default "equity_daily")
#' @param jump_threshold Log return threshold for counting jumps (default 0.4)
#' @return Tibble with quality metrics per ticker: `ticker`, `n_obs`,
#'   `first_date`, `last_date`, `n_jumps`, `max_abs_log_ret`, `n_gaps_5d` and
#'   `n_nonpositive` (all counts are doubles).
#' @family quality-audit
#' @export
hd_quality <- function(dataset = "equity_daily", jump_threshold = 0.4) {
  ds <- hd_datasets()[[dataset]]
  if (is.null(ds)) cli::cli_abort("Unknown dataset: {dataset}")

  jump_threshold <- as.numeric(sprintf("%f", jump_threshold))   # six decimals, as the SQL did

  # n_nonpositive is counted over every row of the ticker, so it is made in a
  # window mutate BEFORE the first row (no previous close) is filtered out.
  out <- .hd_priced_lazy(dataset, ds) |>
    dplyr::mutate(
      prev_close = dplyr::lag(close, order_by = date),
      prev_date = dplyr::lag(date, order_by = date),
      nonpositive = sum(dplyr::if_else(dplyr::coalesce(close <= 0, FALSE), 1L, 0L), na.rm = TRUE),
      .by = ticker
    ) |>
    dplyr::filter(!is.na(prev_close)) |>
    dplyr::mutate(
      log_ret = dd$ln(dplyr::if_else(close > 0 & prev_close > 0, close / prev_close, NA_real_)),
      # Calendar-day boundaries crossed (datediff's meaning), as the difference
      # of UTC day numbers. dd$datediff()/dd$epoch() on a TIMESTAMPTZ need
      # DuckDB's optional icu extension (absent on a fresh machine or CI);
      # dd$epoch_ms() does not, and works for DATE, TIMESTAMP and TIMESTAMPTZ.
      gap_days = dd$floor(dd$epoch_ms(date) / 86400000) - dd$floor(dd$epoch_ms(prev_date) / 86400000)
    ) |>
    dplyr::summarise(
      n_obs = dplyr::n(),
      first_date = min(date),
      last_date = max(date),
      n_jumps = sum(dplyr::if_else(dplyr::coalesce(abs(log_ret) > !!jump_threshold, FALSE), 1L, 0L), na.rm = TRUE),
      max_abs_log_ret = round(max(abs(log_ret), na.rm = TRUE), 3),
      n_gaps_5d = sum(dplyr::if_else(dplyr::coalesce(gap_days > 5L, FALSE), 1L, 0L), na.rm = TRUE),
      n_nonpositive = max(nonpositive, na.rm = TRUE),
      .by = ticker
    ) |>
    dplyr::arrange(dplyr::desc(n_jumps), dplyr::desc(max_abs_log_ret)) |>
    dplyr::collect()

  # Counts were doubles before; the dates are text, as DuckDB printed them
  # (a TIMESTAMP with its time of day, a DATE without).
  out$n_obs <- as.numeric(out$n_obs)
  out$n_nonpositive <- as.numeric(out$n_nonpositive)
  out$first_date <- hd_date_text(out$first_date)
  out$last_date <- hd_date_text(out$last_date)
  dplyr::as_tibble(out)
}

# Text form of a date column: "2020-01-02 00:00:00" for a timestamp, "2020-01-02"
# for a Date (what DuckDB's cast to VARCHAR printed).
hd_date_text <- function(x) {
  if (inherits(x, "POSIXct")) format(x, "%Y-%m-%d %H:%M:%S", tz = "UTC") else format(x)
}
