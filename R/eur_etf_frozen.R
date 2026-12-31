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
# The four US-listed funds (#1288). The listing venue has one home, here: every
# other fund of EUR_ETF_TICKERS (EXSA.DE) is listed in Europe. eur_params reads it.
EUR_US_FUND_TICKERS <- c("EWG", "EWQ", "FEZ", "VGK")
# Longest age, in calendar days, of the regime row a return day may use (#1291).
# Basis: the longest gap between consecutive rows of the regime table is 7 days
# (2001-09, after 9/11); the largest age of any day inside the range is 6. A day
# whose row is older is dropped and counted, never paired with a stale regime.
EUR_REGIME_MAX_AGE_DAYS <- 7L

#' A JSON list as a numeric vector, each JSON null kept as `NA`
#'
#' `unlist()` drops a `NULL`, which shifts every later value one place up. Each
#' null is turned into `NA` first so a position keeps its own timestamp (#1291).
#' @param x A list from `jsonlite::fromJSON(simplifyVector = FALSE)`, or `NULL`.
#' @noRd
eur_json_numeric <- function(x) {
  if (length(x) == 0L) return(numeric(0))
  as.numeric(unlist(lapply(x, function(v) if (is.null(v)) NA_real_ else v)))
}

#' Parse one Yahoo chart reply into dates and adjusted closes
#'
#' @param resp The reply parsed with `jsonlite::fromJSON(simplifyVector = FALSE)`.
#' @return A tibble (`date`, `close`) without missing closes, or `NULL` when the
#'   reply has no result or no usable price. A null close is dropped together
#'   with its own date. Falls back to the unadjusted close when the reply has no
#'   adjusted close at all (as the old target did). Aborts (class
#'   `eur_etf_length_mismatch`) when the timestamps and the closes differ in
#'   length: the dates would not match the prices.
#' @param as_of Time, in seconds since 1970 (UTC), at which the reply was current
#'   (`NULL`: keep every bar). A bar is stamped with its session open; its session
#'   ends `regular$end - regular$start` seconds later (the session length in the
#'   reply's `meta$currentTradingPeriod`). A bar whose session had not ended at
#'   `as_of` is an intraday price, not a close, and is dropped (#1291). A reply
#'   without a session length drops nothing: there is no information to decide.
#'   Use the time the reply was fetched, not the reply's own `regularMarketTime`,
#'   which can be hours old for a thinly traded fund.
#' @return also carries attribute `dropped_unfinished`, the dates of the dropped bars.
#' @noRd
eur_parse_yahoo_chart <- function(resp, as_of = NULL) {
  if (!is.null(as_of) && !(is.numeric(as_of) && length(as_of) == 1L && is.finite(as_of))) {
    cli::cli_abort(c(
      "x" = "{.arg as_of} must be one finite number of seconds since 1970.",
      "i" = "Got {.cls {class(as_of)}} of length {length(as_of)}."
    ), class = "eur_etf_bad_as_of")
  }
  result <- tryCatch(resp$chart$result[[1]], error = function(e) NULL)
  if (is.null(result)) return(NULL)
  ts_data <- eur_json_numeric(result$timestamp)
  adj_close <- eur_json_numeric(result$indicators$adjclose[[1]]$adjclose)
  if (length(adj_close) == 0L || all(is.na(adj_close))) {
    # Fall back to the regular close, as the old target did.
    adj_close <- eur_json_numeric(result$indicators$quote[[1]]$close)
    if (length(adj_close) == 0L) return(NULL)
  }
  if (length(ts_data) == 0L) return(NULL)
  if (length(ts_data) != length(adj_close)) {
    cli::cli_abort(c(
      "x" = "The reply has {length(ts_data)} timestamp{?s} but {length(adj_close)} close{?s}.",
      "i" = "The dates would not match the prices; nothing is parsed."
    ), class = "eur_etf_length_mismatch")
  }
  reg <- tryCatch(result$meta$currentTradingPeriod$regular, error = function(e) NULL)
  session_s <- suppressWarnings(as.numeric(c(reg$end, reg$start)))
  session_len <- if (length(session_s) == 2L) session_s[1L] - session_s[2L] else NA_real_
  unfinished <- if (is.null(as_of) || !is.finite(session_len) || session_len <= 0) {
    rep(FALSE, length(ts_data))
  } else {
    !is.na(ts_data) & ts_data + session_len > as_of
  }
  out <- tibble::tibble(
    date  = as.Date(as.POSIXct(ts_data, origin = "1970-01-01", tz = "UTC")),
    close = adj_close
  )
  dropped <- out$date[unfinished & !is.na(out$date)]
  out <- out[!unfinished, , drop = FALSE] |>
    dplyr::filter(!is.na(close), !is.na(date))
  attr(out, "dropped_unfinished") <- dropped
  out
}

#' The latest quote time among several Yahoo chart replies
#'
#' The time a set of saved replies was current: used as `as_of` when the replies
#' are re-parsed without a new fetch. Aborts (class `eur_etf_no_quote_time`) when
#' no reply carries `meta$regularMarketTime`.
#' @param resps A list of replies parsed with `simplifyVector = FALSE`.
#' @return Seconds since 1970 (UTC), one number.
#' @noRd
eur_latest_quote_time <- function(resps) {
  t <- vapply(resps, function(r) {
    v <- tryCatch(r$chart$result[[1]]$meta$regularMarketTime, error = function(e) NULL)
    if (is.null(v)) NA_real_ else as.numeric(v)
  }, numeric(1))
  if (all(is.na(t))) {
    cli::cli_abort(c(
      "x" = "No reply carries a {.field regularMarketTime}.",
      "i" = "The time the replies were current cannot be read, so unfinished bars cannot be told."
    ), class = "eur_etf_no_quote_time")
  }
  max(t, na.rm = TRUE)
}

#' Refuse to overwrite the saved raw replies of an earlier run
#'
#' The raw replies stand behind the committed file and are git-ignored, so a
#' second run must never replace them (#1291). Call before any request.
#' @param raw_dir Folder the replies are saved in.
#' @param tickers The tickers whose `<ticker>.json` would be written.
#' @return `NULL` invisibly when none exists; aborts (class `eur_etf_raw_exists`).
#' @noRd
eur_refuse_existing_raw <- function(raw_dir, tickers) {
  paths <- file.path(raw_dir, paste0(tickers, ".json"))
  found <- basename(paths)[file.exists(paths)]
  if (length(found) > 0L) {
    cli::cli_abort(c(
      "x" = "Saved raw reply file(s) already exist in {.path {raw_dir}}: {.file {found}}.",
      "i" = "They stand behind the committed price file and are never overwritten.",
      "i" = "To rebuild from them, run with {.code --from-saved}; to fetch again, move the folder away yourself first."
    ), class = "eur_etf_raw_exists")
  }
  invisible(NULL)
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

#' Daily fund returns paired with the regime row known at the position date
#'
#' Per ticker, `eu_ret` is the day-over-day change of the adjusted close on the
#' fund's own trading days; the first day is dropped (no return). Each return day
#' is paired, by an as-of join, with the latest regime row dated on or before its
#' key (#1291):
#' * a fund listed in Europe (not in `us_tickers`, e.g. EXSA.DE) sets its position
#'   at its previous trading day's close, about 17:30 CET, before the US session
#'   of that day closes. Its key is the previous trading day `p(t)`; a regime row
#'   dated on or before `p(t)` carries the VIX of a session that closed earlier.
#' * a US-listed fund (in `us_tickers`) keeps the same-date pairing the SPY
#'   overlay uses: its key is the return day itself.
#' A return day whose key is after the last regime date, or whose row is older
#' than `max_age_days` calendar days, or before the first regime date, is
#' dropped and counted (attribute `join_report`); none is paired with a stale row.
#'
#' @param prices Output of [eur_validate_etf_prices()].
#' @param regime_daily Table with `date` (one row per date), `regime`, `exposure`, `rf_lag`.
#' @param tickers,labels Ticker vector and its named label vector.
#' @param us_tickers The US-listed tickers (default [EUR_US_FUND_TICKERS]).
#' @param max_age_days Oldest regime row, in calendar days, a day may use.
#' @param key_rule `"position_date"` (default) keys a European-listed fund on its
#'   previous trading day; `"return_date"` keys it on the return day, which
#'   reproduces the same-date pairing (look-ahead for that fund). Used to
#'   measure the look-ahead and to show a planted fault in the tests.
#' @return Tibble: date, ticker, label, eu_ret, regime, exposure, rf_lag, with
#'   attribute `join_report`: per ticker `n_returns`, `n_kept`,
#'   `n_dropped_before_start`, `n_dropped_end`, `n_dropped_stale` and
#'   `n_lookahead` (kept days whose regime row's VIX session is on or after the
#'   position date; `NA` for a US-listed fund, whose 15-minute residual is the
#'   same as the SPY baseline's).
#' @noRd
eur_daily_from_prices <- function(prices, regime_daily, tickers, labels,
                                  us_tickers = EUR_US_FUND_TICKERS,
                                  max_age_days = EUR_REGIME_MAX_AGE_DAYS,
                                  key_rule = c("position_date", "return_date")) {
  key_rule <- match.arg(key_rule)
  regime <- regime_daily |>
    dplyr::arrange(date) |>
    dplyr::rename(regime_date = date)
  if (nrow(regime) == 0L || anyDuplicated(regime$regime_date) > 0L) {
    cli::cli_abort(c(
      "x" = "The regime table must have at least one row and one row per date.",
      "i" = "The as-of join would pair a day with a wrong or repeated row."
    ), class = "eur_regime_bad_table")
  }
  regime_end <- max(regime$regime_date)
  # The VIX of regime row r is that of the US session before r: the previous row.
  vix_session <- c(as.Date(NA), regime$regime_date[-nrow(regime)])
  regime_cols <- setdiff(names(regime), "regime_date")

  parts <- lapply(tickers, function(tkr) {
    us <- tkr %in% us_tickers
    d <- prices[prices$ticker == tkr, , drop = FALSE] |>
      dplyr::arrange(date) |>
      dplyr::mutate(
        eu_ret        = adj_close / dplyr::lag(adj_close) - 1,
        position_date = dplyr::lag(date),
        ticker        = tkr,
        label         = unname(labels[tkr])
      ) |>
      dplyr::filter(!is.na(eu_ret)) |>
      dplyr::select(date, position_date, ticker, label, eu_ret)
    d$key <- if (us || key_rule == "return_date") d$date else d$position_date
    j <- dplyr::left_join(d, regime, by = dplyr::join_by(closest(key >= regime_date)))
    age <- as.integer(j$key - j$regime_date)
    status <- dplyr::case_when(
      is.na(j$regime_date)  ~ "before_start",
      j$key > regime_end    ~ "end",
      age > max_age_days    ~ "stale",
      TRUE                  ~ "kept"
    )
    kept <- status == "kept"
    ahead <- !us & kept & !is.na(vix_session[match(j$regime_date, regime$regime_date)]) &
      vix_session[match(j$regime_date, regime$regime_date)] >= j$position_date
    report <- tibble::tibble(
      ticker = tkr,
      listing = if (us) "US" else "Europe",
      n_returns = as.integer(nrow(j)),
      n_kept = sum(kept),
      n_dropped_before_start = sum(status == "before_start"),
      n_dropped_end = sum(status == "end"),
      n_dropped_stale = sum(status == "stale"),
      n_lookahead = if (us) NA_integer_ else sum(ahead)
    )
    list(
      data = j[kept, c("date", "ticker", "label", "eu_ret", regime_cols), drop = FALSE],
      report = report
    )
  })
  out <- dplyr::bind_rows(lapply(parts, `[[`, "data"))
  attr(out, "join_report") <- dplyr::bind_rows(lapply(parts, `[[`, "report"))
  out
}

#' Report lines for the as-of join of [eur_daily_from_prices()]
#' @param report The `join_report` attribute of its result.
#' @return One text line per fund.
#' @noRd
eur_join_report_message <- function(report) {
  sprintf(
    "%s (%s-listed): %d return days, %d kept; dropped %d before the first regime date, %d after the regime end, %d on a regime row older than the cap; look-ahead days: %s.",
    report$ticker, report$listing, report$n_returns, report$n_kept,
    report$n_dropped_before_start, report$n_dropped_end, report$n_dropped_stale,
    ifelse(is.na(report$n_lookahead), "not applicable", as.character(report$n_lookahead))
  )
}
