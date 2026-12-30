# B0 of the Hyperliquid plan (#1105): parsers for the T0/T2 inputs.
#
# SPY and GLD daily close, adjusted close and dividend events come from Yahoo's
# v8 chart endpoint; DTB3 (3-month Treasury bill, discount basis, % a year) from
# FRED's fredgraph CSV. Owner-approved 2026-11-29 for THIS test only: these are
# NOT spliced with, and do not revive, the archived equity_daily / macro_daily
# tables (docs/DATA_SOURCING_LESSONS.md). Price LEVELS from this source are
# never joined to price levels from another source.
#
# Layout: the parsers and the unit conversion are PURE functions over the raw
# response text (tested on small committed fixtures,
# tests/testthat/fixtures/hl_t0/). The two fetch functions only fetch; they are
# not called by tests. scripts/fetch_t0_inputs.R wires them together.
#
# One home per value: the raw DTB3 discount rate is stored as published
# (percent, discount basis). The bond-equivalent yield is derived from it by
# hl_discount_to_bey() whenever it is needed, never stored beside it.

#' Resolve the output directory of scripts/fetch_t0_inputs.R (#1121)
#'
#' The directory is REQUIRED. A default under tempdir() would report OK and
#' then be deleted when R exits, so the data would be lost silently.
#'
#' @param args Character: the trailing command-line arguments: one OUT_DIR and,
#'   optionally, `--yield-snapshot=PATH` (any other option is a usage error).
#' @return List: `status` (0 usable, 2 usage), `out_dir` (the created
#'   directory, or NULL), `yield_snapshot` (the path of the option, or NULL) and
#'   `usage` (the usage line).
#' @noRd
hl_t0_resolve_out_dir <- function(args) {
  usage <- "Usage: Rscript scripts/fetch_t0_inputs.R OUT_DIR [--yield-snapshot=PATH]"
  fail <- function() list(status = 2L, out_dir = NULL, yield_snapshot = NULL, usage = usage)
  if (anyNA(args)) return(fail())
  opt <- startsWith(args, "--") & args != "--help"
  snap_opt <- startsWith(args, "--yield-snapshot=")
  if (any(opt & !snap_opt) || sum(snap_opt) > 1L) return(fail())
  yield_snapshot <- if (any(snap_opt)) sub("^--yield-snapshot=", "", args[snap_opt]) else NULL
  if (!is.null(yield_snapshot) && !nzchar(yield_snapshot)) return(fail())
  pos <- args[!snap_opt]
  if (length(pos) != 1L || !nzchar(pos[[1L]]) || pos[[1L]] %in% c("-h", "--help")) return(fail())
  out_dir <- pos[[1L]]
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  if (!dir.exists(out_dir)) return(fail())
  list(status = 0L, out_dir = out_dir, yield_snapshot = yield_snapshot, usage = usage)
}

# Largest plausible DTB3 discount rate, in percent a year: the validator's upper bound and
# (as a decimal) the bound hl_discount_to_bey() enforces. A 3-month bill discount above 20%
# is a data or unit fault, not a market.
.HL_T0_MAX_DISCOUNT_PCT <- 20

# The regular US session closes at 16:00 New York; an earlier close (a half day) is only
# waited out, never mistaken for open.
.HL_T0_SESSION_CLOSE_HOUR <- 16L

# TRUE for a bar of a COMPLETED session: its New York date is before today's, or it is
# today's and the session has closed. Yahoo returns today's live bar (its `close` is the
# current price) while the market is open; stored as a daily close it would change on a re-run.
.hl_t0_bar_completed <- function(date, now) {
  now_ny <- as.POSIXlt(now, tz = "America/New_York")
  today_ny <- as.Date(format(now_ny, "%Y-%m-%d"))
  date < today_ny | (date == today_ny & now_ny$hour >= .HL_T0_SESSION_CLOSE_HOUR)
}

# A browser-like user agent with a generic client name (no personal details).
.HL_T0_USER_AGENT <- paste(
  "Mozilla/5.0 (X11; Linux x86_64) AppleWebKit/537.36",
  "(KHTML, like Gecko) Chrome/124.0 Safari/537.36"
)

# JSON null / absent -> NA_real_ explicitly (a missing bar is never 0).
.hl_num_or_na <- function(x) {
  if (is.null(x) || length(x) == 0L) NA_real_ else as.numeric(x[[1L]])
}

# Epoch seconds -> the New York calendar date of that instant (Yahoo stamps
# a bar at the market open, 09:30 New York).
.hl_epoch_to_ny_date <- function(ts) {
  as.Date(as.POSIXct(as.numeric(ts), origin = "1970-01-01", tz = "UTC"),
          tz = "America/New_York")
}

#' Parse one Yahoo v8 chart response (daily bars with dividend events)
#'
#' Pure function over the raw JSON text.
#'
#' @param text Character scalar: the response body of
#'   `/v8/finance/chart/<symbol>?interval=1d&events=div`.
#' @param symbol Character scalar: the ticker, stored in the output.
#' @param now The time the response was fetched (default: now). A price bar of a session
#'   not yet closed at `now` (today's live bar) is dropped, so only completed daily closes
#'   are returned.
#' @return List with two tibbles. `prices`: symbol, date, close,
#'   adjusted_close (NA where Yahoo returned null, never 0). `dividends`:
#'   symbol, date, dividend (cash per share, on the ex-dividend date; zero rows
#'   when the fund paid none).
#' @noRd
hl_parse_yahoo_chart <- function(text, symbol, now = Sys.time()) {
  if (!is.character(text) || length(text) != 1L || is.na(text) || !nzchar(text)) {
    cli::cli_abort(c(
      "x" = "{.arg text} must be one non-empty character string.",
      "i" = "Got {.cls {class(text)}} of length {length(text)}."
    ))
  }
  if (!is.character(symbol) || length(symbol) != 1L || is.na(symbol) ||
      !nzchar(symbol)) {
    cli::cli_abort(c("x" = "{.arg symbol} must be one non-empty character string."))
  }
  parsed <- jsonlite::fromJSON(text, simplifyVector = FALSE)
  chart  <- parsed[["chart"]]
  err    <- chart[["error"]]
  if (!is.null(err)) {
    cli::cli_abort(c(
      "x" = "Yahoo chart response for {.val {symbol}} carries an error.",
      "i" = "code: {.val {err[['code']]}}; description: {.val {err[['description']]}}"
    ))
  }
  res <- chart[["result"]]
  if (is.null(res) || length(res) != 1L) {
    cli::cli_abort(c(
      "x" = "Yahoo chart response for {.val {symbol}} has no single result.",
      "i" = "Got {length(res)} result element{?s}."
    ))
  }
  res <- res[[1L]]

  ts    <- unlist(res[["timestamp"]])
  quote <- res[["indicators"]][["quote"]][[1L]]
  adj   <- res[["indicators"]][["adjclose"]][[1L]][["adjclose"]]
  if (length(ts) == 0L || is.null(quote[["close"]]) || is.null(adj)) {
    cli::cli_abort(c(
      "x" = "Yahoo chart response for {.val {symbol}} has no timestamp, close or adjclose series."
    ))
  }
  n <- length(ts)
  if (length(quote[["close"]]) != n || length(adj) != n) {
    cli::cli_abort(c(
      "x" = "Yahoo chart series lengths disagree for {.val {symbol}}.",
      "i" = "timestamps {n}, close {length(quote[['close']])}, adjclose {length(adj)}."
    ))
  }
  prices <- tibble::tibble(
    symbol         = symbol,
    date           = .hl_epoch_to_ny_date(ts),
    close          = vapply(quote[["close"]], .hl_num_or_na, numeric(1L)),
    adjusted_close = vapply(adj, .hl_num_or_na, numeric(1L))
  )

  prices <- prices[.hl_t0_bar_completed(prices$date, now), , drop = FALSE]

  divs <- res[["events"]][["dividends"]]
  dividends <- if (length(divs) == 0L) {
    tibble::tibble(symbol = character(), date = as.Date(character()),
                   dividend = numeric())
  } else {
    tibble::tibble(
      symbol   = symbol,
      date     = .hl_epoch_to_ny_date(vapply(divs, function(d) .hl_num_or_na(d[["date"]]),
                                             numeric(1L), USE.NAMES = FALSE)),
      dividend = vapply(divs, function(d) .hl_num_or_na(d[["amount"]]), numeric(1L),
                        USE.NAMES = FALSE)
    )
  }
  dividends <- dividends[order(dividends$date), , drop = FALSE]
  list(prices = prices, dividends = dividends)
}

#' Parse a FRED fredgraph CSV for DTB3
#'
#' Pure function over the raw CSV text. A missing observation (no auction that
#' day) is published as `.` in the classic format and as an empty field in the
#' current one; both become `NA` explicitly, never 0.
#'
#' @param text Character scalar: the CSV body.
#' @return Tibble: date, dtb3_discount_pct (percent a year, discount basis, as
#'   published).
#' @noRd
hl_parse_fred_dtb3 <- function(text) {
  if (!is.character(text) || length(text) != 1L || is.na(text) || !nzchar(text)) {
    cli::cli_abort(c(
      "x" = "{.arg text} must be one non-empty character string.",
      "i" = "Got {.cls {class(text)}} of length {length(text)}."
    ))
  }
  lines <- strsplit(text, "\r?\n")[[1L]]
  lines <- lines[nzchar(trimws(lines))]
  header <- strsplit(lines[[1L]], ",", fixed = TRUE)[[1L]]
  if (length(header) != 2L || !identical(trimws(header[[2L]]), "DTB3") ||
      !trimws(header[[1L]]) %in% c("DATE", "observation_date")) {
    cli::cli_abort(c(
      "x" = "Unexpected FRED CSV header.",
      "i" = "Expected {.val observation_date,DTB3} (or {.val DATE,DTB3}), got {.val {lines[[1L]]}}."
    ))
  }
  body <- lines[-1L]
  parts <- strsplit(body, ",", fixed = TRUE)
  bad <- which(lengths(parts) > 2L | lengths(parts) < 1L)
  if (length(bad) > 0L) {
    cli::cli_abort(c(
      "x" = "FRED CSV row{?s} {bad} do not have one date and one value."
    ))
  }
  date_chr <- trimws(vapply(parts, `[`, character(1L), 1L))
  val_chr  <- trimws(vapply(parts, function(p) if (length(p) >= 2L) p[[2L]] else "",
                            character(1L)))
  val_chr[val_chr %in% c(".", "")] <- NA_character_
  dates <- as.Date(date_chr, format = "%Y-%m-%d")
  if (anyNA(dates)) {
    cli::cli_abort(c(
      "x" = "FRED CSV has {sum(is.na(dates))} row{?s} with an unreadable date.",
      "i" = "First: {.val {date_chr[is.na(dates)][1L]}}."
    ))
  }
  not_num <- !is.na(val_chr) & !grepl("^-?[0-9]+(\\.[0-9]+)?$", val_chr)
  if (any(not_num)) {
    cli::cli_abort(c(
      "x" = "FRED CSV has {sum(not_num)} non-numeric value{?s}.",
      "i" = "First: {.val {val_chr[not_num][1L]}}."
    ))
  }
  vals <- as.numeric(val_chr)
  tibble::tibble(date = dates, dtb3_discount_pct = vals)
}

#' Discount rate to bond-equivalent yield for a Treasury bill
#'
#' `BEY = 365 * d / (360 - days * d)`, with `d` the discount rate as a decimal
#' and `days` the bill's days to maturity (91 for the 3-month bill DTB3 tracks).
#' DTB3 is quoted on a discount basis; the identity under test (#1105) needs a
#' yield comparable to an interest rate, so the conversion is explicit.
#'
#' @param d Numeric: discount rate as a decimal (4.38 percent is 0.0438).
#' @param days Days to maturity (default 91).
#' @return Numeric: bond-equivalent yield as a decimal; NA stays NA.
#' @noRd
hl_discount_to_bey <- function(d, days = 91) {
  if (!is.numeric(d)) {
    cli::cli_abort(c("x" = "{.arg d} must be numeric.",
                     "i" = "Got {.cls {class(d)}}."))
  }
  if (!is.numeric(days) || length(days) != 1L || is.na(days) || days <= 0) {
    cli::cli_abort(c("x" = "{.arg days} must be one positive number.",
                     "i" = "Got {.val {days}}."))
  }
  max_d <- .HL_T0_MAX_DISCOUNT_PCT / 100
  if (any(!is.na(d) & abs(d) > max_d)) {
    cli::cli_abort(c(
      "x" = "{.arg d} is not a plausible decimal discount rate: |d| exceeds {max_d}.",
      "i" = "Pass 0.0438 for 4.38 percent, not 4.38; the bound is the validator's {max_d * 100} percent."
    ))
  }
  365 * d / (360 - days * d)
}

#' Validate one T0 input table
#'
#' Fails loudly (never repairs) when a table is empty, has dates that are not
#' strictly increasing within a series or duplicated, or has an implausible
#' value.
#'
#' @param df A tibble from the parsers (bound across symbols for prices and
#'   dividends).
#' @param kind One of "prices", "dividends", "dtb3".
#' @return `df`, invisibly, when every check passes.
#' @noRd
hl_validate_t0_table <- function(df, kind = c("prices", "dividends", "dtb3")) {
  kind <- match.arg(kind)
  problems <- character()
  if (nrow(df) == 0L) {
    cli::cli_abort(c("x" = "The {kind} table is empty."))
  }
  groups <- if (kind == "dtb3") rep("DTB3", nrow(df)) else df$symbol
  for (g in unique(groups)) {
    d <- df$date[groups == g]
    if (anyNA(d)) problems <- c(problems, paste0(g, ": missing dates"))
    if (anyDuplicated(d) > 0L) problems <- c(problems, paste0(g, ": duplicate dates"))
    if (!anyNA(d) && is.unsorted(d, strictly = TRUE)) {
      problems <- c(problems, paste0(g, ": dates not strictly increasing"))
    }
  }
  if (kind == "prices") {
    for (col in c("close", "adjusted_close")) {
      v <- df[[col]]
      if (anyNA(v) || any(v <= 0)) {
        problems <- c(problems, paste0(col, ": missing or <= 0 (",
                                       sum(is.na(v) | v <= 0), " rows)"))
      }
    }
  } else if (kind == "dividends") {
    if (anyNA(df$dividend) || any(df$dividend <= 0)) {
      problems <- c(problems, "dividend: missing or <= 0")
    }
  } else {
    v <- df$dtb3_discount_pct
    if (all(is.na(v))) {
      problems <- c(problems, "dtb3_discount_pct: every value is NA")
    } else if (any(!is.na(v) & (v < 0 | v > .HL_T0_MAX_DISCOUNT_PCT))) {
      problems <- c(problems, sprintf("dtb3_discount_pct: a value outside [0, %g]", .HL_T0_MAX_DISCOUNT_PCT))
    }
  }
  if (length(problems) > 0L) {
    cli::cli_abort(c(
      "x" = "The {kind} table failed validation.",
      stats::setNames(problems, rep("i", length(problems)))
    ))
  }
  invisible(df)
}

# One GET, retried on 429 / 5xx, returning the body text. A non-2xx final reply
# is an error naming the status, never an empty string.
.hl_get_text <- function(url, user_agent = NULL, timeout = 30) {
  req <- httr2::request(url)
  if (!is.null(user_agent)) req <- httr2::req_user_agent(req, user_agent)
  resp <- req |>
    httr2::req_timeout(timeout) |>
    httr2::req_retry(
      max_tries = 3,
      is_transient = function(r) httr2::resp_status(r) %in% c(429L, 500L, 502L, 503L, 504L)
    ) |>
    httr2::req_error(is_error = function(r) FALSE) |>
    httr2::req_perform()
  status <- httr2::resp_status(resp)
  if (status < 200L || status >= 300L) {
    cli::cli_abort(c(
      "x" = "GET failed with HTTP {status}.",
      "i" = "Host: {.val {httr2::url_parse(url)$hostname}}."
    ))
  }
  httr2::resp_body_string(resp)
}

#' Fetch one Yahoo v8 chart response (daily bars, dividend events)
#'
#' Network only; parsing is `hl_parse_yahoo_chart()`. Not called by tests.
#'
#' @param symbol Ticker (SPY or GLD for this test).
#' @param from Start date (Date or ISO string).
#' @param to End date, exclusive-ish (default tomorrow, so today is included).
#' @return Character scalar: the raw JSON text.
#' @noRd
hl_fetch_yahoo_chart <- function(symbol, from = "2024-12-01", to = Sys.Date() + 1) {
  p1 <- as.integer(as.numeric(as.POSIXct(as.Date(from), tz = "UTC")))
  p2 <- as.integer(as.numeric(as.POSIXct(as.Date(to), tz = "UTC")))
  url <- paste0(
    "https://query1.finance.yahoo.com/v8/finance/chart/", utils::URLencode(symbol),
    "?period1=", p1, "&period2=", p2, "&interval=1d&events=div"
  )
  .hl_get_text(url, .HL_T0_USER_AGENT)
}

#' Fetch the FRED DTB3 series as a parsed table
#'
#' With `FRED_API_KEY` set, uses FRED's documented API through
#' `fred_fetch_series()` (R/fred_api.R); fredgraph.csv answers 403 to GitHub
#' Actions since 2026-12-19 (#1227). With the key unset, keeps the keyless
#' fredgraph.csv path as before. A key that is set and fails ABORTS with the
#' redacted reason: there is no silent fall-back to the other path, which would
#' hide a revoked key. Both paths return the same columns and keep only dates
#' from `from`. Not called by tests with the network: `fetch_api` and
#' `fetch_csv` are injectable.
#'
#' @param from Start date (Date or ISO string).
#' @param api_key The FRED API key; default the environment variable.
#' @param fetch_api `NULL` (use `fred_fetch_series`) or a function
#'   `(series_id, api_key)` returning the table of `fred_fetch_series()`.
#' @param fetch_csv `NULL` (download) or a function `(from)` returning the CSV
#'   text.
#' @return Tibble: date, dtb3_discount_pct (see [hl_parse_fred_dtb3()]).
#' @noRd
hl_fetch_fred_dtb3 <- function(from = "2024-12-01",
                               api_key = Sys.getenv("FRED_API_KEY"),
                               fetch_api = NULL, fetch_csv = NULL) {
  from <- as.Date(from)
  if (length(from) != 1L || is.na(from)) {
    cli::cli_abort(c("x" = "{.arg from} must be one valid date."))
  }
  if (!is.character(api_key) || length(api_key) != 1L || is.na(api_key)) {
    cli::cli_abort(c("x" = "{.arg api_key} must be one character string."))
  }
  if (nzchar(api_key)) {
    if (is.null(fetch_api)) fetch_api <- fred_fetch_series
    obs <- tryCatch(
      fetch_api("DTB3", api_key),
      error = function(e) {
        reason <- fred_redact(conditionMessage(e), api_key)
        cli::cli_abort(c(
          "x" = "The FRED API request for DTB3 failed.",
          "i" = "{reason}",
          "i" = "FRED_API_KEY is set, so the keyless fredgraph.csv path is not tried."
        ), class = "hl_fred_api_failed", call = NULL)
      }
    )
    out <- tibble::tibble(date = obs$date, dtb3_discount_pct = as.numeric(obs$value))
    return(out[!is.na(out$date) & out$date >= from, , drop = FALSE])
  }
  if (is.null(fetch_csv)) {
    fetch_csv <- function(from) {
      url <- paste0("https://fred.stlouisfed.org/graph/fredgraph.csv?id=DTB3&cosd=",
                    format(from, "%Y-%m-%d"))
      # No custom user agent: on 2026-11-30 FRED answered a browser-like agent and
      # the agent "R-httr2-client" with a dropped connection (curl 92 / 56), and
      # answered the HTTP client's own default agent with 200.
      .hl_get_text(url)
    }
  }
  out <- hl_parse_fred_dtb3(fetch_csv(from))
  out[out$date >= from, , drop = FALSE]
}
