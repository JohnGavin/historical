# Kalshi release distributions as a sizing input (#1215, Step 1)
#
# Kalshi lists, for each scheduled US release (Fed rate decision, CPI, the jobs
# report's unemployment rate, GDP), a ladder of "above X" markets. The price of
# each is the market's probability that the released value ends above X, so the
# ladder is a survival function and the settled distribution can be read off it
# (Diercks, Katz and Wright 2026, FEDS 2026-010). This file holds the whole
# Step 1 chain, in this order:
#
#   1. fetch helpers (httr2, paced, retrying) for the public API, both the
#      historical and the live endpoint sets;
#   2. parsers from the API's JSON to tibbles, which abort on a ticker or field
#      outside the observed set instead of coercing it to NA;
#   3. the distribution builder (monotone CDF from the mode, mean, s);
#   4. the per-event row (snapshot time, quality columns, usable flag);
#   5. the three reports Step 1 ends with: the per-type gate, the calibration
#      report and the power restatement.
#
# Only DERIVED per-event figures are ever stored or published; raw prices stay
# in memory (owner decision, #1215). No code here is copied from a third party.

KALSHI_BASE_URL <- "https://api.elections.kalshi.com/trade-api/v2"

# The vocabulary, written once: series -> release type and the two ticker
# prefixes Kalshi has used (older events carry the legacy prefix).
.kalshi_series_table <- function() {
  tibble::tibble(
    series        = c("KXFED", "KXCPI", "KXU3", "KXGDP"),
    type          = c("fed", "cpi", "unemployment", "gdp"),
    prefix_legacy = c("FED-", "CPI-", "U3-", "GDP-"),
    prefix_current = c("KXFED-", "KXCPI-", "KXU3-", "KXGDP-")
  )
}

#' The Kalshi series used for release distributions
#'
#' One row per series: the series ticker, the release type it stands for, and
#' the two event/market ticker prefixes Kalshi has used (the legacy one for
#' events before 2025, the current one after). Every parser in this file
#' accepts exactly these prefixes and aborts on any other.
#'
#' @return A tibble with columns `series`, `type`, `prefix_legacy`,
#'   `prefix_current`.
#' @family kalshi
#' @export
#' @examples
#' hd_kalshi_series()
hd_kalshi_series <- function() .kalshi_series_table()

.kalshi_allowed_prefixes <- function(series) {
  tab <- .kalshi_series_table()
  if (length(series) != 1L || is.na(series) || !series %in% tab$series) {
    cli::cli_abort(c(
      "x" = "Unknown Kalshi series {.val {series}}.",
      "i" = "Allowed: {.val {tab$series}}."
    ), class = "hd_kalshi_unknown_series")
  }
  row <- tab[tab$series == series, ]
  c(row$prefix_legacy, row$prefix_current)
}

.kalshi_check_ticker <- function(x, series, field) {
  allowed <- .kalshi_allowed_prefixes(series)
  ok <- !is.na(x) & Reduce(`|`, lapply(allowed, function(p) startsWith(x, p)))
  if (!all(ok)) {
    cli::cli_abort(c(
      "x" = "{.field {field}} {.val {unique(x[!ok])}} does not start with an allowed prefix for series {.val {series}}.",
      "i" = "Allowed prefixes: {.val {allowed}}."
    ), class = "hd_kalshi_bad_ticker")
  }
  invisible(x)
}

# ── Scalar parsers: a value outside the expected shape aborts ─────────

.kalshi_num <- function(x, what) {
  if (is.null(x) || length(x) == 0L) return(NA_real_)
  v <- x[[1]]
  if (is.null(v)) return(NA_real_)
  if (is.numeric(v)) return(as.numeric(v))
  if (!is.character(v) || length(v) != 1L) {
    cli::cli_abort(c("x" = "{.field {what}} is not a number or a numeric string."),
                   class = "hd_kalshi_bad_value")
  }
  if (!nzchar(v)) return(NA_real_)
  if (!grepl("^-?([0-9]+[.]?[0-9]*|[.][0-9]+)$", v)) {
    cli::cli_abort(c("x" = "{.field {what}} has the non-numeric value {.val {v}}."),
                   class = "hd_kalshi_bad_value")
  }
  as.numeric(v)
}

# `expiration_value` is the market's settled value, written in several recorded ways. Each is
# listed here and anything else aborts (checked against every settled event of the four series on
# 2026-12-20):
#   * a number, with an optional percent sign ("4.25", "4.0%");
#   * for the Fed series only, a range of the target rate ("0-0.25"): the upper bound, which is
#     what the contracts settle on;
#   * words that restate the result ("Yes", "No", "Above 3.50", "Below 3.50"): no number is
#     recorded for the event, so NA. The strikes' own results still bound the value
#     (settled_lo, settled_hi in the event row).
.kalshi_settled_value <- function(x, series, ticker) {
  v <- .kalshi_chr(x)
  if (is.na(v) || !nzchar(v)) return(NA_real_)
  if (grepl("^(Yes|No|(Above|Below)[[:space:]]+-?[0-9.]+%?)$", v)) return(NA_real_)
  if (series == "KXFED" && grepl("^[0-9.]+-[0-9.]+$", v)) return(as.numeric(sub("^[0-9.]+-", "", v)))
  .kalshi_num(list(sub("%$", "", v)), paste0("expiration_value of ", ticker))
}

.kalshi_chr <- function(x) {
  if (is.null(x) || length(x) == 0L || is.null(x[[1]])) return(NA_character_)
  as.character(x[[1]])
}

.kalshi_time <- function(x, what) {
  na_time <- as.POSIXct(NA_real_, origin = "1970-01-01", tz = "UTC")
  if (is.null(x) || length(x) == 0L || is.null(x[[1]]) || identical(x[[1]], "")) return(na_time)
  v <- x[[1]]
  if (!is.character(v) ||
      !grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}T[0-9]{2}:[0-9]{2}:[0-9]{2}([.][0-9]+)?Z$", v)) {
    cli::cli_abort(c("x" = "{.field {what}} has the unrecognised time {.val {v}}.",
                     "i" = "Expected ISO 8601 UTC, for example 2026-12-09T18:55:00Z."),
                   class = "hd_kalshi_bad_value")
  }
  as.POSIXct(sub("[.][0-9]+Z$", "Z", v), format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
}

.kalshi_bind_times <- function(x) {
  if (length(x) == 0L) return(as.POSIXct(numeric(), origin = "1970-01-01", tz = "UTC"))
  as.POSIXct(vapply(x, as.numeric, numeric(1)), origin = "1970-01-01", tz = "UTC")
}

# ── Parsers ───────────────────────────────────────────────────────────

#' Parse one page of a Kalshi events reply
#'
#' @param body The reply parsed from JSON without simplification
#'   (`httr2::resp_body_json(simplifyVector = FALSE)`).
#' @param series One of `hd_kalshi_series()$series`.
#' @return A tibble: `series`, `event_ticker`, `strike_date` (POSIXct UTC,
#'   `NA` for older events that carry none).
#' @details Aborts (class `hd_kalshi_bad_ticker`) when an event's ticker or its
#'   `series_ticker` is outside the observed set for `series`.
#' @family kalshi
#' @export
hd_kalshi_parse_events <- function(body, series) {
  ev <- body$events
  if (is.null(ev)) {
    cli::cli_abort(c("x" = "The events reply has no {.field events} field."),
                   class = "hd_kalshi_bad_reply")
  }
  tick <- vapply(ev, function(e) .kalshi_chr(e$event_ticker), character(1))
  ser <- vapply(ev, function(e) .kalshi_chr(e$series_ticker), character(1))
  .kalshi_check_ticker(tick, series, "event_ticker")
  if (any(ser != series)) {
    cli::cli_abort(c(
      "x" = "{.field series_ticker} {.val {unique(ser[ser != series])}} differs from the requested series {.val {series}}."
    ), class = "hd_kalshi_bad_ticker")
  }
  tibble::tibble(
    series = rep(series, length(ev)),
    event_ticker = tick,
    strike_date = .kalshi_bind_times(lapply(ev, function(e) .kalshi_time(e$strike_date, "strike_date")))
  )
}

.kalshi_strike_from_ticker <- function(ticker) {
  # A leading N marks a negative strike: CPI-22AUG-TN0.4 is -0.4.
  m <- regmatches(ticker, regexec("-T([-N]?([0-9]+[.]?[0-9]*|[.][0-9]+))$", ticker))[[1]]
  if (length(m) < 2L) NA_real_ else as.numeric(sub("^N", "-", m[2]))
}

.kalshi_parse_market <- function(m, series) {
  ticker <- .kalshi_chr(m$ticker)
  .kalshi_check_ticker(ticker, series, "market ticker")
  event <- .kalshi_chr(m$event_ticker)
  .kalshi_check_ticker(event, series, "event_ticker")

  stype <- .kalshi_chr(m$strike_type)
  if (!is.na(stype) && nzchar(stype) && stype != "greater") {
    cli::cli_abort(c(
      "x" = "Market {.val {ticker}} has {.field strike_type} {.val {stype}}.",
      "i" = "Only {.val greater} ladders (\"above X\") are handled; a different structure needs its own parser."
    ), class = "hd_kalshi_bad_value")
  }
  if (!is.null(m$cap_strike)) {
    cli::cli_abort(c("x" = "Market {.val {ticker}} has a {.field cap_strike}: not an \"above X\" market."),
                   class = "hd_kalshi_bad_value")
  }
  floor_strike <- .kalshi_num(m$floor_strike, "floor_strike")
  from_ticker <- .kalshi_strike_from_ticker(ticker)
  if (is.na(floor_strike)) {
    # Older markets carry no floor_strike; the strike is in the ticker suffix, and the text
    # must say "Above" (otherwise the ladder direction is unknown).
    sub <- .kalshi_chr(m$yes_sub_title)
    if (is.na(from_ticker) || is.na(sub) || !startsWith(sub, "Above")) {
      cli::cli_abort(c(
        "x" = "Market {.val {ticker}} has no {.field floor_strike} and its strike cannot be read from the ticker and {.field yes_sub_title} ({.val {sub}})."
      ), class = "hd_kalshi_bad_value")
    }
    floor_strike <- from_ticker
  } else if (!is.na(from_ticker) && abs(from_ticker - floor_strike) > 1e-4) {
    cli::cli_abort(c(
      "x" = "Market {.val {ticker}}: {.field floor_strike} {floor_strike} disagrees with the strike in its ticker ({from_ticker})."
    ), class = "hd_kalshi_bad_value")
  } else if (!is.na(from_ticker)) {
    # The API sends e.g. 4.099999 for a ticker strike of 4.1: the ticker's value is the exact one.
    floor_strike <- from_ticker
  }

  result <- .kalshi_chr(m$result)
  if (is.na(result) || !result %in% c("yes", "no")) {
    cli::cli_abort(c(
      "x" = "Market {.val {ticker}} has {.field result} {.val {result}}.",
      "i" = "Only settled markets ({.val yes} or {.val no}) are handled."
    ), class = "hd_kalshi_bad_value")
  }
  tibble::tibble(
    ticker = ticker,
    event_ticker = event,
    strike = floor_strike,
    result = result,
    close_time = .kalshi_time(m$close_time, "close_time"),
    expected_expiration_time = .kalshi_time(m$expected_expiration_time, "expected_expiration_time"),
    settled_value = .kalshi_settled_value(m$expiration_value, series, ticker),
    volume = .kalshi_num(m$volume_fp %||% m$volume, "volume")
  )
}

#' Parse one page of a Kalshi markets reply
#'
#' @param body The reply parsed from JSON without simplification.
#' @param series One of `hd_kalshi_series()$series`.
#' @return A tibble, one row per settled "above X" market: `ticker`,
#'   `event_ticker`, `strike`, `result` (`"yes"`/`"no"`), `close_time`,
#'   `expected_expiration_time`, `settled_value` (`NA` when the market records words, not
#'   a number), `volume`.
#' @details The strike is `floor_strike`; older markets without it use the
#'   number in the ticker suffix (and must read "Above"). A ticker outside the
#'   allowed prefixes, a `strike_type` other than `"greater"`, a `cap_strike`,
#'   or an unsettled market aborts, naming the value.
#' @family kalshi
#' @export
hd_kalshi_parse_markets <- function(body, series) {
  mk <- body$markets
  if (is.null(mk)) {
    cli::cli_abort(c("x" = "The markets reply has no {.field markets} field."),
                   class = "hd_kalshi_bad_reply")
  }
  if (length(mk) == 0L) {
    return(tibble::tibble(
      ticker = character(), event_ticker = character(), strike = numeric(),
      result = character(), close_time = .kalshi_bind_times(list()),
      expected_expiration_time = .kalshi_bind_times(list()),
      settled_value = numeric(), volume = numeric()
    ))
  }
  dplyr::bind_rows(lapply(mk, function(m) .kalshi_parse_market(m, series)))
}

#' Parse a Kalshi candlesticks reply
#'
#' Both endpoint sets are read: the historical one (`close`, `previous`,
#' `volume`) and the live one (`close_dollars`, `previous_dollars`,
#' `volume_fp`).
#'
#' @param body The reply parsed from JSON without simplification.
#' @return A tibble: `end_ts` (period end, Unix seconds), `close` (last trade
#'   price in the period, `NA` when nothing traded), `previous` (last trade
#'   price before the period, the carry-forward price), `volume`.
#' @family kalshi
#' @export
hd_kalshi_parse_candles <- function(body) {
  cs <- body$candlesticks
  if (is.null(cs)) {
    cli::cli_abort(c("x" = "The candlesticks reply has no {.field candlesticks} field."),
                   class = "hd_kalshi_bad_reply")
  }
  num <- function(f) vapply(cs, f, numeric(1))
  out <- tibble::tibble(
    end_ts   = num(function(c) .kalshi_num(c$end_period_ts, "end_period_ts")),
    close    = num(function(c) .kalshi_num(c$price$close %||% c$price$close_dollars, "price.close")),
    previous = num(function(c) .kalshi_num(c$price$previous %||% c$price$previous_dollars, "price.previous")),
    volume   = num(function(c) .kalshi_num(c$volume %||% c$volume_fp, "volume"))
  )
  if (anyNA(out$end_ts)) {
    cli::cli_abort(c("x" = "{sum(is.na(out$end_ts))} candle{?s} without {.field end_period_ts}."),
                   class = "hd_kalshi_bad_reply")
  }
  out[order(out$end_ts), , drop = FALSE]
}

#' Parse a Kalshi trades reply
#'
#' @param body The reply parsed from JSON without simplification.
#' @return A tibble: `created_time` (POSIXct UTC), `count` (contracts),
#'   `yes_price` (dollars, 0 to 1).
#' @family kalshi
#' @export
hd_kalshi_parse_trades <- function(body) {
  tr <- body$trades
  if (is.null(tr)) {
    cli::cli_abort(c("x" = "The trades reply has no {.field trades} field."),
                   class = "hd_kalshi_bad_reply")
  }
  tibble::tibble(
    created_time = .kalshi_bind_times(lapply(tr, function(t) .kalshi_time(t$created_time, "created_time"))),
    count = vapply(tr, function(t) .kalshi_num(t$count_fp %||% t$count, "count"), numeric(1)),
    yes_price = vapply(tr, function(t) .kalshi_num(t$yes_price_dollars, "yes_price_dollars"), numeric(1))
  )
}

# ── Fetch helpers ─────────────────────────────────────────────────────

#' One paced, retrying GET against the public Kalshi API
#'
#' No account or key is needed. Requests are throttled to 8 a second (the API
#' allows 600 cost units a second and a candle call costs 50, so about 12 a
#' second), and a 429 or 5xx reply is retried with backoff, honouring
#' `Retry-After`. Every fetch helper takes a `get` function with the signature
#' `get(path, query)` so tests can substitute recorded replies.
#'
#' @param path Path under the API base, for example `"/historical/cutoff"`.
#' @param query Named list of query parameters (`NULL` entries are dropped).
#' @param base API base URL.
#' @param max_tries Attempts before a transient failure is an error.
#' @return The reply parsed from JSON, without simplification.
#' @family kalshi
#' @export
#' @examplesIf interactive()
#' hd_kalshi_get("/historical/cutoff")
hd_kalshi_get <- function(path, query = list(), base = KALSHI_BASE_URL, max_tries = 6L) {
  rlang::check_installed("httr2", reason = "to call the Kalshi API.")
  query <- query[!vapply(query, is.null, logical(1))]
  # A ticker can hold a space (an old GDP event is "GDP-232022 Q4"): encode each path segment.
  segs <- vapply(strsplit(path, "/", fixed = TRUE)[[1]], utils::URLencode, "", reserved = TRUE)
  req <- httr2::request(paste0(base, paste(segs, collapse = "/")))
  req <- httr2::req_url_query(req, !!!query)
  req <- httr2::req_user_agent(req, "historicaldata (public Kalshi data, research use)")
  req <- httr2::req_headers(req, Accept = "application/json")
  req <- httr2::req_throttle(req, rate = 8)
  req <- httr2::req_timeout(req, 60)
  req <- httr2::req_retry(
    req, max_tries = max_tries,
    is_transient = function(resp) httr2::resp_status(resp) %in% c(429L, 500L, 502L, 503L, 504L),
    backoff = function(i) min(2^i, 60)
  )
  httr2::resp_body_json(httr2::req_perform(req), simplifyVector = FALSE)
}

.kalshi_paged <- function(get, path, query, parse, what, max_pages = 500L) {
  pages <- list()
  cursor <- NULL
  for (i in seq_len(max_pages)) {
    q <- c(query, if (!is.null(cursor)) list(cursor = cursor))
    body <- get(path, q)
    pages[[i]] <- parse(body)
    nxt <- body$cursor
    if (is.null(nxt) || !nzchar(nxt)) return(dplyr::bind_rows(pages))
    cursor <- nxt
  }
  cli::cli_abort(c("x" = "{what}: more than {max_pages} pages; stopping rather than looping."),
                 class = "hd_kalshi_bad_reply")
}

#' Fetch every settled event of one Kalshi series
#'
#' @param series One of `hd_kalshi_series()$series`.
#' @param get Function `get(path, query)` returning a parsed reply; defaults to
#'   [hd_kalshi_get()].
#' @return A tibble as from [hd_kalshi_parse_events()], all pages.
#' @family kalshi
#' @export
hd_kalshi_fetch_events <- function(series, get = hd_kalshi_get) {
  .kalshi_allowed_prefixes(series)
  .kalshi_paged(get, "/events", list(series_ticker = series, status = "settled", limit = 200L),
                function(b) hd_kalshi_parse_events(b, series), "Kalshi events")
}

#' Fetch the markets of one event, from whichever endpoint set holds it
#'
#' Markets settled before the API's historical cutoff are under
#' `/historical/markets`, later ones under `/markets`. The historical set is
#' tried first and the live set when it is empty; an event found in neither
#' aborts.
#'
#' @param event_ticker Event ticker, for example `"KXCPI-26NOV"`.
#' @param series One of `hd_kalshi_series()$series`.
#' @param get Function `get(path, query)`; defaults to [hd_kalshi_get()].
#' @return A list: `markets` (tibble from [hd_kalshi_parse_markets()]) and
#'   `source` (`"historical"` or `"live"`).
#' @family kalshi
#' @export
hd_kalshi_fetch_event_markets <- function(event_ticker, series, get = hd_kalshi_get) {
  .kalshi_check_ticker(event_ticker, series, "event_ticker")
  parse <- function(b) hd_kalshi_parse_markets(b, series)
  q <- list(event_ticker = event_ticker, limit = 200L)
  hist <- .kalshi_paged(get, "/historical/markets", q, parse, "Kalshi historical markets")
  if (nrow(hist) > 0L) return(list(markets = hist, source = "historical"))
  live <- .kalshi_paged(get, "/markets", q, parse, "Kalshi markets")
  if (nrow(live) > 0L) return(list(markets = live, source = "live"))
  cli::cli_abort(c("x" = "Event {.val {event_ticker}} has no markets on the historical or the live endpoint."),
                 class = "hd_kalshi_bad_reply")
}

#' Fetch hourly candles for one market
#'
#' @param ticker Market ticker.
#' @param series One of `hd_kalshi_series()$series`.
#' @param source `"historical"` or `"live"` (from [hd_kalshi_fetch_event_markets()]).
#' @param start_ts,end_ts Window in Unix seconds.
#' @param get Function `get(path, query)`; defaults to [hd_kalshi_get()].
#' @return A tibble from [hd_kalshi_parse_candles()].
#' @family kalshi
#' @export
hd_kalshi_fetch_candles <- function(ticker, series, source, start_ts, end_ts, get = hd_kalshi_get) {
  .kalshi_check_ticker(ticker, series, "market ticker")
  source <- rlang::arg_match0(source, c("historical", "live"))
  path <- if (source == "historical") {
    paste0("/historical/markets/", ticker, "/candlesticks")
  } else {
    paste0("/series/", series, "/markets/", ticker, "/candlesticks")
  }
  hd_kalshi_parse_candles(get(path, list(start_ts = as.integer(start_ts), end_ts = as.integer(end_ts),
                                         period_interval = 60L)))
}

#' Fetch the trades of one market in a window
#'
#' @inheritParams hd_kalshi_fetch_candles
#' @param min_ts,max_ts Window in Unix seconds.
#' @return A tibble from [hd_kalshi_parse_trades()], all pages, newest first.
#' @family kalshi
#' @export
hd_kalshi_fetch_trades <- function(ticker, series, source, min_ts, max_ts, get = hd_kalshi_get) {
  .kalshi_check_ticker(ticker, series, "market ticker")
  source <- rlang::arg_match0(source, c("historical", "live"))
  path <- if (source == "historical") "/historical/trades" else "/markets/trades"
  .kalshi_paged(get, path,
                list(ticker = ticker, limit = 1000L, min_ts = as.integer(min_ts), max_ts = as.integer(max_ts)),
                hd_kalshi_parse_trades, "Kalshi trades")
}

# ── Times ─────────────────────────────────────────────────────────────

.kalshi_weekdays_back <- function(d, n) {
  while (n > 0L) {
    d <- d - 1L
    if (as.integer(format(d, "%u")) <= 5L) n <- n - 1L
  }
  d
}

#' Snapshot time for one release
#'
#' The time at which the distribution is read: 20:00 UTC on the day before the
#' release, except the Fed rate decision, where it is 20:00 UTC five weekdays
#' before (the day-before Fed distribution is almost a point mass, #1215).
#' Weekdays are counted without a holiday calendar.
#'
#' @param release_time POSIXct: the event's close time.
#' @param type One of `hd_kalshi_series()$type`.
#' @return POSIXct (UTC), strictly before `release_time`.
#' @family kalshi
#' @export
#' @examples
#' hd_kalshi_snapshot_time(as.POSIXct("2026-12-10 13:29:00", tz = "UTC"), "cpi")
hd_kalshi_snapshot_time <- function(release_time, type) {
  tab <- .kalshi_series_table()
  if (length(type) != 1L || is.na(type) || !type %in% tab$type) {
    cli::cli_abort(c("x" = "Unknown release type {.val {type}}.", "i" = "Allowed: {.val {tab$type}}."),
                   class = "hd_kalshi_bad_value")
  }
  if (!inherits(release_time, "POSIXct") || length(release_time) != 1L || is.na(release_time)) {
    cli::cli_abort(c("x" = "{.arg release_time} must be one non-missing POSIXct."),
                   class = "hd_kalshi_bad_value")
  }
  day <- as.Date(release_time, tz = "UTC")
  snap_day <- if (type == "fed") .kalshi_weekdays_back(day, 5L) else day - 1L
  as.POSIXct(paste(format(snap_day), "20:00:00"), tz = "UTC")
}

# ── Distribution ──────────────────────────────────────────────────────

#' Distribution implied by a ladder of "above X" prices
#'
#' Each price is the probability that the outcome ends above its strike, so
#' `1 - price` is the CDF at that strike. Raw ladders are not always monotone
#' (stale or thin prices). The CDF is repaired outward from the mode, the
#' rule of the Fed paper: the bin between two strikes with the largest raw
#' probability is the mode and its two bounding strikes keep their raw values;
#' moving away from the mode on either side, each strike's CDF value is clipped
#' so the CDF never moves backwards. The result is a proper distribution over
#' the bins (below the lowest strike, between neighbours, above the highest).
#'
#' Moments use bin midpoints. With sorted strikes `k_1 < ... < k_n` and adjacent
#' widths `w_lo = k_2 - k_1` and `w_hi = k_n - k_(n-1)`, the mass below `k_1`
#' sits at `k_1 - w_lo` and the mass above `k_n` at `k_n + w_hi` (one full
#' adjacent width beyond the strike, Revision 1 of the #1215 pre-registration);
#' inner bins sit at their midpoints. `s` is the standard deviation of the bin
#' distribution. `s_halfwidth` is the same with the edge masses at `k_1 - w_lo / 2`
#' and `k_n + w_hi / 2`: a robustness value that never feeds the gate.
#'
#' @param strike Numeric strikes (unique, no `NA`), at least two.
#' @param price Numeric prices in `[0, 1]`, same length as `strike`.
#' @return A list: `strike` and `cdf` (sorted, repaired), `bin_mid`,
#'   `bin_prob` (length `length(strike) + 1`, sum 1), `mode_bin`, `mean`, `s`,
#'   `s_halfwidth`, `modal_prob`, `n_strikes`, `n_adjusted` (strikes whose CDF
#'   value was changed by the repair).
#' @family kalshi
#' @export
#' @examples
#' d <- hd_kalshi_distribution(c(0.1, 0.2, 0.3, 0.4), c(0.95, 0.7, 0.2, 0.05))
#' d$mean; d$s; sum(d$bin_prob)
hd_kalshi_distribution <- function(strike, price) {
  if (!is.numeric(strike) || !is.numeric(price) || length(strike) != length(price)) {
    cli::cli_abort(c("x" = "{.arg strike} and {.arg price} must be numeric vectors of the same length."),
                   class = "hd_kalshi_bad_value")
  }
  if (anyNA(strike) || anyNA(price)) {
    cli::cli_abort(c("x" = "{sum(is.na(strike) | is.na(price))} strike{?s} with a missing strike or price.",
                     "i" = "Drop unpriced strikes first and count them."),
                   class = "hd_kalshi_bad_value")
  }
  if (anyDuplicated(strike) > 0L) {
    cli::cli_abort(c("x" = "Duplicate strike{?s}: {.val {unique(strike[duplicated(strike)])}}."),
                   class = "hd_kalshi_bad_value")
  }
  if (any(price < 0 | price > 1)) {
    cli::cli_abort(c("x" = "Price{?s} outside [0, 1]: {.val {price[price < 0 | price > 1]}}."),
                   class = "hd_kalshi_bad_value")
  }
  n <- length(strike)
  if (n < 2L) {
    cli::cli_abort(c("x" = "A distribution needs at least 2 strikes, got {n}."),
                   class = "hd_kalshi_bad_value")
  }
  o <- order(strike)
  k <- strike[o]
  f_raw <- 1 - price[o]
  raw_bin <- diff(c(0, f_raw, 1))
  b_star <- which.max(raw_bin)             # bin b lies between strike b - 1 and strike b
  f <- f_raw
  if (b_star + 1L <= n) {
    for (i in (b_star + 1L):n) f[i] <- max(f[i], f[i - 1L])
  }
  if (b_star - 2L >= 1L) {
    for (i in (b_star - 2L):1L) f[i] <- min(f[i], f[i + 1L])
  }
  p <- diff(c(0, f, 1))
  w_lo <- k[2] - k[1]
  w_hi <- k[n] - k[n - 1L]
  inner <- (k[-n] + k[-1L]) / 2
  # Primary rule (Revision 1 of the #1215 pre-registration): the open-ended edge masses sit one
  # full adjacent width beyond their strike. The half-width rule is kept as a robustness value only.
  mid <- c(k[1] - w_lo, inner, k[n] + w_hi)
  mid_half <- c(k[1] - w_lo / 2, inner, k[n] + w_hi / 2)
  m <- sum(p * mid)
  m_half <- sum(p * mid_half)
  list(
    strike = k, cdf = f, bin_mid = mid, bin_prob = p, mode_bin = b_star,
    mean = m, s = sqrt(sum(p * (mid - m)^2)),
    s_halfwidth = sqrt(sum(p * (mid_half - m_half)^2)), modal_prob = max(p),
    n_strikes = n, n_adjusted = sum(abs(f - f_raw) > 1e-12)
  )
}

# ── Per-event row ─────────────────────────────────────────────────────

#' One derived row for one settled event
#'
#' Pure: it takes already-fetched, already-parsed inputs and returns the row
#' that is stored and published. Raw prices do not leave this function.
#'
#' Quality columns (window: the 7 days before `snapshot_time`): trades per
#' strike are summed to `n_trades_week`; `age_*_h` are the hours from each
#' strike's last trade in the window to the snapshot (`NA` when it had none,
#' counted in `n_strikes_no_trade`); `hours_to_close` is snapshot to close.
#'
#' An event is `usable` only when ALL hold, and `unusable_reason` lists each
#' failure (never dropped silently):
#' * at least 3 strikes had a price at the snapshot;
#' * the markets' close times agree within 24 hours;
#' * at least 10 trades across the strikes in the window;
#' * the focal strike (price nearest 0.5, the lower on a tie) and both its
#'   neighbours each traded in the window (a focal strike at the edge of the
#'   ladder fails: the body is not covered).
#'
#' `s_halfwidth` is `s` computed with the half-width edge rule (a robustness column, never
#' used by the gate). `s_5_95` repeats the distribution using only strikes priced from 0.05 to
#' 0.95 (`NA` when fewer than 2 qualify; `n_strikes_5_95` says how many did).
#' `settled_value` is Kalshi's recorded settled value (`NA` when the market records words
#' instead of a number); `settled_lo` and `settled_hi` bound it from the strikes' own results
#' (above the highest "yes" strike, at or below the lowest "no" strike). A recorded value that
#' disagrees with them, or results that contradict each other, make the event unusable.
#' The `cal_*` columns are additive sums over the event's priced strikes
#' (price p against outcome y, 1 for `"yes"`), enough to compute the Brier
#' score and a linear recalibration slope without storing any price.
#'
#' @param series One of `hd_kalshi_series()$series`.
#' @param event_ticker Event ticker.
#' @param markets Tibble from [hd_kalshi_parse_markets()] for this event.
#' @param strikes Tibble, one row per market: `ticker`, `price` (last candle
#'   close, or its carry-forward, at or before the snapshot; `NA` if none),
#'   `n_trades` and `last_trade_age_h` (both in the window).
#' @param snapshot_time POSIXct, from [hd_kalshi_snapshot_time()].
#' @return A one-row tibble.
#' @family kalshi
#' @export
hd_kalshi_event_row <- function(series, event_ticker, markets, strikes, snapshot_time) {
  tab <- .kalshi_series_table()
  .kalshi_allowed_prefixes(series)
  .kalshi_check_ticker(event_ticker, series, "event_ticker")
  need <- c("ticker", "price", "n_trades", "last_trade_age_h")
  if (!all(need %in% names(strikes)) || nrow(markets) == 0L) {
    cli::cli_abort(c("x" = "{.arg strikes} needs columns {.val {need}} and {.arg markets} at least one row."),
                   class = "hd_kalshi_bad_value")
  }
  if (!setequal(strikes$ticker, markets$ticker)) {
    cli::cli_abort(c("x" = "{.arg strikes} and {.arg markets} describe different markets."),
                   class = "hd_kalshi_bad_value")
  }
  type <- tab$type[tab$series == series]
  # Same set of tickers on both sides (checked above), so a match loses no row.
  d <- markets[c("ticker", "strike", "result")]
  d <- cbind(d, strikes[match(d$ticker, strikes$ticker), setdiff(need, "ticker"), drop = FALSE])
  d <- d[order(d$strike), , drop = FALSE]

  release_time <- min(markets$close_time)
  spread_h <- as.numeric(difftime(max(markets$close_time), release_time, units = "hours"))
  reasons <- character()
  if (is.na(release_time) || spread_h > 24) {
    reasons <- c(reasons, "market close times differ by more than 24 hours")
  }

  priced <- d[!is.na(d$price), , drop = FALSE]
  n_priced <- nrow(priced)
  if (n_priced < 3L) reasons <- c(reasons, "fewer than 3 priced strikes")

  dist <- if (n_priced >= 2L) hd_kalshi_distribution(priced$strike, priced$price) else NULL
  mid95 <- priced[priced$price >= 0.05 & priced$price <= 0.95, , drop = FALSE]
  s_5_95 <- if (nrow(mid95) >= 2L) hd_kalshi_distribution(mid95$strike, mid95$price)$s else NA_real_

  n_trades_week <- sum(d$n_trades)
  if (n_trades_week < 10) reasons <- c(reasons, "fewer than 10 trades in the 7 days before the snapshot")

  focal_strike <- NA_real_
  n_trades_focal_min <- NA_real_
  if (n_priced >= 1L) {
    fi <- which.min(abs(priced$price - 0.5))
    focal_strike <- priced$strike[fi]
    if (fi == 1L || fi == n_priced) {
      reasons <- c(reasons, "the focal strike is at the edge of the ladder")
    } else {
      n_trades_focal_min <- min(priced$n_trades[(fi - 1L):(fi + 1L)])
      if (n_trades_focal_min < 1) reasons <- c(reasons, "the focal strike or a neighbour had no trade in the window")
    }
  }

  ages <- d$last_trade_age_h
  settled <- unique(markets$settled_value[!is.na(markets$settled_value)])
  if (length(settled) > 1L) {
    reasons <- c(reasons, "markets disagree on the settled value")
    settled <- NA_real_
  } else if (length(settled) == 0L) {
    settled <- NA_real_
  }

  # The strikes' own results bound the settled value: it is above every "yes" strike and at or
  # below every "no" strike. A recorded numeric value must agree with that.
  yes_k <- d$strike[d$result == "yes"]
  no_k <- d$strike[d$result == "no"]
  settled_lo <- if (length(yes_k) > 0L) max(yes_k) else NA_real_
  settled_hi <- if (length(no_k) > 0L) min(no_k) else NA_real_
  if (!is.na(settled_lo) && !is.na(settled_hi) && settled_lo >= settled_hi) {
    reasons <- c(reasons, "strike results contradict each other")
  }
  if (!is.na(settled) && ((!is.na(settled_lo) && settled <= settled_lo) ||
                          (!is.na(settled_hi) && settled > settled_hi))) {
    reasons <- c(reasons, "settled value disagrees with the strikes' results")
  }

  y <- as.numeric(priced$result == "yes")
  p <- priced$price
  tibble::tibble(
    series = series, type = type, event_ticker = event_ticker,
    release_time = release_time, release_date = as.Date(release_time, tz = "UTC"),
    snapshot_time = snapshot_time,
    hours_to_close = as.numeric(difftime(release_time, snapshot_time, units = "hours")),
    n_markets = nrow(d), n_priced = n_priced,
    mean = if (is.null(dist)) NA_real_ else dist$mean,
    s = if (is.null(dist)) NA_real_ else dist$s,
    s_halfwidth = if (is.null(dist)) NA_real_ else dist$s_halfwidth,
    s_5_95 = s_5_95, n_strikes_5_95 = nrow(mid95),
    modal_prob = if (is.null(dist)) NA_real_ else dist$modal_prob,
    n_adjusted = if (is.null(dist)) NA_integer_ else as.integer(dist$n_adjusted),
    focal_strike = focal_strike,
    n_trades_week = n_trades_week, n_trades_focal_min = n_trades_focal_min,
    n_strikes_no_trade = sum(d$n_trades == 0),
    age_min_h = if (all(is.na(ages))) NA_real_ else min(ages, na.rm = TRUE),
    age_median_h = if (all(is.na(ages))) NA_real_ else stats::median(ages, na.rm = TRUE),
    age_max_h = if (all(is.na(ages))) NA_real_ else max(ages, na.rm = TRUE),
    usable = length(reasons) == 0L,
    unusable_reason = paste(reasons, collapse = "; "),
    settled_value = settled, settled_lo = settled_lo, settled_hi = settled_hi,
    n_cal = length(p), cal_sum_p = sum(p), cal_sum_y = sum(y),
    cal_sum_pp = sum(p * p), cal_sum_py = sum(p * y), cal_sum_sqerr = sum((p - y)^2)
  )
}

#' Build the derived row for one event from the API
#'
#' Fetches the event's markets (either endpoint set), the hourly candles and
#' the trades of every strike for the 7 days up to the snapshot, and passes the
#' result to [hd_kalshi_event_row()].
#'
#' @param series One of `hd_kalshi_series()$series`.
#' @param event_ticker Event ticker.
#' @param get Function `get(path, query)`; defaults to [hd_kalshi_get()].
#' @param window_days Look-back window for candles and trades. Default 7.
#' @return A one-row tibble (see [hd_kalshi_event_row()]).
#' @family kalshi
#' @export
hd_kalshi_build_event <- function(series, event_ticker, get = hd_kalshi_get, window_days = 7) {
  got <- hd_kalshi_fetch_event_markets(event_ticker, series, get)
  markets <- got$markets
  type <- .kalshi_series_table()$type[.kalshi_series_table()$series == series]
  release_time <- min(markets$close_time)
  if (is.na(release_time)) {
    cli::cli_abort(c("x" = "Event {.val {event_ticker}} has no market close time."),
                   class = "hd_kalshi_bad_reply")
  }
  snapshot <- hd_kalshi_snapshot_time(release_time, type)
  snap_ts <- as.numeric(snapshot)
  from_ts <- snap_ts - window_days * 86400
  rows <- lapply(markets$ticker, function(tk) {
    candles <- hd_kalshi_fetch_candles(tk, series, got$source, from_ts, snap_ts, get)
    trades <- hd_kalshi_fetch_trades(tk, series, got$source, from_ts, snap_ts, get)
    trades <- trades[as.numeric(trades$created_time) <= snap_ts, , drop = FALSE]
    c_ok <- candles[candles$end_ts <= snap_ts, , drop = FALSE]
    price <- if (nrow(c_ok) == 0L) NA_real_ else {
      last <- c_ok[nrow(c_ok), ]
      if (!is.na(last$close)) last$close else last$previous
    }
    age <- if (nrow(trades) == 0L) NA_real_ else (snap_ts - max(as.numeric(trades$created_time))) / 3600
    tibble::tibble(ticker = tk, price = price, n_trades = nrow(trades), last_trade_age_h = age)
  })
  hd_kalshi_event_row(series, event_ticker, markets, dplyr::bind_rows(rows), snapshot)
}

# ── Reading the stored table ──────────────────────────────────────────

KALSHI_EVENTS_URL <- "https://huggingface.co/datasets/JohnGavin/finance-data/resolve/main/kalshi_events.parquet"

.kalshi_events_columns <- c(
  "series", "type", "event_ticker", "release_time", "release_date", "snapshot_time",
  "hours_to_close", "n_markets", "n_priced", "mean", "s", "s_5_95", "n_strikes_5_95",
  "modal_prob", "n_adjusted", "focal_strike", "n_trades_week", "n_trades_focal_min",
  "n_strikes_no_trade", "age_min_h", "age_median_h", "age_max_h", "usable",
  "unusable_reason", "settled_value", "settled_lo", "settled_hi", "n_cal", "cal_sum_p", "cal_sum_y", "cal_sum_pp",
  "cal_sum_py", "cal_sum_sqerr"
)

#' Read the derived per-event Kalshi table
#'
#' Reads `kalshi_events.parquet`, written by `scripts/kalshi_events.R` and
#' published to the public Hugging Face dataset. It holds derived per-event
#' figures only, never raw prices. A missing file or a missing column aborts:
#' an empty table would look like "no events".
#'
#' @param path Local parquet path or URL. Default: the published file, or the
#'   path in the environment variable `HD_KALSHI_EVENTS_PATH` when set.
#' @return A tibble, one row per settled event, sorted by release time.
#' @family kalshi
#' @export
#' @examplesIf interactive()
#' hd_kalshi_events_read()
hd_kalshi_events_read <- function(path = NULL) {
  rlang::check_installed("arrow", reason = "to read the Kalshi events table.")
  if (is.null(path)) {
    env <- Sys.getenv("HD_KALSHI_EVENTS_PATH", unset = "")
    path <- if (nzchar(env)) env else KALSHI_EVENTS_URL
  }
  tbl <- tryCatch(arrow::read_parquet(path), error = function(e) {
    cli::cli_abort(c("x" = "Cannot read the Kalshi events table at {.path {path}}.",
                     "i" = conditionMessage(e),
                     "i" = "Run the {.file kalshi-events} workflow once so the file exists."),
                   class = "hd_kalshi_bad_table")
  })
  tbl <- tibble::as_tibble(tbl)
  miss <- setdiff(.kalshi_events_columns, names(tbl))
  if (length(miss) > 0L) {
    cli::cli_abort(c("x" = "The Kalshi events table lacks column{?s} {.field {miss}}."),
                   class = "hd_kalshi_bad_table")
  }
  if (nrow(tbl) == 0L) {
    cli::cli_abort(c("x" = "The Kalshi events table at {.path {path}} has no rows."),
                   class = "hd_kalshi_bad_table")
  }
  tbl[order(tbl$release_time), , drop = FALSE]
}

# ── Reports ───────────────────────────────────────────────────────────

.kalshi_check_events <- function(events, need) {
  miss <- setdiff(need, names(events))
  if (length(miss) > 0L) {
    cli::cli_abort(c("x" = "{.arg events} lacks column{?s} {.field {miss}}."),
                   class = "hd_kalshi_bad_value")
  }
}

#' Prior median of s for each event, over earlier events of the same series
#'
#' For each element, the median of the values with a strictly earlier date,
#' after rounding every value to `digits`. For an even number of priors the
#' median is the LOWER of the two middle values, so it is always an observed
#' value and "equal to the median" is well defined. An element with fewer than
#' `prior_min` priors gets `NA`. Used by [hd_kalshi_gate()] and by Step 2 (the
#' "above the prior median" rule), so both read one definition.
#'
#' @param s Numeric values of one series (one release type), any order. `NA` are
#'   an error: drop unusable events first.
#' @param date Dates, same length as `s`; priors are the elements with a strictly
#'   earlier date. Default: the order of `s`.
#' @param prior_min Minimum number of priors. Default 8.
#' @param digits Rounding digits (0.01 of the series unit). Default 2.
#' @return Numeric vector, same length and order as `s`: the rounded prior
#'   median, `NA` where fewer than `prior_min` priors exist.
#' @family kalshi
#' @export
#' @examples
#' hd_kalshi_prior_median(c(1, 2, 3, 4, 5), prior_min = 2L)
hd_kalshi_prior_median <- function(s, date = seq_along(s), prior_min = 8L, digits = 2L) {
  if (!is.numeric(s) || anyNA(s) || length(date) != length(s) || anyNA(date)) {
    cli::cli_abort(c("x" = "{.arg s} must be numeric without {.code NA}, and {.arg date} the same length without {.code NA}."),
                   class = "hd_kalshi_bad_value")
  }
  r <- round(s, digits)
  vapply(seq_along(r), function(i) {
    pri <- sort(r[date < date[i]])
    m <- length(pri)
    if (m < prior_min || m == 0L) NA_real_ else pri[ceiling(m / 2)]
  }, numeric(1))
}

#' Per-type gate on the raw measure s
#'
#' Reports two gates side by side, per release type, on usable events with `s`
#' rounded to `digits` (0.01 of the series unit).
#'
#' The ORIGINAL pre-registered gate (`orig_pass`): at least `min_distinct`
#' distinct rounded values AND no single value shared by more than `max_share`
#' of the events.
#'
#' The REVISED gate (Revision 1, `pass`): (a) no single rounded value is shared
#' by more than `max_share` of the usable events; and (b) among usable events
#' with at least `prior_min` earlier usable events of the same type, the share
#' whose rounded `s` equals the prior median ([hd_kalshi_prior_median()]) is at
#' most `max_share`. The distinct-count condition is dropped. A type with no
#' event that has `prior_min` priors cannot satisfy (b) and fails. `pass` is the
#' revised result, and it is what [hd_kalshi_power()] reads. A type that fails
#' drops out before Step 2.
#'
#' @param events Tibble of events (columns `type`, `usable`, `s`, `release_date`).
#' @param min_distinct Minimum distinct rounded values (original gate only). Default 20.
#' @param max_share Maximum share at one rounded value, and of ties with the prior
#'   median. Default 0.25.
#' @param digits Rounding digits of `s` (0.01 of the series unit). Default 2.
#' @param prior_min Prior usable events needed before an event is tested in (b). Default 8.
#' @return A tibble, one row per type present in `events`: `type`, `n_usable`,
#'   `n_distinct`, `max_share` (share of events on the most common value),
#'   `orig_pass`, `n_with_priors`, `median_tie_share` (`NA` when `n_with_priors`
#'   is 0), `pass` (revised), `reason` (why the revised gate failed, or empty).
#' @family kalshi
#' @export
hd_kalshi_gate <- function(events, min_distinct = 20L, max_share = 0.25, digits = 2L, prior_min = 8L) {
  .kalshi_check_events(events, c("type", "usable", "s", "release_date"))
  types <- sort(unique(events$type))
  rows <- lapply(types, function(ty) {
    e <- events[events$type == ty & events$usable & !is.na(events$s), , drop = FALSE]
    n <- nrow(e)
    if (n == 0L) {
      return(tibble::tibble(type = ty, n_usable = 0L, n_distinct = 0L, max_share = NA_real_,
                            orig_pass = FALSE, n_with_priors = 0L, median_tie_share = NA_real_,
                            pass = FALSE, reason = "no usable events"))
    }
    tab <- table(round(e$s, digits))
    nd <- length(tab)
    share <- max(tab) / n
    orig_pass <- nd >= min_distinct && share <= max_share
    pm <- hd_kalshi_prior_median(e$s, e$release_date, prior_min = prior_min, digits = digits)
    tested <- !is.na(pm)
    n_pri <- sum(tested)
    tie <- if (n_pri == 0L) NA_real_ else mean(abs(round(e$s[tested], digits) - pm[tested]) < 1e-9)
    why <- c(if (share > max_share) sprintf("one value holds %.0f%% of events, limit %.0f%%", 100 * share, 100 * max_share),
             if (n_pri == 0L) sprintf("no event has %d prior usable events", prior_min),
             if (!is.na(tie) && tie > max_share) sprintf("%.0f%% of events tie the prior median, limit %.0f%%", 100 * tie, 100 * max_share))
    tibble::tibble(type = ty, n_usable = n, n_distinct = nd, max_share = share, orig_pass = orig_pass,
                   n_with_priors = n_pri, median_tie_share = tie,
                   pass = length(why) == 0L, reason = paste(why, collapse = "; "))
  })
  dplyr::bind_rows(rows)
}

#' Calibration of the ladder prices at the snapshot, per type
#'
#' Brier score over the settled strikes priced at the snapshot, and the slope
#' of a linear recalibration of outcome on price (1 is perfectly calibrated),
#' with an interval clustered by event: strikes of one event are never
#' independent observations. The linear slope is used, not a logistic one,
#' because it can be computed from the per-event sums in the stored table
#' (`cal_*` columns) without publishing any price; this deviates from the
#' plan's "logistic" wording and is flagged for the owner.
#'
#' The interval is the cluster-robust (sandwich, CR1) estimate with a
#' t quantile on events minus one degrees of freedom. A report: it feeds no gate.
#'
#' @param events Tibble of events with the `cal_*` columns, `n_cal`, `type`, `usable`.
#' @param usable_only Use only usable events. Default `TRUE`.
#' @return A tibble, one row per type: `type`, `n_events`, `n_strikes`,
#'   `brier`, `intercept`, `slope`, `slope_se`, `slope_lo`, `slope_hi`, `note`.
#' @family kalshi
#' @export
hd_kalshi_calibration <- function(events, usable_only = TRUE) {
  .kalshi_check_events(events, c("type", "usable", "n_cal", "cal_sum_p", "cal_sum_y",
                                 "cal_sum_pp", "cal_sum_py", "cal_sum_sqerr"))
  if (usable_only) events <- events[events$usable, , drop = FALSE]
  events <- events[events$n_cal > 0, , drop = FALSE]
  rows <- lapply(sort(unique(events$type)), function(ty) {
    e <- events[events$type == ty, , drop = FALSE]
    g <- nrow(e)
    t1 <- sum(e$n_cal); tp <- sum(e$cal_sum_p); ty_ <- sum(e$cal_sum_y)
    tpp <- sum(e$cal_sum_pp); tpy <- sum(e$cal_sum_py)
    out <- tibble::tibble(type = ty, n_events = g, n_strikes = t1,
                          brier = sum(e$cal_sum_sqerr) / t1, intercept = NA_real_, slope = NA_real_,
                          slope_se = NA_real_, slope_lo = NA_real_, slope_hi = NA_real_, note = "")
    den <- t1 * tpp - tp^2
    if (g < 3L || den <= 1e-12) {
      out$note <- if (g < 3L) "fewer than 3 events: no interval" else "prices do not vary: no slope"
      return(out)
    }
    b <- (t1 * tpy - tp * ty_) / den
    a <- (ty_ - b * tp) / t1
    u1 <- e$cal_sum_y - a * e$n_cal - b * e$cal_sum_p
    u2 <- e$cal_sum_py - a * e$cal_sum_p - b * e$cal_sum_pp
    meat <- matrix(c(sum(u1 * u1), sum(u1 * u2), sum(u1 * u2), sum(u2 * u2)), 2L)
    bread <- solve(matrix(c(t1, tp, tp, tpp), 2L))
    v <- bread %*% meat %*% bread * g / (g - 1)
    se <- sqrt(v[2, 2])
    q <- stats::qt(0.975, df = g - 1L)
    out$intercept <- a; out$slope <- b; out$slope_se <- se
    out$slope_lo <- b - q * se; out$slope_hi <- b + q * se
    out
  })
  dplyr::bind_rows(rows)
}

#' Power restatement from the usable event count
#'
#' The last act of Step 1. Counts usable event days (distinct release dates; two
#' types sharing a day count once) among the types that passed the gate, before
#' and after the prior-events rule (the first `prior_min` usable events of each
#' type serve only as history for the percentile regressor of Step 2). The
#' smallest correlation detectable at the given power is
#' `tanh((z(1 - alpha / 2) + z(power)) / sqrt(n - 3))`. Step 2 runs only when
#' the count after the prior rule reaches `min_n` (the `decisive` row).
#'
#' @param events Tibble of events (columns `type`, `usable`, `release_date`).
#' @param gate Tibble from [hd_kalshi_gate()].
#' @param min_n Minimum usable event days. Default 80.
#' @param prior_min Prior events per type for Step 2's percentile. Default 8.
#' @param alpha,power Two-sided test level and power. Defaults 0.05 and 0.8.
#' @return A tibble, two rows (`scope`: `before_prior_rule`, `after_prior_rule`):
#'   `n_event_days`, `detectable_r`, `meets_min`, `decisive`.
#' @family kalshi
#' @export
hd_kalshi_power <- function(events, gate, min_n = 80L, prior_min = 8L, alpha = 0.05, power = 0.8) {
  .kalshi_check_events(events, c("type", "usable", "release_date"))
  .kalshi_check_events(gate, c("type", "pass"))
  keep <- events[events$usable & events$type %in% gate$type[gate$pass], , drop = FALSE]
  keep <- keep[order(keep$type, keep$release_date), , drop = FALSE]
  after <- if (nrow(keep) == 0L) keep else {
    keep[stats::ave(seq_len(nrow(keep)), keep$type, FUN = seq_along) > prior_min, , drop = FALSE]
  }
  r_det <- function(n) {
    if (n <= 3L) return(NA_real_)
    tanh((stats::qnorm(1 - alpha / 2) + stats::qnorm(power)) / sqrt(n - 3))
  }
  n_before <- length(unique(keep$release_date))
  n_after <- length(unique(after$release_date))
  tibble::tibble(
    scope = c("before_prior_rule", "after_prior_rule"),
    n_event_days = c(n_before, n_after),
    detectable_r = c(r_det(n_before), r_det(n_after)),
    meets_min = c(n_before >= min_n, n_after >= min_n),
    decisive = c(FALSE, TRUE)
  )
}
