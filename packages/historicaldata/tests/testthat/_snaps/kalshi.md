# a ticker outside the allowed prefixes aborts, naming it

    Code
      hd_kalshi_parse_events(body, "KXFED")
    Condition
      Error in `.kalshi_check_ticker()`:
      x event_ticker "KXCPI-26DEC" does not start with an allowed prefix for series "KXFED".
      i Allowed prefixes: "FED-" and "KXFED-".

---

    Code
      hd_kalshi_parse_events(fx("events_kxfed.json"), "KXOIL")
    Condition
      Error in `.kalshi_allowed_prefixes()`:
      x Unknown Kalshi series "KXOIL".
      i Allowed: "KXFED", "KXCPI", "KXU3", and "KXGDP".

---

    Code
      hd_kalshi_parse_events(body2, "KXFED")
    Condition
      Error in `hd_kalshi_parse_events()`:
      x series_ticker "KXCPI" differs from the requested series "KXFED".

---

    Code
      hd_kalshi_parse_events(list(), "KXFED")
    Condition
      Error in `hd_kalshi_parse_events()`:
      x The events reply has no events field.

# markets with an unsupported structure abort rather than coerce

    Code
      hd_kalshi_parse_markets(b, "KXFED")
    Condition
      Error in `.kalshi_parse_market()`:
      x Market "FED-24DEC-T5.50" has strike_type "between".
      i Only "greater" ladders ("above X") are handled; a different structure needs its own parser.

---

    Code
      hd_kalshi_parse_markets(b, "KXFED")
    Condition
      Error in `.kalshi_parse_market()`:
      x Market "FED-24DEC-T5.50" has a cap_strike: not an "above X" market.

---

    Code
      hd_kalshi_parse_markets(b, "KXFED")
    Condition
      Error in `.kalshi_parse_market()`:
      x Market "FED-24DEC-T5.50" has result "".
      i Only settled markets ("yes" or "no") are handled.

---

    Code
      hd_kalshi_parse_markets(b, "KXFED")
    Condition
      Error in `.kalshi_parse_market()`:
      x Market "FED-24DEC-T5.50": floor_strike 9 disagrees with the strike in its ticker (5.5).

---

    Code
      hd_kalshi_parse_markets(b, "KXFED")
    Condition
      Error in `.kalshi_num()`:
      x expiration_value of FED-24DEC-T5.50 has the non-numeric value "n/a".

---

    Code
      hd_kalshi_parse_markets(b, "KXFED")
    Condition
      Error in `.kalshi_time()`:
      x close_time has the unrecognised time "yesterday".
      i Expected ISO 8601 UTC, for example 2026-12-09T18:55:00Z.

---

    Code
      hd_kalshi_parse_markets(b, "KXFED")
    Condition
      Error in `.kalshi_check_ticker()`:
      x market ticker "KXCPI-24DEC-T5.50" does not start with an allowed prefix for series "KXFED".
      i Allowed prefixes: "FED-" and "KXFED-".

---

    Code
      hd_kalshi_parse_markets(b, "KXFED")
    Condition
      Error in `.kalshi_parse_market()`:
      x Market "FED-22JUN-T1.75" has no floor_strike and its strike cannot be read from the ticker and yes_sub_title ("Below 1.75%").

---

    Code
      hd_kalshi_parse_markets(list(), "KXFED")
    Condition
      Error in `hd_kalshi_parse_markets()`:
      x The markets reply has no markets field.

# every recorded settled-value format parses, and an unknown one aborts

    Code
      val("0-0.25", "markets_cpi_24oct_hist.json", "KXCPI")
    Condition
      Error in `.kalshi_num()`:
      x expiration_value of CPI-24OCT-T0.6 has the non-numeric value "0-0.25".

# snapshot is 20:00 UTC the day before, and five weekdays before for the Fed

    Code
      hd_kalshi_snapshot_time(utc("2026-12-10 13:29:00"), "oil")
    Condition
      Error in `hd_kalshi_snapshot_time()`:
      x Unknown release type "oil".
      i Allowed: "fed", "cpi", "unemployment", and "gdp".

---

    Code
      hd_kalshi_snapshot_time("2026-12-10", "cpi")
    Condition
      Error in `hd_kalshi_snapshot_time()`:
      x `release_time` must be one non-missing POSIXct.

# candles parse from both endpoint sets

    Code
      hd_kalshi_parse_candles(list())
    Condition
      Error in `hd_kalshi_parse_candles()`:
      x The candlesticks reply has no candlesticks field.

---

    Code
      hd_kalshi_parse_candles(bad)
    Condition
      Error in `hd_kalshi_parse_candles()`:
      x 1 candle without end_period_ts.

# trades parse and are newest first

    Code
      hd_kalshi_parse_trades(list())
    Condition
      Error in `hd_kalshi_parse_trades()`:
      x The trades reply has no trades field.

# distribution inputs that cannot form a distribution abort

    Code
      hd_kalshi_distribution(1, 0.5)
    Condition
      Error in `hd_kalshi_distribution()`:
      x A distribution needs at least 2 strikes, got 1.

---

    Code
      hd_kalshi_distribution(c(1, 2), c(0.5, NA))
    Condition
      Error in `hd_kalshi_distribution()`:
      x 1 strike with a missing strike or price.
      i Drop unpriced strikes first and count them.

---

    Code
      hd_kalshi_distribution(c(1, 1), c(0.5, 0.4))
    Condition
      Error in `hd_kalshi_distribution()`:
      x Duplicate strike: 1.

---

    Code
      hd_kalshi_distribution(c(1, 2), c(0.5, 1.2))
    Condition
      Error in `hd_kalshi_distribution()`:
      x Price outside [0, 1]: 1.2.

---

    Code
      hd_kalshi_distribution(c(1, 2, 3), c(0.5, 0.2))
    Condition
      Error in `hd_kalshi_distribution()`:
      x `strike` and `price` must be numeric vectors of the same length.

---

    Code
      hd_kalshi_distribution("a", 0.5)
    Condition
      Error in `hd_kalshi_distribution()`:
      x `strike` and `price` must be numeric vectors of the same length.

# event rows reject mismatched inputs

    Code
      hd_kalshi_event_row("KXCPI", "KXFED-26NOV", m, s, snap)
    Condition
      Error in `.kalshi_check_ticker()`:
      x event_ticker "KXFED-26NOV" does not start with an allowed prefix for series "KXCPI".
      i Allowed prefixes: "CPI-" and "KXCPI-".

---

    Code
      hd_kalshi_event_row("KXCPI", "KXCPI-26NOV", m, s[-1, ], snap)
    Condition
      Error in `hd_kalshi_event_row()`:
      x `strikes` and `markets` describe different markets.

---

    Code
      hd_kalshi_event_row("KXCPI", "KXCPI-26NOV", m, s["ticker"], snap)
    Condition
      Error in `hd_kalshi_event_row()`:
      x `strikes` needs columns "ticker", "price", "n_trades", and "last_trade_age_h" and `markets` at least one row.

# an event found on neither endpoint aborts

    Code
      hd_kalshi_build_event("KXCPI", "KXCPI-26NOV", api$get)
    Condition
      Error in `hd_kalshi_fetch_event_markets()`:
      x Event "KXCPI-26NOV" has no markets on the historical or the live endpoint.

---

    Code
      hd_kalshi_fetch_candles("KXCPI-26NOV-T0.3", "KXCPI", "elsewhere", 0, 1, api$get)
    Condition
      Error in `hd_kalshi_fetch_candles()`:
      ! `source` must be one of "historical" or "live", not "elsewhere".

# paged replies are followed to the end

    Code
      .kalshi_paged(endless, "/events", list(), identity, "Test pages", max_pages = 3L)
    Condition
      Error in `.kalshi_paged()`:
      x Test pages: more than 3 pages; stopping rather than looping.

# the prior median is the lower middle value, rounded, from strictly earlier dates

    Code
      hd_kalshi_prior_median(c(1, NA))
    Condition
      Error in `hd_kalshi_prior_median()`:
      x `s` must be numeric without `NA`, and `date` the same length without `NA`.

# calibration says why it has no interval

    Code
      hd_kalshi_calibration(tibble::tibble(type = "cpi"))
    Condition
      Error in `.kalshi_check_events()`:
      x `events` lacks columns usable, n_cal, cal_sum_p, cal_sum_y, cal_sum_pp, cal_sum_py, and cal_sum_sqerr.

# the stored table reads back and a bad file aborts

    Code
      hd_kalshi_events_read(g)
    Condition
      Error in `hd_kalshi_events_read()`:
      x The Kalshi events table lacks column s.

---

    Code
      hd_kalshi_events_read(h)
    Condition
      Error in `hd_kalshi_events_read()`:
      x The Kalshi events table at '<file>' has no rows.

