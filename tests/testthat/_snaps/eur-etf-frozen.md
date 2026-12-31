# a reply of unequal lengths aborts instead of being cut to the shorter (#1291)

    Code
      eur_parse_yahoo_chart(chart(ts0, c(1, 2, 3)))
    Condition
      Error in `eur_parse_yahoo_chart()`:
      x The reply has 4 timestamps but 3 closes.
      i The dates would not match the prices; nothing is parsed.

# a missing fund aborts (it is never dropped silently)

    Code
      eur_validate_etf_prices(p, tickers)
    Condition
      Error in `eur_validate_etf_prices()`:
      x The frozen European fund prices have no rows for: "BBB".
      i Rebuild the file with data-raw/fetch_eur_etf.R; a fund is never dropped silently.

# an unexpected fund, a repeated date and a bad price each abort

    Code
      eur_validate_etf_prices(dup, tickers)
    Condition
      Error in `eur_validate_etf_prices()`:
      x The frozen European fund prices repeat 1 (ticker, date) pair.
      i First: "AAA" on "2020-01-01".

---

    Code
      eur_validate_etf_prices(q, tickers)
    Condition
      Error in `eur_validate_etf_prices()`:
      x The frozen European fund prices have 1 value that is not finite and positive.
      i First: "AAA" on "2020-01-03".

# a wrong column set or a wrong type aborts

    Code
      eur_validate_etf_prices(p[c("date", "ticker")], tickers)
    Condition
      Error in `eur_validate_etf_prices()`:
      x The frozen European fund prices lack required column(s).
      i Need: date, ticker, and adj_close.

