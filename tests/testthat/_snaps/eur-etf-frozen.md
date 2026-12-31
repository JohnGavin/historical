# a reply of unequal lengths aborts instead of being cut to the shorter (#1291)

    Code
      eur_parse_yahoo_chart(chart(ts0, c(1, 2, 3)))
    Condition
      Error in `eur_parse_yahoo_chart()`:
      x The reply has 4 timestamps but 3 closes.
      i The dates would not match the prices; nothing is parsed.

# a bad as_of aborts, and the latest quote time is read from the replies

    Code
      eur_parse_yahoo_chart(r, as_of = "now")
    Condition
      Error in `eur_parse_yahoo_chart()`:
      x `as_of` must be one finite number of seconds since 1970.
      i Got <character> of length 1.

# an existing raw reply makes the fetch refuse before any request

    Code
      eur_refuse_existing_raw(d, c("AAA", "BBB"))
    Condition
      Error in `eur_refuse_existing_raw()`:
      x Saved raw reply file(s) already exist in '<dir>': 'BBB.json'.
      i They stand behind the committed price file and are never overwritten.
      i To rebuild from them, run with `--from-saved`; to fetch again, move the folder away yourself first.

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

