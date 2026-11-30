# Fixtures for the B0 parsers (R/hl_t0_inputs.R)

- `fred_dtb3.csv`: seven real rows trimmed from a FRED `fredgraph.csv?id=DTB3`
  response fetched 2026-11-30 (2024-12-19 to 2024-12-27). The 2024-12-25 row
  is empty: the current FRED format publishes a missing observation as an
  empty field, the classic format as `.`.
- `yahoo_chart_synthetic.json`: SYNTHETIC. Hand-written to follow the Yahoo v8
  chart response structure (`chart.result[0].timestamp`, `indicators.quote[0]`,
  `indicators.adjclose[0]`, `events.dividends`). Every number is invented. It
  was written because Yahoo answered HTTP 429 to every request from the
  development machine on 2026-11-30, so no real response could be trimmed.
  Replace it with a trimmed real response when the endpoint is reachable.
  The fixture has one bar with null close and adjclose (a missing bar) and one
  dividend event.
- `yahoo_chart_error.json`: the error shape Yahoo returns for an unknown
  symbol (`chart.result` null, `chart.error` set).
