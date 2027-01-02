# historicaldata 0.11.0

* `hd_read_parquet()` is now exported. It is the one lazy reader for a local path or a URL and loads the httpfs extension first for a remote source, so root pipeline code can read registry and `hf://` URLs without `duckplyr::read_parquet_duckdb()` (#1284).
* `hd_datasets()`: the reasons of the five `"no-scheduled-refresh"` datasets (`factors`, `metadata`, `macro_vintages`, `metadata_amendments`, `kraken_ohlcvt`) now name the producer script and what its output was compared with on 2027-01-02, instead of pointing at #1258.

# historicaldata 0.9.0

* `hd_factor_null_test()` now returns two more columns, `n_obs` (rows the regression used) and `n_dropped` (rows of `strategy_daily` lost at the joins or the NA filter), between `r_squared` and the `beta_*` columns. It aborts when `strategy_daily` or `rf_daily` has duplicated dates, so `n_dropped` cannot be negative (#1288).

# historicaldata 0.8.0

* Breaking: `hd_guardian_monthly()` is removed. Its only caller was the retired monthly fetch script, and the capped samples it produced had no consumer. `hd_guardian()` is unchanged.

# historicaldata 0.1.1

* `hd_ohlcv()` now correctly handles mixed-dataset batches (e.g.
  `c("AAPL", "BTC")`) by detecting each ticker's dataset, querying each
  parquet separately, and binding the results. Previously, only the first
  ticker's dataset was queried — non-matching tickers were silently dropped.
  When the batch spans datasets, the result is always materialised; pass
  an explicit `dataset = "equity_daily"` (or similar) to force single-dataset
  routing and preserve lazy frames.
