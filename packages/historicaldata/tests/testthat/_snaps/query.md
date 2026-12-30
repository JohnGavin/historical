# hd_ohlcv snapshot of AAPL structure

    Code
      str(result)
    Output
      tibble [5 x 11] (S3: tbl_df/tbl/data.frame)
       $ date          : Date[1:5], format: "2024-01-15" "2024-01-16" ...
       $ open          : num [1:5] 185 186 187 188 178
       $ high          : num [1:5] 186 188 187 188 179
       $ low           : num [1:5] 185 186 186 177 173
       $ close         : num [1:5] 186 188 187 177 174
       $ adjusted_close: num [1:5] 184 186 185 175 172
       $ volume        : num [1:5] 9716473 43644065 46127478 49897172 57473442
       $ ticker        : chr [1:5] "AAPL" "AAPL" "AAPL" "AAPL" ...
       $ source        : chr [1:5] "synthetic" "synthetic" "synthetic" "synthetic" ...
       $ asset_class   : chr [1:5] "equity" "equity" "equity" "equity" ...
       $ updated_at    : POSIXct[1:5], format: "2024-03-15" "2024-03-15" ...

# hd_datasets snapshot

    Code
      str(hd_datasets())
    Output
      List of 26
       $ equity_daily         :List of 8
        ..$ url                 : chr "hf://datasets/JohnGavin/finance-data/equity_daily.parquet"
        ..$ schema              : chr [1:11] "date" "open" "high" "low" ...
        ..$ frequency           : chr "daily"
        ..$ expected_update_days: chr "archived"
        ..$ date_column         : chr "date"
        ..$ description         : chr "US equities daily OHLCV (Yahoo Finance). WARNING: survivorship-biased — universe reflects currently-listed tick"| __truncated__
        ..$ survivorship_biased : logi TRUE
        ..$ known_delistings    : int 0
       $ crypto_daily         :List of 7
        ..$ url                 : chr "hf://datasets/JohnGavin/finance-data/crypto_daily.parquet"
        ..$ schema              : chr [1:10] "date" "open" "high" "low" ...
        ..$ frequency           : chr "daily"
        ..$ expected_update_days: int 1
        ..$ date_column         : chr "date"
        ..$ refresh_workflow    : chr "crypto-daily.yml"
        ..$ description         : chr "Cryptocurrency daily OHLCV (Yahoo Finance)"
       $ crypto_volume_daily  :List of 7
        ..$ url                 : chr "hf://datasets/JohnGavin/finance-data/crypto_volume_daily.parquet"
        ..$ schema              : chr [1:6] "date" "ticker" "volume_usd" "volume_type" ...
        ..$ frequency           : chr "daily"
        ..$ expected_update_days: int 1
        ..$ date_column         : chr "date"
        ..$ refresh_workflow    : chr "crypto-volume-daily.yml"
        ..$ description         : chr "Daily traded volume in USD of 16 Solana ecosystem tokens (CoinGecko, keyless). One row per (ticker, date). GLOB"| __truncated__
       $ macro_daily          :List of 6
        ..$ url                 : chr "hf://datasets/JohnGavin/finance-data/macro_daily.parquet"
        ..$ schema              : chr [1:4] "date" "value" "series_id" "source"
        ..$ frequency           : chr "mixed"
        ..$ expected_update_days: chr "archived"
        ..$ date_column         : chr "date"
        ..$ description         : chr "FRED macro series (SP500, VIX, rates, GDP, CPI, etc.)"
       $ factors              :List of 7
        ..$ url                        : chr "hf://datasets/JohnGavin/finance-data/factors.parquet"
        ..$ schema                     : chr [1:7] "date" "factor_name" "value" "dataset" ...
        ..$ frequency                  : chr "daily+monthly"
        ..$ expected_update_days       : chr "no-scheduled-refresh"
        ..$ no_scheduled_refresh_reason: chr "No workflow under .github/workflows/ refreshes it. Its upload is manual (issue #1258)."
        ..$ date_column                : chr "date"
        ..$ description                : chr "Fama-French factors (FF3, FF5, Momentum, 1926+)"
       $ metadata             :List of 7
        ..$ url                        : chr "hf://datasets/JohnGavin/finance-data/metadata.parquet"
        ..$ schema                     : chr [1:31] "ticker" "dataset" "long_name" "exchange" ...
        ..$ frequency                  : chr "static"
        ..$ expected_update_days       : chr "no-scheduled-refresh"
        ..$ no_scheduled_refresh_reason: chr "No workflow under .github/workflows/ refreshes it. Its upload is manual (issue #1258)."
        ..$ date_column                : chr NA
        ..$ description                : chr "Per-ticker metadata: exchange, sector, market cap, ETF fees/yield/returns, coverage stats"
       $ macro_vintages       :List of 7
        ..$ url                        : chr "hf://datasets/JohnGavin/finance-data/macro_vintages.parquet"
        ..$ schema                     : chr [1:4] "series_id" "date" "pub_date" "value"
        ..$ frequency                  : chr "vintage"
        ..$ expected_update_days       : chr "no-scheduled-refresh"
        ..$ no_scheduled_refresh_reason: chr "No workflow under .github/workflows/ refreshes it. Its upload is manual (issue #1258)."
        ..$ date_column                : chr "date"
        ..$ description                : chr "FRED macro revision history: value as known at each publication date (ALFRED API)"
       $ metadata_amendments  :List of 7
        ..$ url                        : chr "hf://datasets/JohnGavin/finance-data/metadata_amendments.parquet"
        ..$ schema                     : chr [1:9] "ticker" "field" "old_value" "new_value" ...
        ..$ frequency                  : chr "append-only"
        ..$ expected_update_days       : chr "no-scheduled-refresh"
        ..$ no_scheduled_refresh_reason: chr "No workflow under .github/workflows/ refreshes it."
        ..$ date_column                : chr NA
        ..$ description                : chr "PIT log of all metadata changes: computed fields, enrichments, corrections"
       $ jst_macrohistory     :List of 7
        ..$ url                        : chr "https://www.macrohistory.net/app/download/9834512469/JSTdatasetR6.dta"
        ..$ schema                     : chr [1:27] "iso" "year" "eq_tr" "bond_tr" ...
        ..$ frequency                  : chr "annual"
        ..$ expected_update_days       : chr "no-scheduled-refresh"
        ..$ no_scheduled_refresh_reason: chr "No workflow under .github/workflows/ refreshes it. The source is a free download from macrohistory.net, read with hd_jst()."
        ..$ date_column                : chr NA
        ..$ description                : chr "Jorda-Schularick-Taylor Macrohistory Database (Release 6): 18 countries, 1870-2020, annual returns for equity, "| __truncated__
       $ alphavantage_daily   :List of 7
        ..$ url                        : chr NA
        ..$ schema                     : chr [1:8] "date" "open" "high" "low" ...
        ..$ frequency                  : chr "daily"
        ..$ expected_update_days       : chr "no-scheduled-refresh"
        ..$ no_scheduled_refresh_reason: chr "No workflow under .github/workflows/ refreshes it. It is not a parquet snapshot: hd_alphavantage(ticker) fetches it on demand."
        ..$ date_column                : chr "date"
        ..$ description                : chr "US equities daily adjusted OHLCV via AlphaVantage API (not a parquet snapshot). Use hd_alphavantage(ticker) to "| __truncated__
       $ fundamentals         :List of 7
        ..$ url                        : chr "hf://datasets/JohnGavin/finance-data/fundamentals.parquet"
        ..$ schema                     : chr [1:10] "ticker" "cik" "fiscal_period" "period_end" ...
        ..$ frequency                  : chr "filing"
        ..$ expected_update_days       : chr "no-scheduled-refresh"
        ..$ no_scheduled_refresh_reason: chr "No workflow under .github/workflows/ refreshes it. Its pilot coverage is built by scripts/fetch_fundamentals_edgar.R."
        ..$ date_column                : chr NA
        ..$ description                : chr "SEC EDGAR XBRL company-fundamentals revision triangle: one row per (ticker, xbrl_tag, fiscal_period), carrying "| __truncated__
       $ kraken_ohlcvt        :List of 7
        ..$ url                        : chr "hf://datasets/JohnGavin/finance-data/kraken_ohlcvt.parquet"
        ..$ schema                     : chr [1:10] "ticker" "pair" "interval_min" "time" ...
        ..$ frequency                  : chr "60min+1440min"
        ..$ expected_update_days       : chr "no-scheduled-refresh"
        ..$ no_scheduled_refresh_reason: chr "No workflow under .github/workflows/ refreshes it. Its upload is manual (issue #1258)."
        ..$ date_column                : chr NA
        ..$ description                : chr "Kraken exchange OHLCVT bars (hourly + daily) for 19 pairs: 6 crypto majors (BTC, ETH, SOL, XRP, ADA, LINK vs US"| __truncated__
       $ hl_perp_daily        :List of 7
        ..$ url                 : chr "hf://datasets/JohnGavin/finance-data/hyperliquid/perp_daily.parquet"
        ..$ schema              : chr [1:19] "date" "dex" "coin" "symbol" ...
        ..$ frequency           : chr "daily"
        ..$ expected_update_days: int 7
        ..$ date_column         : chr "date"
        ..$ refresh_workflow    : chr "hl-weekly.yml"
        ..$ description         : chr "Hyperliquid perpetual daily OHLCV bars. Hyperliquid perpetuals are synthetic exposure with a funding rate, not "| __truncated__
       $ hl_perp_hourly       :List of 7
        ..$ url                 : chr "hf://datasets/JohnGavin/finance-data/hyperliquid/perp_hourly.parquet"
        ..$ schema              : chr [1:19] "time" "dex" "coin" "symbol" ...
        ..$ frequency           : chr "hourly"
        ..$ expected_update_days: int 7
        ..$ date_column         : chr "time"
        ..$ refresh_workflow    : chr "hl-weekly.yml"
        ..$ description         : chr "Hyperliquid perpetual hourly OHLCV bars. Hyperliquid perpetuals are synthetic exposure with a funding rate, not"| __truncated__
       $ hl_perp_15m          :List of 7
        ..$ url                 : chr "hf://datasets/JohnGavin/finance-data/hyperliquid/perp_15m.parquet"
        ..$ schema              : chr [1:19] "time" "dex" "coin" "symbol" ...
        ..$ frequency           : chr "15min"
        ..$ expected_update_days: int 7
        ..$ date_column         : chr "time"
        ..$ refresh_workflow    : chr "hl-weekly.yml"
        ..$ description         : chr "Hyperliquid perpetual 15-minute OHLCV bars. Hyperliquid perpetuals are synthetic exposure with a funding rate, "| __truncated__
       $ hl_spot_daily        :List of 7
        ..$ url                 : chr "hf://datasets/JohnGavin/finance-data/hyperliquid/spot_daily.parquet"
        ..$ schema              : chr [1:19] "date" "dex" "coin" "symbol" ...
        ..$ frequency           : chr "daily"
        ..$ expected_update_days: int 7
        ..$ date_column         : chr "date"
        ..$ refresh_workflow    : chr "hl-weekly.yml"
        ..$ description         : chr "Hyperliquid spot-market daily OHLCV bars."
       $ hl_spot_hourly       :List of 7
        ..$ url                 : chr "hf://datasets/JohnGavin/finance-data/hyperliquid/spot_hourly.parquet"
        ..$ schema              : chr [1:19] "time" "dex" "coin" "symbol" ...
        ..$ frequency           : chr "hourly"
        ..$ expected_update_days: int 7
        ..$ date_column         : chr "time"
        ..$ refresh_workflow    : chr "hl-weekly.yml"
        ..$ description         : chr "Hyperliquid spot-market hourly OHLCV bars."
       $ hl_spot_15m          :List of 7
        ..$ url                 : chr "hf://datasets/JohnGavin/finance-data/hyperliquid/spot_15m.parquet"
        ..$ schema              : chr [1:19] "time" "dex" "coin" "symbol" ...
        ..$ frequency           : chr "15min"
        ..$ expected_update_days: int 7
        ..$ date_column         : chr "time"
        ..$ refresh_workflow    : chr "hl-weekly.yml"
        ..$ description         : chr "Hyperliquid spot-market 15-minute OHLCV bars."
       $ hl_perp_4h           :List of 7
        ..$ url                 : chr "hf://datasets/JohnGavin/finance-data/hyperliquid/perp_4h.parquet"
        ..$ schema              : chr [1:19] "time" "dex" "coin" "symbol" ...
        ..$ frequency           : chr "4h"
        ..$ expected_update_days: int 7
        ..$ date_column         : chr "time"
        ..$ refresh_workflow    : chr "hl-weekly.yml"
        ..$ description         : chr "Hyperliquid perpetual 4-hour OHLCV bars. Hyperliquid perpetuals are synthetic exposure with a funding rate, not"| __truncated__
       $ hl_spot_4h           :List of 7
        ..$ url                 : chr "hf://datasets/JohnGavin/finance-data/hyperliquid/spot_4h.parquet"
        ..$ schema              : chr [1:19] "time" "dex" "coin" "symbol" ...
        ..$ frequency           : chr "4h"
        ..$ expected_update_days: int 7
        ..$ date_column         : chr "time"
        ..$ refresh_workflow    : chr "hl-weekly.yml"
        ..$ description         : chr "Hyperliquid spot-market 4-hour OHLCV bars."
       $ hl_perp_funding      :List of 7
        ..$ url                 : chr "hf://datasets/JohnGavin/finance-data/hyperliquid/perp_funding.parquet"
        ..$ schema              : chr [1:10] "dex" "coin" "time_ms" "time" ...
        ..$ frequency           : chr "hourly"
        ..$ expected_update_days: int 7
        ..$ date_column         : chr "time"
        ..$ refresh_workflow    : chr "hl-weekly.yml"
        ..$ description         : chr "Hyperliquid perpetual funding-rate history, one row per funding event. `time` is the timestamp; `time_ms` is th"| __truncated__
       $ hl_perp_funding_daily:List of 7
        ..$ url                 : chr "hf://datasets/JohnGavin/finance-data/hyperliquid/perp_funding_daily.parquet"
        ..$ schema              : chr [1:5] "date" "dex" "coin" "funding_sum" ...
        ..$ frequency           : chr "daily"
        ..$ expected_update_days: int 7
        ..$ date_column         : chr "date"
        ..$ refresh_workflow    : chr "hl-weekly.yml"
        ..$ description         : chr "Hyperliquid perpetual funding summed per day. Hyperliquid perpetuals are synthetic exposure with a funding rate"| __truncated__
       $ hl_perp_oi_snapshot  :List of 7
        ..$ url                 : chr "hf://datasets/JohnGavin/finance-data/hyperliquid/perp_oi_snapshot.parquet"
        ..$ schema              : chr [1:8] "fetched_at" "dex" "coin" "open_interest_base" ...
        ..$ frequency           : chr "snapshot"
        ..$ expected_update_days: int 7
        ..$ date_column         : chr "fetched_at"
        ..$ refresh_workflow    : chr "hl-weekly.yml"
        ..$ description         : chr "Hyperliquid perpetual open interest and mark price, one snapshot per weekly run. Hyperliquid perpetuals are syn"| __truncated__
       $ hl_perp_dexs         :List of 7
        ..$ url                 : chr "hf://datasets/JohnGavin/finance-data/hyperliquid/perp_dexs.parquet"
        ..$ schema              : chr [1:3] "dex" "full_name" "fetched_at"
        ..$ frequency           : chr "snapshot"
        ..$ expected_update_days: int 7
        ..$ date_column         : chr "fetched_at"
        ..$ refresh_workflow    : chr "hl-weekly.yml"
        ..$ description         : chr "Hyperliquid perpetual venues (dexs); `fetched_at` is rewritten on every run. Hyperliquid perpetuals are synthet"| __truncated__
       $ hl_perp_markets      :List of 7
        ..$ url                 : chr "hf://datasets/JohnGavin/finance-data/hyperliquid/perp_markets.parquet"
        ..$ schema              : chr [1:12] "dex" "coin" "long_name" "category" ...
        ..$ frequency           : chr "static"
        ..$ expected_update_days: int 7
        ..$ date_column         : chr NA
        ..$ refresh_workflow    : chr "hl-weekly.yml"
        ..$ description         : chr "Hyperliquid perpetual market reference: names, classes, underlying and leverage. `source_fetched_at` is carried"| __truncated__
       $ hl_perp_dex_params   :List of 7
        ..$ url                 : chr "hf://datasets/JohnGavin/finance-data/hyperliquid/perp_dex_params.parquet"
        ..$ schema              : chr [1:5] "dex" "coin" "field" "value" ...
        ..$ frequency           : chr "snapshot"
        ..$ expected_update_days: int 7
        ..$ date_column         : chr "fetched_at"
        ..$ refresh_workflow    : chr "hl-weekly.yml"
        ..$ description         : chr "Hyperliquid perpetual market parameters, a full set of rows added every weekly run. Hyperliquid perpetuals are "| __truncated__

# hd_ohlcv split-and-bind: collect=FALSE informs user

    Code
      result <- hd_ohlcv(c("AAPL", "BTC"), from = "2024-01-02", to = "2024-01-05",
      collect = FALSE)
    Message
      Mixed-dataset batch detected: "crypto_daily" and "equity_daily".
      i Returning materialised tibble; `collect = FALSE` cannot be honoured when binding across datasets.

# hd_ohlcv: empty ticker vector errors

    Code
      hd_ohlcv(character(0))
    Condition
      Error in `hd_ohlcv()`:
      ! `ticker` must be a non-empty character vector.

# date filter works against TIMESTAMP-typed parquet column (#453)

    Code
      names(result)
    Output
      [1] "date"   "ticker" "close" 

# hd_ohlcv: API stability snapshot (#453)

    Code
      args(hd_ohlcv)
    Output
      function (ticker, from = NULL, to = NULL, dataset = NULL, local = FALSE, 
          collect = TRUE) 
      NULL

# hd_ohlcv coerces TIMESTAMP date to Date on a stingy frame

    Code
      as.character(range(dplyr::collect(lazy)$date))
    Output
      [1] "1990-01-01" "1990-05-19"

