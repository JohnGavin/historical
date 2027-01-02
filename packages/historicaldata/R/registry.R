#' Dataset registry
#'
#' Maps dataset names to HF URLs, schemas, and metadata.
#' Adding a new asset class = adding an entry here.
#'
#' @details
#' ## Column naming conventions
#'
#' All datasets use `adjusted_close` as the canonical column name for the
#' dividend/split-adjusted close price (GitHub issue
#' \href{https://github.com/JohnGavin/historical/issues/325}{#325}).
#'
#' | Dataset | Column name | Source API field | Rename location |
#' |---|---|---|---|
#' | `equity_daily` | `adjusted_close` | `adj_close` (yfinance) | `scripts/fetch_equity.py` L163 |
#' | `alphavantage_daily` | `adjusted_close` | `adjusted_close` (AV API) | none — native name |
#'
#' Cached parquets written before \href{https://github.com/JohnGavin/historical/issues/325}{#325}
#' may still contain an `adjusted` column.  The read-time alias in
#' \code{hd_lazy()} and \code{hd_ohlcv()} transparently renames `adjusted`
#' to `adjusted_close` so callers see a consistent schema without re-fetching.
#'
#' See `inst/COLUMN_NAMING.md` for the full canonical-column table and all
#' source-system synonyms (GitHub issue \href{https://github.com/JohnGavin/historical/issues/316}{#316}).
#'
#' ## Update cadence (#863)
#'
#' Each entry also carries `expected_update_days` and `date_column`. They are
#' separate from `frequency`, which describes the observation spacing of the
#' series, not how often the source is refreshed.
#'
#' - `expected_update_days`: an integer (days between refreshes, taken from
#'   the dataset's documented schedule), the string `"archived"` (no refresh
#'   by decision; not judged for age; the reason for each is listed below),
#'   the string `"no-scheduled-refresh"` (nothing refreshes it today: a recorded
#'   fact, not a decision that it should stay so; the entry then carries the
#'   field `no_scheduled_refresh_reason`, a non-empty string stating only
#'   evidenced facts), or `NA_integer_` (no schedule is documented, so none is
#'   claimed; `scripts/check_dataset_cadence.R` reports it as could-not-decide,
#'   so a new dataset is never green by default).
#' - `date_column`: the column holding the observation date, or
#'   `NA_character_` where the dataset has no observation-date column:
#'   `metadata` and `metadata_amendments` (per-ticker and change-log rows),
#'   `jst_macrohistory` (an integer `year`), `fundamentals` (filing and
#'   period dates, not observation dates) and `kraken_ohlcvt` (a bar `time`).
#' - `refresh_workflow` (optional field, present only where it is proved): the
#'   file name under `.github/workflows/` whose successful SCHEDULED run on `main`
#'   shows that the fetch ran and succeeded for every source of the dataset.
#'   `scripts/check_dataset_cadence.R` reads GitHub's record of that workflow to
#'   tell "the source had nothing new" from "the fetch is not succeeding". It is
#'   left out where a green run can hide a failed source, for example the
#'   `data-poll.yml` matrix. Each value's evidence: `crypto-daily.yml` and
#'   `crypto-volume-daily.yml` end with a Verdict step that fails the job on any
#'   skipped ticker, a stale newest bar or a failed guard or upload
#'   (`scripts/worst_exit_code.sh`); `hl-weekly.yml` stops before publishing when a
#'   fetch fails and has the jobs `bars-gate` and the market-reference check turn
#'   the run red for the cases it publishes through.
#'
#' `crypto_daily` is 1 because `.github/workflows/crypto-daily.yml` refreshes
#' it once a day. `crypto_volume_daily` is 1 because
#' `.github/workflows/crypto-volume-daily.yml` refreshes it once a day
#' (06:41 UTC). The 14 `hl_*` Hyperliquid tables are 7 because
#' `.github/workflows/hl-weekly.yml` runs weekly. No other dataset has a
#' documented refresh schedule today: the five datasets `factors`, `metadata`,
#' `macro_vintages`, `metadata_amendments` and `kraken_ohlcvt` are marked
#' `"no-scheduled-refresh"`, each with its reason, and five are `"archived"`.
#'
#' Why each `"archived"` entry is archived (a decision, each one line to revert;
#' owner decisions of #1282):
#'
#' - `equity_daily` and `macro_daily`: the source snapshots are frozen
#'   (`docs/DATA_SOURCING_LESSONS.md`).
#' - `jst_macrohistory`: a fixed release (Release 6, 1870-2020); a new release is
#'   a deliberate change of the registry URL, not a refresh.
#' - `alphavantage_daily`: not a snapshot; `hd_alphavantage()` fetches it on
#'   demand, so an age is not applicable.
#' - `fundamentals`: the pilot file is not published on Hugging Face (HTTP 404,
#'   checked 2027-01-01). `scripts/fetch_fundamentals_edgar.R` writes it to
#'   `data/dist/fundamentals.parquet`; read it with `HD_CACHE_DIR` pointed at that
#'   folder and `hd_fundamentals(local = TRUE)`. Whether to publish it is a
#'   separate owner choice (a public upload, #1258).
#'
#' ## Solana volumes (#871)
#'
#' `crypto_volume_daily` holds the daily traded volume in US dollars of 16
#' Solana ecosystem tokens, one row per `(ticker, date)`, from the keyless
#' CoinGecko endpoint. History starts 2025-12-26 (the first run was limited to
#' 365 days, the keyless cap) and accumulates from there. The volume is global:
#' CoinGecko sums every exchange and chain it tracks
#' (`volume_type = "aggregated"`), so for USDC, USDT, SOL, RENDER and similar
#' tokens it is not Solana-only activity, and it is not interchangeable with
#' Yahoo volume. It carries no price column. `crypto_daily` has prices for only
#' 7 of the 16 tokens (BONK, HNT, PYTH, RAY, SOL, USDC, USDT); the other 9 have
#' none there. The token list is in `docs/DATA_SOURCES.md`.
#'
#' ## Hyperliquid tables (#870)
#'
#' The 14 single-file tables of `HL_HIST_TABLES` (`scripts/hl_history_guard.R`)
#' are registered as `hl_<table>`, for example `hl_perp_funding`. Hyperliquid
#' perpetuals are synthetic exposure with a funding rate, not ownership of the
#' underlying asset. The day-partitioned folders (`perp_ctx_5m`,
#' `perp_l2_book`, `perp_l2_book_runs`, `spot_trades`, `spot_trades_runs`,
#' `perp_1m`, `perp_5m`, `raw`, `books_raw`) are not registered.
#'
#' @return Named list of dataset metadata
#' @family discovery
#' @export
hd_datasets <- function() {
  c(hd_core_datasets(), hd_hl_datasets())
}

#' The registry entries that are written out one by one
#' @return Named list of dataset metadata
#' @noRd
hd_core_datasets <- function() {
  list(
    equity_daily = list(
      url = hd_base_url("equity_daily.parquet"),
      schema = c("date", "open", "high", "low", "close", "adjusted_close",
                 "volume", "ticker", "source", "asset_class", "updated_at"),
      frequency = "daily",
      expected_update_days = "archived",
      date_column = "date",
      description = paste0(
        "US equities daily OHLCV (Yahoo Finance). ",
        "WARNING: survivorship-biased — universe reflects currently-listed ",
        "tickers only. 0 delistings observed across 56 years (1970-2026). ",
        "Known failed firms (Enron, Lehman, Bear Stearns, WorldCom, WaMu) ",
        "are absent. Per-stock Sharpe / CAGR / drawdown metrics overstate ",
        "achievable performance. See GitHub issue #150."
      ),
      survivorship_biased = TRUE,
      known_delistings    = 0L
    ),
    crypto_daily = list(
      url = hd_base_url("crypto_daily.parquet"),
      schema = c("date", "open", "high", "low", "close", "volume",
                 "ticker", "source", "asset_class", "updated_at"),
      frequency = "daily",
      expected_update_days = 1L,
      date_column = "date",
      refresh_workflow = "crypto-daily.yml",
      description = "Cryptocurrency daily OHLCV (Yahoo Finance)"
    ),
    crypto_volume_daily = list(
      url = hd_base_url("crypto_volume_daily.parquet"),
      schema = c("date", "ticker", "volume_usd", "volume_type", "source",
                 "updated_at"),
      frequency = "daily",
      expected_update_days = 1L,
      date_column = "date",
      refresh_workflow = "crypto-volume-daily.yml",
      description = paste0(
        "Daily traded volume in USD of 16 Solana ecosystem tokens (CoinGecko, ",
        "keyless). One row per (ticker, date). GLOBAL volume summed over every ",
        "exchange and chain CoinGecko tracks (volume_type = 'aggregated'), NOT ",
        "Solana-only activity, and not interchangeable with Yahoo volume. ",
        "History starts 2025-12-26 (the first run was limited to 365 days) ",
        "and accumulates from there. No price column; crypto_daily has prices ",
        "for only 7 of the 16 tokens. See GitHub issue #871."
      )
    ),
    macro_daily = list(
      url = hd_base_url("macro_daily.parquet"),
      schema = c("date", "value", "series_id", "source"),
      frequency = "mixed",
      expected_update_days = "archived",
      date_column = "date",
      description = "FRED macro series (SP500, VIX, rates, GDP, CPI, etc.)"
    ),
    factors = list(
      url = hd_base_url("factors.parquet"),
      schema = c("date", "factor_name", "value", "dataset", "frequency", "source", "updated_at"),
      frequency = "daily+monthly",
      expected_update_days = "no-scheduled-refresh",
      no_scheduled_refresh_reason =
        paste0(
          "No workflow under .github/workflows/ refreshes it. Producer not confirmed (compared 2027-01-02): ",
          "scripts/fetch_factors.R writes data/raw/french_factors.parquet, whose 234765 rows and values equal the ",
          "served file's; the served file also has updated_at, which only the consolidated_factors target of the ",
          "root _targets.R adds, and no committed script writes a file named factors.parquet. ",
          "Its upload is manual; compare the output with the served file first (RECOVERY.md)."
        ),
      date_column = "date",
      description = "Fama-French factors (FF3, FF5, Momentum, 1926+)"
    ),
    metadata = list(
      url = hd_base_url("metadata.parquet"),
      schema = c("ticker", "dataset", "long_name", "exchange", "currency",
                 "instrument_type", "sector", "industry", "country",
                 "market_cap", "volume_avg", "fifty_two_week_high", "fifty_two_week_low",
                 "expense_ratio", "yield_pct", "category", "fund_family",
                 "nav_price", "beta_3yr", "ytd_return", "three_yr_return",
                 "start_date", "end_date", "total_obs", "missing_pct",
                 "full_exchange", "yield_type", "short_name", "quote_type",
                 "asset_class", "source"),
      frequency = "static",
      expected_update_days = "no-scheduled-refresh",
      no_scheduled_refresh_reason =
        paste0(
          "No workflow under .github/workflows/ refreshes it. Producers: scripts/fetch_metadata.py then ",
          "scripts/enrich_metadata.py write data/raw/metadata.parquet, which equalled the served file in all ",
          "1662 rows and values on 2027-01-02. Its upload is manual (command in RECOVERY.md)."
        ),
      date_column = NA_character_,
      description = "Per-ticker metadata: exchange, sector, market cap, ETF fees/yield/returns, coverage stats"
    ),
    macro_vintages = list(
      url = hd_base_url("macro_vintages.parquet"),
      schema = c("series_id", "date", "pub_date", "value"),
      frequency = "vintage",
      expected_update_days = "no-scheduled-refresh",
      no_scheduled_refresh_reason =
        paste0(
          "No workflow under .github/workflows/ refreshes it. Producer: scripts/fetch_macro_vintages.R (needs ",
          "FRED_API_KEY) writes data/dist/macro_vintages.parquet, which equalled the served file in all 696 rows ",
          "and values on 2027-01-02. Its upload is manual (command in RECOVERY.md)."
        ),
      date_column = "date",
      description = "FRED macro revision history: value as known at each publication date (ALFRED API)"
    ),
    metadata_amendments = list(
      url = hd_base_url("metadata_amendments.parquet"),
      schema = c("ticker", "field", "old_value", "new_value",
                 "source", "method", "amended_at", "amended_by", "reversible"),
      frequency = "append-only",
      expected_update_days = "no-scheduled-refresh",
      no_scheduled_refresh_reason =
        paste0(
          "Written only by scripts/enrich_metadata.py in the run that rewrites metadata; moves with metadata, ",
          "whose upload is manual. data/raw/metadata_amendments.parquet equalled the served file in all 2923 rows ",
          "and values on 2027-01-02 (command in RECOVERY.md)."
        ),
      date_column = NA_character_,
      description = "PIT log of all metadata changes: computed fields, enrichments, corrections"
    ),
    jst_macrohistory = list(
      url = "https://www.macrohistory.net/app/download/9834512469/JSTdatasetR6.dta",
      schema = c("iso", "year", "eq_tr", "bond_tr", "housing_tr", "bill_rate",
                 "eq_capgain", "eq_dp", "housing_capgain", "housing_rent_yd",
                 "capital_tr", "risky_tr", "safe_tr", "cpi", "gdp", "rgdpmad",
                 "pop", "unemp", "stir", "ltrate", "xrusd", "debtgdp",
                 "tloans", "tmort", "crisisJST", "money", "narrowm"),
      frequency = "annual",
      expected_update_days = "archived",
      date_column = NA_character_,
      description = paste0(
        "Jorda-Schularick-Taylor Macrohistory Database (Release 6): ",
        "18 countries, 1870-2020, annual returns for equity, bonds, housing, ",
        "bills; plus macro, credit, FX, and financial crisis indicators. ",
        "Free download from macrohistory.net. Use hd_jst() to fetch."
      )
    ),
    alphavantage_daily = list(
      url = NA_character_,
      schema = c("date", "open", "high", "low", "close",
                 "adjusted_close", "volume", "ticker"),
      frequency = "daily",
      expected_update_days = "archived",
      date_column = "date",
      description = paste0(
        "US equities daily adjusted OHLCV via AlphaVantage API (not a parquet snapshot). ",
        "Use hd_alphavantage(ticker) to fetch. ",
        "Free tier: 5 req/min, 500/day. Requires ALPHAVANTAGE_API_KEY in ~/.Renviron."
        # Column naming note (issue #325):
        # 'adjusted_close' is the canonical name across all datasets.
        # AlphaVantage's TIME_SERIES_DAILY_ADJUSTED endpoint natively returns
        # 'adjusted_close' — no rename needed.  equity_daily now also uses
        # 'adjusted_close' (renamed from yfinance 'adj_close' at fetch time in
        # fetch_equity.py L163; #325).  See inst/COLUMN_NAMING.md.
      )
    ),
    fundamentals = list(
      url = hd_base_url("fundamentals.parquet"),
      schema = c("ticker", "cik", "fiscal_period", "period_end", "first_filed",
                 "xbrl_tag", "original_value", "latest_value", "restated",
                 "source"),
      frequency = "filing",
      expected_update_days = "archived",
      date_column = NA_character_,
      description = paste0(
        "SEC EDGAR XBRL company-fundamentals revision triangle: one row ",
        "per (ticker, xbrl_tag, fiscal_period), carrying both the ",
        "as-first-reported value (original_value) and the ",
        "post-restatement value (latest_value), keyed by first_filed -- ",
        "the date the filing became public. Use hd_fundamentals(as_of=) ",
        "for point-in-time-safe backtest access (defaults to ",
        "original_value; enforces first_filed <= as_of). See GitHub ",
        "issue #553. PILOT COVERAGE ONLY as of 2026-08: 10 large-cap US ",
        "tickers (AAPL, MSFT, GOOGL, AMZN, JNJ, WMT, PG, JPM, XOM, KO) ",
        "and 4 XBRL tags (Revenues, EarningsPerShareDiluted, ",
        "StockholdersEquity, NetCashProvidedByUsedInOperatingActivities) ",
        "via scripts/fetch_fundamentals_edgar.R. NOT a broad-universe ",
        "dataset -- a ticker outside the pilot list returns zero rows. ",
        "NOT PUBLISHED: the file is not on Hugging Face (HTTP 404, checked ",
        "2027-01-01). scripts/fetch_fundamentals_edgar.R writes it to ",
        "data/dist/fundamentals.parquet; read it with HD_CACHE_DIR set to that ",
        "folder and hd_fundamentals(local = TRUE)."
      )
    ),
    kraken_ohlcvt = list(
      url = hd_base_url("kraken_ohlcvt.parquet"),
      schema = c("ticker", "pair", "interval_min", "time", "open", "high",
                 "low", "close", "volume", "trades"),
      frequency = "60min+1440min",
      expected_update_days = "no-scheduled-refresh",
      no_scheduled_refresh_reason =
        paste0(
          "No workflow under .github/workflows/ refreshes it. Producer: scripts/fetch_kraken_ohlcvt.R writes ",
          "data/raw/kraken_ohlcvt.parquet from a Kraken archive zip held only on the laptop. No local output ",
          "existed on 2027-01-02 to compare with the served file, so whether it reproduces the served table ",
          "is not decided. Its upload is manual; compare first (RECOVERY.md)."
        ),
      date_column = NA_character_,
      description = paste0(
        "Kraken exchange OHLCVT bars (hourly + daily) for 19 pairs: ",
        "6 crypto majors (BTC, ETH, SOL, XRP, ADA, LINK vs USD), ",
        "12 spot FX pairs (EUR/USD, GBP/USD, USD/JPY, USD/CHF, USD/CAD, ",
        "AUD/USD, AUD/JPY, EUR/GBP, EUR/JPY, EUR/CHF, EUR/CAD, EUR/AUD), ",
        "and PAXG/USD tokenised gold. Source: Kraken quarterly OHLCVT ",
        "archive via scripts/fetch_kraken_ohlcvt.R (#436). ",
        "Crypto history from each pair's listing (BTC 2013-10); FX from ",
        "Kraken's fiat-fiat launch (2020-03/2020-06). Caveats: bars exist ",
        "only for periods with trades (hourly gaps are normal in thin ",
        "pairs); FX volume is retail crypto-exchange flow, NOT interbank — ",
        "fine for hourly/daily research, not microstructure. ",
        "Use hd_kraken_ohlcvt() to query."
      )
    )
  )
}

#' The Hyperliquid single-file tables, registered as `hl_<table>` (#863, #870)
#'
#' One row of `spec` per table of `HL_HIST_TABLES` (`scripts/hl_history_guard.R`,
#' the one home of that list), so there is one small helper instead of fourteen
#' hand-copied blocks. Each `schema` was read from the columns of the published
#' file on 2026-12-26, never guessed; the live schema test in
#' `test-remote-live.R` re-checks them. `expected_update_days` is 7 because
#' `.github/workflows/hl-weekly.yml` runs weekly (cron `23 3 * * 0`).
#'
#' `date_column` is the `when` column of `HL_HIST_TABLES` with two exceptions:
#' `hl_perp_funding` uses `time` (a timestamp) instead of `time_ms` (epoch
#' milliseconds), and `hl_perp_dexs` uses `fetched_at`, which every run
#' rewrites (`when` is NA there only because its minimum may move).
#' `hl_perp_markets` has only `source_fetched_at`, which is carried forward,
#' so its `date_column` stays `NA`; the age check judges it on the last
#' successful scheduled run of `hl-weekly.yml` alone.
#'
#' Day-partitioned Hyperliquid folders (`perp_ctx_5m`, `perp_l2_book`,
#' `perp_l2_book_runs`, `spot_trades`, `spot_trades_runs`, `perp_1m`,
#' `perp_5m`, `raw`, `books_raw`) are not registered: the registry's readers
#' take one file per dataset.
#'
#' @return Named list of dataset metadata
#' @noRd
hd_hl_datasets <- function() {
  candle_cols <- c("dex", "coin", "symbol", "instrument_type", "source", "open",
                   "high", "low", "close", "volume_base", "n_trades", "traded",
                   "close_time", "market_class", "is_delisted", "pair_name",
                   "base_token", "quote_token")
  daily_cols <- c("date", candle_cols)
  timed_cols <- c("time", candle_cols)
  perp_note <- paste(
    "Hyperliquid perpetuals are synthetic exposure with a funding rate,",
    "not ownership of the underlying asset."
  )
  spec <- list(
    perp_daily = list(
      schema = daily_cols, frequency = "daily", date_column = "date",
      description = "Hyperliquid perpetual daily OHLCV bars."),
    perp_hourly = list(
      schema = timed_cols, frequency = "hourly", date_column = "time",
      description = "Hyperliquid perpetual hourly OHLCV bars."),
    perp_15m = list(
      schema = timed_cols, frequency = "15min", date_column = "time",
      description = "Hyperliquid perpetual 15-minute OHLCV bars."),
    spot_daily = list(
      schema = daily_cols, frequency = "daily", date_column = "date",
      description = "Hyperliquid spot-market daily OHLCV bars."),
    spot_hourly = list(
      schema = timed_cols, frequency = "hourly", date_column = "time",
      description = "Hyperliquid spot-market hourly OHLCV bars."),
    spot_15m = list(
      schema = timed_cols, frequency = "15min", date_column = "time",
      description = "Hyperliquid spot-market 15-minute OHLCV bars."),
    perp_4h = list(
      schema = timed_cols, frequency = "4h", date_column = "time",
      description = "Hyperliquid perpetual 4-hour OHLCV bars."),
    spot_4h = list(
      schema = timed_cols, frequency = "4h", date_column = "time",
      description = "Hyperliquid spot-market 4-hour OHLCV bars."),
    perp_funding = list(
      schema = c("dex", "coin", "time_ms", "time", "funding_rate", "premium",
                 "interval_hours", "rate_per_hour", "offset_min", "offset_outlier"),
      frequency = "hourly", date_column = "time",
      description = paste("Hyperliquid perpetual funding-rate history, one row per",
                          "funding event. `time` is the timestamp; `time_ms` is the",
                          "same instant in epoch milliseconds (the upsert key).")),
    perp_funding_daily = list(
      schema = c("date", "dex", "coin", "funding_sum", "n_hours"),
      frequency = "daily", date_column = "date",
      description = "Hyperliquid perpetual funding summed per day."),
    perp_oi_snapshot = list(
      schema = c("fetched_at", "dex", "coin", "open_interest_base", "mark_px",
                 "symbol", "instrument_type", "source"),
      frequency = "snapshot", date_column = "fetched_at",
      description = "Hyperliquid perpetual open interest and mark price, one snapshot per weekly run."),
    perp_dexs = list(
      schema = c("dex", "full_name", "fetched_at"),
      frequency = "snapshot", date_column = "fetched_at",
      description = "Hyperliquid perpetual venues (dexs); `fetched_at` is rewritten on every run."),
    perp_markets = list(
      schema = c("dex", "coin", "long_name", "category", "asset_class",
                 "underlying", "class_source", "definition", "source_url",
                 "source_fetched_at", "is_delisted", "max_leverage"),
      frequency = "static", date_column = NA_character_,
      description = paste("Hyperliquid perpetual market reference: names, classes,",
                          "underlying and leverage. `source_fetched_at` is carried",
                          "forward, so no observation-date column is declared.")),
    perp_dex_params = list(
      schema = c("dex", "coin", "field", "value", "fetched_at"),
      frequency = "snapshot", date_column = "fetched_at",
      description = "Hyperliquid perpetual market parameters, a full set of rows added every weekly run.")
  )
  out <- lapply(names(spec), function(tb) {
    s <- spec[[tb]]
    list(
      url = hd_base_url(sprintf("hyperliquid/%s.parquet", tb)),
      schema = s$schema,
      frequency = s$frequency,
      expected_update_days = 7L,
      date_column = s$date_column,
      refresh_workflow = "hl-weekly.yml",
      description = if (startsWith(tb, "perp_")) paste(s$description, perp_note) else s$description
    )
  })
  stats::setNames(out, paste0("hl_", names(spec)))
}

#' List available tickers in a dataset
#'
#' Queries the remote Parquet file for distinct tickers.
#' Uses DuckDB httpfs — only fetches the ticker column.
#'
#' @param dataset Name of dataset (from `hd_datasets()`)
#' @return Character vector of tickers
#' @family discovery
#' @export
hd_tickers <- function(dataset = "equity_daily") {
  ds <- hd_datasets()[[dataset]]
  if (is.null(ds)) {
    cli::cli_abort("Unknown dataset: {dataset}. See {.fn hd_datasets}.")
  }
  # Guard against API-only datasets (e.g. alphavantage_daily, url=NA) and
  # non-HF datasets (e.g. jst_macrohistory, .dta URL with no ticker column).
  if (is.na(ds$url) || !grepl("hf://", ds$url, fixed = TRUE)) {
    cli::cli_abort(c(
      "{.val {dataset}} is not an HF parquet dataset and does not support {.fn hd_tickers}.",
      "i" = "Use the dedicated helper for this dataset (e.g. {.fn hd_alphavantage}, {.fn hd_jst})."
    ))
  }

  hd_read_parquet(hd_dataset_source(dataset)) |>
    dplyr::distinct(ticker) |>
    dplyr::arrange(ticker) |>
    dplyr::collect() |>
    dplyr::pull(ticker)
}

#' Macro series metadata registry
#'
#' Returns a tibble with metadata for every macro series in the dataset,
#' covering FRED series plus CBOE/ICE volatility indicators fetched directly.
#' Useful for filtering by category, frequency, source, or forward-looking
#' status before pulling data with [hd_fred()] or the CBOE fetch script.
#'
#' @return A tibble with columns:
#'   \describe{
#'     \item{series_id}{Series identifier (character)}
#'     \item{description}{Short series name (character)}
#'     \item{long_name}{Descriptive human-readable name (character)}
#'     \item{category}{One of "equity_index", "implied_vol", "interest_rate",
#'       "credit_spread", "inflation", "yield_curve", "commodity", "currency",
#'       "employment", "money_supply", "housing", "output",
#'       "implied_correlation", "implied_dispersion", "options_strategy",
#'       "variance_premium", "vol_strategy" (character)}
#'     \item{frequency}{One of "daily", "monthly", "quarterly" (character)}
#'     \item{forward_looking}{TRUE if the series reflects market expectations (logical)}
#'     \item{market_implied}{TRUE if derived from market prices (logical)}
#'     \item{start_year}{Approximate start year of the series (integer)}
#'     \item{source_detail}{Data provider detail, e.g. "CBOE", "ICE BofA" (character)}
#'     \item{source_type}{Where data is fetched from: "fred", "cboe", or "yahoo" (character)}
#'     \item{implied_from}{Underlying market the indicator is derived from, or
#'       \code{NA_character_} for non-implied series (character)}
#'     \item{liquidity}{Market liquidity of the underlying: "high", "medium",
#'       or "low" (character)}
#'   }
#' @family discovery
#' @export
hd_macro_registry <- function() {
  tibble::tribble(
    ~series_id,          ~description,                              ~long_name,                                            ~category,       ~frequency,  ~forward_looking, ~market_implied, ~start_year, ~source_detail,        ~source_type, ~implied_from,                        ~liquidity,
    # ---- Equity index ----
    "SP500",             "S&P 500 Index",                           "S&P 500 Stock Market Index",                          "equity_index",  "daily",     FALSE,            FALSE,           1957L,       "Standard & Poor's",   "fred",        NA_character_,                        "high",
    # ---- Implied vol: existing FRED series ----
    "VIXCLS",            "CBOE VIX (30-day implied vol)",           "30-Day Expected Volatility (S&P 500 Options)",        "implied_vol",   "daily",     TRUE,             TRUE,            1990L,       "CBOE",                "fred",        "S&P 500 options",                    "high",
    "VXVCLS",            "CBOE VXV (93-day implied vol)",           "93-Day Expected Volatility (S&P 500 Options)",        "implied_vol",   "daily",     TRUE,             TRUE,            2007L,       "CBOE",                "fred",        "S&P 500 options",                    "high",
    "OVXCLS",            "CBOE OVX (crude oil implied vol)",        "Crude Oil Expected Volatility (USO Options)",         "implied_vol",   "daily",     TRUE,             TRUE,            2007L,       "CBOE",                "fred",        "USO crude oil options",              "medium",
    "GVZCLS",            "CBOE GVZ (gold implied vol)",             "Gold Expected Volatility (GLD Options)",              "implied_vol",   "daily",     TRUE,             TRUE,            2008L,       "CBOE",                "fred",        "GLD gold options",                   "medium",
    "EVZCLS",            "CBOE EVZ (EUR/USD implied vol)",          "EUR/USD Expected Volatility (FXE Options)",           "implied_vol",   "daily",     TRUE,             TRUE,            2007L,       "CBOE",                "fred",        "FXE EUR/USD options",                "medium",
    # ---- Interest rates ----
    "DGS2",              "2-Year Treasury Yield",                   "2-Year US Treasury Yield",                            "interest_rate", "daily",     FALSE,            FALSE,           1976L,       "US Treasury",         "fred",        NA_character_,                        "high",
    "DGS10",             "10-Year Treasury Yield",                  "10-Year US Treasury Yield",                           "interest_rate", "daily",     FALSE,            FALSE,           1962L,       "US Treasury",         "fred",        NA_character_,                        "high",
    "DGS30",             "30-Year Treasury Yield",                  "30-Year US Treasury Yield",                           "interest_rate", "daily",     FALSE,            FALSE,           1977L,       "US Treasury",         "fred",        NA_character_,                        "high",
    "DFF",               "Federal Funds Rate (daily)",              "Federal Funds Rate (Daily)",                          "interest_rate", "daily",     FALSE,            FALSE,           1954L,       "Federal Reserve",     "fred",        NA_character_,                        "high",
    "FEDFUNDS",          "Effective Federal Funds Rate",            "Effective Federal Funds Rate (Monthly)",              "interest_rate", "monthly",   FALSE,            FALSE,           1954L,       "Federal Reserve",     "fred",        NA_character_,                        "high",
    # ---- Credit spreads ----
    "BAMLH0A0HYM2",      "ICE BofA US High Yield OAS",             "US High Yield Bond Spread (All Ratings)",             "credit_spread", "daily",     TRUE,             TRUE,            1996L,       "ICE BofA",            "fred",        "corporate bond vs Treasury spread",  "high",
    "BAMLC0A4CBBB",      "ICE BofA BBB Corporate OAS",             "US Investment Grade Bond Spread (BBB)",               "credit_spread", "daily",     TRUE,             TRUE,            1996L,       "ICE BofA",            "fred",        "corporate bond vs Treasury spread",  "medium",
    "BAMLH0A2HYB",       "ICE BofA BB High Yield OAS",             "US High Yield Bond Spread (BB Rating)",               "credit_spread", "daily",     TRUE,             TRUE,            1996L,       "ICE BofA",            "fred",        "corporate bond vs Treasury spread",  "medium",
    # ---- Yield curve ----
    "T10Y2Y",            "10Y-2Y Treasury Spread",                  "Yield Curve Slope (10Y minus 2Y Treasury)",           "yield_curve",   "daily",     TRUE,             TRUE,            1976L,       "US Treasury",         "fred",        "Treasury term structure",            "high",
    "T10Y3M",            "10Y-3M Treasury Spread",                  "Yield Curve Slope (10Y minus 3M Treasury)",           "yield_curve",   "daily",     TRUE,             TRUE,            1982L,       "US Treasury",         "fred",        "Treasury term structure",            "high",
    "DGS20",             "20Y Treasury Constant Maturity Yield",    "20-year Treasury yield (constant maturity, daily)",   "yield_curve",   "daily",     TRUE,             TRUE,            1993L,       "US Treasury",         "fred",        "Treasury term structure; NA 1987-02-19 to 1993-09-30 (series discontinued and reactivated)", "high",
    # ---- Inflation ----
    "T10YIE",            "10-Year Breakeven Inflation",             "10-Year Market-Implied Inflation Rate",               "inflation",     "daily",     TRUE,             TRUE,            2003L,       "TIPS-nominal spread", "fred",        "TIPS vs nominal Treasury spread",    "high",
    "T5YIE",             "5-Year Breakeven Inflation",              "5-Year Market-Implied Inflation Rate",                "inflation",     "daily",     TRUE,             TRUE,            2003L,       "TIPS-nominal spread", "fred",        "TIPS vs nominal Treasury spread",    "high",
    "T5YIFR",            "5Y-5Y Forward Inflation Expectation",     "5-to-10-Year Forward Inflation Expectation",          "inflation",     "daily",     TRUE,             TRUE,            2003L,       "TIPS-nominal spread", "fred",        "TIPS vs nominal Treasury spread",    "high",
    "GDP",               "Gross Domestic Product",                  "US Gross Domestic Product",                           "output",        "quarterly", FALSE,            FALSE,           1947L,       "BEA",                 "fred",        NA_character_,                        "low",
    "UNRATE",            "Unemployment Rate",                       "US Unemployment Rate",                                "employment",    "monthly",   FALSE,            FALSE,           1948L,       "BLS",                 "fred",        NA_character_,                        "low",
    "CPIAUCSL",          "Consumer Price Index",                    "Consumer Price Index (All Urban Consumers)",          "inflation",     "monthly",   FALSE,            FALSE,           1947L,       "BLS",                 "fred",        NA_character_,                        "low",
    "PCEPI",             "PCE Price Index",                         "Personal Consumption Expenditures Price Index",       "inflation",     "monthly",   FALSE,            FALSE,           1959L,       "BEA",                 "fred",        NA_character_,                        "low",
    # ---- Commodities ----
    "DCOILWTICO",        "WTI Crude Oil Spot",                      "WTI Crude Oil Spot Price",                            "commodity",     "daily",     FALSE,            FALSE,           1986L,       "EIA",                 "fred",        NA_character_,                        "medium",
    # ---- Currency ----
    "DTWEXBGS",          "Trade-Weighted USD Index",                "Trade-Weighted US Dollar Index",                      "currency",      "daily",     FALSE,            FALSE,           2006L,       "Federal Reserve",     "fred",        NA_character_,                        "medium",
    "DEXUSEU",           "USD per EUR (daily)",                     "U.S. Dollars to Euro Spot Exchange Rate (Daily)",     "currency",      "daily",     FALSE,            FALSE,           1999L,       "Federal Reserve H.10","fred",        "post-EUR-inception leg of the 1970-present EUR/USD chain (pair with DEXGEUS pre-1999)", "high",
    "DEXGEUS",           "DM per USD (daily, legacy)",              "German Marks to U.S. Dollar Exchange Rate (Daily)",   "currency",      "daily",     FALSE,            FALSE,           1971L,       "Federal Reserve H.10","fred",        "pre-1999 leg of EUR/USD chain; series discontinued 1998-12-31, splice to DEXUSEU at 1.95583 DEM/EUR", "high",
    # ---- Housing / money ----
    "CSUSHPISA",         "Case-Shiller Home Price Index",           "S&P/Case-Shiller Home Price Index",                   "housing",       "monthly",   FALSE,            FALSE,           1987L,       "S&P/Case-Shiller",    "fred",        NA_character_,                        "low",
    "M2SL",              "M2 Money Supply",                         "M2 Money Supply",                                     "money_supply",  "monthly",   FALSE,            FALSE,           1959L,       "Federal Reserve",     "fred",        NA_character_,                        "low",
    # ---- CBOE term structure (fetched via fetch_cboe_vol.R) ----
    "VIX9D",             "CBOE VIX9D (9-day implied vol)",          "9-Day Expected Volatility (S&P 500 Options)",         "implied_vol",   "daily",     TRUE,             TRUE,            2011L,       "CBOE",                "cboe",        "S&P 500 options",                    "high",
    "VIX3M",             "CBOE VIX3M (3-month implied vol)",        "3-Month Expected Volatility (S&P 500 Options)",       "implied_vol",   "daily",     TRUE,             TRUE,            2009L,       "CBOE",                "cboe",        "S&P 500 options",                    "high",
    "VIX6M",             "CBOE VIX6M (6-month implied vol)",        "6-Month Expected Volatility (S&P 500 Options)",       "implied_vol",   "daily",     TRUE,             TRUE,            2008L,       "CBOE",                "cboe",        "S&P 500 options",                    "high",
    "VIX1Y",             "CBOE VIX1Y (1-year implied vol)",         "1-Year Expected Volatility (S&P 500 Options)",        "implied_vol",   "daily",     TRUE,             TRUE,            2007L,       "CBOE",                "cboe",        "S&P 500 options",                    "high",
    "SKEW",              "CBOE SKEW (tail risk)",                   "Tail Risk Index (S&P 500 OTM Put Skew)",              "implied_vol",   "daily",     TRUE,             TRUE,            1990L,       "CBOE",                "cboe",        "S&P 500 OTM put options",            "high",
    "MOVE",              "ICE BofA MOVE (bond vol)",                "Bond Market Volatility (Treasury Options)",           "implied_vol",          "daily",     TRUE,             TRUE,            2002L,       "ICE BofA",            "yahoo",       "Treasury options (swaptions)",                     "medium",
    # ---- CBOE VIX term structure extras (fetched via fetch_cboe_vol.R) ----
    "VIX1D",             "CBOE 1-Day VIX",                          "Overnight Expected Volatility (S&P 500 Options)",     "implied_vol",          "daily",     TRUE,             TRUE,            2022L,       "CBOE",                "cboe",        "S&P 500 options",                                  "high",
    "VVIX",              "CBOE VIX of VIX",                         "Volatility of Volatility (VIX Options)",              "implied_vol",          "daily",     TRUE,             TRUE,            2006L,       "CBOE",                "cboe",        "VIX options",                                      "high",
    # ---- CBOE equity index vol ----
    "VXN",               "CBOE Nasdaq-100 VIX",                     "Nasdaq-100 Expected Volatility (NDX Options)",        "implied_vol",          "daily",     TRUE,             TRUE,            2009L,       "CBOE",                "cboe",        "Nasdaq-100 options",                               "high",
    "VXD",               "CBOE DJIA VIX",                           "Dow Jones Expected Volatility (DJX Options)",         "implied_vol",          "daily",     TRUE,             TRUE,            2009L,       "CBOE",                "cboe",        "DJIA options",                                     "high",
    "RVX",               "CBOE Russell 2000 VIX",                   "Russell 2000 Expected Volatility (RUT Options)",      "implied_vol",          "daily",     TRUE,             TRUE,            2009L,       "CBOE",                "cboe",        "Russell 2000 options",                             "high",
    # ---- CBOE international / ETF vol ----
    "VXEEM",             "CBOE EM ETF VIX",                         "Emerging Markets Expected Volatility (EEM Options)",  "implied_vol",          "daily",     TRUE,             TRUE,            2011L,       "CBOE",                "cboe",        "EEM options",                                      "medium",
    "VXEWZ",             "CBOE Brazil ETF VIX",                     "Brazil Expected Volatility (EWZ Options)",            "implied_vol",          "daily",     TRUE,             TRUE,            2011L,       "CBOE",                "cboe",        "EWZ options",                                      "medium",
    "VXFXI",             "CBOE China ETF VIX",                      "China Expected Volatility (FXI Options)",             "implied_vol",          "daily",     TRUE,             TRUE,            2011L,       "CBOE",                "cboe",        "FXI options",                                      "medium",
    "VXEFA",             "CBOE EAFE ETF VIX",                       "Developed ex-US Expected Volatility (EFA Options)",   "implied_vol",          "daily",     TRUE,             TRUE,            2008L,       "CBOE",                "cboe",        "EFA options",                                      "medium",
    # ---- CBOE single-stock vol ----
    "VXAPL",             "CBOE Apple VIX",                          "Apple Expected Volatility (AAPL Options)",            "implied_vol",          "daily",     TRUE,             TRUE,            2011L,       "CBOE",                "cboe",        "AAPL options",                                     "high",
    "VXAZN",             "CBOE Amazon VIX",                         "Amazon Expected Volatility (AMZN Options)",           "implied_vol",          "daily",     TRUE,             TRUE,            2011L,       "CBOE",                "cboe",        "AMZN options",                                     "high",
    "VXGOG",             "CBOE Google VIX",                         "Alphabet Expected Volatility (GOOG Options)",         "implied_vol",          "daily",     TRUE,             TRUE,            2011L,       "CBOE",                "cboe",        "GOOG options",                                     "high",
    "VXGS",              "CBOE Goldman Sachs VIX",                  "Goldman Sachs Expected Volatility (GS Options)",      "implied_vol",          "daily",     TRUE,             TRUE,            2011L,       "CBOE",                "cboe",        "GS options",                                       "medium",
    "VXIBM",             "CBOE IBM VIX",                            "IBM Expected Volatility (IBM Options)",               "implied_vol",          "daily",     TRUE,             TRUE,            2011L,       "CBOE",                "cboe",        "IBM options",                                      "medium",
    # ---- CBOE commodity vol (OVX/GVZ CBOE CDN; OVXCLS/GVZCLS are FRED equivalents) ----
    "OVX",               "CBOE OVX (crude oil implied vol, CDN)",   "Crude Oil Expected Volatility (USO Options, CBOE CDN)","implied_vol",         "daily",     TRUE,             TRUE,            2007L,       "CBOE",                "cboe",        "USO crude oil options",                            "medium",
    "GVZ",               "CBOE GVZ (gold implied vol, CDN)",        "Gold Expected Volatility (GLD Options, CBOE CDN)",    "implied_vol",          "daily",     TRUE,             TRUE,            2008L,       "CBOE",                "cboe",        "GLD gold options",                                 "medium",
    "VXSLV",             "CBOE Silver ETF VIX",                     "Silver Expected Volatility (SLV Options)",            "implied_vol",          "daily",     TRUE,             TRUE,            2011L,       "CBOE",                "cboe",        "SLV options",                                      "medium",
    "VXGDX",             "CBOE Gold Miners ETF VIX",                "Gold Miners Expected Volatility (GDX Options)",       "implied_vol",          "daily",     TRUE,             TRUE,            2011L,       "CBOE",                "cboe",        "GDX options",                                      "medium",
    # ---- CBOE bond vol ----
    "VXTLT",             "CBOE Treasury Bond ETF VIX",              "Long Treasury Expected Volatility (TLT Options)",     "implied_vol",          "daily",     TRUE,             TRUE,            2004L,       "CBOE",                "cboe",        "TLT options",                                      "high",
    # ---- CBOE implied correlation ----
    "COR1M",             "CBOE 1-Month Implied Correlation",        "1-Month S&P 500 Pairwise Implied Correlation",        "implied_correlation",  "daily",     TRUE,             TRUE,            2006L,       "CBOE",                "cboe",        "S&P 500 index vs component options",               "high",
    "COR3M",             "CBOE 3-Month Implied Correlation",        "3-Month S&P 500 Pairwise Implied Correlation",        "implied_correlation",  "daily",     TRUE,             TRUE,            2006L,       "CBOE",                "cboe",        "S&P 500 index vs component options",               "high",
    "COR6M",             "CBOE 6-Month Implied Correlation",        "6-Month S&P 500 Pairwise Implied Correlation",        "implied_correlation",  "daily",     TRUE,             TRUE,            2006L,       "CBOE",                "cboe",        "S&P 500 index vs component options",               "high",
    "COR1Y",             "CBOE 1-Year Implied Correlation",         "1-Year S&P 500 Pairwise Implied Correlation",         "implied_correlation",  "daily",     TRUE,             TRUE,            2006L,       "CBOE",                "cboe",        "S&P 500 index vs component options",               "high",
    # ---- CBOE implied dispersion ----
    "DSPX",              "CBOE S&P 500 Dispersion Index",           "S&P 500 Implied Dispersion (Component vs Index Vol Gap)", "implied_dispersion", "daily",   TRUE,             TRUE,            2014L,       "CBOE",                "cboe",        "S&P 500 index vs component options",               "high",
    # ---- CBOE options strategy benchmarks (realised returns, NOT forward-looking) ----
    "BXM",               "CBOE BuyWrite Monthly: sell ATM SPX call monthly, hold underlying, roll at expiry", "S&P 500 Covered Call Strategy Return (Monthly ATM)",  "options_strategy",     "daily",     FALSE,            FALSE,           2002L,       "CBOE",                "cboe",        NA_character_,                                      "high",
    "BXY",               "CBOE 2% OTM BuyWrite: sell 2% OTM SPX call, less premium but lower cap risk", "S&P 500 Covered Call Strategy Return (2% OTM)",       "options_strategy",     "daily",     FALSE,            FALSE,           1988L,       "CBOE",                "cboe",        NA_character_,                                      "high",
    "BXMD",              "CBOE 30-Delta BuyWrite: sell 30-delta SPX call (further OTM), highest upside retention", "S&P 500 Covered Call Strategy Return (30-Delta)",     "options_strategy",     "daily",     FALSE,            FALSE,           1986L,       "CBOE",                "cboe",        NA_character_,                                      "high",
    "BXMC",              "CBOE Midpoint BuyWrite: sell SPX call at bid/ask midpoint strike", "S&P 500 Covered Call Strategy Return (Midpoint)",     "options_strategy",     "daily",     FALSE,            FALSE,           1990L,       "CBOE",                "cboe",        NA_character_,                                      "high",
    "BXMW",              "CBOE Weekly BuyWrite: sell ATM SPX call weekly, higher premium capture from faster rolls", "S&P 500 Weekly Covered Call Strategy Return",         "options_strategy",     "daily",     FALSE,            FALSE,           2012L,       "CBOE",                "cboe",        NA_character_,                                      "high",
    "PUT",               "CBOE PutWrite Monthly: sell ATM SPX put monthly, hold T-bills as collateral", "S&P 500 Cash-Secured Put Strategy Return (Monthly)",  "options_strategy",     "daily",     FALSE,            FALSE,           1991L,       "CBOE",                "cboe",        NA_character_,                                      "high",
    "WPUT",              "CBOE Weekly PutWrite: sell ATM SPX put weekly, faster premium capture", "S&P 500 Weekly Put Write Strategy Return",            "options_strategy",     "daily",     FALSE,            FALSE,           2006L,       "CBOE",                "cboe",        NA_character_,                                      "high",
    "PPUT",              "CBOE Protective Put: long SPX + buy 5% OTM put for tail protection", "S&P 500 with 5% OTM Put Protection Return",           "options_strategy",     "daily",     FALSE,            FALSE,           1986L,       "CBOE",                "cboe",        NA_character_,                                      "high",
    "CLL",               "CBOE 95-110 Collar: long SPX + buy 95% put + sell 110% call, capped upside/downside", "S&P 500 Collar Strategy Return (95% Put / 110% Call)","options_strategy",     "daily",     FALSE,            FALSE,           2008L,       "CBOE",                "cboe",        NA_character_,                                      "high",
    "CLLZ",              "CBOE Zero-Cost Collar: long SPX + collar where put premium equals call premium received", "S&P 500 Zero-Premium Collar Strategy Return",         "options_strategy",     "daily",     FALSE,            FALSE,           1986L,       "CBOE",                "cboe",        NA_character_,                                      "high",
    "BFLY",              "CBOE Iron Butterfly: short ATM straddle + long OTM strangle wings, profits from low vol", "S&P 500 Iron Butterfly Strategy Return",              "options_strategy",     "daily",     FALSE,            FALSE,           1986L,       "CBOE",                "cboe",        NA_character_,                                      "high",
    "CNDR",              "CBOE Iron Condor: short OTM strangle + long further OTM wings, profits from range-bound", "S&P 500 Iron Condor Strategy Return",                 "options_strategy",     "daily",     FALSE,            FALSE,           1986L,       "CBOE",                "cboe",        NA_character_,                                      "high",
    # ---- CBOE variance risk premium (forward-looking: implied minus realised spread) ----
    "VPD",               "CBOE Variance Premium Demand Index",      "Variance Risk Premium (Implied minus Realized Vol)",  "variance_premium",     "daily",     TRUE,             TRUE,            2007L,       "CBOE",                "cboe",        "S&P 500 options vs realized",                      "high",
    "VPN",               "CBOE Variance Premium Net Index",         "Net Variance Premium (Options Buyer/Seller P&L)",     "variance_premium",     "daily",     TRUE,             TRUE,            2008L,       "CBOE",                "cboe",        "S&P 500 options vs realized",                      "high",
    # ---- CBOE vol strategy (realised strategy returns, NOT forward-looking) ----
    "LOVOL",             "CBOE Long Vol: systematic long front-month VIX futures, profits from vol spikes", "Systematic Long VIX Futures Strategy Return",         "vol_strategy",         "daily",     FALSE,            FALSE,           2006L,       "CBOE",                "cboe",        NA_character_,                                      "medium",
    "SHORTVOL",          "CBOE Short Vol: systematic short front-month VIX futures, profits from contango carry", "Systematic Short VIX Futures Strategy Return",        "vol_strategy",         "daily",     FALSE,            FALSE,           2005L,       "CBOE",                "cboe",        NA_character_,                                      "medium",
    # ---- International implied vol indices ----
    "VSTOXX",            "Eurex VSTOXX: 30-day Euro Stoxx 50 implied vol from Eurex options",    "Euro Stoxx 50 Expected Volatility (Eurex Options)",   "implied_vol",          "daily",     TRUE,             TRUE,            1999L,       "Eurex/STOXX",         "stoxx",       "Euro Stoxx 50 options",                            "high",
    "VDAX",              "Eurex VDAX-NEW: 30-day DAX implied vol from Eurex options",            "DAX Expected Volatility (Eurex Options)",              "implied_vol",          "daily",     TRUE,             TRUE,            1992L,       "Eurex/STOXX",         "stoxx",       "DAX options",                                      "high",
    "VCAC",              "Euronext VCAC: 30-day CAC 40 implied vol",                             "CAC 40 Expected Volatility (Euronext Options)",        "implied_vol",          "daily",     TRUE,             TRUE,            2008L,       "Euronext",            "investing_com","CAC 40 options",                                   "medium",
    "VFTSE",             "LSEG VFTSE: 30-day FTSE 100 implied vol from LSE options",             "FTSE 100 Expected Volatility (LSE Options)",           "implied_vol",          "daily",     TRUE,             TRUE,            2000L,       "LSEG",                "lseg",        "FTSE 100 options",                                 "high",
    "VHSI",              "HKEX VHSI: 30-day Hang Seng implied vol",                              "Hang Seng Expected Volatility (HKEX Options)",        "implied_vol",          "daily",     TRUE,             TRUE,            2003L,       "HKEX",                "yahoo",       "Hang Seng options",                                "medium",
    "NKV1",              "JPX Nikkei 225 VI: 30-day Nikkei implied vol from Osaka Exchange options", "Nikkei 225 Expected Volatility (OSE Options)",     "implied_vol",          "daily",     TRUE,             TRUE,            2018L,       "JPX/Osaka",           "yahoo",       "Nikkei 225 options",                               "medium",
    "AXVI",              "S&P/ASX 200 VIX: 30-day ASX 200 implied vol",                          "S&P/ASX 200 Expected Volatility (ASX Options)",       "implied_vol",          "daily",     TRUE,             TRUE,            2008L,       "ASX/S&P",             "yahoo",       "ASX 200 options",                                  "medium",
    "INDIAVIX",          "NSE India VIX: 30-day NIFTY 50 implied vol (CBOE methodology)",        "NIFTY 50 Expected Volatility (NSE Options)",           "implied_vol",          "daily",     TRUE,             TRUE,            2008L,       "NSE India",           "yahoo",       "NIFTY 50 options",                                 "medium"
  )
}

#' List forward-looking macro series
#'
#' Returns the subset of `hd_macro_registry()` where `forward_looking == TRUE`.
#'
#' @return Tibble of forward-looking macro series metadata
#' @family discovery
#' @export
hd_macro_forward <- function() {
  hd_macro_registry() |> dplyr::filter(forward_looking)
}

#' Construct HF dataset URL using DuckDB's native `hf://` protocol
#'
#' DuckDB 0.10+ understands `hf://datasets/...` URLs, and they are 34% faster
#' than `resolve/main/` URLs. The protocol is served by the httpfs extension,
#' which a fresh machine must install first: a clean CI runner failed every
#' `hf://` read with 'Extension "httpfs" not found ... Install it first using
#' "INSTALL httpfs"' (run 52810402149 of dashboard-freshness.yml). The earlier
#' wording here, "no httpfs extension needed", was wrong.
#'
#' @param filename Parquet filename
#' @return `hf://datasets/{repo}/{filename}` URL
#' @noRd
hd_base_url <- function(filename) {
  repo <- Sys.getenv("HD_HF_REPO", unset = "JohnGavin/finance-data")
  sprintf("hf://datasets/%s/%s", repo, filename)
}

#' Resolve the read location for a dataset (test-only sample-data seam)
#'
#' Centralises the `local` vs remote `ds$url` branch that every accessor in
#' `R/query.R`, `R/registry.R`, and `R/ranked.R` used to repeat inline, and
#' adds a TEST-ONLY override: when the environment variable
#' `HD_USE_SAMPLE_DATA` is set (non-empty), returns the path to the bundled
#' sample Parquet fixture instead ([hd_sample_path()]) so the package test
#' suite can run hermetically against committed fixtures rather than the
#' live `hf://` endpoint (issue #580 Phase 2).
#'
#' `HD_USE_SAMPLE_DATA` is a test-only seam — production behaviour with the
#' env var unset is byte-for-byte identical to before this function existed:
#' `local` cache path when `local = TRUE`, `ds$url` otherwise. There is
#' deliberately no automatic online/offline fallback here (that would change
#' production behaviour); see [hd_is_online()] if such a fallback is ever
#' wanted, and add it explicitly.
#'
#' @param dataset Dataset name from [hd_datasets()] (e.g. `"equity_daily"`).
#' @param local If `TRUE`, resolve to the local cache path
#'   (`file.path(hd_cache_path(), paste0(dataset, ".parquet"))`) instead of
#'   the registry's remote `ds$url`. Ignored when `HD_USE_SAMPLE_DATA` is set.
#' @return Character scalar: a file path or `hf://` URL.
#' @keywords internal
#' @noRd
hd_dataset_source <- function(dataset, local = FALSE) {
  if (nzchar(Sys.getenv("HD_USE_SAMPLE_DATA"))) {
    return(hd_sample_path(dataset))
  }
  if (local) {
    file.path(hd_cache_path(), paste0(dataset, ".parquet"))
  } else {
    hd_datasets()[[dataset]]$url
  }
}
