# script appends two critiques on the newest results row, then exits 1

    Code
      cat(f976, "\n")
    Output
      UNIVERSE MISMATCH: OLMAR-1 declared 30 tickers but tested 20. The ten sector SPDRs (XLF XLE XLV XLK XLI XLP XLU XLB XLY XLRE) were declared and never tested: data/dist/equity_daily.parquet holds 0 rows for each, so hd_ohlcv() returned nothing and olmar_prices dropped them without a warning. Verdict: data-source gap, not a deliberate cut and not short history. The 2 OLMAR results rows are append-only and unchanged; every one of them was computed on the 20 tickers SPY QQQ IWM DIA AAPL MSFT GOOGL AMZN META JPM BAC GS JNJ PFE UNH XOM CVX HD WMT PG. Any earlier text that says 30 tickers is wrong for these results. The declared universe now equals the 20 tested (PR #1021) and gate S48 fails when they differ. A run with the ten added must be logged as a new implementation row, not a re-tune. Ticker facts are QUOTED from a read on 2026-11-03, not recomputed by this script. Details: docs/olmar-universe-findings-976-977.md. Tracked in [#976](https://github.com/JohnGavin/historical/issues/976). This row is not a verdict on the strategy. 

---

    Code
      cat(f977, "\n")
    Output
      SURVIVORSHIP: probably biased upward, size unknown. The 20-ticker list was written on 2026-05-23, after the whole 2010-2026 test window, mostly from today's mega-caps (16 of 20 are current large US stocks). The only price source, equity_daily, records no delistings. 19 of 20 tickers have a first bar before 2010-01-04, so they existed then (existence, not liquidity); META starts 2012-05-18 and enters mid-sample. The four index ETFs (SPY QQQ IWM DIA) are not selected by survivorship. The magnitude cannot be told without 2010 point-in-time constituents or market caps plus delisting records, which are not in the repo (#150); the literature figure of +1 to +3 pp/year CAGR is not quantified for this list. The equal-weight comparison on the same 20 shares the bias, so it is less affected than the absolute Sharpe. The 2 OLMAR results rows are append-only and unchanged. First-bar dates are QUOTED from a read on 2026-11-03, not recomputed by this script. Details: docs/olmar-universe-findings-976-977.md. Tracked in [#977](https://github.com/JohnGavin/historical/issues/977). This row is not a verdict on the strategy. 

# script exits 3 and writes nothing when the OLMAR lineage is absent

    Code
      cat(grep("^seed_olmar", r$out, value = TRUE), sep = "\n")
    Output
      seed_olmar_universe_critique: INDETERMINATE - no OLMAR-1 hypothesis row found 

