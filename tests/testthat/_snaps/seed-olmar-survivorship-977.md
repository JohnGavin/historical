# appends exactly one survivorship-bias critique, then does nothing

    Code
      cat(gsub("[0-9]+(\\.[0-9]+)?", "<n>", after$finding), "\n")
    Output
      SURVIVORSHIP SIZE ESTIMATE. Universe is a <n> list of current mega-caps tested over <n>-<n>; equity_daily has no delistings and <n> of <n> S&P <n> members as of <n>-<n>-<n> are absent from it. Against <n> random same-size universes of <n> members present in the data, OLMAR-<n> Sharpe <n> is at percentile <n> (median <n>) and equal-weight Sharpe <n> at percentile <n> (median <n>). Hindsight inflates the absolute Sharpe by about +<n> to +<n> (OLMAR-<n>) and +<n> to +<n> (equal-weight); it does not explain OLMAR-<n>'s gap to equal-weight (-<n> vs random median -<n>). The delta is a floor: failed names cannot be tested on this data. Liquidity-ranked alternative: OLMAR-<n> Sharpe <n>, equal-weight <n>. The <n> OLMAR full-period results rows are append-only and unchanged. Script: scripts/olmar_survivorship_<n>.R; details: docs/olmar-universe-findings-<n>-<n>.md. Tracked in [#<n>](https://github.com/JohnGavin/historical/issues/<n>). This row is not a verdict on the strategy. 

# exits 3 and writes nothing when the OLMAR lineage is absent

    Code
      cat(grep("^seed_olmar|nothing was written", r$out, value = TRUE), sep = "\n")
    Output
      seed_olmar_survivorship_977: INDETERMINATE - no OLMAR-1 hypothesis row found 
        nothing was written

