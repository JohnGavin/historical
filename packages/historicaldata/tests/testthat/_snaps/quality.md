# hd_jumps warns, with a class, when the file has non-positive prices

    Code
      hd_jumps(threshold = 0.4)
    Condition
      Warning:
      ! "equity_daily" holds 4 prices at or below zero in 2 tickers.
      i Returns next to them are undefined and are skipped, so no jump is reported there.
      i See the n_nonpositive column of `hd_quality()` for the count per ticker.
    Output
      # A tibble: 3 x 6
        ticker date       prev_close close log_ret pct_change
        <chr>  <date>          <dbl> <dbl>   <dbl>      <dbl>
      1 NEG    2024-01-04          4     8   0.693        100
      2 POS    2024-01-02          1     2   0.693        100
      3 POS    2024-01-03          2     3   0.406         50

# hd_jumps and hd_quality give a clear error when the price column is missing

    Code
      hd_quality("equity_daily")
    Condition
      Error in `hd_quality()`:
      x "equity_daily" has no "adjusted_close" column to audit.
      i Columns present: "date", "ticker", and "price".

