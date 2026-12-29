# hd_jumps warns, with a class, when the file has non-positive prices

    Code
      invisible(hd_jumps(threshold = 0.4))
    Condition
      Warning:
      ! "equity_daily" holds 4 prices at or below zero in 2 tickers.
      i Returns next to them are undefined and are skipped, so no jump is reported there.
      i See the n_nonpositive column of `hd_quality()` for the count per ticker.

# hd_jumps and hd_quality give a clear error when the price column is missing

    Code
      hd_quality("equity_daily")
    Condition
      Error in `hd_quality()`:
      x "equity_daily" has no "adjusted_close" column to audit.
      i Columns present: "date", "ticker", and "price".

