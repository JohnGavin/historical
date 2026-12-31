# the venue home and the age cap are fixed in one place

    Code
      args(eur_daily_from_prices)
    Output
      function (prices, regime_daily, tickers, labels, us_tickers = EUR_US_FUND_TICKERS, 
          max_age_days = EUR_REGIME_MAX_AGE_DAYS, key_rule = c("position_date", 
              "return_date")) 
      NULL

# a return day whose key is after the last regime date is dropped and counted

    Code
      as.data.frame(rep)
    Output
        ticker listing n_returns n_kept n_dropped_before_start n_dropped_end
      1    EUR  Europe         7      3                      0             4
      2    USF      US         0      0                      0             0
        n_dropped_stale n_lookahead
      1               0           0
      2               0          NA

# a regime table with a repeated date or no rows aborts

    Code
      run(p, rg)
    Condition
      Error in `eur_daily_from_prices()`:
      x The regime table must have at least one row and one row per date.
      i The as-of join would pair a day with a wrong or repeated row.

# the report line says what was dropped and why

    Code
      cat(eur_join_report_message(rep), sep = "\n")
    Output
      EXSA.DE (Europe-listed): 100 return days, 80 kept; dropped 0 before the first regime date, 18 after the regime end, 2 on a regime row older than the cap; look-ahead days: 0.
      FEZ (US-listed): 90 return days, 85 kept; dropped 0 before the first regime date, 5 after the regime end, 0 on a regime row older than the cap; look-ahead days: not applicable.

