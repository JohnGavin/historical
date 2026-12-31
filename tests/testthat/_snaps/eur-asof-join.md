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

