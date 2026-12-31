# a missing fund aborts rather than counting against an empty US calendar

    Code
      eur_exsa_non_us_days(px, regime_end, as.Date("2020-01-01"), as.Date(
        "2020-01-05"))
    Condition
      Error in `eur_exsa_non_us_days()`:
      x Cannot build the US calendar: no rows for "VGK".
      i Counting against an incomplete calendar would give a wrong count.

# on the committed file: the measured count and the report message

    Code
      cat(eur_exsa_non_us_days_message(r), "\n")
    Output
      EXSA.DE return days on no US fund date: 121 on or before 2026-04-10, 27 inside 2020-01-02..2023-12-29. 

