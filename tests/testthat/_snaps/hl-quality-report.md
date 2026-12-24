# a label outside HLQ_CHECKS aborts, and every label of the report is listed

    Code
      hlq_check_id("Q99 unknown check")
    Condition
      Error in `hlq_check_id()`:
      x "Q99 unknown check" is not a check label of HLQ_CHECKS
      i Known labels: "Q1 gaps", "Q2 duplicates", "Q3 bar consistency", "missing values", "future-dated bars", "gate verdict", "Q4 grains agree", "Q5 stale prices", "Q6 zero-volume bars", "Q7 peg outliers", "Q8 trades vs bars", "Q9 freshness", "Q9 pair age", "Q10 pre-listing bars", and "exempted untraded bars"

# the Q9 pair age entry follows the rows AFTER the exchange's last bar was applied

    Code
      print(data.frame(case = c("delisted", "quiet", "behind", "not asked"), status = c(
        delisted$status, quiet$status, behind$status, unasked$status), reason = c(
        delisted$reason, quiet$reason, behind$reason, unasked$reason)), row.names = FALSE)
    Output
            case        status                     reason
        delisted          PASS                           
           quiet          PASS                           
          behind          FAIL    1 of 2 market(s) failed
       not asked INDETERMINATE 1 of 2 market(s) undecided

# the results of a clean report: one entry per check and scope, with its status

    Code
      print(tab, row.names = FALSE)
    Output
       check_id          scope        status
            Q10     perp_daily          PASS
             Q1     perp_daily          PASS
             Q5     perp_daily INDETERMINATE
             Q6     perp_daily          PASS
             Q9     perp_daily          PASS
            Q9P     perp_daily          PASS
            EXU     perp_daily         shown
            Q10    perp_hourly          PASS
             Q1    perp_hourly          PASS
             Q5    perp_hourly INDETERMINATE
             Q6    perp_hourly          PASS
             Q9    perp_hourly          PASS
            Q9P    perp_hourly          PASS
            EXU    perp_hourly         shown
            Q10       perp_15m          PASS
             Q1       perp_15m          PASS
             Q5       perp_15m INDETERMINATE
             Q6       perp_15m          PASS
             Q9       perp_15m          PASS
            Q9P       perp_15m          PASS
            EXU       perp_15m         shown
            Q10        perp_4h          PASS
             Q1        perp_4h          PASS
             Q5        perp_4h INDETERMINATE
             Q6        perp_4h          PASS
             Q9        perp_4h          PASS
            Q9P        perp_4h          PASS
            EXU        perp_4h         shown
            Q10     spot_daily          PASS
             Q1     spot_daily          PASS
             Q5     spot_daily INDETERMINATE
             Q6     spot_daily          PASS
             Q9     spot_daily          PASS
            Q9P     spot_daily          PASS
            EXU     spot_daily         shown
            Q10    spot_hourly          PASS
             Q1    spot_hourly          PASS
             Q5    spot_hourly INDETERMINATE
             Q6    spot_hourly          PASS
             Q9    spot_hourly          PASS
            Q9P    spot_hourly          PASS
            EXU    spot_hourly         shown
            Q10       spot_15m          PASS
             Q1       spot_15m          PASS
             Q5       spot_15m INDETERMINATE
             Q6       spot_15m          PASS
             Q9       spot_15m          PASS
            Q9P       spot_15m          PASS
            EXU       spot_15m         shown
            Q10        spot_4h          PASS
             Q1        spot_4h          PASS
             Q5        spot_4h INDETERMINATE
             Q6        spot_4h          PASS
             Q9        spot_4h          PASS
            Q9P        spot_4h          PASS
            EXU        spot_4h         shown
             Q4 perp 15m/1h/1d INDETERMINATE
             Q4 spot 15m/1h/1d INDETERMINATE
             Q7 spot 15m/1h/1d          PASS
             Q8       spot 15m          PASS

