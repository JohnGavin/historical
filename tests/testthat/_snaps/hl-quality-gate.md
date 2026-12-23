# Q8 reader budget: a read that runs over the total time is NOT RUN

    Code
      tick <- 0
      hl_gate_q8(.q8_gate_stage(), .q8_stub(trades = .q8_gate_trades()), .now,
      total_s = 250, clock = clock)
    Condition
      Error in `within_budget()`:
      x reading the published trades ran over the time budget of 250 s

# pin: hl_gate_run's five fields on a pass, a fail and an undecided stage

    Code
      print(five(pass))
    Output
      $status
      [1] 0
      
      $violations
      [1] table  market time   rule  
      <0 rows> (or 0-length row.names)
      
      $counts
              table rows exempted_untraded na_rows excepted
      1  perp_daily    8                 0       0        0
      2 perp_hourly    8                 0       0        0
      3    perp_15m    8                 0       0        0
      4     perp_4h    8                 0       0        0
      5  spot_daily    8                 0       0        0
      6 spot_hourly    8                 0       0        0
      7    spot_15m    8                 0       0        0
      8     spot_4h    8                 0       0        0
      
      $undecided
      character(0)
      
      $other
      character(0)
      
    Code
      print(five(fail))
    Output
      $status
      [1] 1
      
      $violations
              table market                 time                    rule
      1 perp_hourly    BTC 2026-01-01T01:00:00Z low_above_open_or_close
      
      $counts
              table rows exempted_untraded na_rows excepted
      1  perp_daily    8                 0       0        0
      2 perp_hourly    8                 0       0        0
      3    perp_15m    8                 0       0        0
      4     perp_4h    8                 0       0        0
      5  spot_daily    8                 0       0        0
      6 spot_hourly    8                 0       0        0
      7    spot_15m    8                 0       0        0
      8     spot_4h    8                 0       0        0
      
      $undecided
      character(0)
      
      $other
      character(0)
      
    Code
      print(five(undecided))
    Output
      $status
      [1] 3
      
      $violations
      [1] table  market time   rule  
      <0 rows> (or 0-length row.names)
      
      $counts
              table rows exempted_untraded na_rows excepted
      1  perp_daily    8                 0       0        0
      2 perp_hourly    8                 0       0        0
      3    perp_15m    8                 0       0        0
      4     perp_4h   NA                NA      NA       NA
      5  spot_daily    8                 0       0        0
      6 spot_hourly    8                 0       0        0
      7    spot_15m    8                 0       0        0
      8     spot_4h    8                 0       0        0
      
      $undecided
      [1] "perp_4h: the file is missing"
      
      $other
      character(0)
      

# pin: the step-summary table of the report on the fresh fixture stage

    Code
      cat(hl_gate_markdown(r$counts), sep = "\n")
    Output
      ## Hyperliquid quality report
      
      | check | table | result | n_markets | n_pass | n_fail | n_undecided | note |
      |---|---|---|---|---|---|---|---|
      | Q10 pre-listing bars | perp_daily | PASS | 2 | 2 | 0 | 0 | 0 bar(s) in 0 market(s) |
      | Q1 gaps | perp_daily | PASS | 2 | 2 | 0 | 0 | 0 missing bar(s); pre-listing bars excluded |
      | Q5 stale prices | perp_daily | INDETERMINATE | 2 | 0 | 0 | 2 | shown, not blocking: 0 run(s) over the market's own limit; pre-listing bars excluded |
      | Q6 zero-volume bars | perp_daily | PASS | 2 | 2 | 0 | 0 | 0 of 8 bar(s) have zero volume |
      | Q9 freshness | perp_daily | PASS | 2 | 2 | 0 | 0 |  |
      | exempted untraded bars | perp_daily | shown |  |  |  |  | 0 bar(s) |
      | Q10 pre-listing bars | perp_hourly | PASS | 2 | 2 | 0 | 0 | 0 bar(s) in 0 market(s) |
      | Q1 gaps | perp_hourly | PASS | 2 | 2 | 0 | 0 | 0 missing bar(s); pre-listing bars excluded |
      | Q5 stale prices | perp_hourly | INDETERMINATE | 2 | 0 | 0 | 2 | shown, not blocking: 0 run(s) over the market's own limit; pre-listing bars excluded |
      | Q6 zero-volume bars | perp_hourly | PASS | 2 | 2 | 0 | 0 | 0 of 8 bar(s) have zero volume |
      | Q9 freshness | perp_hourly | PASS | 2 | 2 | 0 | 0 |  |
      | exempted untraded bars | perp_hourly | shown |  |  |  |  | 0 bar(s) |
      | Q10 pre-listing bars | perp_15m | PASS | 2 | 2 | 0 | 0 | 0 bar(s) in 0 market(s) |
      | Q1 gaps | perp_15m | PASS | 2 | 2 | 0 | 0 | 0 missing bar(s); pre-listing bars excluded |
      | Q5 stale prices | perp_15m | INDETERMINATE | 2 | 0 | 0 | 2 | shown, not blocking: 0 run(s) over the market's own limit; pre-listing bars excluded |
      | Q6 zero-volume bars | perp_15m | PASS | 2 | 2 | 0 | 0 | 0 of 8 bar(s) have zero volume |
      | Q9 freshness | perp_15m | PASS | 2 | 2 | 0 | 0 |  |
      | exempted untraded bars | perp_15m | shown |  |  |  |  | 0 bar(s) |
      | Q10 pre-listing bars | perp_4h | PASS | 2 | 2 | 0 | 0 | 0 bar(s) in 0 market(s) |
      | Q1 gaps | perp_4h | PASS | 2 | 2 | 0 | 0 | 0 missing bar(s); pre-listing bars excluded |
      | Q5 stale prices | perp_4h | INDETERMINATE | 2 | 0 | 0 | 2 | shown, not blocking: 0 run(s) over the market's own limit; pre-listing bars excluded |
      | Q6 zero-volume bars | perp_4h | PASS | 2 | 2 | 0 | 0 | 0 of 8 bar(s) have zero volume |
      | Q9 freshness | perp_4h | PASS | 2 | 2 | 0 | 0 |  |
      | exempted untraded bars | perp_4h | shown |  |  |  |  | 0 bar(s) |
      | Q10 pre-listing bars | spot_daily | PASS | 2 | 2 | 0 | 0 | 0 bar(s) in 0 market(s) |
      | Q1 gaps | spot_daily | PASS | 2 | 2 | 0 | 0 | 0 missing bar(s); pre-listing bars excluded |
      | Q5 stale prices | spot_daily | INDETERMINATE | 2 | 0 | 0 | 2 | shown, not blocking: 0 run(s) over the market's own limit; pre-listing bars excluded |
      | Q6 zero-volume bars | spot_daily | PASS | 2 | 2 | 0 | 0 | 0 of 8 bar(s) have zero volume |
      | Q9 freshness | spot_daily | PASS | 2 | 2 | 0 | 0 |  |
      | exempted untraded bars | spot_daily | shown |  |  |  |  | 0 bar(s) |
      | Q10 pre-listing bars | spot_hourly | PASS | 2 | 2 | 0 | 0 | 0 bar(s) in 0 market(s) |
      | Q1 gaps | spot_hourly | PASS | 2 | 2 | 0 | 0 | 0 missing bar(s); pre-listing bars excluded |
      | Q5 stale prices | spot_hourly | INDETERMINATE | 2 | 0 | 0 | 2 | shown, not blocking: 0 run(s) over the market's own limit; pre-listing bars excluded |
      | Q6 zero-volume bars | spot_hourly | PASS | 2 | 2 | 0 | 0 | 0 of 8 bar(s) have zero volume |
      | Q9 freshness | spot_hourly | PASS | 2 | 2 | 0 | 0 |  |
      | exempted untraded bars | spot_hourly | shown |  |  |  |  | 0 bar(s) |
      | Q10 pre-listing bars | spot_15m | PASS | 2 | 2 | 0 | 0 | 0 bar(s) in 0 market(s) |
      | Q1 gaps | spot_15m | PASS | 2 | 2 | 0 | 0 | 0 missing bar(s); pre-listing bars excluded |
      | Q5 stale prices | spot_15m | INDETERMINATE | 2 | 0 | 0 | 2 | shown, not blocking: 0 run(s) over the market's own limit; pre-listing bars excluded |
      | Q6 zero-volume bars | spot_15m | PASS | 2 | 2 | 0 | 0 | 0 of 8 bar(s) have zero volume |
      | Q9 freshness | spot_15m | PASS | 2 | 2 | 0 | 0 |  |
      | exempted untraded bars | spot_15m | shown |  |  |  |  | 0 bar(s) |
      | Q10 pre-listing bars | spot_4h | PASS | 2 | 2 | 0 | 0 | 0 bar(s) in 0 market(s) |
      | Q1 gaps | spot_4h | PASS | 2 | 2 | 0 | 0 | 0 missing bar(s); pre-listing bars excluded |
      | Q5 stale prices | spot_4h | INDETERMINATE | 2 | 0 | 0 | 2 | shown, not blocking: 0 run(s) over the market's own limit; pre-listing bars excluded |
      | Q6 zero-volume bars | spot_4h | PASS | 2 | 2 | 0 | 0 | 0 of 8 bar(s) have zero volume |
      | Q9 freshness | spot_4h | PASS | 2 | 2 | 0 | 0 |  |
      | exempted untraded bars | spot_4h | shown |  |  |  |  | 0 bar(s) |
      | Q4 grains agree | perp 15m/1h/1d | INDETERMINATE | 8 | 0 | 0 | 8 | counts are market x comparison |
      | Q4 grains agree | spot 15m/1h/1d | INDETERMINATE | 8 | 0 | 0 | 8 | counts are market x comparison |
      | Q7 peg outliers | spot 15m/1h/1d | INDETERMINATE | 2 | 0 | 0 | 2 | 0 data-error day(s), 0 real-depeg day(s); not judged: 2 absent, 0 not 1:1, 0 not cross-checkable |
      | Q8 trades vs bars | spot 15m | INDETERMINATE | 1 | 0 | 0 | 1 | 0 bar(s) compared, 0 differ; shortfall 0, excess 0, no trades 0, not collected 0 (the 7 whole UTC days before the newest ledger) |

