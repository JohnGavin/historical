# a close 62 bps above the peg is 62 bps; an untraded bar has no distance, never 0

    Code
      hl_dash_peg(bars, "1d")[1:2, ]
    Output
        coin          t dev_close_bps dev_max_bps traded vol_est_quote range_bps
      1 @150 2026-03-01            NA          NA  FALSE            NA        NA
      2 @150 2026-03-02             0           1   TRUE            10         2

# the finest grain is the 15-minute file; without it, the hourly one

    list(max_span_days = list("1d" = NA_real_, "1h" = 120, "15m" = 21), 
        pairs = list(list(id = "@150", grains = list(list(grain = "1d", 
            start = "2026-03-01", end = "2026-03-20", n = 20L, max_span_days = NA_real_), 
            list(grain = "1h", start = "2026-03-10T00:00:00Z", end = "2026-03-20T23:00:00Z", 
                n = 264L, max_span_days = 120), list(grain = "15m", 
                start = "2026-03-19T00:00:00Z", end = "2026-03-20T23:45:00Z", 
                n = 192L, max_span_days = 21)))))

# a planted FAIL sorts first and a NOT RUN never reads as PASS

    Code
      print(q[c("check", "scope", "status", "reason")], row.names = FALSE)
    Output
       check      scope        status
          Q3   spot_15m          FAIL
          Q8   spot_15m INDETERMINATE
        G_NA   spot_15m       NOT RUN
          Q6   spot_15m         shown
          Q1 spot_daily          PASS
          Q7       spot          PASS
                                                 reason
                                  1 bar(s) break a rule
       shortfall (may include collector gaps): 1 bar(s)
                                the gate did not finish
                                                       
                                                       
                                                       

# Q7's depeg day is carried with its class; a column with every value missing has share 1

    Code
      print(sc[sc$table == "spot_trades", c("table", "column", "type", "n_rows",
        "n_null", "share_missing")], row.names = FALSE)
    Output
             table column   type n_rows n_null share_missing
       spot_trades   coin string      2      1           0.5
       spot_trades     px double      2      2           1.0

# an empty pair list aborts instead of drawing an empty page

    Code
      hl_dash_coins(js, pairs)
    Condition
      Error in `.tpairs_unreadable()`:
      x the COINS list of worker.js is empty

---

    Code
      hl_dash_members(character(), .hdf_qr())
    Condition
      Error in `hl_dash_members()`:
      x the collector's pair list is empty: the page has no member to show

# a bar with 5 trades counted and 3 collected is incomplete with 2 missing; equal is complete

    Code
      print(st[st$coin == "@150" & st$state != "no trades" & st$state !=
        "not collected", ], row.names = FALSE)
    Output
       coin                   t n_trades collected n_missing      state
       @150 2026-03-20 00:00:00        5         3         2 incomplete
       @150 2026-03-20 00:15:00        2         2         0   complete

# a pair the collector never covered has 'not started' as its collection start fact

    list(schema_version = 1L, data_through = "2026-03-20", judged_at = "2026-03-21 03:00", 
        quality_run_id = "52000", quality_code_revision = "aaaaaaaaaaaa", 
        build_run_id = "local", build_code_revision = "unknown", 
        source_revision = "abcdef012345", built_at = "2026-03-21 04:00", 
        bars_state = "published", n_pairs = 2L, n_not_judged = 0L, 
        n_pairs_traded_30d = 2L, n_checks_fail = 1L, n_checks_indeterminate = 1L, 
        n_depeg_real = 1L, n_depeg_data_error = 0L, n_trades_collected = 0L, 
        share_bars_complete = "no bar judged", n_schema_tables = 4L, 
        peg_limit_bps = 50, peg_clip_bps = 300, default_window_months = 3, 
        summary_window_days = 90, max_file_bytes = 5e+06, trade_collection_started__150 = "2026-03-19", 
        trade_collection_started__153 = "not started")

# a file of the wrong column type fails the validator; a changed byte fails the checksum

    Code
      hl_dash_validate(out2)
    Condition
      Error in `bad()`:
      x 'peg_1_1d.json': column dev_close_bps must hold num, not chr

# every check of the quality report has help text and no other

    Code
      names(hl_dash_hover())
    Output
      [1] "checks" "terms" 

# the whole pipeline builds the fixture, and deleting an input makes the build fail naming its target

    Code
      print(jsonlite::fromJSON(file.path(out, "schema.json"))[c("table", "column",
        "n_rows")][1:3, ], row.names = FALSE)
    Output
            table column n_rows
         spot_15m   coin    100
         spot_15m   high    100
       spot_daily   coin    100

---

    Code
      print(grep("^(peg|liq|trades)_", names_out, value = TRUE, invert = TRUE))
    Output
      [1] "members.json"       "grain_windows.json" "quality.json"      
      [4] "depeg_days.json"    "schema.json"        "hover.json"        
      [7] "facts.json"        

