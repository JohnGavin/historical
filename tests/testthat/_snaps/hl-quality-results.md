# each fault gives 'invalid' with its own message

    Code
      cat(r1$reason, r2$reason, r3$reason, r4$reason, r5$reason, r6$reason, r7$reason,
      r8$reason, r9$reason, sep = "\n")
    Output
      x quality results: column schema_version is 2, this code reads version 1
      x quality results: column reason is missing
      i all missing: "reason"
      x quality results: column status has value "PASSED" outside its vocabulary
      i allowed: "PASS", "FAIL", "INDETERMINATE", "NOT RUN", and "shown"
      x quality results: column check_id has value "Q99" outside its vocabulary
      i allowed: "Q1", "Q2", "Q3", "G_NA", "G_FUTURE", "GATE", "Q4", "Q5", "Q6", "Q7", "Q8", "Q9", "Q9P", "Q10", and "EXU"
      x quality results: column run_id has more than one value: "other" and "77"
      x quality results: column (key) has a duplicate row: row_kind=check, check_id=Q4, level=market, scope=perp 15m/1h/1d, market=BTC, comparison=daily high = max hourly high, day=NA, column_position=NA
      i 1 duplicate row in all
      x quality results: column extra is not part of version 1
      i all extra: "extra"
      x quality results: column n_problem must be integer, not <numeric>
      x quality results: column status is NA in 1 row that must carry it (check)

