# Q8 reader budget: a read that runs over the total time is NOT RUN

    Code
      tick <- 0
      hl_gate_q8(.q8_gate_stage(), .q8_stub(trades = .q8_gate_trades()), .now,
      total_s = 250, clock = clock)
    Condition
      Error in `within_budget()`:
      x reading the published trades ran over the time budget of 250 s

