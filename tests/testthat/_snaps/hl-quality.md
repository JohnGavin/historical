# Q8: a duplicate (coin, time, tid) is a usage error, not a result

    Code
      .q8(trades = rbind(tr, tr[1, ]))
    Condition
      Error in `hl_q8_prepare_trades()`:
      x `trades` has 1 duplicate (coin, time, tid) key
      i the published files hold one row per trade; a duplicate would count twice

---

    Code
      .q8(bars = rbind(b, b[1, ]))
    Condition
      Error in `hl_q8_prepare_bars()`:
      x `bars_15m` has 1 duplicate (coin, time) bar
      i Q2 reports duplicates; Q8 needs one bar per slot

# Q8: a malformed input is a usage error

    Code
      .q8(bars = .q8_bars()[names(.q8_bars()) != "n_trades"])
    Condition
      Error in `hl_q_prepare()`:
      x `bars` lacks column(s) n_trades (grain "15m")

---

    Code
      .q8(trades = .q8_trades()[c("coin", "time")])
    Condition
      Error in `hl_q8_prepare_trades()`:
      x `trades` lacks column(s) tid, px, and sz

---

    Code
      .q8(ledger = .q8_ledger()["coins"])
    Condition
      Error in `hl_q8_check_ledger()`:
      x `coverage` lacks column(s) run_time, final, and dropped

---

    Code
      .q8(window = list(start = .q8_win$end, end = .q8_win$start))
    Condition
      Error in `hl_q8_check_window()`:
      x `window` must be list(start, end): two POSIXct times, start before end

---

    Code
      .q8(trades = tr)
    Condition
      Error in `hl_q8_prepare_trades()`:
      x `trades`: `coin` must be character; time (ms), tid, px and sz numeric

