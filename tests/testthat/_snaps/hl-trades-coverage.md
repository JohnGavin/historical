# unknown shapes and unknown coins fail the whole row, naming why

    Code
      tc$hl_trades_parse_message("{\"channel\":\"newTrades\",\"data\":\"x\"}", coins)
    Condition
      Error in `.trades_corrupt()`:
      x Corrupt trade row: unknown message shape: channel newTrades

---

    Code
      tc$hl_trades_parse_message(msg("@999", SINCE, 1), coins)
    Condition
      Error in `.trades_corrupt()`:
      x Corrupt trade row: a trade of a coin the header does not name: @999

---

    Code
      tc$hl_trades_parse_message("not json", coins)
    Condition
      Error in `.trades_corrupt()`:
      x Corrupt trade row: a message is not JSON

---

    Code
      tc$hl_trades_parse_message(msg("@166", SINCE, 1, sz = "-1"), coins)
    Condition
      Error in `.trades_corrupt()`:
      x Corrupt trade row: unknown message shape: a trade has a missing or malformed field

---

    Code
      tc$hl_trades_unframe("{\"format\":\"hl-l2book-v1\"}\n")
    Condition
      Error in `.trades_corrupt()`:
      x Corrupt trade row: unknown format

---

    Code
      tc$hl_trades_unframe(paste0(frame(SINCE, msg("@166", SINCE, 1)), "x"))
    Condition
      Error in `.trades_corrupt()`:
      x Corrupt trade row: header says 288 body bytes, row holds 289

# a 270 s hole with candle loss in it is a FAIL of its day, classed R1a (no invocation alive)

    Code
      cat(grep("^\\(a2\\) 2026", res$fail, value = TRUE), sep = "\n")
    Output
      (a2) 2026-12-13: 270 s in no connection (R1a 270 s, R1b 0 s) and the candles show trades lost in the bars that hold them: @150 16.667% of trades, @166 16.667% of trades

# planted fault: a socket that went down while its invocation lived is R1b, not R1a

    Code
      print(lossy$info$coverage_days, row.names = FALSE)
    Output
              day uncovered_s r1a_s r1b_s                  lost
       2026-12-13         200     0   200 @166 7.143% of trades

