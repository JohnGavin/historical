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

