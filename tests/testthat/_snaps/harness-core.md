# C11: a delay, horizon or look-back that is not a whole number of at least 1 is refused at read time

    Code
      hx_read_study(study_with(delay = list(1.5)))
    Condition
      Error in `hx_read_study()`:
      x delay must be whole numbers of at least 1.
      i Got 1.5.

---

    Code
      hx_read_study(study_with(params = list(lookback = list(20, 30.5))))
    Condition
      Error in `hx_read_study()`:
      x lookback must be whole numbers of at least 1.
      i Got 20 and 30.5.

---

    Code
      hx_read_study(study_with(half_spread_bps = list(crypto = -1)))
    Condition
      Error in `hx_read_study()`:
      x half_spread_bps must name each asset class with a number of at least 0.
      i Got -1.

# C11: a fee tier or half-spread class the study cannot cost is found before anything is logged

    Code
      hx_fee_taker(bad_tier)
    Condition
      Error in `hx_fee_taker()`:
      x Fee tier 99 is not exactly once in the committed fee table.

# the code version is the commit hash; an unreadable tree is not a clean one

    Code
      hx_code_version(nowhere)
    Condition
      Error in `hx_code_version()`:
      x Could not read the commit hash of the code.
      i `git -C <root> rev-parse HEAD` did not give one 40-character hash.

