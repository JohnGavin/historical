# the main aborts of the engine read well

    Code
      hx_run(m$w, m$p, c(X = 0), 0, 10000)
    Condition
      Error in `hx_run()`:
      x `delay` must be a whole number of at least 1.
      i Got 0. A fill at the close the decision was made on is not possible.

---

    Code
      hx_run(m$w, m$p, c(X = 0), 1.5, 10000)
    Condition
      Error in `hx_run()`:
      x `delay` must be a whole number of at least 1.
      i Got 1.5. A fill at the close the decision was made on is not possible.

---

    Code
      hx_run(mf$w, mf$p, c(X = 0), 1, 10000)
    Condition
      Error in `hx_run()`:
      x A held position has a missing funding: "X" on "2025-01-03".
      i A gap while holding is never filled or treated as zero.

---

    Code
      hx_run(mr$w, mr$p, c(X = 0), 1, 10000)
    Condition
      Error in `hx_run()`:
      x A held position has a missing return: "X" on "2025-01-03".
      i A gap while holding is never filled or treated as zero.

---

    Code
      hx_run(mg$w, mg$p, c(X = 0), 1, 10000)
    Condition
      Error in `hx_run()`:
      x A target weight on "X" has no price at its fill date "2025-01-03".
      i The market has later bars, so this is a gap, not the end of its trading.

