# mismatched lengths abort

    Code
      hd_paired_sharpe_diff(c(0.01, 0.02, 0.03), c(0.01, 0.02))
    Condition
      Error in `hd_paired_sharpe_diff()`:
      x `a` and `b` must have the same length.
      i `a` has 3, `b` has 2.
      i Series are paired by position; align them before calling.

