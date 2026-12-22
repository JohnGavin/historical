# a duplicated date raises the classed duplicate-date error (#1233)

    Code
      sort_and_check_dates(pr, "test")
    Condition
      Error in `sort_and_check_dates()`:
      x test(): portfolio dates are not strictly increasing after sorting.
      i A duplicated or missing date would make cumprod()/cummax() meaningless.

