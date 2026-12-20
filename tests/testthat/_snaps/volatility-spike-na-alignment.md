# roll_mean_safe public signature and argument-validation errors are stable

    Code
      args(roll_mean_safe)
    Output
      function (x, n, min_frac = 0.5) 
      NULL

---

    Code
      roll_mean_safe(c(1, 2, 3), n = 0L)
    Condition
      Error in `.validate_rolling_args()`:
      x `n` must be a single positive integer.
      i Received: 0

