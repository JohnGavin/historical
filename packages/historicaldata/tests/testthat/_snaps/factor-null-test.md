# names of the result are stable: n_obs and n_dropped before the beta_* block

    Code
      names(res)
    Output
      [1] "alpha_annual"    "alpha_tstat_hac" "r_squared"       "n_obs"          
      [5] "n_dropped"       "beta_Mkt_RF"     "beta_SMB"        "beta_HML"       

# duplicated dates in strategy_daily or rf_daily abort before the joins

    Code
      hd_factor_null_test(dup_strategy, fx$rf, fx$factors)
    Condition
      Error in `hd_factor_null_test()`:
      x `strategy_daily` has duplicated dates.
      i 1 duplicated row; the joins would fan out and n_dropped would be wrong.

---

    Code
      hd_factor_null_test(fx$strategy, dup_rf, fx$factors)
    Condition
      Error in `hd_factor_null_test()`:
      x `rf_daily` has duplicated dates.
      i 1 duplicated row; the joins would fan out and n_dropped would be wrong.

