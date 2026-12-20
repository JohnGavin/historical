# summarize_regime_allocation() returns one row per group without .env$ error (#489 Cluster D)

    Code
      names(result)
    Output
       [1] "scheme"               "signal_type"          "allocation_fn"       
       [4] "n_months"             "mean_allocation"      "pct_invested"        
       [7] "mean_ret"             "sd_ret"               "sharpe"              
      [10] "annual_ret"           "mean_ret_allocated"   "sd_ret_allocated"    
      [13] "sharpe_allocated"     "annual_ret_allocated" "max_dd"              
      [16] "max_dd_allocated"    

# summarize_regime_allocation() signature is stable

    Code
      args(summarize_regime_allocation)
    Output
      function (backtest_results, annual_rf = 0.02, strategy = NULL) 
      NULL

