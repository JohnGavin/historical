# shadow_summary names the ratio per_trade_ratio and has no `sharpe` column

    Code
      names(out)
    Output
      [1] "entry_offset"    "exit_offset"     "n_trades"        "mean_return"    
      [5] "median_return"   "win_rate"        "per_trade_ratio"

# shadow_optimal and shadow_caption say per-trade, not annualised, not excess

    Code
      cat(cap, "\n")
    Output
      Shadow trade analysis for Avoid Worst Days strategy. Entry offsets: 0–3 business days forward; exit offsets: −5 to +5 business days. Ratios are mean/sd of individual trade returns (per-trade ratio, not annualised, not excess). Actual timing (0,0) per-trade ratio: 0.93. Best offset (0, 0) per-trade ratio: 0.93. Signal timing is well-calibrated: no meaningful improvement from neighbouring offsets. 

# the insufficient-trades caption does not call the analysis a Sharpe either

    Code
      cat(cap, "\n")
    Output
      Shadow trade analysis: insufficient trades for analysis. 

