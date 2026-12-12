# every research label is registered as a TOTAL-basis series (registry rows)

    Code
      print(vapply(RESEARCH_LABELS, hd_return_basis_of, character(1)))
    Output
                       Research: RF + factor overlay 
                                             "total" 
         Research: cap-weighted market (Mkt-RF + RF) 
                                             "total" 
                          Research: ETF buy and hold 
                                             "total" 
                          Research: ETF/cash overlay 
                                             "total" 
                   Research: JST equity total return 
                                             "total" 
                    Research: JST equity/bills trend 
                                             "total" 
      Research: asset panel (adjusted-close returns) 
                                             "total" 

# vmo_results Sharpe is on the excess basis; overlay cash leg earns 0, not rf

    Code
      names(out)
    Output
      [1] "ticker"        "asset"         "strategy"      "cagr_pct"     
      [5] "vol_pct"       "sharpe"        "max_dd_pct"    "pct_in_market"

# jt_pooled Sharpe is on the excess basis (pooled bill rate deducted)

    Code
      names(out)
    Output
      [1] "strategy" "period"   "n_years"  "cagr"     "vol"      "sharpe"   "max_dd"  

