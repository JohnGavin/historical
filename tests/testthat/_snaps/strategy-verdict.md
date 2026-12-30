# a leaderboard without the published DSR column aborts

    Code
      compute_strategy_verdict(lb[, setdiff(names(lb), "dsr_pvalue")], names_tbl)
    Condition
      Error in `compute_strategy_verdict()`:
      x compute_strategy_verdict(): leaderboard lacks required column(s).
      i Need: period, strategy, net_cagr, dsr_pvalue, dsr_pvalue_klogged, detection_underpowered, and borrow_status.

# the verdict rule text names the basis

    Code
      cat(strategy_verdict_rule_text())
    Output
      Keep = net CAGR > 0, DSR p < 0.05 and detection powered. Failed = hindsight (not tradeable) series, a no-alpha falsification verdict, or net CAGR < 0 with DSR p > 0.5. Otherwise Watch. DSR p is the published value for the strategies that existed when the admission gate began, and the logged-trials value for any admitted since.

