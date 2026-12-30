# the dashboard-freshness check step cannot lose its exit status behind tee (#1283)

    Code
      cat(step$shell, "\n")
    Output
      bash 

---

    Code
      cat(step$run)
    Output
      set -o pipefail
      nix develop --command Rscript scripts/check_dashboard_freshness.R --data-staleness \
        | tee ./dashboard-freshness-out.md

