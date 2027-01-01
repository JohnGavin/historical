# each diagram node's line still holds the symbol it names

    Code
      print(as.data.frame(links[, c("node", "file")]), row.names = FALSE)
    Output
          node                                     file
        HLD_SD               scripts/hl_history_guard.R
        HLD_SH               scripts/hl_history_guard.R
       HLD_S15               scripts/hl_history_guard.R
        HLD_ST                     docs/DATA_SOURCES.md
       HLD_STR                     docs/DATA_SOURCES.md
        HLD_QR                   R/hl_quality_results.R
        HLD_WK cloudflare/hl-trades-collector/worker.js
        HLD_DR             scripts/drain_hl_trades_d1.R
        HLD_PC          scripts/check_hl_trades_pairs.R
        HLD_TC       scripts/check_hl_trades_coverage.R
       HLD_WKL          .github/workflows/hl-weekly.yml
        HLD_Q7                           R/hl_quality.R
        HLD_Q8                           R/hl_quality.R
        HLD_QB                   R/hl_quality_results.R
        HLD_TG                R/hl_dashboard/_targets.R
        HLD_JF                         R/hl_dashboard.R
        HLD_WF       .github/workflows/hl-dashboard.yml
        HLD_PG                docs/hyperliquid-data.qmd
        HLD_T1                docs/hyperliquid-data.qmd
        HLD_T2                docs/hyperliquid-data.qmd
        HLD_T3                docs/hyperliquid-data.qmd
        HLD_T4                docs/hyperliquid-data.qmd
        HLD_T5                docs/hyperliquid-data.qmd
        HLD_T6                docs/hyperliquid-data.qmd
        HLD_HW                     docs/hyperliquid.qmd
        HLD_DB                       docs/DASHBOARDS.md
       HLD_NAV                  docs/vignette-shared.js

# the maximise guard lists every element with a job of its own

    Code
      cat(line, "\n")
    Output
      var NO_MAX = '.modebar, .js-plotly-plot, [class*="rangeslider"], tr, summary, details, a, button:not(.hl-max), input, select, textarea, label' 

