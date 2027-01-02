# no root file reads a URL through read_parquet_duckdb() outside the allow-list

    Code
      print(.rr_allow)
    Output
                                                                                             R/hl_quality_results.R 
      "sourced without the package by scripts/hl_quality_gate.R:67, so hd_read_parquet() is not on its search path" 
                                                                                    scripts/check_dataset_cadence.R 
                                     "has its own httpfs set-up (cdc_ensure_httpfs) and is run without the package" 

# the scan finds a planted direct call and ignores a comment

    Code
      print(.rr_offenders(root))
    Output
      [1] "R/planted.R"      "docs/planted.qmd"

