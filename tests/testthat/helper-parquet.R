# Root-suite copy of the Parquet fixture helpers: one home, the package's
# helper (write_ts_parquet(), local_no_duckplyr_fallback()), loaded here so the
# two suites cannot drift (issue #1272).
source(here::here("packages", "historicaldata", "tests", "testthat", "helper-parquet.R"),
       local = TRUE)
