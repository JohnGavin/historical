# Control for local_no_duckplyr_fallback() (helper-parquet.R, issue #1272).
#
# The remote readers (hd_jumps, hd_quality, hd_search, hd_exchanges, ...) are
# tested with the switch on. A switch that never errors would make those tests
# say nothing, so this file shows both sides on a call duckplyr cannot
# translate (sapply() has no DuckDB equivalent): off, duckplyr silently runs it
# in plain R (the whole table is pulled into R); on, the same call is an error.

untranslatable <- function() {
  duckplyr::as_duckdb_tibble(tibble::tibble(x = 1:3)) |>
    dplyr::mutate(y = sapply(x, identity)) |>
    dplyr::collect()
}

test_that("without the switch an untranslatable call falls back to plain R and still answers", {
  withr::local_envvar(c(DUCKPLYR_FORCE = NA))
  expect_equal(untranslatable()$y, 1:3)
})

test_that("with the switch an untranslatable call is an error, not a silent fall-back", {
  local_no_duckplyr_fallback()
  expect_error(untranslatable(), "translate")
})
