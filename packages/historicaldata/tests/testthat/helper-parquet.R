# Test helpers for writing Parquet fixtures from R and for forbidding a silent
# fall-back from duckplyr to plain R (issue #1272). testthat auto-loads
# `helper-*.R` before the tests.

#' Write a data frame to Parquet with a zone-less TIMESTAMP date column.
#'
#' The fixtures used to be written by DuckDB (`COPY ... TO ... (FORMAT PARQUET)`),
#' which stores a POSIXct date as a plain TIMESTAMP. arrow stores a UTC POSIXct
#' as TIMESTAMP WITH TIME ZONE, which the DuckDB bundled here cannot cast to a
#' DATE, so the column is cast to a zone-less microsecond timestamp before
#' writing: the same stored type as before.
#'
#' @param df Data frame; `df[[ts_col]]` is POSIXct.
#' @param path Output file.
#' @param ts_col Name of the timestamp column.
#' @return `path`, invisibly.
#' @noRd
write_ts_parquet <- function(df, path, ts_col = "date") {
  tb <- arrow::arrow_table(df)
  tb[[ts_col]] <- tb[[ts_col]]$cast(arrow::timestamp("us"))
  arrow::write_parquet(tb, path)
  invisible(path)
}

#' Make a fall-back from duckplyr to plain R an error for this scope.
#'
#' When a verb or function cannot be translated to DuckDB, duckplyr normally
#' runs it in plain R, which for a remote dataset means downloading the whole
#' file. With `DUCKPLYR_FORCE=TRUE` the same situation is an error instead, so
#' a test that passes proves the whole pipeline ran inside DuckDB. Do NOT
#' attach duckplyr in a test that uses this: `library(duckplyr)` routes every
#' dplyr verb through duckplyr, including the ones in the test itself.
#'
#' @param env Environment the setting is scoped to (the calling test).
#' @return Invisible; called for its side effect via [withr::local_envvar()].
#' @noRd
local_no_duckplyr_fallback <- function(env = parent.frame()) {
  withr::local_envvar(c(DUCKPLYR_FORCE = "TRUE"), .local_envir = env)
}
