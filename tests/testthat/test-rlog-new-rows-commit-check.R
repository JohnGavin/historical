testthat::local_edition(3)

assign(".RLOG_CHECK_NO_MAIN", TRUE, envir = globalenv())
withr::defer(rm(".RLOG_CHECK_NO_MAIN", envir = globalenv()), teardown_env())
source(here::here("scripts", "rlog_new_rows_commit_check.R"), local = TRUE)

ct <- as.POSIXct("2026-12-06 20:50:00", tz = "UTC")

test_that("a row a few minutes before its commit passes", {
  r <- rlog_commit_check_rows("a.parquet", ct - 300, ct)
  expect_equal(r$verdict, "PASS")
})

test_that("a row 2 hours off fails (falsification: red is reachable)", {
  expect_equal(rlog_commit_check_rows("a.parquet", ct - 7200, ct)$verdict, "FAIL")
})

test_that("a row later than its commit fails even inside the tolerance", {
  expect_equal(rlog_commit_check_rows("a.parquet", ct + 60, ct)$verdict, "FAIL")
})

test_that("a missing timestamp is INDETERMINATE, not a pass", {
  r <- rlog_commit_check_rows("a.parquet", as.POSIXct(NA), ct)
  expect_equal(r$verdict, "INDETERMINATE")
})

test_that("ISO offsets convert to UTC seconds", {
  expect_equal(.tz_offset_secs(c("2026-12-06T20:50:00+01:00", "2026-12-06T20:50:00Z")),
               c(3600, 0))
})
