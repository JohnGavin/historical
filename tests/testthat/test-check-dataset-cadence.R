testthat::local_edition(3)

# scripts/check_dataset_cadence.R (#863 slices 1-2). The judging functions are
# tested with an injected reader and a fixed `today`, so no network and no
# clock. A planted overdue dataset must go red; a dataset with no date column
# must be COULD-NOT-DECIDE, never a pass.

.repo <- normalizePath(here::here())
source(file.path(.repo, "scripts", "check_dataset_cadence.R"))

.today <- as.Date("2026-12-09")
.reader <- function(dates) {
  function(dataset, date_column) dates[[dataset]]
}
.entry <- function(days, col = "date") {
  list(expected_update_days = days, date_column = col)
}

test_that("a dataset inside its cadence is WITHIN-CADENCE", {
  r <- cdc_judge("a", .entry(1L), .reader(list(a = as.Date("2026-12-08"))), .today)
  expect_equal(r$verdict, "WITHIN-CADENCE")
  expect_equal(r$age_days, 1)
})

test_that("the one-day grace is inclusive and no more", {
  edge <- .today - (30L + CDC_GRACE_DAYS)
  expect_equal(cdc_judge("a", .entry(30L), .reader(list(a = edge)), .today)$verdict,
               "WITHIN-CADENCE")
  expect_equal(cdc_judge("a", .entry(30L), .reader(list(a = edge - 1L)), .today)$verdict,
               "OLDER-THAN-CADENCE")
})

test_that("a planted overdue dataset is OLDER-THAN-CADENCE and the run exits 1", {
  reg <- list(fresh = .entry(1L), overdue = .entry(1L))
  rd <- .reader(list(fresh = as.Date("2026-12-08"), overdue = as.Date("2026-11-01")))
  out <- utils::capture.output(status <- cdc_run(reg, rd, .today))
  expect_equal(status, 1L)
  expect_match(paste(out, collapse = "\n"), "overdue +OLDER-THAN-CADENCE")
  # The wording must not claim a cause.
  expect_false(any(grepl("fetch broke|broken", out)))
  expect_match(paste(out, collapse = "\n"), "cause unknown")
})

test_that("a dataset with no date column is COULD-NOT-DECIDE and the run exits 3", {
  reg <- list(fresh = .entry(1L), nodate = .entry(1L, col = NA_character_))
  rd <- .reader(list(fresh = as.Date("2026-12-08")))
  out <- utils::capture.output(status <- cdc_run(reg, rd, .today))
  expect_equal(status, 3L)
  expect_match(paste(out, collapse = "\n"), "nodate +COULD-NOT-DECIDE")
  expect_match(paste(out, collapse = "\n"), "no date column")
})

test_that("an NA cadence and an unreadable dataset are COULD-NOT-DECIDE with a reason", {
  na_c <- cdc_judge("a", .entry(NA_integer_), .reader(list()), .today)
  expect_equal(na_c$verdict, "COULD-NOT-DECIDE")
  expect_match(na_c$reason, "no update cadence")
  boom <- function(dataset, date_column) stop("network down")
  bad <- cdc_judge("a", .entry(1L), boom, .today)
  expect_equal(bad$verdict, "COULD-NOT-DECIDE")
  expect_match(bad$reason, "network down")
  empty <- cdc_judge("a", .entry(1L), .reader(list(a = as.Date(NA))), .today)
  expect_equal(empty$verdict, "COULD-NOT-DECIDE")
})

test_that("an archived dataset is not judged and is not read", {
  boom <- function(dataset, date_column) stop("must not be read")
  r <- cdc_judge("a", .entry("archived"), boom, .today)
  expect_equal(r$verdict, "ARCHIVED")
})

test_that("older-than-cadence outranks could-not-decide in the exit status", {
  reg <- list(overdue = .entry(1L), nodate = .entry(1L, col = NA_character_))
  rd <- .reader(list(overdue = as.Date("2020-01-01")))
  utils::capture.output(status <- cdc_run(reg, rd, .today))
  expect_equal(status, 1L)
})

test_that("an unknown dataset name is a usage error (exit 2)", {
  utils::capture.output(status <- cdc_run(list(a = .entry(1L)), .reader(list()), .today,
                                          datasets = "nope"))
  expect_equal(status, 2L)
})

# A newest value that is not a date (an epoch-millisecond number) or that lies
# in the future must never read as WITHIN-CADENCE (#1169, #870).
test_that("a planted epoch-millisecond number is COULD-NOT-DECIDE naming the dataset", {
  ms <- 1766707200000  # 2025-12-26 in epoch milliseconds
  reg <- list(hl_perp_funding_daily = .entry(7L, col = "time_ms"))
  out <- utils::capture.output(status <- cdc_run(reg, .reader(list(hl_perp_funding_daily = ms)), .today))
  r <- cdc_judge("hl_perp_funding_daily", .entry(7L), .reader(list(hl_perp_funding_daily = ms)), .today)
  expect_equal(r$verdict, "COULD-NOT-DECIDE")
  expect_match(r$reason, "not a date")
  expect_equal(status, 3L)
  expect_match(paste(out, collapse = "\n"), "hl_perp_funding_daily +COULD-NOT-DECIDE")
})

test_that("a planted future date is COULD-NOT-DECIDE, not WITHIN-CADENCE", {
  r <- cdc_judge("a", .entry(7L), .reader(list(a = .today + 400L)), .today)
  expect_equal(r$verdict, "COULD-NOT-DECIDE")
  expect_match(r$reason, "later than today")
  # A timestamp and an ISO string are still understood.
  ts <- as.POSIXct("2026-12-08 10:00:00", tz = "UTC")
  expect_equal(cdc_judge("a", .entry(7L), .reader(list(a = ts)), .today)$verdict, "WITHIN-CADENCE")
  expect_equal(cdc_judge("a", .entry(7L), .reader(list(a = "2026-12-08T00:00:00Z")), .today)$verdict,
               "WITHIN-CADENCE")
  # Today itself is not the future.
  expect_equal(cdc_judge("a", .entry(7L), .reader(list(a = .today)), .today)$verdict, "WITHIN-CADENCE")
  expect_equal(cdc_judge("a", .entry(7L), .reader(list(a = "not a date")), .today)$verdict,
               "COULD-NOT-DECIDE")
})

test_that("the dataset-name column fits the longest hl_ name", {
  reg <- list(hl_perp_funding_daily = .entry(7L), x = .entry(7L))
  out <- utils::capture.output(cdc_run(reg, .reader(list(hl_perp_funding_daily = as.Date("2026-12-08"),
                                                         x = as.Date("2026-12-08"))), .today))
  expect_match(out[1], "^hl_perp_funding_daily +WITHIN-CADENCE")
  expect_match(out[2], "^x {21} WITHIN-CADENCE")
})

# The reader on a local Parquet file (#1169). A text column of 23-character
# values ("2026-12-20 11:47:07 UTC", as in hl_perp_oi_snapshot) must come back
# whole: DuckDB 1.5.1 answers max() of a text column from truncated statistics.
.write_parquet <- function(df) {
  path <- withr::local_tempfile(fileext = ".parquet", .local_envir = parent.frame())
  duckplyr::compute_parquet(duckplyr::as_duckdb_tibble(df), path)
  path
}

test_that("a text timestamp column is read whole and is WITHIN-CADENCE", {
  stamps <- sprintf("2026-12-%02d %02d:47:07 UTC", rep(1:20, each = 50L), rep(0:49 %% 24L, 20L))
  path <- .write_parquet(data.frame(fetched_at = stamps, x = seq_along(stamps)))
  newest <- cdc_newest_from_path(path, "fetched_at")
  expect_identical(newest, max(stamps))
  expect_identical(nchar(newest), 23L)
  r <- cdc_judge("a", .entry(7L, "fetched_at"), function(d, c) cdc_newest_from_path(path, c),
                 as.Date("2026-12-26"))
  expect_equal(r$verdict, "WITHIN-CADENCE")
  expect_equal(r$newest, as.Date("2026-12-20"))
})

test_that("a text column with NAs ignores them; an all-NA one gives NA", {
  path <- .write_parquet(data.frame(t = c("2026-12-01 00:00:00 UTC", NA, "2026-12-02 00:00:00 UTC")))
  expect_identical(cdc_newest_from_path(path, "t"), "2026-12-02 00:00:00 UTC")
  path_na <- .write_parquet(data.frame(t = c(NA_character_, NA_character_)))
  expect_true(is.na(cdc_newest_from_path(path_na, "t")))
})

test_that("a timestamp column still works on the fast path", {
  ts <- as.POSIXct("2026-12-08 10:00:00", tz = "UTC") + 3600 * (0:30)
  path <- .write_parquet(data.frame(ts = ts))
  newest <- cdc_newest_from_path(path, "ts")
  expect_s3_class(newest, "POSIXt")
  expect_equal(cdc_as_date(newest), as.Date("2026-12-09"))
  d <- .write_parquet(data.frame(d = as.Date("2026-12-01") + 0:5))
  expect_equal(cdc_newest_from_path(d, "d"), as.Date("2026-12-06"))
})

# End to end through the package's own read path, on the bundled fixtures.
.run_script <- function(args) {
  out <- suppressWarnings(system2(
    file.path(R.home("bin"), "Rscript"),
    c(file.path(.repo, "scripts", "check_dataset_cadence.R"), args),
    stdout = TRUE, stderr = TRUE, env = "HD_USE_SAMPLE_DATA=1"))
  list(status = attr(out, "status") %||% 0L, text = paste(out, collapse = "\n"))
}
`%||%` <- function(a, b) if (is.null(a)) b else a

test_that("the real registry on sample fixtures: crypto_daily is overdue far in the future", {
  skip_if_not_installed("pkgload")
  r <- .run_script(c("--today=2099-01-01", "--datasets=crypto_daily,equity_daily"))
  expect_equal(r$status, 1L)
  expect_match(r$text, "crypto_daily +OLDER-THAN-CADENCE")
  expect_match(r$text, "equity_daily +ARCHIVED")
})

test_that("the real registry: metadata has no date column -> exit 3", {
  skip_if_not_installed("pkgload")
  r <- .run_script("--datasets=metadata,equity_daily")
  expect_equal(r$status, 3L)
  expect_match(r$text, "metadata +COULD-NOT-DECIDE")
})

test_that("a bad argument is exit 2", {
  skip_if_not_installed("pkgload")
  expect_equal(.run_script("--bogus")$status, 2L)
})
