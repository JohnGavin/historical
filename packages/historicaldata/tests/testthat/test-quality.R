# Tests for R/quality.R: hd_jumps() and hd_quality() (issue #1272, step C3).
#
# Both read the dataset through hd_dataset_source(), so they run offline here.
# The bundled equity sample carries the legacy column `adjusted`, while the
# registry asks for `adjusted_close`; both functions alias it at read time
# (the same alias hd_ohlcv() and hd_lazy() apply), so the sample is used
# unmodified. The other fixtures are a few hand-made rows whose answer is
# worked out in the comment above them.
#
# Every test forbids a silent fall-back from duckplyr to plain R
# (local_no_duckplyr_fallback()): on the remote file a fall-back would download
# the whole dataset, so a passing test shows the pipeline ran inside DuckDB.
# duckplyr is NOT attached here for the same reason.

# Route hd_dataset_source() (the HD_USE_SAMPLE_DATA seam) to `path`.
local_equity_source <- function(path, env = parent.frame()) {
  testthat::local_mocked_bindings(
    hd_dataset_source = function(...) path,
    .package = "historicaldata", .env = env
  )
  invisible(path)
}

# The bundled equity sample, unmodified (column `adjusted`), through the
# HD_USE_SAMPLE_DATA seam. Returns the rows with the column the oracle uses.
local_sample_equity <- function(env = parent.frame()) {
  local_sample_data(env)
  eq <- arrow::read_parquet(historicaldata:::hd_sample_path("equity_daily"))
  stopifnot("adjusted" %in% names(eq), !("adjusted_close" %in% names(eq)))
  names(eq)[names(eq) == "adjusted"] <- "adjusted_close"
  eq
}

# A plain-R oracle for the per-ticker log returns of a price table.
oracle_returns <- function(eq) {
  eq <- eq[order(eq$ticker, eq$date), ]
  eq$prev_close <- ave(eq$adjusted_close, eq$ticker,
                       FUN = function(z) c(NA, z[-length(z)]))
  eq$prev_date <- ave(as.numeric(eq$date), eq$ticker,
                      FUN = function(z) c(NA, z[-length(z)]))
  eq$log_ret <- log(eq$adjusted_close / ifelse(eq$prev_close == 0, NA, eq$prev_close))
  eq[!is.na(eq$prev_close), ]
}

# --- hd_jumps ---------------------------------------------------------------

test_that("hd_jumps matches a plain-R computation on the bundled sample rows", {
  skip_if_not_installed("arrow")
  local_no_duckplyr_fallback()
  eq <- local_sample_equity()

  thr <- 0.02
  got <- hd_jumps(threshold = thr, n = 7)

  r <- oracle_returns(eq)
  r <- r[!is.na(r$log_ret) & abs(r$log_ret) > thr, ]
  r <- r[order(-abs(r$log_ret)), ][1:7, ]
  want <- tibble::tibble(
    ticker = r$ticker, date = as.Date(r$date), prev_close = r$prev_close,
    close = r$adjusted_close, log_ret = round(r$log_ret, 4),
    pct_change = round((r$adjusted_close / r$prev_close - 1) * 100, 1)
  )
  expect_equal(got, want)
  expect_s3_class(got$date, "Date")
  expect_false(is.unsorted(rev(abs(got$log_ret))))
})

test_that("hd_jumps honours n and returns an empty, well-typed table when nothing jumps", {
  skip_if_not_installed("arrow")
  local_no_duckplyr_fallback()
  local_sample_equity()

  expect_equal(nrow(hd_jumps(threshold = 0.001, n = 3)), 3L)
  expect_equal(nrow(hd_jumps(threshold = 0.001, n = 0)), 0L)
  none <- hd_jumps(threshold = 50)
  expect_equal(nrow(none), 0L)
  expect_named(none, c("ticker", "date", "prev_close", "close", "log_ret", "pct_change"))
  expect_s3_class(none$date, "Date")
  expect_type(none$log_ret, "double")
})

test_that("hd_jumps finds a hand-made jump up and down, and ignores a zero previous close", {
  skip_if_not_installed("arrow")
  local_no_duckplyr_fallback()
  # AAA: 100, 100, 200 (+log 2 = 0.6931), 200, 50 (-log 4 = -1.3863).
  # ZZZ starts at 0: the next return divides by a zero previous close and is
  # not a number, so it is never flagged. ONE has a single row: no return.
  path <- withr::local_tempfile(fileext = ".parquet")
  write_ts_parquet(tibble::tibble(
    date = as.POSIXct(c("2024-01-01", "2024-01-02", "2024-01-03", "2024-01-12", "2024-01-13",
                        "2024-01-01", "2024-01-02", "2024-01-03", "2024-01-01"), tz = "UTC"),
    ticker = c(rep("AAA", 5), rep("ZZZ", 3), "ONE"),
    adjusted_close = c(100, 100, 200, 200, 50, 0, 10, 10, 5)
  ), path)
  local_equity_source(path)

  # ZZZ's zero price is reported (one price, one ticker); AAA's jumps are not
  # affected by it.
  expect_warning(got <- hd_jumps(threshold = 0.4), class = "hd_nonpositive_prices")
  expect_equal(got, tibble::tibble(
    ticker = c("AAA", "AAA"),
    date = as.Date(c("2024-01-13", "2024-01-03")),
    prev_close = c(200, 100), close = c(50, 200),
    log_ret = c(-1.3863, 0.6931), pct_change = c(-75, 100)
  ))
})

test_that("hd_jumps and hd_quality leave the return undefined at a non-positive price instead of erroring", {
  skip_if_not_installed("arrow")
  local_no_duckplyr_fallback()
  # The real equity_daily file holds negative back-adjusted prices. NEG: -1, -2
  # (no return is defined at or after a non-positive price), 4 (previous -2),
  # then 8 (+log 2, a real jump). Only that last return is defined.
  path <- withr::local_tempfile(fileext = ".parquet")
  write_ts_parquet(tibble::tibble(
    date = as.POSIXct(c("2024-01-01", "2024-01-02", "2024-01-03", "2024-01-04"), tz = "UTC"),
    ticker = "NEG", adjusted_close = c(-1, -2, 4, 8)
  ), path)
  local_equity_source(path)
  expect_warning(got <- hd_jumps(threshold = 0.4), class = "hd_nonpositive_prices")
  expect_equal(got$date, as.Date("2024-01-04"))
  expect_equal(got$log_ret, 0.6931)
  q <- hd_quality(jump_threshold = 0.4)
  expect_equal(q$n_jumps, 1)
  expect_equal(q$max_abs_log_ret, 0.693)
})

test_that("hd_quality counts every non-positive price per ticker, the first row included", {
  skip_if_not_installed("arrow")
  local_no_duckplyr_fallback()
  # NEG: -1 (first row), -2, 4, 8 => 2 prices at or below zero. ZER: 0 (first
  # row), 0, 5, 5 => 2. POS: all positive => 0. The pipeline drops each
  # ticker's first row before summarising, so a count made after that drop
  # would give NEG 1 and ZER 1.
  path <- withr::local_tempfile(fileext = ".parquet")
  d <- as.POSIXct(c("2024-01-01", "2024-01-02", "2024-01-03", "2024-01-04"), tz = "UTC")
  write_ts_parquet(tibble::tibble(
    date = rep(d, 3), ticker = rep(c("NEG", "ZER", "POS"), each = 4),
    adjusted_close = c(-1, -2, 4, 8,  0, 0, 5, 5,  1, 2, 3, 4)
  ), path)
  local_equity_source(path)
  q <- hd_quality(jump_threshold = 0.4)
  expect_identical(names(q)[ncol(q)], "n_nonpositive")
  expect_type(q$n_nonpositive, "double")
  got <- stats::setNames(q$n_nonpositive, q$ticker)
  expect_equal(got[c("NEG", "ZER", "POS")], c(NEG = 2, ZER = 2, POS = 0))
})

test_that("hd_jumps warns, with a class, when the file has non-positive prices", {
  skip_if_not_installed("arrow")
  local_no_duckplyr_fallback()
  path <- withr::local_tempfile(fileext = ".parquet")
  d <- as.POSIXct(c("2024-01-01", "2024-01-02", "2024-01-03", "2024-01-04"), tz = "UTC")
  write_ts_parquet(tibble::tibble(
    date = rep(d, 3), ticker = rep(c("NEG", "ZER", "POS"), each = 4),
    adjusted_close = c(-1, -2, 4, 8,  0, 0, 5, 5,  1, 2, 3, 4)
  ), path)
  local_equity_source(path)
  # 4 prices at or below zero, in 2 tickers.
  cnd <- expect_warning(hd_jumps(threshold = 0.4), class = "hd_nonpositive_prices")
  expect_match(conditionMessage(cnd), "4")
  expect_match(conditionMessage(cnd), "2")
  expect_match(conditionMessage(cnd), "hd_quality")
  # Snapshot the warning only: the printed tibble has an exact tie (NEG and POS
  # both 0.693) whose row order is not fixed.
  expect_snapshot(invisible(hd_jumps(threshold = 0.4)))
})

test_that("hd_jumps and hd_quality are clean on a series with only positive prices", {
  skip_if_not_installed("arrow")
  local_no_duckplyr_fallback()
  path <- withr::local_tempfile(fileext = ".parquet")
  write_ts_parquet(tibble::tibble(
    date = as.POSIXct(c("2024-01-01", "2024-01-02", "2024-01-03"), tz = "UTC"),
    ticker = "AAA", adjusted_close = c(100, 200, 200)
  ), path)
  local_equity_source(path)
  expect_no_warning(got <- hd_jumps(threshold = 0.4))
  expect_equal(nrow(got), 1L)
  expect_equal(hd_quality(jump_threshold = 0.4)$n_nonpositive, 0)
})

test_that("hd_jumps takes the threshold with six decimals, as the SQL version did", {
  skip_if_not_installed("arrow")
  local_no_duckplyr_fallback()
  path <- withr::local_tempfile(fileext = ".parquet")
  # One return of exactly log(1.5) = 0.4054651081...
  write_ts_parquet(tibble::tibble(
    date = as.POSIXct(c("2024-01-01", "2024-01-02"), tz = "UTC"),
    ticker = "AAA", adjusted_close = c(100, 150)
  ), path)
  local_equity_source(path)
  # 0.4054652 prints as 0.405465 with six decimals, which the return exceeds;
  # compared unrounded the return would not exceed it.
  expect_equal(nrow(hd_jumps(threshold = 0.4054652)), 1L)
  expect_equal(nrow(hd_jumps(threshold = 0.41)), 0L)
})

test_that("hd_jumps and hd_quality reject an unknown dataset", {
  expect_error(hd_jumps("no_such_dataset"), "Unknown dataset")
  expect_error(hd_quality("no_such_dataset"), "Unknown dataset")
})

test_that("hd_jumps and hd_quality run on the unmodified bundled sample (adjusted aliased at read time)", {
  skip_if_not_installed("arrow")
  local_no_duckplyr_fallback()
  local_sample_data()
  expect_s3_class(hd_jumps("equity_daily", threshold = 0.02, n = 5), "tbl_df")
  q <- hd_quality("equity_daily", jump_threshold = 0.02)
  expect_s3_class(q, "tbl_df")
  expect_gt(nrow(q), 0L)
})

test_that("hd_jumps and hd_quality give a clear error when the price column is missing", {
  skip_if_not_installed("arrow")
  local_no_duckplyr_fallback()
  path <- withr::local_tempfile(fileext = ".parquet")
  write_ts_parquet(tibble::tibble(
    date = as.POSIXct(c("2024-01-01", "2024-01-02"), tz = "UTC"),
    ticker = "AAA", price = c(1, 2)
  ), path)
  local_equity_source(path)
  expect_error(hd_jumps("equity_daily"), class = "hd_price_column_missing")
  expect_error(hd_quality("equity_daily"), "has no .adjusted_close. column",
               class = "hd_price_column_missing")
  # The wording is part of the interface (snapshot policy: cli_abort messages).
  expect_snapshot(error = TRUE, hd_quality("equity_daily"))
})

test_that("hd_jumps and hd_quality still read a file that already has adjusted_close", {
  skip_if_not_installed("arrow")
  local_no_duckplyr_fallback()
  path <- withr::local_tempfile(fileext = ".parquet")
  write_ts_parquet(tibble::tibble(
    date = as.POSIXct(c("2024-01-01", "2024-01-02"), tz = "UTC"),
    ticker = "AAA", adjusted_close = c(100, 200)
  ), path)
  local_equity_source(path)
  expect_equal(nrow(hd_jumps(threshold = 0.4)), 1L)
  expect_equal(hd_quality(jump_threshold = 0.4)$n_jumps, 1)
})

test_that("hd_jumps and hd_quality use close for a dataset without adjusted_close", {
  skip_if_not_installed("arrow")
  local_no_duckplyr_fallback()
  path <- withr::local_tempfile(fileext = ".parquet")
  write_ts_parquet(tibble::tibble(
    date = as.POSIXct(c("2024-01-01", "2024-01-02"), tz = "UTC"),
    ticker = "BTC", close = c(100, 200)
  ), path)
  local_equity_source(path)
  ds <- names(Filter(function(d) !("adjusted_close" %in% d$schema) && "close" %in% d$schema,
                     hd_datasets()))[1]
  skip_if(is.na(ds), "no close-only dataset in the registry")
  expect_equal(nrow(hd_jumps(ds, threshold = 0.4)), 1L)
  expect_equal(hd_quality(ds, jump_threshold = 0.4)$n_jumps, 1)
})

# --- hd_quality -------------------------------------------------------------

test_that("hd_quality matches a plain-R computation on the bundled sample rows", {
  skip_if_not_installed("arrow")
  local_no_duckplyr_fallback()
  eq <- local_sample_equity()

  thr <- 0.02
  res <- hd_quality(jump_threshold = thr)

  r <- oracle_returns(eq)
  r$gap <- as.numeric(r$date) / 86400 - r$prev_date / 86400
  want <- do.call(rbind, lapply(split(r, r$ticker), function(d) {
    tibble::tibble(
      ticker = d$ticker[1], n_obs = as.numeric(nrow(d)),
      first_date = format(min(d$date), "%Y-%m-%d %H:%M:%S", tz = "UTC"),
      last_date = format(max(d$date), "%Y-%m-%d %H:%M:%S", tz = "UTC"),
      n_jumps = sum(abs(d$log_ret) > thr, na.rm = TRUE),
      max_abs_log_ret = round(max(abs(d$log_ret), na.rm = TRUE), 3),
      n_gaps_5d = sum(d$gap > 5, na.rm = TRUE),
      # every row of the ticker, the first included
      n_nonpositive = as.numeric(sum(eq$adjusted_close[eq$ticker == d$ticker[1]] <= 0, na.rm = TRUE))
    )
  }))
  expect_equal(res[order(res$ticker), ], want[order(want$ticker), ], ignore_attr = TRUE)
  # n_obs and the counts were doubles; the dates are text.
  expect_type(res$n_obs, "double")
  expect_type(res$first_date, "character")
  # Most jumps first; among equal counts, the largest move first.
  expect_false(is.unsorted(-res$n_jumps))
  same <- res$n_jumps[-1] == res$n_jumps[-nrow(res)]
  expect_true(all(diff(res$max_abs_log_ret)[same] <= 0))
})

test_that("hd_quality counts jumps and gaps over 5 days on hand-made rows, TIMESTAMP and DATE alike", {
  skip_if_not_installed("arrow")
  local_no_duckplyr_fallback()
  # AAA: returns 0, +0.6931, 0, -1.3863 => 2 jumps above 0.4, max 1.386;
  #      the 9-day step from 01-03 to 01-12 is one gap over 5 days.
  # ZZZ: first close 0 => its first return is undefined; 2 observations
  #      with a previous close, 0 jumps, max |log return| 0 (one defined return).
  # ONE: a single row, no return, so it is absent.
  days <- c("2024-01-01", "2024-01-02", "2024-01-03", "2024-01-12", "2024-01-13",
            "2024-01-01", "2024-01-02", "2024-01-03", "2024-01-01")
  tick <- c(rep("AAA", 5), rep("ZZZ", 3), "ONE")
  px <- c(100, 100, 200, 200, 50, 0, 10, 10, 5)
  # ZZZ's first close is 0: one non-positive price, on its first row.
  want <- function(first, last) tibble::tibble(
    ticker = c("AAA", "ZZZ"), n_obs = c(4, 2),
    first_date = c(first[1], first[2]), last_date = c(last[1], last[2]),
    n_jumps = c(2, 0), max_abs_log_ret = c(1.386, 0), n_gaps_5d = c(1, 0),
    n_nonpositive = c(0, 1)
  )

  ts_path <- withr::local_tempfile(fileext = ".parquet")
  write_ts_parquet(tibble::tibble(
    date = as.POSIXct(days, tz = "UTC"), ticker = tick, adjusted_close = px
  ), ts_path)
  local_equity_source(ts_path)
  expect_equal(hd_quality(jump_threshold = 0.4),
               want(c("2024-01-02 00:00:00", "2024-01-02 00:00:00"),
                    c("2024-01-13 00:00:00", "2024-01-03 00:00:00")))

  date_path <- withr::local_tempfile(fileext = ".parquet")
  arrow::write_parquet(tibble::tibble(
    date = as.Date(days), ticker = tick, adjusted_close = px
  ), date_path)
  local_equity_source(date_path)
  expect_equal(hd_quality(jump_threshold = 0.4),
               want(c("2024-01-02", "2024-01-02"), c("2024-01-13", "2024-01-03")))
})

test_that("hd_quality counts calendar-day boundaries crossed, on TIMESTAMPTZ, TIMESTAMP and DATE alike", {
  skip_if_not_installed("arrow")
  local_no_duckplyr_fallback()
  # The gap is the number of calendar-day boundaries crossed (datediff's
  # meaning), not elapsed 24-hour periods, and it needs no DuckDB extension.
  # One pair of rows per ticker, constant price, so only the gap varies:
  #   AAA: 1969-12-30 18:00 -> 1970-01-05 06:00 = 6 boundaries (5.5 days
  #        elapsed, and before 1970: a day count that truncates instead of
  #        flooring would give 5)                              => over 5 days
  #   BBB: 2024-01-01 23:00 -> 2024-01-07 01:00 = 6 boundaries (5 days 2 hours
  #        elapsed)                                            => over 5 days
  #   CCC: 2024-02-01 00:30 -> 2024-02-06 23:30 = 5 boundaries (5 days 23 hours
  #        elapsed)                                            => not over 5
  # For the DATE column the same pairs lose their time of day: 6, 6 and 5.
  tick <- rep(c("AAA", "BBB", "CCC"), each = 2)
  px <- rep(100, 6)
  stamps <- c("1969-12-30 18:00:00", "1970-01-05 06:00:00",
              "2024-01-01 23:00:00", "2024-01-07 01:00:00",
              "2024-02-01 00:30:00", "2024-02-06 23:30:00")
  days <- c("1969-12-30", "1970-01-05", "2024-01-01", "2024-01-07",
            "2024-02-01", "2024-02-06")
  gaps <- function() {
    res <- hd_quality()
    res <- res[order(res$ticker), ]
    stats::setNames(res$n_gaps_5d, res$ticker)
  }
  want <- c(AAA = 1, BBB = 1, CCC = 0)

  # TIMESTAMP WITH TIME ZONE: what arrow writes for a UTC POSIXct, and the
  # type of the bundled equity sample.
  tz_path <- withr::local_tempfile(fileext = ".parquet")
  arrow::write_parquet(tibble::tibble(
    date = as.POSIXct(stamps, tz = "UTC"), ticker = tick, adjusted_close = px
  ), tz_path)
  local_equity_source(tz_path)
  expect_equal(gaps(), want)

  # Zone-less TIMESTAMP.
  ts_path <- withr::local_tempfile(fileext = ".parquet")
  write_ts_parquet(tibble::tibble(
    date = as.POSIXct(stamps, tz = "UTC"), ticker = tick, adjusted_close = px
  ), ts_path)
  local_equity_source(ts_path)
  expect_equal(gaps(), want)

  # DATE.
  date_path <- withr::local_tempfile(fileext = ".parquet")
  arrow::write_parquet(tibble::tibble(
    date = as.Date(days), ticker = tick, adjusted_close = px
  ), date_path)
  local_equity_source(date_path)
  expect_equal(gaps(), want)
})
