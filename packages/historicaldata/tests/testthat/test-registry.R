test_that("hd_datasets returns expected structure", {
  ds <- hd_datasets()
  expect_type(ds, "list")
  expect_true(length(ds) >= 2)
  expect_named(ds, c("equity_daily", "crypto_daily", "crypto_volume_daily", "macro_daily", "factors", "macro_vintages", "metadata", "metadata_amendments", "fundamentals", "jst_macrohistory", "alphavantage_daily", "kraken_ohlcvt",
                    paste0("hl_", c("perp_daily", "perp_hourly", "perp_15m", "spot_daily",
                                    "spot_hourly", "spot_15m", "perp_4h", "spot_4h",
                                    "perp_funding", "perp_funding_daily", "perp_oi_snapshot",
                                    "perp_dexs", "perp_markets", "perp_dex_params"))),
               ignore.order = TRUE)

  # Each dataset has required fields
  for (nm in names(ds)) {
    expect_true(all(c("url", "schema", "frequency", "description") %in% names(ds[[nm]])),
                info = paste("Missing fields in", nm))
    expect_type(ds[[nm]]$url, "character")
    expect_type(ds[[nm]]$schema, "character")
  }
})

test_that("every entry declares expected_update_days and date_column (#863)", {
  ds <- hd_datasets()
  for (nm in names(ds)) {
    e <- ds[[nm]]
    expect_true(all(c("expected_update_days", "date_column") %in% names(e)),
                info = paste("Missing cadence fields in", nm))
    d <- e$expected_update_days
    expect_true(identical(d, "archived") || identical(d, "no-scheduled-refresh") ||
                  (is.numeric(d) && length(d) == 1L && (is.na(d) || d > 0)),
                info = paste("expected_update_days must be a positive number, NA, 'archived' or 'no-scheduled-refresh':", nm))
    col <- e$date_column
    expect_true(is.character(col) && length(col) == 1L, info = paste("date_column type:", nm))
    # A declared date column must be a column the schema lists.
    if (!is.na(col)) {
      expect_true(col %in% e$schema, info = paste("date_column not in schema:", nm))
    }
  }
  # The archived set is pinned: adding or dropping a name is a reviewed diff.
  # equity_daily and macro_daily: frozen snapshots (docs/DATA_SOURCING_LESSONS.md).
  # jst_macrohistory, alphavantage_daily, fundamentals: #1282 (reasons in the
  # roxygen of hd_datasets()).
  is_arch <- vapply(ds, function(e) identical(e$expected_update_days, "archived"),
                    logical(1))
  expect_setequal(names(ds)[is_arch],
                  c("equity_daily", "macro_daily", "jst_macrohistory",
                    "alphavantage_daily", "fundamentals"))
  expect_false(any(vapply(ds[is_arch], function(e) !is.null(e$no_scheduled_refresh_reason),
                          logical(1))))
  # crypto_daily is refreshed daily by .github/workflows/crypto-daily.yml.
  expect_identical(ds$crypto_daily$expected_update_days, 1L)
  # crypto_volume_daily is refreshed daily by .github/workflows/crypto-volume-daily.yml (#871).
  expect_identical(ds$crypto_volume_daily$expected_update_days, 1L)
  expect_identical(ds$crypto_volume_daily$date_column, "date")
  expect_identical(
    ds$crypto_volume_daily$schema,
    c("date", "ticker", "volume_usd", "volume_type", "source", "updated_at")
  )
  expect_match(ds$crypto_volume_daily$url,
               "^hf://datasets/.+/crypto_volume_daily\\.parquet$")
  expect_match(ds$crypto_volume_daily$description, "GLOBAL volume")
  # No documented schedule and nothing refreshes it -> a named value, not an invented number.
  expect_identical(ds$factors$expected_update_days, "no-scheduled-refresh")
  # No observation-date column.
  for (nm in c("metadata", "metadata_amendments", "jst_macrohistory",
               "fundamentals", "kraken_ohlcvt")) {
    expect_true(is.na(ds[[nm]]$date_column), info = nm)
  }
})

test_that("no-scheduled-refresh is a closed, reviewed set, each with a reason (#863)", {
  ds <- hd_datasets()
  is_nsr <- vapply(ds, function(e) identical(e$expected_update_days, "no-scheduled-refresh"),
                   logical(1))
  # Adding a name here is a reviewed diff: a new dataset with a bare NA stays
  # could-not-decide in scripts/check_dataset_cadence.R until someone decides.
  expect_setequal(names(ds)[is_nsr],
                  c("factors", "metadata", "macro_vintages", "metadata_amendments",
                    "kraken_ohlcvt"))
  for (nm in names(ds)[is_nsr]) {
    why <- ds[[nm]]$no_scheduled_refresh_reason
    expect_true(is.character(why) && length(why) == 1L && !is.na(why) && nzchar(trimws(why)),
                info = paste("no_scheduled_refresh_reason missing or empty:", nm))
    # The stated fact is checkable: no workflow names this dataset's refresh.
    expect_null(ds[[nm]]$refresh_workflow, info = nm)
  }
  # The reason field exists nowhere else, and no entry is left with a bare NA cadence.
  others <- ds[!is_nsr]
  expect_false(any(vapply(others, function(e) !is.null(e$no_scheduled_refresh_reason), logical(1))))
  expect_false(any(vapply(ds, function(e) isTRUE(is.na(e$expected_update_days)), logical(1))))
})

test_that("refresh_workflow is set only for the proved datasets (#863)", {
  ds <- hd_datasets()
  has <- names(ds)[vapply(ds, function(e) !is.null(e$refresh_workflow), logical(1))]
  hl <- grep("^hl_", names(ds), value = TRUE)
  expect_setequal(has, c("crypto_daily", "crypto_volume_daily", hl))
  expect_identical(ds$crypto_daily$refresh_workflow, "crypto-daily.yml")
  expect_identical(ds$crypto_volume_daily$refresh_workflow, "crypto-volume-daily.yml")
  for (nm in hl) expect_identical(ds[[nm]]$refresh_workflow, "hl-weekly.yml", info = nm)
  # The data-poll matrix can be green while one source failed: never named.
  expect_false(any(vapply(ds, function(e) identical(e$refresh_workflow, "data-poll.yml"),
                          logical(1))))
  # A named workflow must exist, when the repo's workflow folder is reachable.
  wf_dir <- tryCatch(file.path(here::here(), ".github", "workflows"), error = function(e) "")
  if (dir.exists(wf_dir)) {
    for (w in unique(unlist(lapply(ds, `[[`, "refresh_workflow")))) {
      expect_true(file.exists(file.path(wf_dir, w)), info = w)
    }
  }
})

test_that("detect_dataset classifies tickers correctly", {
  expect_equal(historicaldata:::detect_dataset("BTC"), "crypto_daily")
  expect_equal(historicaldata:::detect_dataset("ETH"), "crypto_daily")
  expect_equal(historicaldata:::detect_dataset("SOL"), "crypto_daily")
  expect_equal(historicaldata:::detect_dataset("AAPL"), "equity_daily")
  expect_equal(historicaldata:::detect_dataset("MSFT"), "equity_daily")
})

test_that("hd_cache_path returns a path", {
  path <- hd_cache_path()
  expect_type(path, "character")
  expect_true(nzchar(path))
})

test_that("hd_datasets snapshot", {
  expect_snapshot(str(hd_datasets()))
})

test_that("registry schema matches actual parquet columns for sample-backed datasets", {
  # Hermetic version (#580 Phase 2): checks only the registry entries that
  # have a bundled sample fixture (see hd_sample_path()). The full-coverage
  # version against every registry entry (including non-parquet datasets
  # like jst_macrohistory and alphavantage_daily) is preserved, unchanged,
  # in test-remote-live.R (opt-in via HD_TEST_LIVE=1).
  local_sample_data()

  ds_list <- hd_datasets()
  sample_backed <- c("equity_daily", "crypto_daily", "macro_daily", "factors", "metadata",
                     "fundamentals")  # #865: schema must list cik
  for (nm in intersect(names(ds_list), sample_backed)) {
    ds <- ds_list[[nm]]
    actual_cols <- duckplyr::read_parquet_duckdb(historicaldata:::hd_dataset_source(nm)) |>
      utils::head(1) |>
      dplyr::collect() |>
      names()
    # Apply the same backward-compat alias that hd_lazy()/hd_ohlcv_single()
    # applies at read time (#325 / #397): parquets written before the rename
    # still contain 'adjusted'; the schema declares the post-alias canonical
    # name 'adjusted_close'.  Normalise before comparing so this test checks
    # the caller-visible schema, not the raw parquet column names.
    if ("adjusted" %in% actual_cols && !("adjusted_close" %in% actual_cols)) {
      actual_cols[actual_cols == "adjusted"] <- "adjusted_close"
    }
    missing_from_parquet <- setdiff(ds$schema, actual_cols)
    extra_in_parquet     <- setdiff(actual_cols, ds$schema)
    msg <- paste0(
      "dataset '", nm, "': ",
      if (length(missing_from_parquet)) paste("in schema not in parquet:", paste(missing_from_parquet, collapse=", ")),
      if (length(extra_in_parquet))     paste("in parquet not in schema:", paste(extra_in_parquet, collapse=", "))
    )
    expect_true(
      setequal(actual_cols, ds$schema),
      label = msg
    )
  }
})
