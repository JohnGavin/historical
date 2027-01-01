library(testthat)

# hd_download() fetched hf:// addresses with download.file(), which cannot read
# them (#1263). These tests run without network: the downloader is mocked.

test_that("hf:// addresses translate to https resolve URLs; anything else aborts", {
  to_https <- historicaldata:::hd_hf_https_url
  expect_identical(
    to_https("hf://datasets/owner/repo/equity_daily.parquet"),
    "https://huggingface.co/datasets/owner/repo/resolve/main/equity_daily.parquet"
  )
  expect_identical(
    to_https("hf://datasets/owner/repo@abc123/hyperliquid/hl_perp_daily.parquet"),
    "https://huggingface.co/datasets/owner/repo/resolve/abc123/hyperliquid/hl_perp_daily.parquet"
  )
  expect_snapshot(to_https("https://example.org/x.parquet"), error = TRUE)
  expect_error(to_https(NA_character_), class = "rlang_error")
  expect_error(to_https("hf://datasets/owner/repo"), class = "rlang_error")
})

test_that("a failed download gives NA for that name, a warning and no file", {
  cache <- withr::local_tempdir()
  withr::local_envvar(HD_CACHE_DIR = cache, HD_USE_SAMPLE_DATA = "")
  testthat::local_mocked_bindings(
    hd_download_file = function(url, dest) {
      writeLines("partial", dest)  # the downloader leaves a stub behind, then fails
      stop("cannot open URL: HTTP status was '404 Not Found'")
    }
  )
  expect_snapshot(
    res <- suppressMessages(hd_download("fundamentals"))
  )
  expect_true(is.na(res[["fundamentals"]]))
  expect_identical(list.files(cache, all.files = TRUE, no.. = TRUE), character(0))
  # An unknown name is NA too, not an empty string.
  res2 <- suppressWarnings(suppressMessages(hd_download("no_such_dataset")))
  expect_true(is.na(res2[["no_such_dataset"]]))
})

test_that("a successful download lands in the cache under its name; a cache hit skips", {
  cache <- withr::local_tempdir()
  withr::local_envvar(HD_CACHE_DIR = cache, HD_USE_SAMPLE_DATA = "")
  urls <- character(0)
  testthat::local_mocked_bindings(
    hd_download_file = function(url, dest) {
      urls <<- c(urls, url)
      writeLines("bytes", dest)
      invisible(0L)
    }
  )
  res <- suppressMessages(hd_download("crypto_daily"))
  expect_identical(unname(res), file.path(cache, "crypto_daily.parquet"))
  expect_true(file.exists(res[["crypto_daily"]]))
  expect_match(urls, "^https://huggingface\\.co/datasets/.+/resolve/main/crypto_daily\\.parquet$")
  # Second call: cache hit, the downloader is not called again.
  suppressMessages(hd_download("crypto_daily"))
  expect_length(urls, 1L)
  # force = TRUE downloads again.
  suppressMessages(hd_download("crypto_daily", force = TRUE))
  expect_length(urls, 2L)
  # No half-written file is left in the cache folder.
  expect_identical(list.files(cache), "crypto_daily.parquet")
})

test_that("dataset = NULL fetches every hf:// dataset except the hl_* tables", {
  cache <- withr::local_tempdir()
  withr::local_envvar(HD_CACHE_DIR = cache, HD_USE_SAMPLE_DATA = "")
  fetched <- character(0)
  testthat::local_mocked_bindings(
    hd_download_file = function(url, dest) {
      fetched <<- c(fetched, url)
      writeLines("bytes", dest)
      invisible(0L)
    }
  )
  res <- suppressMessages(hd_download())
  reg <- hd_datasets()
  has_hf <- vapply(reg, function(e) !is.na(e$url) && startsWith(e$url, "hf://"), logical(1))
  expected <- setdiff(names(reg)[has_hf], grep("^hl_", names(reg), value = TRUE))
  expect_setequal(names(res), expected)
  expect_false(any(grepl("^hl_", names(res))))
  expect_false(any(grepl("/hyperliquid/", fetched, fixed = TRUE)))
  expect_false(any(c("jst_macrohistory", "alphavantage_daily") %in% names(res)))
  # An hl_* table is fetched only when it is named.
  res_hl <- suppressMessages(hd_download("hl_perp_dexs"))
  expect_match(fetched[length(fetched)], "/resolve/main/hyperliquid/perp_dexs\\.parquet$")
  expect_false(is.na(res_hl[["hl_perp_dexs"]]))
})
