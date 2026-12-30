# Tests for R/metadata.R: hd_search() and hd_exchanges() (issue #1272, step C3).
#
# They read the `metadata` dataset through hd_dataset_source(), so
# HD_USE_SAMPLE_DATA (local_sample_data()) points them at the bundled
# metadata_sample.parquet and they run offline. Each test also forbids a silent
# fall-back from duckplyr to plain R (local_no_duckplyr_fallback()): on the
# remote file a fall-back would download it all. duckplyr is NOT attached here.

sample_metadata <- function() {
  arrow::read_parquet(historicaldata:::hd_sample_path("metadata"))
}

# The rows a pattern should select, worked out in plain R: the ticker matches
# the pattern, or the lower-cased name matches the lower-cased pattern.
oracle_search <- function(md, pattern, dataset = NULL) {
  hit <- grepl(pattern, md$ticker) | grepl(tolower(pattern), tolower(md$long_name))
  hit[is.na(hit)] <- FALSE
  if (!is.null(dataset)) hit <- hit & md$dataset == dataset
  out <- md[hit, ]
  out[order(out$dataset, out$ticker), ]
}

test_that("hd_search selects the same rows as a plain-R regex search, sorted by dataset then ticker", {
  skip_if_not_installed("arrow")
  local_sample_data()
  local_no_duckplyr_fallback()
  md <- sample_metadata()

  for (pat in c("^A", "^AAPL$", "bitcoin", "[A-Z]{4}$", "Inc")) {
    got <- hd_search(pat)
    want <- oracle_search(md, pat)
    expect_gt(nrow(want), 0L)
    expect_equal(got$ticker, want$ticker, info = pat)
    expect_equal(got$dataset, want$dataset, info = pat)
    expect_named(got, names(md))
  }
  expect_s3_class(hd_search("^A"), "tbl_df")
})

test_that("hd_search turns a glob into a regex and can be limited to one dataset", {
  skip_if_not_installed("arrow")
  local_sample_data()
  local_no_duckplyr_fallback()
  md <- sample_metadata()

  expect_equal(hd_search("*coin*"), hd_search("coin"))
  one <- hd_search("^", dataset = "crypto_daily")
  expect_setequal(one$ticker, md$ticker[md$dataset == "crypto_daily"])
  expect_true(all(one$dataset == "crypto_daily"))
  expect_equal(nrow(hd_search("^", dataset = "no_such_dataset")), 0L)
})

test_that("hd_search returns an empty table with every column when nothing matches", {
  skip_if_not_installed("arrow")
  local_sample_data()
  local_no_duckplyr_fallback()
  md <- sample_metadata()

  none <- hd_search("zzzqqq")
  expect_equal(nrow(none), 0L)
  expect_named(none, names(md))
  expect_type(none$ticker, "character")
})

test_that("hd_search treats a quote-laden pattern as data, not SQL", {
  skip_if_not_installed("arrow")
  local_sample_data()
  local_no_duckplyr_fallback()

  expect_equal(nrow(hd_search("x'; DROP TABLE metadata;--")), 0L)
  expect_equal(nrow(hd_search("\\' OR 1=1 --", dataset = "a'b")), 0L)
  expect_gt(nrow(hd_search("^AAPL$")), 0L)   # the data is untouched
})

test_that("hd_exchanges counts tickers and lists the datasets per exchange", {
  skip_if_not_installed("arrow")
  local_sample_data()
  local_no_duckplyr_fallback()
  md <- sample_metadata()

  got <- hd_exchanges()
  want <- stats::aggregate(
    ticker ~ exchange + full_exchange, data = md, FUN = length)
  expect_equal(nrow(got), nrow(want))
  expect_named(got, c("exchange", "full_exchange", "n_tickers", "datasets"))
  expect_type(got$n_tickers, "double")
  expect_false(is.unsorted(rev(got$n_tickers)))
  for (i in seq_len(nrow(got))) {
    sel <- md$exchange == got$exchange[i] & md$full_exchange == got$full_exchange[i]
    expect_equal(got$n_tickers[i], sum(sel))
    expect_equal(got$datasets[i], paste(sort(unique(md$dataset[sel])), collapse = ", "))
  }
})

test_that("hd_exchanges can be limited to one dataset, and is empty for an unknown one", {
  skip_if_not_installed("arrow")
  local_sample_data()
  local_no_duckplyr_fallback()
  md <- sample_metadata()

  crypto <- hd_exchanges("crypto_daily")
  expect_equal(sum(crypto$n_tickers), sum(md$dataset == "crypto_daily"))
  expect_true(all(crypto$datasets == "crypto_daily"))

  none <- hd_exchanges("no_such_dataset")
  expect_equal(nrow(none), 0L)
  expect_named(none, c("exchange", "full_exchange", "n_tickers", "datasets"))
  expect_type(none$n_tickers, "double")
})
