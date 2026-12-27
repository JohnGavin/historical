testthat::local_edition(3)
hx_load_harness()

test_that("market rule file reads and has the four keys", {
  r <- hx_read_rule(here::here("data", "harness", "market_rule.csv"))
  expect_setequal(names(r), c("min_median_traded_usd", "window_days", "crypto_top_n", "min_bars"))
  bad <- withr::local_tempfile(fileext = ".csv")
  writeLines(c("key,value,reason", "window_days,90,x"), bad)
  expect_error(hx_read_rule(bad), "exactly the keys")
})

test_that("C2: market selection as of a date ignores later bars and later volumes", {
  tabs <- hx_synth_tables(seed = 2)
  rule <- hx_test_rule()
  d0 <- as.Date("2025-06-01")
  a <- hx_markets_asof(tabs$daily, tabs$markets, d0, rule)
  changed <- tabs$daily
  late <- changed$date >= d0
  changed$close[late] <- changed$close[late] * 7
  changed$volume_base[late] <- 1e-9
  b <- hx_markets_asof(changed, tabs$markets, d0, rule)
  expect_identical(a, b)
  expect_equal(nrow(a), 5L)
  expect_lte(max(a$rank_in_class), 5L)
})

test_that("a market delisted later is still eligible earlier, and a thin one is not", {
  tabs <- hx_synth_tables(seed = 3, coins = LETTERS[1:6])
  tabs$daily <- tabs$daily[!(tabs$daily$coin == "F" & tabs$daily$date > as.Date("2025-07-01")), ]
  tabs$markets$is_delisted[tabs$markets$coin == "F"] <- TRUE
  tabs$daily$volume_base[tabs$daily$coin == "E"] <- 1e-6
  a <- hx_markets_asof(tabs$daily, tabs$markets, as.Date("2025-06-01"), hx_test_rule())
  expect_true("F" %in% a$coin)
  expect_false("E" %in% a$coin)
  expect_false("F" %in% hx_markets_asof(tabs$daily, tabs$markets, as.Date("2025-10-01"),
                                       hx_test_rule())$coin)
  expect_equal(hx_delisted_without_bars(tabs$daily, tabs$markets)$n_without_bars, 0L)
})

test_that("C5: a request past the data cut aborts, also through market selection", {
  cut <- bt_partition_dates()$equity$holdout_end
  tabs <- hx_synth_tables(seed = 4, last = cut)
  expect_error(hx_prices("A", "1d", as.Date("2026-01-01"), cut + 1, HX_TEST_SHA, tables = tabs),
               "after the data cut")
  expect_error(hx_markets_asof(tabs$daily, tabs$markets, cut + 5, hx_test_rule(), cut),
               "after the data cut")
  later <- hx_synth_tables(seed = 4, last = cut + 30)
  expect_error(hx_read_tables(HX_TEST_SHA, hx_synth_source(later), cut = cut + 30) |>
                 (\(t) hx_markets_asof(t$daily, t$markets, cut, hx_test_rule(), cut))(),
               "after the data cut")
  leaky <- function(table, version, cut) later[[c(perp_daily = "daily",
    perp_funding_daily = "funding", perp_markets = "markets")[[table]]]]
  expect_error(hx_read_tables(HX_TEST_SHA, leaky, cut = cut), "after the data cut|rows after")
})

test_that("hx_prices: shape, gaps, missing funding, and the aborting checks", {
  tabs <- hx_synth_tables(seed = 5)
  tabs$daily <- tabs$daily[!(tabs$daily$coin == "A" & tabs$daily$date == as.Date("2025-03-03")), ]
  tabs$funding <- tabs$funding[!(tabs$funding$coin == "A" & tabs$funding$date == as.Date("2025-03-04")), ]
  p <- hx_prices("A", "1d", as.Date("2025-03-01"), as.Date("2025-03-31"), HX_TEST_SHA, tables = tabs)
  expect_named(p, c("date", "open", "high", "low", "close", "volume_usd", "funding", "source"))
  expect_equal(attr(p, "gaps"), as.Date("2025-03-03"))
  expect_equal(attr(p, "missing_funding"), as.Date("2025-03-04"))
  expect_true(is.na(p$funding[p$date == as.Date("2025-03-04")]))
  expect_equal(nrow(p), 30L)
  expect_error(hx_prices("A", "4h", as.Date("2025-03-01"), as.Date("2025-03-31"), HX_TEST_SHA, tables = tabs),
               "not available")
  expect_error(hx_prices("A", "1d", as.Date("2025-03-01"), as.Date("2025-03-31"), "main", tables = tabs),
               "40-character")
  dup <- tabs; dup$daily <- rbind(dup$daily, dup$daily[dup$daily$coin == "A" & dup$daily$date == as.Date("2025-03-10"), ])
  expect_error(hx_prices("A", "1d", as.Date("2025-03-01"), as.Date("2025-03-31"), HX_TEST_SHA, tables = dup),
               "duplicate")
  neg <- tabs; neg$daily$close[neg$daily$coin == "A" & neg$daily$date == as.Date("2025-03-10")] <- -1
  expect_error(hx_prices("A", "1d", as.Date("2025-03-01"), as.Date("2025-03-31"), HX_TEST_SHA, tables = neg),
               "non-positive")
  hl <- tabs; hl$daily$high[hl$daily$coin == "A" & hl$daily$date == as.Date("2025-03-10")] <- 1
  expect_error(hx_prices("A", "1d", as.Date("2025-03-01"), as.Date("2025-03-31"), HX_TEST_SHA, tables = hl),
               "high below")
})

test_that("study file: unknown and missing fields abort; trial ids are stable", {
  f <- here::here("studies", "trend_crypto5.yaml")
  s <- hx_read_study(f)
  tr <- hx_expand(s)
  expect_equal(nrow(tr), 72L)
  expect_equal(anyDuplicated(tr$trial_id), 0L)
  expect_identical(hx_expand(s)$trial_id, tr$trial_id)
  expect_true(hx_primary_id(s, tr) %in% tr$trial_id)
  h <- hx_study_hash(s, tr)
  s2 <- s; s2$claim <- paste(s$claim, "more")
  expect_false(identical(h, hx_study_hash(s2, hx_expand(s2))))
  s3 <- s; s3$params$lookback <- s$params$lookback[-1]
  expect_false(identical(h, hx_study_hash(s3, hx_expand(s3))))
  txt <- readLines(f)
  w <- withr::local_tempfile(fileext = ".yaml")
  writeLines(c(txt, "surprise: 1"), w)
  expect_error(hx_read_study(w), "wrong fields")
  writeLines(txt[!startsWith(txt, "capital_usd")], w)
  expect_error(hx_read_study(w), "wrong fields")
  # kill criterion must not be returns based
  expect_false(grepl("underperform|sharpe|drawdown|[0-9]+ years? of", s$kill_criterion, ignore.case = TRUE))
})
