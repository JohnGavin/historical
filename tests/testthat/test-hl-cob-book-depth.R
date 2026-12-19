testthat::local_edition(3)
# Order-book depth at three fixed trade sizes (#1103): R/hl_cob_inputs.R (fill cost, summary,
# read step) and its place in the cost-of-beta table (R/hl_cob_table.R). Hand-built books, no network.

source(here::here("R/hl_cob_inputs.R"))
source(here::here("R/hl_cob_table.R"))

# A hand-checkable 3-level book. Prices in USD, sizes in COIN units.
#   asks 100 x 5 (500 USD), 101 x 5 (505 USD), 102 x 5 (510 USD)   total 1,515 USD
#   bids  99 x 5 (495 USD),  98 x 5 (490 USD),  97 x 5 (485 USD)   total 1,470 USD
#   mid = 99.5
.b <- list(bid_px = c(99, 98, 97), bid_sz = c(5, 5, 5), ask_px = c(100, 101, 102), ask_sz = c(5, 5, 5))
.fc <- function(sizes, b = .b) {
  hl_book_fill_cost(b$bid_px, b$bid_sz, b$ask_px, b$ask_sz, sizes)
}

test_that("the three sizes are the fixed home constant, in USD notional", {
  expect_identical(.HL_COB_DEPTH_SIZES_USD, c(1000, 10000, 100000))
})

test_that("a size inside the touch fills at the touch; exact cost against mid", {
  f <- .fc(400)
  buy <- f[f$side == "buy", ]
  sell <- f[f$side == "sell", ]
  # 400 USD < the 500 USD at the best ask: fills at exactly 100; cost (100 / 99.5 - 1) * 1e4
  expect_equal(buy$fill_px, 100)
  expect_equal(buy$cost_bps, (100 / 99.5 - 1) * 1e4)
  expect_equal(buy$cost_bps, 50.25125628, tolerance = 1e-8)
  expect_equal(sell$fill_px, 99)
  expect_equal(sell$cost_bps, (1 - 99 / 99.5) * 1e4)
  expect_true(is.na(buy$reason))
})

test_that("a size that eats two levels fills at the volume-weighted price (hand arithmetic)", {
  f <- .fc(1000)
  buy <- f[f$side == "buy", ]
  sell <- f[f$side == "sell", ]
  # Buy 1,000 USD: all 5 at 100 (500 USD), then 500 USD at 101 = 4.950495 coin; qty 9.950495
  expect_equal(buy$fill_px, 1000 / (5 + 500 / 101))
  expect_equal(buy$fill_px, 100.4975124, tolerance = 1e-7)
  expect_equal(buy$cost_bps, (100.4975124 / 99.5 - 1) * 1e4, tolerance = 1e-6)
  # Sell 1,000 USD: 495 USD at 99 (5 coin), then 505 USD at 98 = 5.153061 coin: needs 490 USD
  # at 98 and only 5 coin are there, so it reaches the third level (97)
  expect_equal(sell$fill_px, 1000 / (5 + 5 + 15 / 97))
  expect_equal(sell$fill_px, 1000 / (10 + 15 / 97))
})

test_that("a sell that eats two levels fills at the volume-weighted bid", {
  f <- .fc(800)
  sell <- f[f$side == "sell", ]
  # 495 USD at 99 (5 coin), then 305 USD at 98 = 3.112245 coin: qty 8.112245
  expect_equal(sell$fill_px, 800 / (5 + 305 / 98))
  expect_equal(sell$cost_bps, (1 - 800 / (5 + 305 / 98) / 99.5) * 1e4)
  expect_true(sell$cost_bps > 0)
})

test_that("a book too thin for the size gives NA and says why", {
  f <- .fc(100000)
  expect_true(all(is.na(f$fill_px)))
  expect_true(all(is.na(f$cost_bps)))
  expect_match(f$reason[f$side == "buy"], "book too thin: 3 levels hold 1,515 USD, size is 100,000 USD")
  expect_match(f$reason[f$side == "sell"], "3 levels hold 1,470 USD")
  # the exact edge: the whole book is fillable
  g <- .fc(1515)
  expect_false(is.na(g$fill_px[g$side == "buy"]))
  expect_equal(g$fill_px[g$side == "buy"], 1515 / 15)
})

test_that("the default sizes come back per side, read as USD and not as coin units", {
  deep <- list(bid_px = c(99, 98), bid_sz = c(1e5, 1e5), ask_px = c(100, 101), ask_sz = c(1e5, 1e5))
  f <- .fc(.HL_COB_DEPTH_SIZES_USD, deep)
  expect_equal(nrow(f), 6L)
  # Unit guard: read as 100,000 COIN units, the size would use up the 1e5 coin at the best ask
  # and walk into the next level; read as USD it is 1,000 coin at 100, so it fills at the touch.
  expect_equal(f$fill_px[f$side == "buy" & f$size_usd == 1e5], 100)
  expect_equal(f$fill_px[f$side == "sell" & f$size_usd == 1e5], 99)
})

test_that("an unusable book or size aborts", {
  expect_error(hl_book_fill_cost(c(97, 98), c(1, 1), c(100, 101), c(1, 1)), "not usable")  # bids rising
  expect_error(hl_book_fill_cost(c(101), 1, c(100), 1), "not usable")                      # crossed
  expect_error(hl_book_fill_cost(c(99), 0, c(100), 1), "not usable")                       # zero size
  expect_error(.fc(-5), "positive")
})

test_that("quoted spread is the touch width over the mid", {
  expect_equal(hl_book_quoted_spread_bps(99, 100), 1 / 99.5 * 1e4)
})

# ── Summary across snapshots ────────────────────────────────────────────────

.snap <- function(coin, b = .b, nsf = 0L, dex = "") {
  tibble::tibble(dex = dex, coin = coin, n_sig_figs = nsf,
                 bid_px = list(b$bid_px), bid_sz = list(b$bid_sz),
                 ask_px = list(b$ask_px), ask_sz = list(b$ask_sz))
}
.thin_b <- list(bid_px = c(99), bid_sz = c(1), ask_px = c(100), ask_sz = c(1))   # 100 USD a side

test_that("a thin snapshot counts as infinite cost, never skipped", {
  # 6 snapshots: 4 deep enough for 400 USD, 2 only 100 USD deep. The median over all 6 is finite;
  # the 90th percentile (no interpolation) is the 6th value, an infinite one: NA.
  books <- dplyr::bind_rows(replicate(4, .snap("BTC"), simplify = FALSE),
                            replicate(2, .snap("BTC", .thin_b), simplify = FALSE))
  s <- hl_book_depth_summary(books, sizes_usd = 400, min_snapshots = 5L)
  b <- s[s$side == "buy", ]
  expect_equal(b$n_snapshots, 6L)
  expect_equal(b$n_thin, 2L)
  expect_equal(b$cost_median_bps, (100 / 99.5 - 1) * 1e4)
  expect_true(is.na(b$cost_p90_bps))
  expect_equal(b$status, "ok")
  # More than half thin: the median is infinite, so NA with the count
  books2 <- dplyr::bind_rows(replicate(2, .snap("BTC"), simplify = FALSE),
                             replicate(4, .snap("BTC", .thin_b), simplify = FALSE))
  s2 <- hl_book_depth_summary(books2, sizes_usd = 400, min_snapshots = 5L)
  b2 <- s2[s2$side == "buy", ]
  expect_true(is.na(b2$cost_median_bps))
  expect_match(b2$status, "NA: book too thin to fill 400 USD in 4 of 6 snapshots")
})

test_that("only full-precision snapshots are used, and few snapshots are INDETERMINATE", {
  books <- dplyr::bind_rows(.snap("BTC"), .snap("BTC", nsf = 4L), .snap("ETH"))
  s <- hl_book_depth_summary(books, sizes_usd = 400, min_snapshots = 2L)
  expect_equal(s$n_snapshots[s$coin == "BTC" & s$side == "buy"], 1L)
  expect_match(s$status[s$coin == "BTC" & s$side == "buy"], "INDETERMINATE: 1 order-book snapshots, fewer than 2")
  expect_true(is.na(s$cost_median_bps[s$coin == "BTC" & s$side == "buy"]))
  # the 3 sizes x 2 sides per market by default
  d <- hl_book_depth_summary(.snap("BTC"), min_snapshots = 1L)
  expect_equal(nrow(d), 6L)
  expect_equal(sort(unique(d$size_usd)), c(1000, 10000, 100000))
})

test_that("the percentile is an observed snapshot's cost, the median the middle one", {
  mk <- function(ask1) list(bid_px = 99, bid_sz = 1e6, ask_px = ask1, ask_sz = 1e6)
  asks <- c(100, 100.1, 100.2, 100.3, 100.4, 100.5, 100.6, 100.7, 100.8, 100.9)
  books <- dplyr::bind_rows(lapply(asks, function(a) .snap("BTC", mk(a))))
  s <- hl_book_depth_summary(books, sizes_usd = 1000, pctl = 0.9, min_snapshots = 10L)
  b <- s[s$side == "buy", ]
  # a single level holds the whole size, so the fill is the touch; the mid moves with the ask
  all_cost <- vapply(asks, function(a) (a / ((99 + a) / 2) - 1) * 1e4, numeric(1))
  expect_equal(b$cost_median_bps, stats::median(all_cost))
  expect_equal(b$cost_p90_bps, sort(all_cost)[9])    # type 1: ceiling(0.9 * 10) = the 9th value
})

# ── In the cost-of-beta table ───────────────────────────────────────────────

cfg <- hl_cob_read_config(hl_cob_config_paths(here::here("data/hl_cob")))
day <- as.Date("2026-11-29")
.set <- tibble::tibble(dex = c("", "xyz"), coin = c("BTC", "xyz:GOLD"), rank = 1:2,
                       selection = c("top N", "strategy leg"), traded_value_median_usd = c(1e9, 5e8))
.params <- tibble::tibble(dex = c("", "xyz"), coin = c("BTC", "xyz:GOLD"), sz_decimals = c(5, 4),
                          growth_mode = c(FALSE, FALSE), deployer_fee_scale = c(NA_real_, 1),
                          slot = Sys.time())
.vol <- tibble::tibble(dex = c("", "xyz"), coin = c("BTC", "xyz:GOLD"), vol_365 = c(0.5, 0.2),
                       vol_252_weekday = c(0.5, 0.2), last_close = c(50000, 4000), n_bars = 400L)
.fa <- tibble::tibble(dex = c("", "xyz"), coin = c("BTC", "xyz:GOLD"), window = "since_listing",
                      start = day - 100, end = day, n_hours = 2400L, n_days = 100L,
                      mean = c(0.10, 0.05), mean_lo = c(0.08, 0.02), mean_hi = c(0.12, 0.08),
                      median = c(0.10, 0.05), median_lo = c(0.08, 0.02), median_hi = c(0.12, 0.08),
                      status = "ranked")
.spread <- tibble::tibble(dex = c("", "xyz"), coin = c("BTC", "xyz:GOLD"),
                          spread_weekday_bps = c(1, 3), spread_weekday_days = 25L,
                          spread_weekend_bps = c(2, 6), spread_weekend_days = 8L, n_dropped = 0L,
                          spread_status = "ok")
.etf <- tibble::tibble(coin = "xyz:GOLD", etf = "GLD", etf_kind = "spot", expense_ratio = 0.004,
                       distribution_yield = 0, rf = 0.04, etf_reason = NA_character_)
.dp <- tibble::tibble(coin = "xyz:GOLD", multiplier = 0.5, interest_per_8h = NA_real_,
                      params_fetched_at = Sys.time())
.markets <- tibble::tibble(dex = c("", "xyz"), coin = c("BTC", "xyz:GOLD"),
                           asset_class = c("crypto", "commodity"))
.build <- function(depth) {
  hl_cob_build_table(.set, .fa, .vol, .params, .dp, .spread, cfg, .etf, markets = .markets,
                     depth = depth)
}

test_that("a long shows the BUY cost and a short the SELL cost; a market with no book says so", {
  books <- dplyr::bind_rows(replicate(3, .snap("BTC"), simplify = FALSE))
  depth <- hl_book_depth_summary(books, sizes_usd = .HL_COB_DEPTH_SIZES_USD, min_snapshots = 3L)
  t <- .build(depth)
  btc_l <- t[t$coin == "BTC" & t$side == "long", ]
  btc_s <- t[t$coin == "BTC" & t$side == "short", ]
  # 1,000 USD: buy 5 at 100 and 500 USD at 101; sell 5 at 99, then 505 USD from the 98 and 97 levels
  expect_equal(btc_l$book_med_1000, (1000 / (5 + 500 / 101) / 99.5 - 1) * 1e4)
  expect_equal(btc_s$book_med_1000, (1 - 1000 / (5 + 5 + 15 / 97) / 99.5) * 1e4)
  expect_equal(btc_l$book_spread_bps, 1 / 99.5 * 1e4)
  expect_match(btc_l$book_status_10000, "NA: book too thin to fill 10,000 USD in 3 of 3")
  g <- t[t$coin == "xyz:GOLD" & t$side == "long", ]
  expect_equal(g$book_status_1000, "NA: no order-book snapshots for this market")
  # no book published at all
  t0 <- .build(NULL)
  expect_equal(unique(t0$book_status_1000), "NA: order-book snapshots not published yet")
})

test_that("the page table has the book columns, with the status in the cell when there is no figure", {
  books <- dplyr::bind_rows(replicate(3, .snap("BTC"), simplify = FALSE))
  t <- .build(hl_book_depth_summary(books, min_snapshots = 3L))
  d <- hl_cob_page_table(t, "long", "since_listing")
  expect_true(all(c("book_spread_bps", "book_cost_1000_usd_bps", "book_cost_10000_usd_bps",
                    "book_cost_100000_usd_bps") %in% names(d)))
  expect_lt(match("spread_weekend_bps", names(d)), match("book_spread_bps", names(d)))
  expect_match(d$book_cost_1000_usd_bps[d$market == "BTC"], "^[0-9.]+ \\(90th pct [0-9.]+\\)$")
  expect_match(d$book_cost_100000_usd_bps[d$market == "BTC"], "^NA: book too thin")
  expect_equal(d$book_spread_bps[d$market == "xyz:GOLD"], "NA: no order-book snapshots for this market")
})

# ── The read step, against a real parquet folder ────────────────────────────

test_that("the read step keeps the liquid set, full precision, the window; list columns survive", {
  skip_if_not_installed("arrow")
  skip_if_not_installed("duckplyr")
  root <- withr::local_tempdir()
  one <- function(coin, nsf, t) {
    tibble::tibble(run_time = as.POSIXct(t, tz = "UTC"), coin = coin, dex = "", pass = 0L, n_sig_figs = nsf,
                   bid_px = list(c(99, 98)), bid_sz = list(c(5, 5)), bid_n = list(c(1L, 1L)),
                   ask_px = list(c(100, 101)), ask_sz = list(c(5, 5)), ask_n = list(c(1L, 1L)))
  }
  for (d in c("2026-10-20", "2026-12-03")) {
    dir <- file.path(root, paste0("date=", d))
    dir.create(dir)
    arrow::write_parquet(dplyr::bind_rows(one("AAA", 0L, paste(d, "10:00:00")),
                                          one("AAA", 4L, paste(d, "10:00:00")),
                                          one("BBB", 0L, paste(d, "10:00:00"))),
                         file.path(dir, "cf-2.parquet"))
  }
  prep <- hl_cob_book_prep("AAA", as.POSIXct("2026-11-15", tz = "UTC"))
  got <- dplyr::collect(prep(duckplyr::read_parquet_duckdb(file.path(root, "date=*", "cf-2.parquet"))))
  expect_equal(nrow(got), 1L)
  expect_equal(got$coin, "AAA")
  expect_equal(unlist(got$ask_px[[1]]), c(100, 101))
  s <- hl_book_depth_summary(got, sizes_usd = 400, min_snapshots = 1L)
  expect_equal(s$cost_median_bps[s$side == "buy"], (100 / 99.5 - 1) * 1e4)
})
