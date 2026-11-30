testthat::local_edition(3)
# Cost-of-beta inputs and arithmetic (#1105, R/hl_cob_inputs.R). No network: every case is a
# hand-checkable fixture or a committed file. Each gate is made to fail once on a planted
# fault, so a pass is not a ritual.

source(here::here("R/hl_cob_inputs.R"))

.fx_path <- function(...) here::here("tests", "testthat", "fixtures", "hl_cob", ...)

# ── annualisation and sign ──────────────────────────────────────────────────

test_that("funding is annualised by 8,760 hourly rates (hand fixture)", {
  # 0.00001 an hour x 8,760 = 0.0876 a year; 0.0000125 (the 0.01%/8h default rate) = 0.1095
  expect_equal(hl_cob_annualise_funding(c(0.00001, 0.0000125, 0, -0.00001)),
               c(0.0876, 0.1095, 0, -0.0876))
  expect_equal(.HL_COB_HOURS_PER_YEAR, 24L * 365L)
  expect_error(hl_cob_annualise_funding("0.1"), "numeric")
})

test_that("a short pays the negative of what a long pays", {
  long_paid <- c(0.0876, -0.05, 0)
  expect_equal(hl_cob_side_paid(long_paid, "long"), long_paid)
  expect_equal(hl_cob_side_paid(long_paid, "short"), c(-0.0876, 0.05, 0))
  # a positive rate means longs pay: a long has a cost, a short has income (negative paid)
  expect_gt(hl_cob_side_paid(0.1, "long"), 0)
  expect_lt(hl_cob_side_paid(0.1, "short"), 0)
  expect_error(hl_cob_side_paid(0.1, "flat"))
})

# ── bootstrap ───────────────────────────────────────────────────────────────

.mk_funding <- function(weeks, mu, week_sd = 0.0003, noise_sd = 0.0005, seed = 1L,
                        start = as.POSIXct("2026-01-05 00:00:00", tz = "UTC")) {
  withr::with_seed(seed, {
    n <- weeks * 7L * 24L
    time <- start + 3600 * (seq_len(n) - 1L)
    wk <- rep(seq_len(weeks), each = 7L * 24L)
    eff <- stats::rnorm(weeks, 0, week_sd)[wk]
    list(time = time, week = .hl_cob_week(time), rate = mu + eff + stats::rnorm(n, 0, noise_sd))
  })
}

test_that("the weekly-block 90% interval covers a known mean at about its nominal rate", {
  mu <- 0.0004
  hit <- vapply(seq_len(100L), function(i) {
    s <- .mk_funding(26L, mu, seed = i)
    ci <- hl_cob_block_boot_ci(s$rate, s$week, "mean", reps = 300L, seed = i)
    ci[["lo"]] <= mu && mu <= ci[["hi"]]
  }, logical(1))
  # 90% nominal; 26 blocks undercover a little. A broken interval (fixed, or collapsed to the
  # point estimate) would sit far outside this band.
  expect_gte(mean(hit), 0.78)
  expect_lte(mean(hit), 0.99)
})

test_that("planted fault: a series with a real mean shift is ranked, not INDETERMINATE", {
  shifted <- .mk_funding(14L, mu = 0.0005, seed = 11L)         # about +440% a year, 6 standard errors
  st <- hl_cob_funding_stats(shifted$time, shifted$rate, "2026-01-05", "2026-12-31", reps = 300L)
  expect_identical(st$status, "ranked")
  expect_gt(st$mean_lo, 0)
  # the control: the same noise around zero spans zero and is INDETERMINATE for ranking
  flat <- .mk_funding(14L, mu = 0, seed = 11L)
  st0 <- hl_cob_funding_stats(flat$time, flat$rate, "2026-01-05", "2026-12-31", reps = 300L)
  expect_match(st0$status, "INDETERMINATE: mean interval spans zero")
  expect_lte(st0$mean_lo, 0); expect_gte(st0$mean_hi, 0)
})

test_that("fewer than 30 days of funding is INDETERMINATE and carries no interval", {
  s <- .mk_funding(4L, mu = 0.0005, seed = 3L)                 # 28 days
  st <- hl_cob_funding_stats(s$time, s$rate, "2026-01-05", "2026-12-31", reps = 100L)
  expect_match(st$status, "INDETERMINATE: 28 days of funding, fewer than 30")
  expect_true(is.na(st$mean) && is.na(st$mean_lo) && is.na(st$median_hi))
  expect_equal(st$n_days, 28L)
  # the window cuts the data: 14 weeks but a 20-day window is INDETERMINATE too
  long <- .mk_funding(14L, mu = 0.0005, seed = 3L)
  cut <- hl_cob_funding_stats(long$time, long$rate, "2026-01-05", "2026-01-24", reps = 100L)
  expect_equal(cut$n_days, 20L)
  expect_match(cut$status, "INDETERMINATE")
})

test_that("the bootstrap is deterministic and refuses bad input", {
  s <- .mk_funding(8L, mu = 0.0003, seed = 5L)
  a <- hl_cob_block_boot_ci(s$rate, s$week, "median", reps = 200L)
  b <- hl_cob_block_boot_ci(s$rate, s$week, "median", reps = 200L)
  expect_identical(a, b)
  expect_error(hl_cob_block_boot_ci(c(1, NA, 3), c("a", "a", "b")), "NA-free")
  expect_error(hl_cob_block_boot_ci(1:4, c("a", "a", "a", "a")), "at least 2")
  expect_error(hl_cob_block_boot_ci(1:4, c("a", "b")), "differs|has 2")
  expect_error(hl_cob_block_boot_ci(1:4, c("a", "a", "b", "b"), level = 1.2), "level")
})

# ── interest baseline ───────────────────────────────────────────────────────

test_that("the interest-term baseline is multiplier x interest: 0.5 gives 5.475% a year", {
  expect_equal(hl_cob_interest_baseline(0.5), 0.05475)           # 0.5 x 0.0001/8 x 8760
  expect_equal(hl_cob_interest_baseline(1), 0.1095)
  expect_equal(hl_cob_interest_baseline(0.5, interest_per_8h = 0), 0)   # an FX market: no interest term
  expect_true(is.na(hl_cob_interest_baseline(NA_real_)))
})

# ── volatility ──────────────────────────────────────────────────────────────

test_that("volatility annualises close-to-close log returns by sqrt(365), or sqrt(252) weekdays", {
  r <- rep(c(0.01, -0.01), 10L)                                 # 20 returns
  date <- as.Date("2026-11-02") + 0:20                          # Monday, 21 consecutive days
  close <- 100 * exp(c(0, cumsum(r)))
  expect_equal(hl_cob_volatility(date, close), stats::sd(r) * sqrt(365))
  # weekday-only keeps the returns whose bar is Mon-Fri
  wd <- as.POSIXlt(date[-1L])$wday %in% 1:5
  expect_equal(hl_cob_volatility(date, close, weekday_only = TRUE), stats::sd(r[wd]) * sqrt(252))
  # a missing day is not bridged: the return across a gap is dropped
  gap <- date[-5L]
  v_gap <- hl_cob_volatility(gap, close[-5L])
  expect_equal(v_gap, stats::sd(r[-c(4L, 5L)]) * sqrt(365))
  expect_true(is.na(hl_cob_volatility(date[1:2], close[1:2])))
  expect_error(hl_cob_volatility(rev(date), close), "increasing")
  expect_error(hl_cob_volatility(date, c(close[-1L], -1)), "positive")
})

# ── fees ────────────────────────────────────────────────────────────────────

test_that("fee multiplier: deployerFeeScale held fixed, then varied", {
  # fixed scale = 1 (the standard HIP-3 case): twice the base rate, as trade.xyz states
  expect_equal(hl_fee_multiplier(TRUE, 1, FALSE), 2)
  # varied: a share s <= 1 adds s of the fee; above 1 the protocol fee is raised to match
  expect_equal(hl_fee_multiplier(TRUE, c(0, 0.5, 1, 2, 3), FALSE), c(1, 1.5, 2, 4, 6))
  expect_equal(hl_fee_multiplier(FALSE, NA_real_, FALSE), 1)    # a core perp: the base rate
  expect_true(is.na(hl_fee_multiplier(TRUE, NA_real_, FALSE)))  # unknown scale: not guessed
  expect_error(hl_fee_multiplier(TRUE, -0.1, FALSE), "negative")
  expect_error(hl_fee_multiplier(c(TRUE, FALSE, TRUE), c(1, 1), FALSE), "same length")
})

test_that("planted fault: growth mode on with the scale fixed cuts the fee by at least 90%", {
  off <- hl_fee_multiplier(TRUE, c(0.1111, 0.5, 1), FALSE)
  on  <- hl_fee_multiplier(TRUE, c(0.1111, 0.5, 1), TRUE)
  expect_true(all(on <= 0.1 * off + 1e-12))                     # a cut of at least 90%
  expect_equal(1 - on / off, rep(0.9, 3))
  # and a growth flag that did nothing would fail the line above
  expect_false(isTRUE(all.equal(on, off)))
})

test_that("round-trip taker cost reproduces the published trade.xyz rates", {
  base <- 0.00045                                               # tier 0 perp taker, Hyperliquid fee page
  expect_equal(hl_round_trip_taker_bps(base, 1), 9)             # core: 2 x 0.045% = 9 bps
  # trade.xyz's tables (read 2026-11-30): standard HIP-3 tier 0 taker 0.090%, growth 0.0090%
  expect_equal(hl_round_trip_taker_bps(base, hl_fee_multiplier(TRUE, 1, FALSE)) / 2, 0.090 / 100 * 1e4)
  expect_equal(hl_round_trip_taker_bps(base, hl_fee_multiplier(TRUE, 1, TRUE)) / 2, 0.0090 / 100 * 1e4)
})

# ── spread ──────────────────────────────────────────────────────────────────

.mk_ctx <- function(coin, weekday_days, weekend_days, wk_spread, we_spread, mid = 100) {
  mon <- as.Date("2026-11-02")                                   # a Monday
  days <- c(mon + rep(c(0:4), length.out = weekday_days) + 7L * ((seq_len(weekday_days) - 1L) %/% 5L),
            mon + 5L + 7L * ((seq_len(weekend_days) - 1L) %/% 2L) +
              ((seq_len(weekend_days) - 1L) %% 2L))
  typ <- c(rep("wk", weekday_days), rep("we", weekend_days))
  sp <- ifelse(typ == "wk", wk_spread, we_spread)
  tibble::tibble(dex = "", coin = coin,
                 fetched_at = as.POSIXct(paste(days, "12:00:00"), tz = "UTC"),
                 mid_px = mid, impact_bid_px = mid - sp / 1e4 * mid / 2, impact_ask_px = mid + sp / 1e4 * mid / 2)
}

test_that("impact spread: weekday and weekend medians, with the days each rests on", {
  ctx <- dplyr::bind_rows(.mk_ctx("AAA", 25L, 8L, wk_spread = 10, we_spread = 40),
                          .mk_ctx("BBB", 5L, 3L, wk_spread = 6, we_spread = 12))
  s <- hl_impact_spread_summary(ctx)
  a <- s[s$coin == "AAA", ]
  expect_equal(a$spread_weekday_bps, 10); expect_equal(a$spread_weekend_bps, 40)
  expect_equal(a$spread_weekday_days, 25L); expect_equal(a$spread_weekend_days, 8L)
  expect_identical(a$spread_status, "ok")
  b <- s[s$coin == "BBB", ]
  expect_equal(b$spread_weekday_days, 5L)
  expect_match(b$spread_status, "INDETERMINATE: 5 weekday days of snapshots, fewer than 20")
  # planted fault: a weekend-heavy mix must not leak into the weekday median
  expect_false(isTRUE(all.equal(a$spread_weekday_bps, a$spread_weekend_bps)))
})

test_that("impact spread drops crossed books and missing prices, and counts them", {
  ctx <- .mk_ctx("CCC", 20L, 2L, wk_spread = 8, we_spread = 8)
  ctx$impact_ask_px[1] <- ctx$impact_bid_px[1] - 1             # crossed
  ctx$impact_bid_px[2] <- NA_real_                              # missing
  s <- hl_impact_spread_summary(ctx)
  expect_equal(s$n_dropped, 2L)
  expect_equal(s$spread_weekday_bps, 8)
  expect_error(hl_impact_spread_summary(ctx[, c("dex", "coin")]), "lacks")
  expect_equal(nrow(hl_impact_spread_summary(ctx[0, ])), 0L)
})

# ── minimum order ───────────────────────────────────────────────────────────

test_that("minimum notional is the larger of $10 and one size step", {
  m <- hl_min_notional(c(4, 0, 1), c(4000, 3000, 50000))
  expect_equal(m$step_usd, c(0.4, 3000, 5000))                  # 10^-szDecimals x price
  expect_equal(m$min_notional_usd, c(10, 3000, 5000))
  expect_error(hl_min_notional(1, -1), "positive")
  expect_error(hl_min_notional(1:2, 1), "differ")
  # the constant capital threshold: $10 / 10% of a leg / half the capital in the leg = $200
  expect_equal(hl_min_capital(trade_share = 0.1, leg_weight = 0.5), 200)
  expect_error(hl_min_capital(0, 0.5), "positive")
})

# ── ETF comparison ──────────────────────────────────────────────────────────

test_that("ETF route cost: long pays rf - yield + expense; a short earns it", {
  rf <- 0.04; dy <- 0.012; er <- 0.001
  expect_equal(hl_etf_route_cost("long", rf, dy, er), 0.029)
  expect_equal(hl_etf_route_cost("short", rf, dy, er, borrow = 0.005), -0.024)
  # the sign: with no expense ratio and no borrow a short is exactly the negative of a long
  expect_equal(hl_etf_route_cost("short", rf, dy, 0, borrow = 0), -hl_etf_route_cost("long", rf, dy, 0))
  # no borrow source: the short route is NA, never a number that pretends to be complete
  expect_true(is.na(hl_etf_route_cost("short", rf, dy, er)))
  expect_false(is.na(hl_etf_route_cost("long", rf, dy, er)))
})

test_that("distribution yield is trailing-12-month dividends over the last close; short history is NA", {
  d <- as.Date("2025-01-01") + 0:499
  prices <- tibble::tibble(symbol = "SPY", date = d, close = seq(100, 200, length.out = 500))
  divs <- tibble::tibble(symbol = "SPY", date = as.Date(c("2025-03-20", "2025-12-20", "2026-03-20")),
                         dividend = c(1, 2, 3))
  asof <- as.Date("2026-05-15")                                  # last bar; window (2025-05-15, 2026-05-15]
  last_close <- prices$close[prices$date == asof]
  expect_equal(hl_distribution_yield(prices, divs, "SPY", asof), (2 + 3) / last_close)
  # fewer than 365 days of history: a missing history is not a zero yield
  expect_true(is.na(hl_distribution_yield(prices[prices$date >= as.Date("2026-01-01"), ], divs, "SPY", asof)))
  # a fund with a long history and no distributions is a real zero
  expect_equal(hl_distribution_yield(prices, divs[0, ], "SPY", asof), 0)
  expect_true(is.na(hl_distribution_yield(prices, divs, "GLD", asof)))
})

# ── liquid set ──────────────────────────────────────────────────────────────

.mk_daily <- function(spec, days = 30L, end = as.Date("2026-11-29")) {
  dplyr::bind_rows(lapply(seq_len(nrow(spec)), function(i) {
    tibble::tibble(dex = spec$dex[i], coin = spec$coin[i], date = end - rev(seq_len(days)) + 1L,
                   close = 10, volume_base = spec$vol[i])
  }))
}

test_that("liquid set: a delisted market is out, a strategy leg is in below the threshold", {
  spec <- tibble::tibble(
    dex = "", coin = c("BIG", "DEAD", "M1", "M2", "M3", "LEG", "ABSENT"),
    vol = c(1000, 5000, 400, 300, 200, 1, 800)                   # DEAD is the most liquid, but delisted
  )
  markets <- tibble::tibble(dex = "", coin = c("BIG", "DEAD", "M1", "M2", "M3", "LEG"),
                            is_delisted = c(FALSE, TRUE, FALSE, FALSE, FALSE, FALSE))
  set <- hl_liquid_set(.mk_daily(spec), markets, legs = "LEG", n_top = 3L)
  expect_false("DEAD" %in% set$coin)                             # delisted: excluded
  expect_false("ABSENT" %in% set$coin)                           # not in the market table: excluded
  expect_true("LEG" %in% set$coin)                               # a leg far below the cut
  expect_equal(set$selection[set$coin == "LEG"], "strategy leg")
  expect_setequal(set$coin, c("BIG", "M1", "M2", "LEG"))         # top 3 live: BIG, M1, M2
  expect_equal(set$traded_value_median_usd[set$coin == "BIG"], 10000)   # volume_base x close
  expect_equal(set$rank[set$coin == "BIG"], 1L)
  miss <- hl_liquid_set_missing_legs(set, .mk_daily(spec), markets, legs = c("LEG", "DEAD", "GONE"))
  expect_equal(miss$reason[miss$coin == "DEAD"], "delisted")
  expect_equal(miss$reason[miss$coin == "GONE"], "not in the venue's market table")
})

test_that("liquid set ranks by the 30-day MEDIAN, not a one-day spike", {
  base <- .mk_daily(tibble::tibble(dex = "", coin = c("SPIKE", "STEADY"), vol = c(1, 50)))
  base$volume_base[base$coin == "SPIKE" & base$date == max(base$date)] <- 100000
  markets <- tibble::tibble(dex = "", coin = c("SPIKE", "STEADY"), is_delisted = FALSE)
  set <- hl_liquid_set(base, markets, legs = character(), n_top = 1L)
  expect_equal(set$coin, "STEADY")
  expect_error(hl_liquid_set(base[0, ], markets), "no rows")
  expect_error(hl_liquid_set(base[, c("dex", "coin")], markets), "needs")
})

# ── market parameters from published raw replies ───────────────────────────

test_that("market parameters: the latest usable reply of each exchange wins", {
  lines <- readLines(.fx_path("ctx_raw_docs.jsonl"), warn = FALSE)
  mp <- hl_parse_ctx_market_params(lines)
  expect_setequal(paste(mp$dex, mp$coin), c(" BTC", "xyz xyz:GOLD", "xyz xyz:SP500"))
  gold <- mp[mp$coin == "xyz:GOLD", ]
  # the newer document has growth mode on and a 0.5 scale; the older one had neither
  expect_true(gold$growth_mode); expect_equal(gold$deployer_fee_scale, 0.5)
  # the core reply of the newer document failed (HTTP 429): the older one is used, not NA
  btc <- mp[mp$coin == "BTC", ]
  expect_equal(btc$sz_decimals, 5)
  expect_false(btc$growth_mode)                                  # absent growthMode is OFF, not NA
  expect_true(is.na(btc$deployer_fee_scale))                     # a core market has no scale
  expect_equal(mp$sz_decimals[mp$coin == "xyz:SP500"], 3)
})

test_that("an absent growthMode is FALSE, and an unknown value or no usable reply aborts", {
  lines <- readLines(.fx_path("ctx_raw_docs.jsonl"), warn = FALSE)
  old <- hl_parse_ctx_market_params(lines[1L])
  expect_false(old$growth_mode[old$coin == "xyz:GOLD"])          # absent in the older document
  expect_true(old$growth_mode[old$coin == "xyz:SP500"])
  odd <- sub('"growthMode":"enabled"', '"growthMode":"paused"', lines[2L], fixed = TRUE)
  expect_error(hl_parse_ctx_market_params(odd), "Unknown")
  dead <- '{"collector":"cf-1","slot":"2026-11-29T00:00:00.000Z","replies":[{"dex":"","status":429,"ok":false,"reply":null}]}'
  expect_error(hl_parse_ctx_market_params(dead), "No usable")
  expect_error(hl_parse_ctx_market_params(character()), "non-empty")
  badnum <- sub('"deployerFeeScale":"0.5"', '"deployerFeeScale":"half"', lines[2L], fixed = TRUE)
  expect_error(hl_parse_ctx_market_params(badnum), "plain number")
})

test_that("funding parameters: the newest value per market and field", {
  t1 <- as.POSIXct("2026-12-01", tz = "UTC"); t2 <- as.POSIXct("2026-12-08", tz = "UTC")
  p <- tibble::tibble(
    dex = "xyz", coin = c("xyz:GOLD", "xyz:GOLD", "xyz:EUR", "xyz:EUR"),
    field = c("assetToFundingMultiplier", "assetToFundingMultiplier",
              "assetToFundingMultiplier", "assetToFundingInterestRate"),
    value = c("0.5", "1.0", "0.5", "0.0"), fetched_at = c(t1, t2, t2, t2))
  l <- hl_cob_latest_dex_params(p)
  expect_equal(l$multiplier[l$coin == "xyz:GOLD"], 1)           # the later fetch
  expect_equal(l$interest_per_8h[l$coin == "xyz:EUR"], 0)       # an override of zero is a value
  expect_true(is.na(l$interest_per_8h[l$coin == "xyz:GOLD"]))   # no override: the default applies
  expect_equal(nrow(hl_cob_latest_dex_params(NULL)), 0L)         # not published yet: empty, not an error
  expect_error(hl_cob_latest_dex_params(p[, c("dex", "coin")]), "lacks")
})

# ── committed hand-entered inputs ──────────────────────────────────────────

test_that("every committed input file carries its MANUAL marker, issue, source and date", {
  cfg <- hl_cob_read_config(hl_cob_config_paths(here::here("data/hl_cob")))
  expect_setequal(names(cfg), names(HL_COB_CONFIG_FILES))
  expect_equal(cfg$fee_schedule$taker_rate[cfg$fee_schedule$tier == 0], 0.00045)
  expect_equal(cfg$funding_change$change_date, "2025-12-19")
  expect_setequal(cfg$expense_ratios$etf, c("SPY", "GLD"))
  expect_true(all(c("BTC", "ETH", "OTHER_CORE") %in% cfg$impact_notional$scope))
  # the expense-ratio rows carry their own source URL and date
  expect_true(all(grepl("^https://", cfg$expense_ratios$source_url)))
  expect_true(all(grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", cfg$expense_ratios$read_on)))
})

test_that("planted fault: a file without its marker, issue or date is refused", {
  src <- hl_cob_config_paths(here::here("data/hl_cob"))
  for (fault in c("# MANUAL: no source", "#1109", "2026-11-30")) {
    d <- withr::local_tempdir()
    for (nm in names(src)) {
      txt <- readLines(src[[nm]], warn = FALSE)
      if (nm == "fee_schedule") txt <- gsub(fault, "REDACTED", txt, fixed = TRUE)
      writeLines(txt, file.path(d, HL_COB_CONFIG_FILES[[nm]]))
    }
    expect_error(hl_cob_read_config(hl_cob_config_paths(d)), "lacks its MANUAL marker")
  }
  expect_error(hl_cob_config_paths(withr::local_tempdir()), "missing")
})
