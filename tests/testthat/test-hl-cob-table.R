testthat::local_edition(3)
# Cost-of-beta table assembly (#1105, R/hl_cob_table.R, R/plan_hl_cost_of_beta.R): hand-built
# inputs, no network. The plan file is only parsed and its target names checked.

source(here::here("R/hl_cob_inputs.R"))
source(here::here("R/hl_cob_table.R"))

cfg <- hl_cob_read_config(hl_cob_config_paths(here::here("data/hl_cob")))
day <- as.Date("2026-11-29")

.set <- tibble::tibble(
  dex = c("", "xyz"), coin = c("BTC", "xyz:GOLD"), rank = 1:2,
  selection = c("top N", "strategy leg"), traded_value_median_usd = c(1e9, 5e8)
)
.params <- tibble::tibble(dex = c("", "xyz"), coin = c("BTC", "xyz:GOLD"), sz_decimals = c(5, 4),
                          growth_mode = c(FALSE, FALSE), deployer_fee_scale = c(NA_real_, 1),
                          slot = Sys.time())
.vol <- tibble::tibble(dex = c("", "xyz"), coin = c("BTC", "xyz:GOLD"), vol_365 = c(0.5, 0.2),
                       vol_252_weekday = c(0.5, 0.2), last_close = c(50000, 4000), n_bars = 400L)
.fa <- tibble::tibble(
  dex = c("", "xyz"), coin = c("BTC", "xyz:GOLD"), window = "since_listing",
  start = day - 100, end = day, n_hours = 2400L, n_days = 100L,
  mean = c(0.10, 0.05), mean_lo = c(0.08, 0.02), mean_hi = c(0.12, 0.08),
  median = c(0.10, 0.05), median_lo = c(0.08, 0.02), median_hi = c(0.12, 0.08), status = "ranked"
)
.spread <- tibble::tibble(dex = c("", "xyz"), coin = c("BTC", "xyz:GOLD"),
                          spread_weekday_bps = c(1, 3), spread_weekday_days = 5L,
                          spread_weekend_bps = c(2, 6), spread_weekend_days = 3L, n_dropped = 0L,
                          spread_status = "INDETERMINATE: 5 weekday days of snapshots, fewer than 20")
.dp <- tibble::tibble(coin = "xyz:GOLD", multiplier = 0.5, interest_per_8h = NA_real_,
                      params_fetched_at = Sys.time())
.etf <- tibble::tibble(coin = "xyz:GOLD", etf = "GLD", etf_kind = "spot", expense_ratio = 0.004,
                       distribution_yield = 0, rf = 0.04, etf_reason = NA_character_)

.build <- function(...) {
  args <- list(set = .set, funding_all = .fa, vol = .vol, params = .params, dex_params = .dp,
               spread = .spread, cfg = cfg, etf = .etf)
  over <- list(...)
  args[names(over)] <- over
  do.call(hl_cob_build_table, args)
}

test_that("one row per market x side x window; a short pays the negative of a long", {
  t <- .build()
  expect_equal(nrow(t), 4L)
  g <- t[t$coin == "xyz:GOLD", ]
  expect_equal(g$funding_paid[g$side == "long"], 0.05)
  expect_equal(g$funding_paid[g$side == "short"], -0.05)
  # the short's interval is the long's, flipped
  expect_equal(g$funding_paid_lo[g$side == "short"], -0.08)
  expect_equal(g$funding_paid_hi[g$side == "short"], -0.02)
  expect_equal(g$carry_per_vol[g$side == "long"], 0.05 / 0.2)
  # baseline 0.5 x 0.0001/8 x 8760 = 5.475%; funding above it is the part a premium explains
  expect_equal(g$baseline_paid[g$side == "long"], 0.05475)
  expect_equal(g$funding_above_baseline[g$side == "long"], 0.05 - 0.05475)
  expect_equal(g$funding_above_baseline[g$side == "short"], -0.05 + 0.05475)
})

test_that("fees, minimum order and impact notional follow the inputs", {
  t <- .build()
  b <- t[t$coin == "BTC" & t$side == "long", ]
  g <- t[t$coin == "xyz:GOLD" & t$side == "long", ]
  expect_equal(b$round_trip_taker_bps, 9)                      # core: 2 x 0.045%
  expect_equal(g$round_trip_taker_bps, 18)                     # builder at scale 1: 2 x 0.090%
  expect_equal(b$impact_notional_usd, 20000)
  expect_true(is.na(g$impact_notional_usd))
  expect_match(g$impact_notional_note, "not stated for builder")
  expect_equal(b$min_notional_usd, 10)                         # 10^-5 x 50000 = 0.5 < $10
  expect_equal(g$min_notional_usd, 10)
  # growth mode cuts the fee by 90%
  gm <- .build(params = dplyr::mutate(.params, growth_mode = c(FALSE, TRUE)))
  expect_equal(gm$round_trip_taker_bps[gm$coin == "xyz:GOLD"][1], 1.8)
})

test_that("a core market has no baseline and says why; a missing multiplier says why", {
  t <- .build()
  expect_match(t$baseline_status[t$coin == "BTC"][1], "core perp")
  expect_true(is.na(t$baseline_paid[t$coin == "BTC"][1]))
  t2 <- .build(dex_params = .dp[0, ])
  expect_match(t2$baseline_status[t2$coin == "xyz:GOLD"][1], "not yet published")
  expect_true(all(is.na(t2$funding_above_baseline[t2$coin == "xyz:GOLD"])))
})

test_that("INDETERMINATE statuses pass through, and the ETF cost is NA with a reason, never zero", {
  fa <- .fa
  fa$status[2] <- "INDETERMINATE: mean interval spans zero"
  t <- .build(funding_all = fa)
  expect_match(t$funding_status[t$coin == "xyz:GOLD"][1], "INDETERMINATE")
  expect_match(t$spread_status[1], "INDETERMINATE")
  g <- t[t$coin == "xyz:GOLD", ]
  expect_equal(g$etf_cost[g$side == "long"], 0.04 - 0 + 0.004)
  expect_true(is.na(g$etf_cost[g$side == "short"]))             # no borrow source
  expect_match(g$etf_status[g$side == "short"], "borrow")
  b <- t[t$coin == "BTC", ]
  expect_true(all(is.na(b$etf_cost)))
  expect_match(b$etf_status[1], "no matching ETF")
  # a failed Yahoo fetch: the yield is NA and the reason names it
  e2 <- .etf; e2$distribution_yield <- NA_real_; e2$etf_reason <- "Yahoo: HTTP 429"
  t3 <- .build(etf = e2)
  expect_match(t3$etf_status[t3$coin == "xyz:GOLD"][1], "Yahoo: HTTP 429")
  expect_true(all(is.na(t3$etf_cost[t3$coin == "xyz:GOLD"])))
})

test_that("ETF inputs name the missing piece", {
  map <- tibble::tibble(coin = c("a", "b", "c", "d"), etf = c("SPY", "SLV", "GLD", "USO"),
                        etf_kind = "spot")
  exp <- tibble::tibble(etf = c("SPY", "GLD"), expense_ratio_pct = c(0.0945, 0.4))
  yl <- tibble::tibble(etf = c("SPY", "SLV", "GLD", "USO"),
                       distribution_yield = c(0.012, NA, NA, NA),
                       reason = c(NA, "no Yahoo history fetched for this ETF", "Yahoo: HTTP 429",
                                  "no Yahoo history fetched for this ETF"))
  r <- hl_cob_etf_inputs(map, exp, yl, rf = 0.04)
  expect_true(is.na(r$etf_reason[r$etf == "SPY"]))
  expect_equal(r$expense_ratio[r$etf == "SPY"], 0.000945)
  expect_match(r$etf_reason[r$etf == "SLV"], "no expense ratio")
  expect_match(r$etf_reason[r$etf == "GLD"], "HTTP 429")
  r2 <- hl_cob_etf_inputs(map, exp, yl, rf = NA_real_, rf_reason = "FRED: down")
  expect_match(r2$etf_reason[r2$etf == "SPY"], "FRED: down")
})

test_that("windows: since listing, since the multiplier change, and one common window", {
  set <- tibble::tibble(dex = c("", "xyz", "xyz"), coin = c("BTC", "xyz:GOLD", "xyz:NEW"))
  daily <- tibble::tibble(
    dex = rep(c("", "xyz", "xyz"), each = 2), coin = rep(c("BTC", "xyz:GOLD", "xyz:NEW"), each = 2),
    date = as.Date(c("2024-01-01", "2024-01-02", "2025-06-01", "2025-06-02", "2026-02-01", "2026-02-02")),
    traded = TRUE)
  w <- hl_cob_windows(set, daily, cfg$funding_change, end = day)
  expect_equal(w$start[w$coin == "BTC" & w$window == "since_listing"], as.Date("2024-01-01"))
  expect_equal(w$start[w$coin == "xyz:GOLD" & w$window == "since_multiplier_change"], as.Date("2025-12-19"))
  # a market listed after the change starts at its listing
  expect_equal(w$start[w$coin == "xyz:NEW" & w$window == "since_multiplier_change"], as.Date("2026-02-01"))
  expect_true(all(w$start[w$window == "common"] == as.Date("2026-02-01")))
  expect_false("since_multiplier_change" %in% w$window[w$coin == "BTC"])
  expect_error(hl_cob_windows(set, daily[0, ], cfg$funding_change, day), "No market")
})

test_that("funding_all and vol_all give one row per market and window", {
  t0 <- as.POSIXct("2026-01-05", tz = "UTC")
  time <- t0 + 3600 * (0:(24 * 70 - 1))
  f <- tibble::tibble(dex = "", coin = "BTC", time = time,
                      rate_per_hour = 0.00001 + 0.000002 * sin(seq_along(time)))
  w <- tibble::tibble(dex = "", coin = "BTC", window = "since_listing",
                      start = as.Date("2026-01-05"), end = as.Date("2026-03-15"))
  fa <- hl_cob_funding_all(f, w, reps = 100L)
  expect_equal(nrow(fa), 1L)
  expect_equal(fa$n_days, 70L)
  expect_equal(fa$status, "ranked")
  d <- tibble::tibble(dex = "", coin = "BTC", date = as.Date("2026-01-01") + 0:59,
                      close = 100 * exp(cumsum(rep(c(0.01, -0.01), 30))), traded = TRUE)
  v <- hl_cob_vol_all(d, tibble::tibble(dex = "", coin = "BTC"))
  expect_equal(v$n_bars, 60L)
  expect_equal(v$last_close, d$close[60])
  expect_gt(v$vol_365, 0)
})

test_that("the page table renders every number from the table and shows statuses for NA cells", {
  p <- hl_cob_page_table(.build(), "long", "since_listing")
  expect_equal(p$market, c("BTC", "xyz:GOLD"))
  expect_equal(p$funding_a_year[1], "10.0%")                    # 0.10 -> 10.0%
  expect_equal(p$funding_90pct_interval[1], "8.0% to 12.0%")
  expect_equal(p$funding_per_volatility[2], "0.25")             # 0.05 / 0.2
  expect_equal(p$round_trip_taker_bps, c("9.0", "18.0"))
  expect_match(p$spread_weekday_bps[1], "INDETERMINATE")
  expect_match(p$impact_notional_usd[2], "not stated")
  expect_equal(p$impact_notional_usd[1], "20,000")
  expect_match(p$above_interest_baseline[1], "core perp")
  expect_equal(p$above_interest_baseline[2], "-0.5%")           # 5.0% - 5.475%
  expect_match(p$etf_cost_a_year[1], "no matching ETF")
  expect_equal(p$etf_cost_a_year[2], "4.4%")
  s <- hl_cob_page_table(.build(), "short", "since_listing")
  expect_equal(s$funding_a_year[1], "-10.0%")
  expect_match(s$etf_cost_a_year[2], "borrow")
  expect_error(hl_cob_page_table(.build(), "flat"))
})

test_that("the plan file parses and exposes the documented targets", {
  expect_no_error(parse(here::here("R/plan_hl_cost_of_beta.R")))
  expect_no_error(parse(here::here("R/hl_cob_table.R")))
  suppressMessages(pkgload::load_all(here::here("packages/historicaldata"), quiet = TRUE))
  source(here::here("R/plan_hl_cost_of_beta.R"))
  tg <- plan_hl_cost_of_beta()
  nm <- vapply(tg, function(x) x$settings$name, character(1))
  expect_true(all(c("hl_cost_of_beta", "hl_cob_set", "hl_cob_notes", "hl_cob_config") %in% nm))
  expect_equal(anyDuplicated(nm), 0L)
  # the two network targets are always re-evaluated, so a stale fetch never ships as current
  cues <- vapply(tg[nm %in% c("hl_cob_ctx_params_raw", "hl_cob_etf_raw")],
                 function(x) x$cue$mode, character(1))
  expect_true(all(cues == "always"))
})
