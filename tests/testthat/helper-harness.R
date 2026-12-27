# Helpers for the research-harness tests (#1270). Synthetic data only: no test here reads
# the network or any real return.
# HX_R_DIR lets a scratch script point the tests at a copy of R/ with a deliberate fault,
# to see each check fail once on purpose (plan 1270, "each seen to fail once").
testthat::local_edition(3)

hx_test_root <- function() {
  d <- Sys.getenv("HX_R_DIR", unset = "")
  if (nzchar(d)) d else here::here("R")
}

hx_load_harness <- function() {
  r <- hx_test_root()
  for (f in c("glossary", "plan_partitions", "plan_inference_params", "hl_cob_inputs",
              "harness_markets", "harness_prices", "harness_study", "harness_engine",
              "harness_log_rows", "harness_report")) {
    source(file.path(r, paste0(f, ".R")), local = FALSE)
  }
  suppressMessages(pkgload::load_all(here::here("packages", "historicaldata"), quiet = TRUE))
  source(here::here("scripts", "harness_log_write.R"), local = FALSE)
  invisible(TRUE)
}

HX_TEST_SHA <- strrep("a", 40)

# Synthetic tables. `coins` random walks with daily log-return mean `drift` and sd `vol`;
# `trend_coin` (optional) gets a persistent trend. Dates run first..last; funding is a
# small constant per day with 24 hours.
hx_synth_tables <- function(seed = 1, coins = LETTERS[1:7], first = as.Date("2023-01-01"),
                            last = as.Date("2025-12-31"), drift = 0, vol = 0.03,
                            volume_base = 5e6, funding = 1e-4, trend_coin = NULL) {
  set.seed(seed)
  dates <- seq(first, last, by = "day")
  daily <- list(); fund <- list()
  for (i in seq_along(coins)) {
    cn <- coins[i]
    r <- stats::rnorm(length(dates), drift, vol)
    traded <- volume_base * (1 + 0.2 * i) * exp(stats::rnorm(length(dates), 0, 0.3))
    if (identical(cn, trend_coin)) {
      reg <- rep(c(0.01, -0.01), each = 90, length.out = length(dates))
      r <- r + reg
    }
    cl <- 100 * exp(cumsum(r))
    daily[[cn]] <- tibble::tibble(date = dates, dex = "", coin = cn, source = "x",
                                  open = cl, high = cl * 1.01, low = cl * 0.99, close = cl,
                                  volume_base = traded / cl)
    fund[[cn]] <- tibble::tibble(date = dates, coin = cn, funding_sum = funding, n_hours = 24L)
  }
  list(
    daily = dplyr::bind_rows(daily), funding = dplyr::bind_rows(fund),
    markets = tibble::tibble(dex = "", coin = coins, asset_class = "crypto", is_delisted = FALSE),
    version = HX_TEST_SHA, cut = bt_partition_dates()$equity$holdout_end
  )
}

# A source function (as hx_read_tables() takes) over a list from hx_synth_tables().
hx_synth_source <- function(tabs) {
  function(table, version, cut) {
    switch(table,
      perp_daily = tabs$daily[tabs$daily$date <= cut, ],
      perp_funding_daily = tabs$funding[tabs$funding$date <= cut, ],
      perp_markets = tabs$markets)
  }
}

# A small study list, as hx_read_study() returns it, for tests.
hx_test_study <- function(from = "2025-02-01", to = "2025-12-31", lookbacks = c(20, 40, 60),
                          horizons = c(1, 5), costs = c(1, 2), delay = c(1, 2),
                          primary = list(lookback = 60, horizon = 1, cost = 1, delay = 1),
                          block_length = 10) {
  list(
    name = "test_trend", claim = "A test claim about trend.", `null` = "No effect.",
    predictor = "trailing return above zero",
    mechanism = "A test mechanism [doi:10.1016/j.jfineco.2011.11.003]",
    counterparty = "A test counterparty who trades the other side",
    kill_criterion = "funding data stops, or fewer than three markets are eligible",
    reviewer = "tester", block_length = block_length, markets = "liquid_crypto", bar = "1d",
    from = as.Date(from), to = as.Date(to), horizons = horizons, strategy = "trend_sign",
    params = list(lookback = lookbacks), costs = costs, delay = delay, capital_usd = 10000,
    version = HX_TEST_SHA, primary = primary, benchmark = "equal_weight_reset",
    metric = "net Sharpe difference", expected_effect = 0.3,
    decision_rule = "test rule", half_spread_bps = list(crypto = 2), fee_tier = 0,
    assumptions = c("a", "b"),
    # hx_read_study() copies the rule file's values into a liquid_crypto study
    market_rule = hx_rule_canonical(hx_test_rule())
  )
}

hx_test_rule <- function() list(min_median_traded_usd = 5e6 / 2, window_days = 90,
                                crypto_top_n = 5, min_bars = 101)
