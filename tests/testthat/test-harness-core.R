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

# ── Read-time checks (fix 2) ──────────────────────────────────────────────────────────────

study_with <- function(...) {
  y <- yaml::read_yaml(here::here("studies", "trend_crypto5.yaml"))
  edits <- list(...)
  for (n in names(edits)) y[[n]] <- edits[[n]]
  f <- withr::local_tempfile(fileext = ".yaml", .local_envir = parent.frame())
  yaml::write_yaml(y, f)
  f
}

test_that("C11: a delay, horizon or look-back that is not a whole number of at least 1 is refused at read time", {
  expect_error(hx_read_study(study_with(delay = list(1.5))), "whole numbers")
  expect_error(hx_read_study(study_with(delay = list(0))), "whole numbers")
  expect_error(hx_read_study(study_with(horizons = list(2.5))), "whole numbers")
  expect_error(hx_read_study(study_with(params = list(lookback = list(20, 30.5)))), "whole numbers")
  expect_error(hx_read_study(study_with(params = list(lookback = list(0, 20)))), "whole numbers")
  expect_error(hx_read_study(study_with(block_length = 0.5)), "block_length")
  expect_error(hx_read_study(study_with(capital_usd = 0)), "capital_usd")
  expect_error(hx_read_study(study_with(half_spread_bps = list(crypto = -1))), "half_spread_bps")
  expect_error(hx_read_study(study_with(costs = list(0, 1))), "costs")
  # the committed study, and whole numbers written as 5.0, still load
  expect_no_error(hx_read_study(here::here("studies", "trend_crypto5.yaml")))
  expect_no_error(hx_read_study(study_with(horizons = list(1, 5.0))))
  expect_snapshot(error = TRUE, hx_read_study(study_with(delay = list(1.5))))
  expect_snapshot(error = TRUE, hx_read_study(study_with(params = list(lookback = list(20, 30.5)))))
  expect_snapshot(error = TRUE, hx_read_study(study_with(half_spread_bps = list(crypto = -1))))
})

test_that("C11: a fee tier or half-spread class the study cannot cost is found before anything is logged", {
  st <- hx_test_study(); tr <- hx_expand(st)
  pan <- hx_build_panel(hx_synth_tables(seed = 61, coins = LETTERS[1:6]), st, hx_test_rule())
  expect_length(hx_check_costs(pan, st), 0L)
  bad_tier <- st; bad_tier$fee_tier <- 99
  expect_match(hx_check_costs(pan, bad_tier), "Fee tier")
  bad_cls <- st; bad_cls$half_spread_bps <- list(equity = 2)
  expect_match(hx_check_costs(pan, bad_cls), "no value for the class")
  pf <- hx_preflight(bad_tier, tr, pan)
  expect_false(pf$ok)
  expect_true(any(grepl("Fee tier", hx_preflight_lines(pf))))
  expect_snapshot(error = TRUE, hx_fee_taker(bad_tier))
})

# ── The market rule is part of the study (fix 3) ──────────────────────────────────────────

test_that("C12: the study hash and the sealed sample spec cover the market rule values", {
  f <- here::here("studies", "trend_crypto5.yaml")
  rule <- hx_read_rule(here::here("data", "harness", "market_rule.csv"))
  s <- hx_read_study(f, rule); tr <- hx_expand(s)
  expect_identical(s$market_rule, hx_rule_canonical(rule))
  h <- hx_study_hash(s, tr)
  # a different rule is a different study, the trials stay the same
  for (k in names(rule)) {
    r2 <- rule; r2[[k]] <- r2[[k]] + 1
    s2 <- hx_read_study(f, r2)
    expect_identical(hx_expand(s2)$trial_id, tr$trial_id)
    expect_false(identical(h, hx_study_hash(s2, tr)), info = k)
    expect_false(identical(.hx_sample_spec(s, h), .hx_sample_spec(s2, h)), info = k)
  }
  expect_match(.hx_sample_spec(s, h), "crypto_top_n")
  expect_match(.hx_sample_spec(s, h), "5000000")
  # a liquid_crypto study that does not carry the rule has no hash
  s3 <- s; s3$market_rule <- NULL
  expect_error(hx_study_hash(s3, tr), "must carry the market rule")
  # a panel is not built with a rule other than the study's
  tabs <- hx_synth_tables(seed = 62, coins = LETTERS[1:6])
  st <- hx_test_study(); other <- hx_test_rule(); other$crypto_top_n <- 4
  expect_error(hx_build_panel(tabs, st, other), "not the one the study carries")
  # a study over an explicit list has no rule to cover
  s4 <- hx_read_study(study_with(markets = list("BTC", "ETH")), rule)
  expect_null(s4$market_rule)
})

# ── Market-selection data faults, duplicate funding (fix 10) ──────────────────────────────

test_that("a missing close or volume in the selection window is named, not mistaken for an illiquid market", {
  tabs <- hx_synth_tables(seed = 71, coins = LETTERS[1:7])
  d0 <- as.Date("2025-06-01")
  clean <- hx_markets_asof(tabs$daily, tabs$markets, d0, hx_test_rule())
  expect_equal(nrow(attr(clean, "faults")), 0L)
  # G (the most traded) has one missing volume in the window
  bad <- tabs$daily
  bad$volume_base[bad$coin == "G" & bad$date == as.Date("2025-05-10")] <- NA
  a <- hx_markets_asof(bad, tabs$markets, d0, hx_test_rule())
  expect_false("G" %in% a$coin)
  f <- attr(a, "faults")
  expect_equal(f$coin, "G"); expect_equal(f$date, as.Date("2025-05-10")); expect_equal(f$field, "volume_base")
  # a coin that is below the liquidity floor anyway is left out quietly
  thin <- bad
  thin$volume_base[thin$coin == "G"] <- 1e-9
  thin$volume_base[thin$coin == "G" & thin$date == as.Date("2025-05-10")] <- NA
  expect_equal(nrow(attr(hx_markets_asof(thin, tabs$markets, d0, hx_test_rule()), "faults")), 0L)
  # a coin listed too recently to be selected (too few bars) is not named either
  new <- bad
  new <- new[!(new$coin == "G" & new$date < as.Date("2025-05-01")), ]
  expect_equal(nrow(attr(hx_markets_asof(new, tabs$markets, d0, hx_test_rule()), "faults")), 0L)
  # a crypto coin that could not reach the top crypto_top_n is not named, one that could is
  rule <- hx_test_rule(); rule$crypto_top_n <- 3
  top3 <- hx_markets_asof(tabs$daily, tabs$markets, d0, rule)
  expect_equal(nrow(top3), 3L)
  all_ranked <- hx_markets_asof(tabs$daily, tabs$markets, d0, modifyList(rule, list(crypto_top_n = 99)))
  low <- all_ranked$coin[nrow(all_ranked)]
  expect_false(low %in% top3$coin)
  lowbad <- tabs$daily
  lowbad$volume_base[lowbad$coin == low & lowbad$date == as.Date("2025-05-10")] <- NA
  expect_equal(nrow(attr(hx_markets_asof(lowbad, tabs$markets, d0, rule), "faults")), 0L)
  # the same fault with room in the top N is named
  expect_equal(attr(hx_markets_asof(lowbad, tabs$markets, d0, modifyList(rule, list(crypto_top_n = 99))),
                    "faults")$coin, low)
  # and the top-ranked coin, with the rule at 3, is still named
  hibad <- tabs$daily
  hi <- top3$coin[1]
  hibad$volume_base[hibad$coin == hi & hibad$date == as.Date("2025-05-10")] <- NA
  expect_equal(attr(hx_markets_asof(hibad, tabs$markets, d0, rule), "faults")$coin, hi)
  # the panel and the preflight carry the fault
  st <- hx_test_study(); tr <- hx_expand(st)
  pan <- hx_build_panel(list(daily = bad, funding = tabs$funding, markets = tabs$markets,
                             version = tabs$version, cut = tabs$cut), st, hx_test_rule())
  expect_true("G" %in% pan$faults$coin)
  pf <- hx_preflight(st, tr, pan)
  expect_false(pf$ok)
  expect_true(any(grepl("missing close or volume: [1-9]", hx_preflight_lines(pf))))
})

test_that("two funding rows for one coin and date abort", {
  tabs <- hx_synth_tables(seed = 72)
  tabs$funding <- rbind(tabs$funding, tabs$funding[tabs$funding$coin == "A" & tabs$funding$date == as.Date("2025-03-10"), ])
  expect_error(hx_prices("A", "1d", as.Date("2025-03-01"), as.Date("2025-03-31"), HX_TEST_SHA, tables = tabs),
               "two funding rows")
  expect_no_error(hx_prices("B", "1d", as.Date("2025-03-01"), as.Date("2025-03-31"), HX_TEST_SHA, tables = tabs))
})

# ── The code version and the tree (fix 8, finding 5 of review 2) ──────────────────────────

test_that("the code version is the commit hash; an unreadable tree is not a clean one", {
  repo <- withr::local_tempdir()
  .init_scratch_git_repo(repo)
  writeLines("x", file.path(repo, "a.txt"))
  system2("git", c("-C", repo, "add", "a.txt"))
  system2("git", c("-C", repo, "commit", "-q", "-m", "first"), stdout = FALSE)
  head <- system2("git", c("-C", repo, "rev-parse", "HEAD"), stdout = TRUE)
  expect_identical(hx_code_version(repo), head)
  expect_true(hx_tree_status(repo)$clean)
  writeLines("y", file.path(repo, "b.txt"))
  st <- hx_tree_status(repo)
  expect_false(st$clean); expect_match(st$dirty, "b.txt")
  # not a repository: git fails, and that is neither clean nor a hash
  nowhere <- withr::local_tempdir()
  expect_error(hx_tree_status(nowhere), "Could not check the git tree")
  expect_error(hx_code_version(nowhere), "Could not read the commit hash")
  expect_snapshot(error = TRUE, hx_code_version(nowhere))
})
