testthat::local_edition(3)
# T0 of the Hyperliquid plan (#1105): mf_tsm's SPY+GLD variant, parameters
# unchanged. Tests: the pre-registered drop rule, a hand-checkable position on
# a tiny fixture, the planted fault (signal lag removed), that the variant code
# reproduces mf_tsm on all four legs, and the per-leg statistics.

pkg_path <- if (dir.exists(here::here("packages/historicaldata"))) {
  here::here("packages/historicaldata")
} else {
  file.path(dirname(here::here()), "packages/historicaldata")
}
suppressMessages(pkgload::load_all(pkg_path, quiet = TRUE))
source(here::here("R/utils_rolling.R"))
source(here::here("R/utils_metrics.R"))
source(here::here("R/plan_managed_futures.R"))
source(here::here("R/plan_strategy_names.R"))
source(here::here("R/plan_cost_convention.R"))
source(here::here("R/plan_strategy_correlation.R"))
source(here::here("R/plan_leaderboard.R"))
source(here::here("R/plan_qa_gates.R"))

.params <- list(lookback = 12L, vol_target = 0.10, max_leverage = 3,
                cost_monthly = 0.001)

# The strategy_names row the leaderboard reads for mf_tsm (long_short, monthly).
.sn <- tibble::tibble(
  code_name = "mf_tsm", short_name = "Managed Futures", frequency = "monthly",
  ann_factor = 12, turnover_pct_per_period_avg = 10, directionality = "long_short"
)

.t0 <- function(port, legs = c("SPY", "GLD"), k = 30) {
  .hl_t0_two_leg(port, legs, k_trials = k, mf_params = .params,
                 strategy_names_tbl = .sn)
}

.target_command <- function(target_list, name) {
  hit <- vapply(target_list, function(t) identical(t$settings$name, name), logical(1))
  if (sum(hit) != 1L) stop("target '", name, "' not found (or not unique)")
  target_list[[which(hit)]]$command$expr[[1]]
}

# ── drop rule ───────────────────────────────────────────────────────────────

test_that("drop rule: E <= 0 or p > 0.5 drops; otherwise continues", {
  expect_identical(.hl_t0_verdict(E = -0.1, dsr_p = 0.01), "DROP")
  expect_identical(.hl_t0_verdict(E = 1, dsr_p = 0.6), "DROP")
  expect_identical(.hl_t0_verdict(E = 1, dsr_p = 0.2), "CONTINUE")
  expect_identical(.hl_t0_verdict(E = 0, dsr_p = 0.01), "DROP")   # boundary
  expect_identical(.hl_t0_verdict(E = 1, dsr_p = 0.5), "CONTINUE") # p = 0.5 is not > 0.5
})

test_that("drop rule: a missing input is INDETERMINATE unless the other decides", {
  expect_identical(.hl_t0_verdict(E = NA_real_, dsr_p = 0.2), "INDETERMINATE")
  expect_identical(.hl_t0_verdict(E = 1, dsr_p = NA_real_), "INDETERMINATE")
  expect_identical(.hl_t0_verdict(E = NA_real_, dsr_p = 0.9), "DROP")
  expect_identical(.hl_t0_verdict(E = -1, dsr_p = NA_real_), "DROP")
})

# ── hand-checkable position ─────────────────────────────────────────────────

.tiny <- function(n = 20L) {
  # SPY alternates 0 / +2% (always positive 12m return, known vol);
  # GLD falls a constant 0.5% a month (negative signal, zero vol -> cap).
  tibble::tibble(
    date = seq(as.Date("2010-01-01"), by = "month", length.out = n),
    SPY  = rep(c(0, 0.02), length.out = n),
    GLD  = rep(-0.005, n),
    RF   = 0.001
  )
}

test_that("two-leg run reproduces a hand-checked position", {
  port <- .mf_variant_portfolio(.tiny(), c("SPY", "GLD"), .params)
  # every window of 12 alternating months holds six 0s and six 0.02s
  vol_spy <- stats::sd(c(rep(0, 6), rep(0.02, 6))) * sqrt(12)
  expect_equal(port$pos_SPY[14:20], rep(0.10 / vol_spy, 7))
  expect_true(0.10 / vol_spy < 3)                    # the cap does not bind here
  expect_equal(port$pos_GLD[14:20], rep(-3, 7))      # zero vol -> capped, short
  # warm-up: no signal for the first lookback + 1 months, position flat
  expect_true(all(is.na(port$sig_SPY[1:13])))
  expect_true(all(port$pos_SPY[1:13] == 0))
  # month 14 return: RF + (pos_SPY*exc_SPY + pos_GLD*exc_GLD)/2 - cost
  exc_spy <- port$SPY[14] - 0.001
  exc_gld <- -0.005 - 0.001
  expect_equal(
    port$ret_ls[14],
    0.001 + (0.10 / vol_spy * exc_spy + (-3) * exc_gld) / 2 - 0.001
  )
})

# ── planted fault: signal lag removed ───────────────────────────────────────

test_that("the signal lag is applied: removing it changes the position", {
  n <- 20L
  d <- tibble::tibble(
    date = seq(as.Date("2010-01-01"), by = "month", length.out = n),
    SPY  = c(rep(-0.01, 14), 0.40, rep(0.01, n - 15L)),
    GLD  = rep(0.004, n),
    RF   = 0.001
  )
  lagged <- .mf_variant_portfolio(d, c("SPY", "GLD"), .params, lag = 1L)
  fault  <- .mf_variant_portfolio(d, c("SPY", "GLD"), .params, lag = 0L)
  # month 15 holds the +40% jump: the lagged signal cannot know it
  expect_equal(lagged$sig_SPY[15], -1)
  expect_equal(fault$sig_SPY[15], 1)
  expect_false(isTRUE(all.equal(lagged$ret_ls, fault$ret_ls)))
})

test_that("no look-ahead: changing month t's return leaves month t's position alone", {
  d <- .tiny(30L)
  d2 <- d
  d2$SPY[25] <- d2$SPY[25] + 0.3
  a <- .mf_variant_portfolio(d,  c("SPY", "GLD"), .params)
  b <- .mf_variant_portfolio(d2, c("SPY", "GLD"), .params)
  expect_equal(a$pos_SPY[25], b$pos_SPY[25])
  expect_false(isTRUE(all.equal(a$pos_SPY[26], b$pos_SPY[26])))
  # the faulted (lag 0) version leaks: its month-25 position moves
  a0 <- .mf_variant_portfolio(d,  c("SPY", "GLD"), .params, lag = 0L)
  b0 <- .mf_variant_portfolio(d2, c("SPY", "GLD"), .params, lag = 0L)
  expect_false(isTRUE(all.equal(a0$pos_SPY[25], b0$pos_SPY[25])))
})

# ── reuse: the variant code IS mf_tsm when given all four legs ──────────────

test_that("variant code over four legs reproduces mf_portfolios$ret_ls", {
  set.seed(1105)
  n <- 120L
  d <- tibble::tibble(
    date = seq(as.Date("2000-01-01"), by = "month", length.out = n),
    SPY = stats::rnorm(n, 0.007, 0.04), TLT = stats::rnorm(n, 0.004, 0.03),
    GLD = stats::rnorm(n, 0.006, 0.045), DBC = stats::rnorm(n, 0.003, 0.05),
    RF  = 0.002
  )
  plan <- plan_managed_futures()
  env <- list2env(list(mf_data = d, mf_params = .params),
                  envir = new.env(parent = globalenv()))
  env$mf_signals <- eval(.target_command(plan, "mf_signals"), envir = env)
  env$mf_portfolios <- eval(.target_command(plan, "mf_portfolios"), envir = env)
  ref <- env$mf_portfolios

  v <- .mf_variant_portfolio(d, c("SPY", "TLT", "GLD", "DBC"), .params)
  # mf_portfolios drops the warm-up months (NA long-only return); compare there
  v <- v[stats::complete.cases(v[, paste0("sig_", c("SPY", "TLT", "GLD", "DBC"))]), ]
  expect_equal(nrow(v), nrow(ref))
  expect_equal(v$date, ref$date)
  expect_equal(v$ret_ls, ref$ret_ls)
})

# ── T0 summary ──────────────────────────────────────────────────────────────

.random_legs <- function(n = 200L, drift = 0.006, seed = 7L) {
  set.seed(seed)
  tibble::tibble(
    date = seq(as.Date("2000-01-01"), by = "month", length.out = n),
    SPY = stats::rnorm(n, drift, 0.04),
    GLD = stats::rnorm(n, drift, 0.045),
    RF  = 0.002
  )
}

test_that(".hl_t0_two_leg returns the pre-registered fields and verdict text", {
  port <- .mf_variant_portfolio(.random_legs(), c("SPY", "GLD"), .params)
  t0 <- .t0(port)
  expect_named(t0, c("summary", "legs", "verdict", "verdict_own_cost", "record", "note"))
  expect_named(t0$legs, c("leg", "n_months", "share_long", "share_short",
                          "mean_abs_pos_long", "mean_abs_pos_short",
                          "max_leverage", "r_leg"))
  expect_setequal(t0$legs$leg, c("SPY", "GLD"))
  expect_equal(sum(t0$legs$r_leg), 1)
  expect_true(all(t0$legs$share_long + t0$legs$share_short <= 1 + 1e-12))
  expect_true(all(t0$legs$max_leverage <= 3 + 1e-12))
  expect_identical(
    t0$note,
    "legs chosen by venue availability; both legs' full-sample ETF returns were known when chosen"
  )
  # the binding verdict is the leaderboard-basis one; own-cost is reported only
  expect_identical(t0$verdict, t0$summary$verdict_binding)
  expect_identical(t0$verdict_own_cost, t0$summary$verdict_own_cost)
  expect_identical(t0$summary$k_trials, 30)
  if (identical(t0$verdict, "DROP")) {
    expect_identical(
      t0$record,
      "the two-leg mf_tsm variant is dropped; CMR and crypto momentum not yet assessed"
    )
  } else {
    expect_true(is.na(t0$record))
  }
})

test_that("DROP verdict carries the exact record text", {
  # both legs fall every month: negative-then-short is profitable, so build
  # the opposite -- a series whose trend reverses each year -> E <= 0 is not
  # guaranteed; force a drop through the p-value instead (huge K, flat edge).
  port <- .mf_variant_portfolio(.random_legs(drift = 0), c("SPY", "GLD"), .params)
  t0 <- .t0(port, k = 5000)
  expect_identical(t0$verdict, "DROP")
  expect_identical(t0$record, .HL_T0_DROP_RECORD)
  expect_identical(
    .HL_T0_DROP_RECORD,
    "the two-leg mf_tsm variant is dropped; CMR and crypto momentum not yet assessed"
  )
})

test_that("a larger trial count never lowers the DSR p-value (new trial is counted)", {
  port <- .mf_variant_portfolio(.random_legs(), c("SPY", "GLD"), .params)
  s1 <- .t0(port, k = 10)$summary
  s2 <- .t0(port, k = 11)$summary
  expect_gt(s2$dsr_pvalue_own_cost, s1$dsr_pvalue_own_cost)
  expect_gt(s2$dsr_pvalue_leaderboard, s1$dsr_pvalue_leaderboard)
})

test_that("per-leg share of variance sums to one and a long-only toy is all long", {
  n <- 60L
  d <- tibble::tibble(
    date = seq(as.Date("2010-01-01"), by = "month", length.out = n),
    SPY = rep(c(0.01, 0.03), length.out = n),   # always up, non-zero vol
    GLD = rep(c(0.02, 0.00, 0.04), length.out = n),
    RF  = 0.001
  )
  port <- .mf_variant_portfolio(d, c("SPY", "GLD"), .params)
  t0 <- .t0(port, k = 5)
  expect_equal(t0$legs$share_long, c(1, 1))
  expect_equal(t0$legs$share_short, c(0, 0))
  expect_true(all(is.na(t0$legs$mean_abs_pos_short)))  # no short months: NA, not 0
  expect_equal(sum(t0$legs$r_leg), 1)
})

test_that(".hl_t0_two_leg aborts on too few scored months and bad k_trials", {
  port <- .mf_variant_portfolio(.random_legs(n = 30L), c("SPY", "GLD"), .params)
  expect_error(.t0(port, k = 5), "at least 24")
  port2 <- .mf_variant_portfolio(.random_legs(), c("SPY", "GLD"), .params)
  expect_error(.t0(port2, k = NA_real_), "k_trials")
})

test_that(".mf_variant_portfolio aborts on a missing leg column", {
  expect_error(.mf_variant_portfolio(.tiny(), c("SPY", "QQQ"), .params), "QQQ")
})

# ── leaderboard cost basis (#1105) ──────────────────────────────────────────

.four <- c("SPY", "TLT", "GLD", "DBC")
.four_data <- function(n = 150L, seed = 11L) {
  set.seed(seed)
  tibble::tibble(
    date = seq(as.Date("2000-01-01"), by = "month", length.out = n),
    SPY = stats::rnorm(n, 0.007, 0.04), TLT = stats::rnorm(n, 0.004, 0.03),
    GLD = stats::rnorm(n, 0.006, 0.045), DBC = stats::rnorm(n, 0.003, 0.05),
    RF  = 0.002
  )
}
.scored <- function(port, legs) {
  port[stats::complete.cases(port[, paste0("sig_", legs)]), ]
}

test_that(".mf_gross_ret adds back exactly mf_params$cost_monthly", {
  expect_equal(.mf_gross_ret(c(0.01, -0.02, NA), .params), c(0.011, -0.019, NA))
})

test_that(".rt_entry_managed_futures defaults to the four legs; legs= changes the weights", {
  d  <- .four_data()
  p4 <- .scored(.mf_variant_portfolio(d, .four, .params), .four)
  expect_identical(.rt_entry_managed_futures(p4),
                   .rt_entry_managed_futures(p4, legs = .four))
  p2 <- .scored(.mf_variant_portfolio(d, c("SPY", "GLD"), .params), c("SPY", "GLD"))
  e2 <- .rt_entry_managed_futures(p2, legs = c("SPY", "GLD"))
  expect_true(all(e2$turnover[-1] >= 0))
  # a two-leg book holds pos/2 per leg, so the same positions trade more value
  # than they would at pos/4: weights scale with 1 / length(legs)
  e2_as4 <- .rt_entry_managed_futures(
    transform(p2, pos_TLT = 0, pos_DBC = 0, TLT = 0, DBC = 0),
    legs = .four
  )
  expect_gt(mean(e2$turnover[-1]), mean(e2_as4$turnover[-1]))
})

test_that("calibration: the variant cost basis over four legs equals the leaderboard path", {
  d  <- .four_data()
  # reference = exactly what the leaderboard does for Managed Futures:
  # mf_portfolios -> measured turnover -> .strategy_turnover_cost_basis() ->
  # .calc_cost_metrics() on ret_ls + cost_monthly.
  plan <- plan_managed_futures()
  env <- list2env(list(mf_data = d, mf_params = .params),
                  envir = new.env(parent = globalenv()))
  env$mf_signals <- eval(.target_command(plan, "mf_signals"), envir = env)
  env$mf_portfolios <- eval(.target_command(plan, "mf_portfolios"), envir = env)
  ref_p  <- env$mf_portfolios
  ref_rt <- build_strategy_realised_turnover(
    list(mf_tsm = .rt_entry_managed_futures(ref_p)), .sn
  )
  ref_cb <- .strategy_turnover_cost_basis(.sn, ref_rt, internal_only = character(0))
  ref_net <- .calc_cost_metrics(ref_p$ret_ls + .params$cost_monthly,
                                cost_per_month = ref_cb$monthly_cost)$net_cagr

  sc <- .scored(.mf_variant_portfolio(d, .four, .params), .four)
  cb <- .hl_t0_cost_basis(sc, .four, .params, .sn)
  expect_equal(cb$net_cagr, ref_net, tolerance = 1e-12)
  expect_equal(cb$cost_monthly, ref_cb$monthly_cost, tolerance = 1e-12)
  expect_equal(cb$cost_turnover, ref_cb$turnover, tolerance = 1e-12)
  expect_identical(cb$cost_basis, "leaderboard")
  expect_identical(cb$turnover_basis, "measured")
})

test_that("leaderboard cost = measured turnover x 0.5% x 4 legs + 3%/12 borrow (hand check)", {
  sc <- .scored(.mf_variant_portfolio(.random_legs(), c("SPY", "GLD"), .params),
                c("SPY", "GLD"))
  cb <- .hl_t0_cost_basis(sc, c("SPY", "GLD"), .params, .sn)
  expect_equal(cb$cost_monthly, cb$cost_turnover * 0.005 * 4 + 0.03 / 12)
  # net total return = own-cost return + own cost - leaderboard cost
  expect_equal(cb$net_ret, sc$ret_ls + 0.001 - cb$cost_monthly)
})

test_that("the leaderboard-basis result moves with the cost difference", {
  port <- .mf_variant_portfolio(.random_legs(), c("SPY", "GLD"), .params)
  s <- .t0(port)$summary
  expect_equal(s$cost_monthly_leaderboard, s$cost_turnover * 0.005 * 4 + 0.03 / 12)
  # a heavier cost than the variant's own 10 bps lowers E and the net Sharpe
  expect_gt(s$cost_monthly_leaderboard, .params$cost_monthly)
  expect_lt(s$E_leaderboard_pct, s$E_own_cost_pct)
  expect_lt(s$net_sharpe_leaderboard, s$net_sharpe)
})

test_that("the exported verdict is the binding (leaderboard-basis) one", {
  port <- .mf_variant_portfolio(.random_legs(drift = 0.004, seed = 3L),
                                c("SPY", "GLD"), .params)
  t0 <- .t0(port, k = 14)
  expect_identical(t0$verdict,
                   .hl_t0_verdict(t0$summary$E_leaderboard_pct,
                                  t0$summary$dsr_pvalue_leaderboard))
  expect_identical(t0$verdict_own_cost,
                   .hl_t0_verdict(t0$summary$E_own_cost_pct,
                                  t0$summary$dsr_pvalue_own_cost))
})

test_that("a case where the bases disagree: own-cost CONTINUE, leaderboard DROP", {
  # E is positive on both bases here, but the leaderboard cost pushes the
  # deflated-Sharpe p above 0.5; the binding verdict must be DROP.
  # fixture found by search (seed 16, drift 0.008, K = 14): own-cost E 5.5 %,
  # p 0.14; leaderboard-basis E 1.3 %, p 0.81.
  port <- .mf_variant_portfolio(.random_legs(drift = 0.008, seed = 16L),
                                c("SPY", "GLD"), .params)
  t0 <- .t0(port, k = 14)
  expect_identical(t0$verdict_own_cost, "CONTINUE")
  expect_gt(t0$summary$E_leaderboard_pct, 0)
  expect_gt(t0$summary$dsr_pvalue_leaderboard, 0.5)
  expect_identical(t0$verdict, "DROP")
  expect_identical(t0$record, .HL_T0_DROP_RECORD)
})

test_that(".hl_t0_cost_basis aborts without exactly one mf_tsm row", {
  sc <- .scored(.mf_variant_portfolio(.random_legs(), c("SPY", "GLD"), .params),
                c("SPY", "GLD"))
  bad <- .sn
  bad$code_name <- "other"
  expect_error(.hl_t0_cost_basis(sc, c("SPY", "GLD"), .params, bad), "mf_tsm")
})
