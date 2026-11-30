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

.params <- list(lookback = 12L, vol_target = 0.10, max_leverage = 3,
                cost_monthly = 0.001)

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
  t0 <- .hl_t0_two_leg(port, c("SPY", "GLD"), k_trials = 30)
  expect_named(t0, c("summary", "legs", "verdict", "record", "note"))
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
  expect_identical(t0$verdict, t0$summary$verdict)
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
  t0 <- .hl_t0_two_leg(port, c("SPY", "GLD"), k_trials = 5000)
  expect_identical(t0$verdict, "DROP")
  expect_identical(t0$record, .HL_T0_DROP_RECORD)
  expect_identical(
    .HL_T0_DROP_RECORD,
    "the two-leg mf_tsm variant is dropped; CMR and crypto momentum not yet assessed"
  )
})

test_that("a larger trial count never lowers the DSR p-value (new trial is counted)", {
  port <- .mf_variant_portfolio(.random_legs(), c("SPY", "GLD"), .params)
  p1 <- .hl_t0_two_leg(port, c("SPY", "GLD"), k_trials = 10)$summary$dsr_pvalue
  p2 <- .hl_t0_two_leg(port, c("SPY", "GLD"), k_trials = 11)$summary$dsr_pvalue
  expect_gt(p2, p1)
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
  t0 <- .hl_t0_two_leg(port, c("SPY", "GLD"), k_trials = 5)
  expect_equal(t0$legs$share_long, c(1, 1))
  expect_equal(t0$legs$share_short, c(0, 0))
  expect_true(all(is.na(t0$legs$mean_abs_pos_short)))  # no short months: NA, not 0
  expect_equal(sum(t0$legs$r_leg), 1)
})

test_that(".hl_t0_two_leg aborts on too few scored months and bad k_trials", {
  port <- .mf_variant_portfolio(.random_legs(n = 30L), c("SPY", "GLD"), .params)
  expect_error(.hl_t0_two_leg(port, c("SPY", "GLD"), k_trials = 5), "at least 24")
  port2 <- .mf_variant_portfolio(.random_legs(), c("SPY", "GLD"), .params)
  expect_error(.hl_t0_two_leg(port2, c("SPY", "GLD"), k_trials = NA_real_),
               "k_trials")
})

test_that(".mf_variant_portfolio aborts on a missing leg column", {
  expect_error(.mf_variant_portfolio(.tiny(), c("SPY", "QQQ"), .params), "QQQ")
})
