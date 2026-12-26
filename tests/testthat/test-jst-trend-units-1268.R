testthat::local_edition(3)
# #1268: the 150-year JST trend backtest.
# JST returns and rates are FRACTIONS (0.06 = 6%); the targets used to divide
# them by 100 again. Also covered: the unit guard, no signal carried across a
# gap of missing years, the per-country (not per-run) minimum, the caption
# (results only, no pass/fail word) and the Germany 1922 comparison rows.
# All data are synthetic (hermetic).

pkg_path <- if (dir.exists(here::here("packages/historicaldata"))) {
  here::here("packages/historicaldata")
} else {
  file.path(dirname(here::here()), "packages/historicaldata")
}
suppressMessages(pkgload::load_all(pkg_path, quiet = TRUE))
source(here::here("R/utils_metrics.R"))
source(here::here("R/plan_jst.R"))
source(here::here("R/plan_jst_trend.R"))

.cmd <- function(name) {
  tl <- plan_jst_trend()
  hit <- vapply(tl, function(t) identical(t$settings$name, name), logical(1))
  tl[[which(hit)]]$command$expr[[1]]
}
.run1268 <- function(cmd, ...) {
  env <- list2env(list(...), envir = new.env(parent = globalenv()))
  eval(cmd, envir = env)
}
.fraction_toy <- function(iso = "AAA", years = 1900:1999, eq = 0.06, bill = 0.02) {
  tibble::tibble(
    iso = iso, year = years, eq_tr = eq, bond_tr = 0.03, bill_rate = bill
  )
}

test_that("a 6% year grows the equity index by 1.06 (no second division by 100)", {
  raw <- .fraction_toy(eq = 0.06)
  out <- .run1268(.cmd("jt_data"), jst_raw = raw,
                  jt_params = list(ma_years = 3L, min_years = 5L))
  # The index is a running product, so the first kept year (4th, lag 1) is 1.06^k.
  first <- out[1, ]
  expect_equal(first$eq_idx, 1.06^(first$year - 1900L + 1L))
  # And the equity leg of the trend return is the 6% itself.
  expect_equal(unique(out$tf_ret[out$trend_sig == 1L]), 0.06)
})

test_that("percent input stops with the unit guard's error, not a wrong answer", {
  pct <- .fraction_toy(eq = 6, bill = 2)
  expect_error(
    .run1268(.cmd("jt_data"), jst_raw = pct,
             jt_params = list(ma_years = 3L, min_years = 5L)),
    "fractions"
  )
  expect_error(
    .run1268(.cmd("jt_sensitivity"), jst_raw = pct, jt_params = list(ma_sweep = 3L)),
    "fractions"
  )
})

test_that("jst_check_units: fractions pass, percent stops, no values stops", {
  expect_silent(jst_check_units(.fraction_toy()))
  expect_error(jst_check_units(.fraction_toy(eq = 6)), "fractions")
  expect_error(jst_check_units(.fraction_toy(bill = 2)), "fractions")
  none <- .fraction_toy(eq = NA_real_, bill = NA_real_)
  expect_error(jst_check_units(none), "cannot check units")
  expect_error(jst_check_units(.fraction_toy()[0, ]), "cannot check units")
})

test_that("the evidence premium function is covered by the same guard", {
  expect_error(jst_premium_years(.fraction_toy(eq = 6, bill = 2)), "fractions")
  expect_equal(unique(jst_premium_years(.fraction_toy())$equity_premium), 4)
})

# Two runs of years with a gap between them. A rising index then a crash
# means the signal at the end of run 1 must NOT be used in the first years of
# run 2.
.gap_toy <- function() {
  yrs <- c(1900:1939, 1950:1989)
  tibble::tibble(
    iso = "GAP", year = yrs, eq_tr = 0.05, bond_tr = 0.03, bill_rate = 0.01
  )
}

test_that("no signal is carried across a gap of missing years", {
  out <- .run1268(.cmd("jt_data"), jst_raw = .gap_toy(),
                  jt_params = list(ma_years = 3L, min_years = 5L))
  # Run 2 starts in 1950: 3 years to fill the average, then 1 year of lag, so
  # the first usable year is 1953; 1950-1952 would carry the 1939 signal.
  expect_false(any(out$year %in% 1950:1952))
  expect_true(1953L %in% out$year)
  # Same rule in the sensitivity sweep: the pooled series has only usable years
  # (needs 5 countries, so replicate the country).
  many <- do.call(rbind, lapply(paste0("G", 1:5), function(i) {
    x <- .gap_toy(); x$iso <- i; x
  }))
  sens <- .run1268(.cmd("jt_sensitivity"), jst_raw = many,
                   jt_params = list(ma_sweep = 3L))
  # 2 runs x (40 - 3 average years - nothing else: lag takes the 4th)... the
  # usable years are the 4th year onward within each run: 2 x 37 = 74.
  expect_equal(sens$n_years_pool, 74L)
})

test_that("the minimum years rule is per country, not per run", {
  # Two runs of 40 years: each below 60, together above 60 usable years.
  out <- .run1268(.cmd("jt_data"), jst_raw = .gap_toy(),
                  jt_params = list(ma_years = 3L, min_years = 60L))
  expect_gt(nrow(out), 0L)
  expect_equal(nrow(out), 74L)
  # And a country with too few usable years in total is dropped.
  out2 <- .run1268(.cmd("jt_data"), jst_raw = .gap_toy(),
                   jt_params = list(ma_years = 3L, min_years = 80L))
  expect_equal(nrow(out2), 0L)
})

test_that("a run of years shorter than the look-back gives no signal and no rows", {
  long1 <- 1900:1939
  long2 <- 1950:1989
  short <- c(1942L, 1945:1946)   # a run of 1 year, then a run of 2 (< look-back 3)
  mk <- function(yrs) {
    tibble::tibble(
      iso = "SHO", year = yrs, eq_tr = 0.05 + 0.1 * sin(yrs),
      bond_tr = 0.03, bill_rate = 0.01
    )
  }
  with_short <- mk(c(long1, short, long2))
  without    <- mk(c(long1, long2))
  prm <- list(ma_years = 3L, min_years = 5L)

  full <- as.data.frame(jst_trend_years(with_short, 3L))
  s <- full[full$year %in% short, ]
  expect_equal(nrow(s), length(short))
  expect_true(all(is.na(s$eq_ma)))
  expect_true(all(is.na(s$trend_sig)))

  out  <- .run1268(.cmd("jt_data"), jst_raw = with_short, jt_params = prm)
  base <- .run1268(.cmd("jt_data"), jst_raw = without, jt_params = prm)
  expect_false(any(out$year %in% short))
  # The long runs are untouched by the short run's presence.
  expect_gt(nrow(base), 0L)
  expect_equal(as.data.frame(out), as.data.frame(base))
  cols <- c("year", "eq_ma", "trend_sig", "tf_ret")
  keep <- full$year %in% c(long1, long2)
  got <- full[keep, cols]
  rownames(got) <- NULL
  expect_equal(got, as.data.frame(jst_trend_years(without, 3L))[, cols])
})

# ── Caption ─────────────────────────────────────────────────────────────────
.pool_rows <- function(bh_sh, tf_sh, extra = NULL) {
  r <- tibble::tibble(
    strategy = c("Pooled Buy-and-Hold", "Pooled Trend (MA-12y)",
                 "Pooled Buy-and-Hold", "Pooled Trend (MA-12y)"),
    period   = c("Full", "Full", "OOS", "OOS"),
    n_years  = 100L, cagr = c(10.1, 9.2, 9.9, 9.1), vol = 15,
    sharpe   = c(bh_sh, tf_sh, bh_sh, tf_sh), max_dd = -30
  )
  if (!is.null(extra)) r <- dplyr::bind_rows(r, extra)
  r
}
.caption <- function(pool, wins = 3L) {
  .run1268(
    .cmd("jt_caption"),
    jt_params = list(oos_start = 1950L, ma_years = 12L),
    jt_data = tibble::tibble(iso = c("AAA", "BBB"), year = c(1880L, 2019L)),
    jt_pooled = pool,
    jt_pervasiveness = list(n_countries = 16L, n_tf_wins = wins,
                            pct_tf_wins = round(wins / 16 * 100, 1),
                            avg_sharpe_lift = -0.03)
  )
}

test_that("the caption never says passed or failed, and has no typed threshold", {
  for (cap in list(.caption(.pool_rows(0.30, 0.25)), .caption(.pool_rows(0.25, 0.30)))) {
    expect_false(grepl("pass|fail", cap, ignore.case = TRUE))
    expect_false(grepl("200-year|17 ", cap, ignore.case = TRUE))
    expect_match(cap, "16 ", fixed = TRUE)   # the computed country count
  }
})

test_that("the caption's comparison flips with the numbers", {
  below <- .caption(.pool_rows(bh_sh = 0.30, tf_sh = 0.25))
  above <- .caption(.pool_rows(bh_sh = 0.25, tf_sh = 0.30))
  expect_match(below, "trend is below buy and hold", fixed = TRUE)
  expect_false(grepl("trend is above buy and hold", below, fixed = TRUE))
  expect_match(above, "trend is above buy and hold", fixed = TRUE)
  expect_false(grepl("trend is below buy and hold", above, fixed = TRUE))
  expect_match(below, "0.3", fixed = TRUE)
  expect_match(below, "0.25", fixed = TRUE)
  expect_match(below, "1880-2019", fixed = TRUE)
})

test_that("the caption picks the full-sample rows by exact label, not the Germany rows", {
  ex <- tibble::tibble(
    strategy = c("Pooled Buy-and-Hold", "Pooled Trend (MA-12y)"),
    period   = rep(jt_period_without_germany(1922L), 2),
    n_years  = 100L, cagr = c(9.9, 9.1), vol = 15,
    sharpe   = c(0.40, 0.36), max_dd = -30
  )
  cap <- .caption(.pool_rows(0.30, 0.25, extra = ex))
  # headline figures come from the "Full" rows
  expect_match(cap, "trend is below buy and hold", fixed = TRUE)
  expect_match(cap, "0.25", fixed = TRUE)
  # the Germany comparison is stated separately, with its own numbers
  expect_match(cap, "0.36", fixed = TRUE)
  expect_match(cap, "Germany 1922", fixed = TRUE)
})

# ── Germany 1922 comparison rows ────────────────────────────────────────────
test_that("jt_pooled adds labelled rows without Germany 1922, with their own period", {
  mk <- function(i, yrs) .fraction_toy(iso = i, years = yrs, eq = 0.06, bill = 0.02)
  d <- dplyr::bind_rows(lapply(c("C1", "C2", "C3", "C4", "C5"), mk, yrs = 1900:1999))
  d$eq_idx <- 1; d$eq_ma <- NA_real_; d$trend_sig <- 1L; d$tf_ret <- d$eq_tr
  # Germany with 1922 in the sample
  # (1923 has no bill rate in the real data, so only 1922 is in the sample)
  deu <- mk("DEU", setdiff(1900:1999, 1923L))
  deu$eq_tr[deu$year == 1922] <- 20  # a huge 1922 return
  deu$eq_idx <- 1; deu$eq_ma <- NA_real_; deu$trend_sig <- 1L; deu$tf_ret <- deu$eq_tr
  jd <- dplyr::bind_rows(d, deu) |>
    dplyr::select("iso", "year", "eq_tr", "bond_tr", "bill_rate",
                  "eq_idx", "eq_ma", "trend_sig", "tf_ret")
  out <- .run1268(.cmd("jt_pooled"), jt_data = jd, jt_params = list(oos_start = 1950L))
  lab <- jt_period_without_germany(1922L)
  ex <- out[out$period == lab, ]
  expect_equal(nrow(ex), 2L)
  expect_setequal(ex$strategy, c("Pooled Buy-and-Hold", "Pooled Trend (MA-12y)"))
  # Own period value: the plain "Full" rows still include 1922 and differ.
  full <- out[out$period == "Full" & out$strategy == "Pooled Buy-and-Hold", ]
  expect_false(isTRUE(all.equal(full$sharpe, ex$sharpe[ex$strategy == "Pooled Buy-and-Hold"])))
  # Without a German hyperinflation year in the data there is nothing to compare.
  out0 <- .run1268(.cmd("jt_pooled"), jt_data = jd[jd$iso != "DEU", ],
                   jt_params = list(oos_start = 1950L))
  expect_false(any(out0$period == lab))
})
