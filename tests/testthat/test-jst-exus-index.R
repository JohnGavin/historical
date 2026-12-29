testthat::local_edition(3)
# Non-US share index from 1871 (Refs #1178), built from the JST database.
#   1. Dollar conversion: a yearly dollar return is (1 + local return) times the
#      exchange rate of the year before divided by the rate of this year, minus
#      one. The rate is local currency per dollar, so a rising rate is a loss.
#   2. Weights use the PRIOR year's real GDP (rgdpmad * pop): a change in the
#      GDP of year t must not move the index of year t.
#   3. Gaps: a year with no share return, no exchange rate, or on the short
#      named list is "unknown". The return from the last known year to the next
#      known year is booked once, in the next known year.
#   4. An offsetting +800% / -87.5% pair (a bad exchange rate) must not move the
#      index by more than the pair's two-year return when the year is named.
#   5. Constituent counts, interpolated counts, units and input checks.
#   6. The overlap comparison with a fund (EFA): year-end to year-end returns.
# All data are synthetic (hermetic). Every expected value is a hand computation
# written out in the test, never read back from the code under test.

source(here::here("R/plan_jst.R"))
source(here::here("R/plan_jst_exus.R"))

# One country's rows. rgdp and pop default to 1 so the weight is 1 unless a test
# sets them. `interp` is the database's flag (1 or NA).
.cty <- function(iso, years, eq_tr, xrusd, rgdp = 1, pop = 1, interp = NA_real_) {
  n <- length(years)
  data.frame(
    iso = iso, country = paste0("Land ", iso), year = years,
    eq_tr = eq_tr, eq_tr_interp = rep_len(interp, n), xrusd = xrusd,
    rgdpmad = rep_len(rgdp, n), pop = rep_len(pop, n),
    stringsAsFactors = FALSE
  )
}
.none <- data.frame(iso = character(), year = integer(), stringsAsFactors = FALSE)
.at <- function(x, iso, year, col = "usd_return") {
  x[[col]][x$iso == iso & x$year == year]
}

# ---- 1. dollar conversion --------------------------------------------------

testthat::test_that("a dollar return uses last year's rate over this year's rate", {
  raw <- .cty("AAA", 2000:2002, eq_tr = c(0.30, 0.10, 0.20), xrusd = c(2, 4, 4))
  r <- jst_exus_dollar_returns(raw, named_unknown = .none)
  # 2001: 1.10 * 2 / 4 - 1 = -0.45 (the local currency halved in value).
  # The inverted formula (rate this year over last year) would give +1.20.
  testthat::expect_equal(.at(r, "AAA", 2001), -0.45)
  # 2002: 1.20 * 4 / 4 - 1 = 0.20
  testthat::expect_equal(.at(r, "AAA", 2002), 0.20)
  # 2000 has no earlier rate, so no dollar return
  testthat::expect_true(is.na(.at(r, "AAA", 2000)))
})

testthat::test_that("the United States is never a constituent", {
  raw <- rbind(
    .cty("AAA", 2000:2001, eq_tr = c(0, 0.1), xrusd = c(1, 1)),
    .cty("USA", 2000:2001, eq_tr = c(0, 0.5), xrusd = c(1, 1))
  )
  r <- jst_exus_dollar_returns(raw, named_unknown = .none)
  testthat::expect_false("USA" %in% r$iso)
  testthat::expect_true("AAA" %in% r$iso)
})

# ---- 3. gaps and named years -----------------------------------------------

testthat::test_that("a gap with no share return books one return in the next known year", {
  # eq_tr is missing in 2002-03 (rates exist), as for Japan 1946-47.
  raw <- .cty("BBB", 2000:2005,
    eq_tr = c(0.1, 0.2, NA, NA, 0.5, 0.1), xrusd = c(1, 2, 10, 20, 4, 5)
  )
  r <- jst_exus_dollar_returns(raw, named_unknown = .none)
  # 2001: 1.2 * 1 / 2 - 1 = -0.4
  testthat::expect_equal(.at(r, "BBB", 2001), -0.4)
  # 2004: missing years count as 0%: 1 * 1 * 1.5 * 2 / 4 - 1 = -0.25
  testthat::expect_equal(.at(r, "BBB", 2004), -0.25)
  # 2005: 1.1 * 4 / 5 - 1 = -0.12
  testthat::expect_equal(.at(r, "BBB", 2005), -0.12)
  # the unknown years carry no return
  testthat::expect_true(is.na(.at(r, "BBB", 2002)))
  testthat::expect_true(is.na(.at(r, "BBB", 2003)))
})

testthat::test_that("a named year is unknown and its return is booked once, in the next year", {
  raw <- .cty("CCC", 2000:2005,
    eq_tr = c(0.0, 0.5, 0.2, 0.1, 0.0, 0.0), xrusd = c(1, 0.1, 0.5, 2, 2, 2)
  )
  named <- data.frame(iso = "CCC", year = 2001L, stringsAsFactors = FALSE)
  with_rule <- jst_exus_dollar_returns(raw, named_unknown = named)
  # 2002 covers 2001 and 2002: 1.5 * 1.2 * 1 / 0.5 - 1 = 2.6
  testthat::expect_equal(.at(with_rule, "CCC", 2002), 2.6)
  testthat::expect_true(is.na(.at(with_rule, "CCC", 2001)))
  # no named years: 2001 is 1.5 * 1 / 0.1 - 1 = 14, 2002 is 1.2 * 0.1 / 0.5 - 1 = -0.76
  plain <- jst_exus_dollar_returns(raw, named_unknown = .none)
  testthat::expect_equal(.at(plain, "CCC", 2001), 14)
  testthat::expect_equal(.at(plain, "CCC", 2002), -0.76)
})

testthat::test_that("a year with no exchange rate is unknown and booked over the gap", {
  raw <- .cty("DDD", 2000:2004,
    eq_tr = c(0.1, 0.2, 0.3, 0.4, 0.0), xrusd = c(2, 2, NA, 4, 4)
  )
  r <- jst_exus_dollar_returns(raw, named_unknown = .none)
  # 2003 covers 2002 and 2003: 1.3 * 1.4 * 2 / 4 - 1 = -0.09
  testthat::expect_equal(.at(r, "DDD", 2003), 1.3 * 1.4 * 2 / 4 - 1)
  testthat::expect_true(is.na(.at(r, "DDD", 2002)))
})

testthat::test_that("the version that leaves a country out over its gap takes only the one-year step", {
  raw <- .cty("BBB", 2000:2005,
    eq_tr = c(0.1, 0.2, NA, NA, 0.5, 0.1), xrusd = c(1, 2, 10, 20, 4, 5)
  )
  r <- jst_exus_dollar_returns(raw, named_unknown = .none, left_out = "BBB")
  # 2004: only 2004's local return and the rate of 2003: 1.5 * 20 / 4 - 1 = 6.5
  # (the gap's move of the rate from 2 to 20 is hidden; that is the upper bound)
  testthat::expect_equal(.at(r, "BBB", 2004), 6.5)
  # years before and after the gap are unchanged
  testthat::expect_equal(.at(r, "BBB", 2001), -0.4)
  testthat::expect_equal(.at(r, "BBB", 2005), -0.12)
})

testthat::test_that("leaving a country out over a named year drops that year's local return too", {
  raw <- .cty("CCC", 2000:2005, eq_tr = c(0.0, 0.5, 0.2, 0.1, 0.0, 0.0), xrusd = c(1, 0.1, 0.5, 2, 2, 2))
  named <- data.frame(iso = "CCC", year = 2001L, stringsAsFactors = FALSE)
  r <- jst_exus_dollar_returns(raw, named_unknown = named, left_out = "CCC")
  # only 2002's own return (1.2) and the rate of 2001 (0.1): 1.2 * 0.1 / 0.5 - 1
  testthat::expect_equal(.at(r, "CCC", 2002), 1.2 * 0.1 / 0.5 - 1)
})

testthat::test_that("the first known year has a dollar return when the year before has a rate", {
  # Share returns start in 2002 but the rate exists from 2000. The return of
  # 2002 covers the end of 2001 to the end of 2002 and the rate of 2001 is known:
  # 1.2 * 2 / 4 - 1 = -0.4, one year booked (never the unknown years before it).
  raw <- .cty("LLL", 2000:2004, eq_tr = c(NA, NA, 0.2, 0.1, 0.1), xrusd = c(1, 2, 4, 4, 4),
              rgdp = 1, pop = c(10, 20, 40, 80, 160), interp = c(1, NA, NA, NA, NA))
  for (lo in list(character(), "LLL")) {
    r <- jst_exus_dollar_returns(raw, named_unknown = .none, left_out = lo)
    testthat::expect_equal(.at(r, "LLL", 2002), 1.2 * 2 / 4 - 1)
    testthat::expect_equal(.at(r, "LLL", 2002, "n_years_booked"), 1L)
    # weighted by the previous year's GDP (2001), which is also its "start" weight
    testthat::expect_equal(.at(r, "LLL", 2002, "gdp_prior"), 20)
    testthat::expect_equal(.at(r, "LLL", 2002, "gdp_start"), 20)
    # only the booked year can be flagged: the 2000 interpolation is outside it
    testthat::expect_false(.at(r, "LLL", 2002, "interpolated"))
    testthat::expect_equal(.at(r, "LLL", 2003), 1.1 * 4 / 4 - 1)
  }
  # the country enters the index in 2002, not in 2003
  r <- jst_exus_dollar_returns(raw, named_unknown = .none)
  r$version <- "v"
  ix <- jst_exus_index_from(r, "equal")
  testthat::expect_equal(ix$year, 2002:2004)
  testthat::expect_equal(ix$n_countries, c(1L, 1L, 1L))
})

testthat::test_that("the first known year has no dollar return when the year before has no rate or does not exist", {
  # no rate in 2001: the starting rate is unknown, so no return in 2002
  gap <- .cty("MMM", 2000:2003, eq_tr = c(NA, NA, 0.2, 0.1), xrusd = c(1, NA, 4, 4))
  r <- jst_exus_dollar_returns(gap, named_unknown = .none)
  testthat::expect_true(is.na(.at(r, "MMM", 2002)))
  testthat::expect_equal(.at(r, "MMM", 2003), 0.1)
  # the first row of the data has no year before it
  first <- .cty("NNN", 2000:2002, eq_tr = c(0.3, 0.1, 0.1), xrusd = c(2, 4, 4))
  r2 <- jst_exus_dollar_returns(first, named_unknown = .none)
  testthat::expect_true(is.na(.at(r2, "NNN", 2000)))
  testthat::expect_equal(.at(r2, "NNN", 2001), 1.1 * 2 / 4 - 1)
})

testthat::test_that("the default named list is Germany 1923, 1945, 1946 and 1948, each with a reason", {
  nm <- JST_EXUS_NAMED_UNKNOWN
  testthat::expect_equal(nm$iso, rep("DEU", 4))
  testthat::expect_equal(nm$year, c(1923L, 1945L, 1946L, 1948L))
  testthat::expect_true(all(nzchar(nm$reason)))
})

# ---- 2. weights ------------------------------------------------------------

.two <- function(pop_f = c(60, 60, 60, 60)) {
  rbind(
    .cty("EEE", 2000:2003, eq_tr = c(0, 0.10, 0.20, 0.30), xrusd = 1, rgdp = 2, pop = 10),
    .cty("FFF", 2000:2003, eq_tr = c(0, 0.30, 0.10, 0.00), xrusd = 1, rgdp = 1, pop = pop_f)
  )
}
.idx <- function(raw, weighting, named = .none) {
  r <- jst_exus_dollar_returns(raw, named_unknown = named)
  r$version <- "v"
  jst_exus_index_from(r, weighting = weighting)
}

testthat::test_that("equal weights are the plain average of the dollar returns", {
  ix <- .idx(.two(), "equal")
  testthat::expect_equal(ix$year, 2001:2003)
  testthat::expect_equal(ix$return_pct, c(20, 15, 15))
  # level: 100 at the end of 2000, then compounded
  testthat::expect_equal(ix$index_level, 100 * c(1.20, 1.20 * 1.15, 1.20 * 1.15 * 1.15))
})

testthat::test_that("GDP weights use real GDP per head times population of the PRIOR year", {
  ix <- .idx(.two(), "gdp")
  # weights from the year before: EEE 2 * 10 = 20, FFF 1 * 60 = 60 -> 0.25 / 0.75
  # 2001: 0.25 * 0.10 + 0.75 * 0.30 = 0.25; 2002: 0.25 * 0.20 + 0.75 * 0.10 = 0.125
  # 2003: 0.25 * 0.30 + 0.75 * 0.00 = 0.075
  testthat::expect_equal(ix$return_pct, c(25, 12.5, 7.5))
  testthat::expect_equal(ix$index_level[3], 100 * 1.25 * 1.125 * 1.075)
})

testthat::test_that("a change in the GDP of year t does not move the index of year t (no look-ahead)", {
  base <- .idx(.two(), "gdp")
  # Population of FFF in 2001 becomes 10 times larger.
  moved <- .idx(.two(pop_f = c(60, 600, 60, 60)), "gdp")
  testthat::expect_equal(moved$return_pct[moved$year == 2001], base$return_pct[base$year == 2001])
  # It does enter the weights of 2002: (20 * 0.20 + 600 * 0.10) / 620
  testthat::expect_equal(
    moved$return_pct[moved$year == 2002], 100 * (20 * 0.20 + 600 * 0.10) / 620
  )
  testthat::expect_false(isTRUE(all.equal(
    moved$return_pct[moved$year == 2002], base$return_pct[base$year == 2002]
  )))
})

testthat::test_that("the last-known-year weights use GDP at the start of the booking window", {
  # GGG is unknown in 2002 (named). Its 2003 return is weighted by GDP of 2002
  # under the prior-year rule and of 2001 (its last known year) under
  # the last-known-year rule.
  raw <- rbind(
    .cty("GGG", 2000:2003, eq_tr = c(0, 0.1, 0.1, 0.1), xrusd = 1,
         rgdp = 1, pop = c(10, 20, 40, 80)),
    .cty("HHH", 2000:2003, eq_tr = c(0, 0.0, 0.0, 0.0), xrusd = 1,
         rgdp = 1, pop = 20)
  )
  named <- data.frame(iso = "GGG", year = 2002L, stringsAsFactors = FALSE)
  r <- jst_exus_dollar_returns(raw, named_unknown = named)
  r$version <- "v"
  prior <- jst_exus_index_from(r, "gdp")
  start <- jst_exus_index_from(r, "gdp_start")
  # 2003 GGG return = 1.1 * 1.1 - 1 = 0.21. Prior-year weights: GGG 40, HHH 20.
  testthat::expect_equal(prior$return_pct[prior$year == 2003], 100 * (40 * 0.21) / 60)
  # Last-known-year weights: GGG 20 (2001), HHH 20 (2002 own prior year).
  testthat::expect_equal(start$return_pct[start$year == 2003], 100 * (20 * 0.21) / 40)
})

# ---- 4. offsetting pair ----------------------------------------------------

testthat::test_that("a +800% then -87.5% pair is booked as its two-year return when the year is named", {
  raw <- rbind(
    .cty("GGG", 2000:2003, eq_tr = 0, xrusd = c(9, 1, 8, 8)),
    .cty("HHH", 2000:2003, eq_tr = 0, xrusd = 1)
  )
  # 2001 is +800% (1 * 9 / 1 - 1) and 2002 is -87.5% (1 * 1 / 8 - 1). Over the
  # two years the country gained 9 / 8 - 1 = 12.5%.
  plain <- .idx(raw, "equal")
  testthat::expect_equal(plain$index_level[plain$year == 2002], 100 * (1 + 4) * (1 - 0.4375))
  named <- data.frame(iso = "GGG", year = 2001L, stringsAsFactors = FALSE)
  ruled <- .idx(raw, "equal", named = named)
  # GGG is out of 2001; in 2002 it enters with +12.5%, averaged with HHH's 0%.
  testthat::expect_equal(ruled$index_level[ruled$year == 2002], 100 * 1.0625)
  # Never more than the pair's own two-year return; without the rule it is far above.
  testthat::expect_lte(ruled$index_level[ruled$year == 2002], 100 * 1.125)
  testthat::expect_gt(plain$index_level[plain$year == 2002], 100 * 1.125)
  # the year after changes nothing
  testthat::expect_equal(ruled$index_level[ruled$year == 2003], ruled$index_level[ruled$year == 2002])
})

# ---- 5. counts, flags, units, input checks ---------------------------------

testthat::test_that("the index reports how many countries it holds and how many are interpolated", {
  raw <- rbind(
    .cty("GGG", 2000:2003, eq_tr = 0, xrusd = c(9, 1, 8, 8)),
    .cty("HHH", 2000:2003, eq_tr = 0, xrusd = 1, interp = c(NA, NA, 1, NA)),
    .cty("III", 2002:2003, eq_tr = c(0, 0.1), xrusd = 1)
  )
  named <- data.frame(iso = "GGG", year = 2001L, stringsAsFactors = FALSE)
  ix <- .idx(raw, "equal", named = named)
  # 2001: HHH only. 2002: GGG (booked) and HHH. 2003: GGG, HHH and III.
  testthat::expect_equal(ix$n_countries, c(1L, 2L, 3L))
  # HHH is flagged in 2002 only
  testthat::expect_equal(ix$n_interpolated, c(0L, 1L, 0L))
})

testthat::test_that("an interpolated year inside a booked window flags the booked return", {
  raw <- .cty("JJJ", 2000:2003, eq_tr = c(0, 0.1, 0.1, 0.1), xrusd = 1,
              interp = c(NA, 1, NA, NA))
  named <- data.frame(iso = "JJJ", year = 2001L, stringsAsFactors = FALSE)
  r <- jst_exus_dollar_returns(raw, named_unknown = named)
  testthat::expect_true(.at(r, "JJJ", 2002, "interpolated"))
  testthat::expect_false(.at(r, "JJJ", 2003, "interpolated"))
})

testthat::test_that("returns that look like percentages stop the build", {
  raw <- .cty("AAA", 2000:2003, eq_tr = c(5, 12, -4, 8), xrusd = 1)
  testthat::expect_error(jst_exus_dollar_returns(raw, named_unknown = .none), "percent")
})

testthat::test_that("missing columns, repeated years and years with a hole stop the build", {
  raw <- .cty("AAA", 2000:2003, eq_tr = c(0, 0.1, 0.1, 0.1), xrusd = 1)
  testthat::expect_error(
    jst_exus_dollar_returns(raw[, setdiff(names(raw), "xrusd")], named_unknown = .none), "xrusd"
  )
  testthat::expect_error(jst_exus_dollar_returns(rbind(raw, raw[1, ]), named_unknown = .none), "once")
  testthat::expect_error(jst_exus_dollar_returns(raw[-2, ], named_unknown = .none), "consecutive")
})

testthat::test_that("a GDP-weighted index with a missing weight stops rather than dropping the country", {
  raw <- rbind(
    .cty("AAA", 2000:2002, eq_tr = c(0, 0.1, 0.1), xrusd = 1),
    .cty("BBB", 2000:2002, eq_tr = c(0, 0.1, 0.1), xrusd = 1, pop = c(1, NA, 1))
  )
  r <- jst_exus_dollar_returns(raw, named_unknown = .none)
  r$version <- "v"
  testthat::expect_error(jst_exus_index_from(r, "gdp"), "weight")
  # equal weights need none
  testthat::expect_equal(jst_exus_index_from(r, "equal")$n_countries, c(2L, 2L))
})

testthat::test_that("a year with no constituent stops the index instead of leaving a hole", {
  raw <- rbind(
    .cty("AAA", 2000:2001, eq_tr = c(0, 0.1), xrusd = 1),
    .cty("BBB", 2003:2004, eq_tr = c(0, 0.1), xrusd = 1)
  )
  r <- jst_exus_dollar_returns(raw, named_unknown = .none)
  r$version <- "v"
  testthat::expect_error(jst_exus_index_from(r, "equal"), "no country")
})

testthat::test_that("the compound yearly return is the geometric mean in percent", {
  # (1.10 * 0.90)^(1/2) - 1 = sqrt(0.99) - 1
  testthat::expect_equal(jst_exus_compound_pct(c(0.10, -0.10)), 100 * (sqrt(0.99) - 1))
  testthat::expect_true(is.na(jst_exus_compound_pct(numeric())))
})

testthat::test_that("the extreme list holds years above +150% or below -60%, not the limits themselves", {
  r <- data.frame(
    iso = "AAA", country = "Land AAA", year = 2000:2003, version = "v",
    usd_return = c(1.5, 1.5001, -0.6, -0.6001), n_years_booked = 1L,
    stringsAsFactors = FALSE
  )
  out <- jst_exus_extreme_years(r, "v")
  testthat::expect_equal(sort(out$year), c(2001L, 2003L))
  testthat::expect_equal(out$return_pct[order(out$year)], c(150.01, -60.01))
})

# ---- 6. overlap with the fund ----------------------------------------------

.fund <- function() {
  # Last trading day of each year at the value, plus mid-year noise and a
  # partial year at the end (it must not become a return).
  data.frame(
    date = as.Date(c(
      "2001-08-27", "2001-12-31", "2002-06-14", "2002-12-31", "2003-06-13",
      "2003-12-31", "2004-06-15", "2004-12-31", "2005-03-15"
    )),
    adjusted_close = c(95, 100, 50, 90, 70, 108, 80, 118.8, 130),
    stringsAsFactors = FALSE
  )
}
.index <- function() {
  rbind(
    data.frame(year = 2002:2004, weighting = "equal", return_pct = c(-8, 25, 5)),
    data.frame(year = 2002:2004, weighting = "gdp", return_pct = c(-11, 18, 12))
  )
}

testthat::test_that("year-end fund returns use the last trading day and skip incomplete years", {
  r <- jst_exus_year_end_returns(.fund())
  # 2002: 90 / 100 - 1; 2003: 108 / 90 - 1; 2004: 118.8 / 108 - 1.
  # 2001 has no earlier year-end; 2005 ends in March, so it is not a year.
  testthat::expect_equal(r$year, 2002:2004)
  testthat::expect_equal(r$return, c(-0.10, 0.20, 0.10), tolerance = 1e-12)
})

testthat::test_that("the overlap check reports correlation, tracking error and the return gap", {
  out <- jst_exus_overlap(.index(), .fund())
  testthat::expect_equal(out$weighting, c("equal", "gdp"))
  testthat::expect_equal(out$n_years, c(3L, 3L))
  testthat::expect_equal(out$first_year, c(2002L, 2002L))
  testthat::expect_equal(out$last_year, c(2004L, 2004L))
  f <- c(-0.10, 0.20, 0.10)
  hand <- function(x) {
    n <- length(x)
    d <- x - f
    sd_d <- sqrt(sum((d - sum(d) / n)^2) / (n - 1))
    sx <- sqrt(sum((x - sum(x) / n)^2) / (n - 1))
    sf <- sqrt(sum((f - sum(f) / n)^2) / (n - 1))
    cov <- sum((x - sum(x) / n) * (f - sum(f) / n)) / (n - 1)
    c(
      cor = cov / (sx * sf), te = 100 * sd_d,
      idx = 100 * (prod(1 + x)^(1 / n) - 1), fund = 100 * (prod(1 + f)^(1 / n) - 1)
    )
  }
  e <- hand(c(-0.08, 0.25, 0.05))
  g <- hand(c(-0.11, 0.18, 0.12))
  testthat::expect_equal(out$correlation, c(e[["cor"]], g[["cor"]]))
  testthat::expect_equal(out$tracking_error_pct, c(e[["te"]], g[["te"]]))
  testthat::expect_equal(out$index_cagr_pct, c(e[["idx"]], g[["idx"]]))
  testthat::expect_equal(out$fund_cagr_pct, c(e[["fund"]], g[["fund"]]))
  testthat::expect_equal(out$gap_points, c(e[["idx"]] - e[["fund"]], g[["idx"]] - g[["fund"]]))
})

testthat::test_that("only years present on both sides are compared, and too few years stop the check", {
  idx <- .index()
  idx <- idx[idx$year != 2003, ]
  testthat::expect_error(jst_exus_overlap(idx, .fund()), "at least 3")
  # an index that starts earlier than the fund compares only the shared years
  early <- rbind(
    data.frame(year = 1990:2001, weighting = "equal", return_pct = 1),
    .index()[.index()$weighting == "equal", ]
  )
  out <- jst_exus_overlap(early, .fund())
  testthat::expect_equal(out$first_year, 2002L)
  testthat::expect_equal(out$n_years, 3L)
})

# ---- summary for the page --------------------------------------------------

testthat::test_that("the summary gives the page its counts, versions and the left-out country's gap", {
  raw <- rbind(
    .cty("AAA", 2000:2005, eq_tr = c(0, 0.1, 0.1, 0.1, 0.1, 0.1), xrusd = 1,
         interp = c(NA, NA, 1, NA, NA, NA)),
    .cty("JPN", 2000:2005, eq_tr = c(0.1, 0.2, NA, NA, 0.5, 0.1), xrusd = c(1, 2, 10, 20, 4, 5))
  )
  raw$country[raw$iso == "AAA"] <- "Aland"
  raw$country[raw$iso == "JPN"] <- "Japland"
  ret <- jst_exus_returns_all(raw)
  idx <- dplyr::bind_rows(jst_exus_index_from(ret, "equal"), jst_exus_index_from(ret, "gdp"))
  chk <- data.frame(weighting = c("equal", "gdp"), gap_points = c(3, 1))
  s <- jst_exus_summarise(raw, ret, idx, chk)
  testthat::expect_equal(s$year_range, c(2001, 2005))
  testthat::expect_equal(s$base_year, 2000)
  testthat::expect_equal(s$n_countries, 2L)
  testthat::expect_equal(s$n_first_year, 2L)
  testthat::expect_equal(s$countries, c("Aland", "Japland"))
  testthat::expect_equal(s$interpolated$year, 2002)
  # JPN: known 2000, 2001, 2004, 2005. The gap is 2002-03, between rates 2 and 4.
  g <- s$left_out_gap
  testthat::expect_equal(g$start_year, 2001)
  testthat::expect_equal(g$end_year, 2004)
  testthat::expect_equal(g$gap_years, 2002:2003)
  testthat::expect_equal(c(g$rate_start, g$rate_end), c(2, 4))
  testthat::expect_equal(g$booked_pct, 100 * (1.5 * 2 / 4 - 1))
  testthat::expect_equal(g$left_out_pct, 100 * (1.5 * 20 / 4 - 1))
  # the GDP gap decides the proposal: 1 point is within the 2-point limit
  testthat::expect_false(s$market_size_proposed)
  s2 <- jst_exus_summarise(raw, ret, idx, data.frame(weighting = c("equal", "gdp"), gap_points = c(3, -2.5)))
  testthat::expect_true(s2$market_size_proposed)
  # compound figures: the whole period covers every index year
  whole <- s$compound[s$compound$version == JST_EXUS_MAIN_VERSION & s$compound$weighting == "equal" &
    s$compound$period == "whole", ]
  testthat::expect_equal(whole$n_years, 5L)
})

# ---- targets and wiring ----------------------------------------------------

testthat::test_that("the plan has the four targets and docs/_targets.R registers it", {
  target_names <- vapply(plan_jst_exus(), function(t) t$settings$name, character(1))
  testthat::expect_equal(
    target_names, c("jst_exus_returns", "jst_exus_index", "jst_exus_check", "jst_exus_summary")
  )
  src <- readLines(here::here("docs", "_targets.R"), warn = FALSE)
  testthat::expect_true(any(grepl('source(here::here("R/plan_jst_exus.R"))', src, fixed = TRUE)))
  testthat::expect_true(any(grepl("plan_jst_exus()", src, fixed = TRUE)))
})

testthat::test_that("the returns and index targets build from the raw table, in three versions and two weightings", {
  raw <- rbind(
    .cty("AAA", 2000:2004, eq_tr = c(0, 0.1, 0.1, 0.1, 0.1), xrusd = 1),
    .cty("BBB", 2000:2004, eq_tr = c(0, 0.2, 0.0, 0.1, 0.1), xrusd = 1)
  )
  tl <- plan_jst_exus()
  get <- function(name) {
    hit <- vapply(tl, function(t) identical(t$settings$name, name), logical(1))
    tl[[which(hit)]]$command$expr[[1]]
  }
  env <- list2env(list(jst_raw = raw), envir = new.env(parent = globalenv()))
  returns <- eval(get("jst_exus_returns"), envir = env)
  testthat::expect_setequal(returns$version, unname(JST_EXUS_VERSIONS))
  testthat::expect_true(all(c("country", "iso", "year", "usd_return", "interpolated") %in% names(returns)))
  env$jst_exus_returns <- returns
  index <- eval(get("jst_exus_index"), envir = env)
  testthat::expect_setequal(index$weighting, c("equal", "gdp"))
  testthat::expect_setequal(index$version, unname(JST_EXUS_VERSIONS))
  testthat::expect_true(all(c(
    "year", "version", "weighting", "return_pct", "index_level", "n_countries", "n_interpolated"
  ) %in% names(index)))
})
