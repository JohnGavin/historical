testthat::local_edition(3)
# JST country statistics behind the Evidence page (Refs #792):
#   1. Units. The JST returns are fractions (0.06 = 6%). The page headed its
#      columns "(%)" but showed fractions. The targets now hold percentages
#      (multiply by 100, THEN round).
#   2. Order of operations. The pass test (mean > 0, t > 2, > 50% positive years)
#      and the decade Sharpe were computed from values already rounded to two
#      decimals. They must use the unrounded values.
#   3. Germany with and without the 1922-23 hyperinflation, both computed.
# All data are synthetic (hermetic). Every expected value below is an
# independent base-R hand computation, never read back from the code under test.

source(here::here("R/plan_jst.R"))

.target_command <- function(target_list, name) {
  hit <- vapply(target_list, function(t) identical(t$settings$name, name), logical(1))
  if (sum(hit) != 1L) stop("target '", name, "' not found (or not unique)")
  target_list[[which(hit)]]$command$expr[[1]]
}
.run <- function(name, ...) {
  env <- list2env(list(...), envir = new.env(parent = globalenv()))
  eval(.target_command(plan_jst(), name), envir = env)
}

# Independent hand computation of one country's full-sample statistics.
.stats <- function(prem) {
  n <- length(prem)
  m <- mean(prem)
  s <- sqrt(sum((prem - m)^2) / (n - 1))
  c(n = n, mean = m, sd = s, t = m / (s / sqrt(n)), pos = 100 * mean(prem > 0))
}

.mk <- function(iso, prem, years, bill = 0.02, crisis = 0) {
  data.frame(
    iso = iso, year = years, eq_tr = bill + prem, bill_rate = bill,
    crisisJST = crisis, stringsAsFactors = FALSE
  )
}

# AAA: a small but certain premium. mean 0.004 (0.4%), sd about 0.0005.
.prem_aaa <- 0.004 + rep(c(0.0005, -0.0005), 15)
# BBB: mean 0.06 (6%), sd about 0.10.
.prem_bbb <- rep(c(0.16, 0.06, -0.04), 10)
# CCC: four years built so the t-statistic is 2.004. Rounded to 2 decimals that
# is 2.00, and the old test `t_stat > 2` on the rounded value said "fail".
.e <- c(-1.5, -0.5, 0.5, 1.5)
.m <- 2.004 * sd(.e) / sqrt(4)
.prem_ccc <- 0.01 * (.m + .e)
# DEU: 28 ordinary years plus 1922 (+2060%) and 1923 (-90%).
.prem_deu <- rep(c(0.16, 0.06, -0.04), 10)
.prem_deu[which(1900:1929 == 1922)] <- 20.6
.prem_deu[which(1900:1929 == 1923)] <- -0.9

.raw <- rbind(
  .mk("AAA", .prem_aaa, 1900:1929),
  .mk("BBB", .prem_bbb, 1900:1929, crisis = c(1, 1, rep(0, 28))),
  .mk("CCC", .prem_ccc, 1900:1903),
  .mk("DEU", .prem_deu, 1900:1929)
)

testthat::test_that("jst_pervasiveness reports percentages, not fractions", {
  out <- .run("jst_pervasiveness", jst_raw = .raw)
  bbb <- out[out$iso == "BBB", ]
  hand <- .stats(.prem_bbb)
  testthat::expect_equal(bbb$mean_premium, round(100 * hand[["mean"]], 2))  # 6, not 0.06
  testthat::expect_equal(bbb$sd_premium, round(100 * hand[["sd"]], 2))      # 10.17, not 0.10
  testthat::expect_equal(bbb$t_stat, round(hand[["t"]], 2))                 # a ratio: unchanged by units
  testthat::expect_equal(bbb$pct_positive, round(hand[["pos"]], 1))         # already a percentage (66.7)
})

testthat::test_that("the pass test uses unrounded values (small mean, t just above 2)", {
  out <- .run("jst_pervasiveness", jst_raw = .raw)
  # AAA: mean 0.4%. Rounded to two decimals as a fraction it was 0.00, which
  # failed `mean_premium > 0` although t is about 43.
  aaa <- out[out$iso == "AAA", ]
  testthat::expect_gt(.stats(.prem_aaa)[["t"]], 2)
  testthat::expect_true(aaa$pervasive)
  testthat::expect_equal(aaa$mean_premium, 0.4)
  # CCC: t = 2.004 shows as 2 after rounding, but is above 2.
  ccc <- out[out$iso == "CCC", ]
  testthat::expect_gt(.stats(.prem_ccc)[["t"]], 2)
  testthat::expect_true(ccc$pervasive)
})

testthat::test_that("the decade Sharpe is computed before rounding", {
  out <- .run("jst_equity_premium", jst_raw = .raw)
  aaa <- out[out$iso == "AAA" & out$decade == 1900, ]
  p <- .prem_aaa[1:10]                       # years 1900-1909
  hand <- .stats(p)
  testthat::expect_equal(aaa$mean_premium, round(100 * hand[["mean"]], 2))
  testthat::expect_equal(aaa$sharpe, round(hand[["mean"]] / hand[["sd"]], 2))
  testthat::expect_false(is.na(aaa$sharpe))  # the rounded ratio was 0/0
  testthat::expect_gt(aaa$sharpe, 7)
})

testthat::test_that("Germany is shown with and without 1922-23, both computed", {
  out <- .run("jst_germany_hyperinflation", jst_raw = .raw)
  testthat::expect_equal(nrow(out), 2L)
  keep <- !(1900:1929 %in% c(1922, 1923))
  all_ <- .stats(.prem_deu)
  ex   <- .stats(.prem_deu[keep])
  testthat::expect_equal(out$n_years, c(30L, 28L))
  testthat::expect_equal(out$t_stat, round(c(all_[["t"]], ex[["t"]]), 2))
  testthat::expect_equal(out$mean_premium, round(100 * c(all_[["mean"]], ex[["mean"]]), 2))
  # The verdict flips only because of the two years.
  testthat::expect_equal(out$pervasive, c(FALSE, TRUE))
  testthat::expect_match(out$sample[2], "1922")
})

testthat::test_that("the country table carries crisis count and years, zero where none", {
  per <- .run("jst_pervasiveness", jst_raw = .raw)
  cr  <- .run("jst_crises", jst_raw = .raw)
  tab <- .run("jst_country_table", jst_pervasiveness = per, jst_crises = cr)
  testthat::expect_setequal(tab$iso, per$iso)
  testthat::expect_equal(tab$n_crises[tab$iso == "BBB"], 2L)
  testthat::expect_equal(tab$crisis_years[tab$iso == "BBB"], "1900, 1901")
  testthat::expect_equal(tab$n_crises[tab$iso == "AAA"], 0L)
  testthat::expect_equal(tab$crisis_years[tab$iso == "AAA"], "")
  testthat::expect_false(is.unsorted(rev(tab$mean_premium)))  # sorted high to low
})

testthat::test_that("jst_summary names the countries that fail and counts those tested", {
  per <- .run("jst_pervasiveness", jst_raw = .raw)
  s <- .run("jst_summary", jst_raw = .raw, jst_pervasiveness = per)
  testthat::expect_equal(s$pervasive_total, 4L)
  testthat::expect_equal(s$pervasive_count, 3L)
  testthat::expect_equal(s$failing, "DEU")
})
