testthat::local_edition(3)
# CMR cost sensitivity (#1105 part A, R/plan_cmr_cost_sensitivity.R). The four net CAGRs and
# the break-even cost, on a hand-checkable fixture, plus the calibration gate: the
# leaderboard basis must reproduce the leaderboard's own CMR number or nothing is reported.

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
source(here::here("R/plan_cmr_cost_sensitivity.R"))

# The two strategy_names rows .strategy_turnover_cost_basis() needs: cmr (long_short, a
# hand-typed 100% turnover) and pso_optimal (named in .HD_COST_INTERNAL_ONLY).
.sn <- tibble::tibble(
  code_name = c("cmr", "pso_optimal"), short_name = c("CMR", "PSO Optimal"),
  frequency = "daily", ann_factor = 252, turnover_pct_per_period_avg = c(100, 10),
  directionality = c("long_short", "long_only")
)
.rt <- function(measured = 0.3) {
  tibble::tibble(code_name = c("cmr", "pso_optimal"),
                 turnover_realised = c(measured, NA_real_),
                 na_reason = c(if (is.na(measured)) "no weights" else NA_character_, "blend"))
}
.gross <- rep(0.01, 24L)
.net   <- .gross - 0.002                                       # CMR's own 20 bps a trade, here a flat 0.2% a month
.cagr  <- function(g, cost) prod(1 + g - cost)^(12 / length(g)) - 1

.run <- function(gross = .gross, net = .net, rt = .rt(), calib = NULL) {
  if (is.null(calib)) calib <- .cagr(gross, 0.0225)
  .cmr_cost_sensitivity(gross, net, .sn, rt, leaderboard_net_cagr = calib)
}

test_that("the four bases reproduce hand-computed costs and CAGRs", {
  s <- .run()
  by <- function(b) s[s$basis == b, ]
  # leaderboard: hand-typed turnover 1.0 x 0.005 x 4 + 3%/12 = 0.0225 (CMR's turnover is distrusted)
  expect_equal(by("leaderboard")$cost_monthly, 0.0225)
  expect_equal(by("leaderboard")$net_cagr, .cagr(.gross, 0.0225))
  # without the borrow term: 1.0 x 0.005 x 4 = 0.02
  expect_equal(by("leaderboard_no_borrow")$cost_monthly, 0.02)
  expect_equal(by("leaderboard_no_borrow")$net_cagr, .cagr(.gross, 0.02))
  # measured turnover 0.3 x 0.005 x 4 = 0.006, no borrow
  expect_equal(by("measured_no_borrow")$cost_monthly, 0.006)
  expect_equal(by("measured_no_borrow")$cost_turnover, 0.3)
  expect_equal(by("measured_no_borrow")$net_cagr, .cagr(.gross, 0.006))
  # own cost: the series CMR itself deducts
  expect_equal(by("own_cost")$net_cagr, .cagr(.net, 0))
  expect_identical(s$borrow_included[s$basis %in% c("leaderboard", "leaderboard_no_borrow")], c(TRUE, FALSE))
  expect_equal(unique(s$n_months), 24L)
  # the ordering that a missing borrow term or a wrong turnover would break
  expect_lt(by("leaderboard")$net_cagr, by("leaderboard_no_borrow")$net_cagr)
  expect_lt(by("leaderboard_no_borrow")$net_cagr, by("measured_no_borrow")$net_cagr)
})

test_that("the break-even cost is where net CAGR is zero", {
  s <- .run()
  be <- s[s$basis == "breakeven", ]
  expect_equal(be$cost_monthly, 0.01, tolerance = 1e-8)           # gross 1% a month: break-even at 1%
  expect_equal(be$net_cagr, 0, tolerance = 1e-8)
  expect_true(is.na(be$note))
  # a gross series that never makes money has no break-even cost, and says so
  neg <- .run(gross = rep(-0.001, 24L), net = rep(-0.0012, 24L))
  nb <- neg[neg$basis == "breakeven", ]
  expect_true(is.na(nb$cost_monthly))
  expect_match(nb$note, "gross CAGR is not positive")
})

test_that("planted fault: a gross series that is not the leaderboard's fails the calibration", {
  # the leaderboard's number was computed on .gross; feeding the own-cost series instead
  expect_error(.run(gross = .net, calib = .cagr(.gross, 0.0225)), "Calibration failed")
  # and a leaderboard figure that is off by a hair is refused, not rounded away
  expect_error(.run(calib = .cagr(.gross, 0.0225) + 1e-6), "Calibration failed")
  # the control: the exact figure passes
  expect_s3_class(.run(calib = .cagr(.gross, 0.0225)), "tbl_df")
})

test_that("missing inputs abort with a reason, never a silent NA", {
  expect_error(.run(rt = .rt(measured = NA_real_)), "no measured turnover")
  expect_error(.cmr_cost_sensitivity(.gross, .net, .sn, .rt(), leaderboard_net_cagr = NA_real_),
               "finite number")
  expect_error(.cmr_cost_sensitivity(.gross, .net, .sn, .rt()[2, ], leaderboard_net_cagr = 0),
               class = "rlang_error")
})

test_that("the target is wired to the leaderboard's own inputs", {
  tg <- plan_cmr_cost_sensitivity()
  expect_length(tg, 1L)
  expect_identical(tg[[1]]$settings$name, "cmr_cost_sensitivity")
  deps <- all.names(tg[[1]]$command$expr)
  expect_true(all(c("leaderboard", "strat_returns_gross_wide", "strat_returns_wide",
                    "strategy_names", "strategy_realised_turnover") %in% deps))
  expect_true(parse(text = deparse(tg[[1]]$command$expr)) |> length() >= 1L)
})
