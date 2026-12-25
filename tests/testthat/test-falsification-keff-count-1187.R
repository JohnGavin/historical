testthat::local_edition(3)

# Regression tests for #1187 (gaps 1 and 2): the number of tests used to
# discount the falsification results must be the simulated K_eff_strat, never
# the Frobenius concentration measure K_eff_frob (which FALLS when a copy of a
# strategy is added). Text-level checks: the targets are bodies of tar_target()
# calls and are not run by verify.sh.

plan_src <- function(f) {
  paste(readLines(here::here("R", f), warn = FALSE), collapse = "\n")
}

test_that("fals_delta_z is given K_eff_strat, not K_eff_frob", {
  src <- plan_src("plan_falsification.R")
  expect_match(src, "hd_delta_z\\(z_is, z_oos, k_eff_count = fals_keff\\$K_eff_strat\\)")
  expect_no_match(src, "k_eff_count\\s*=\\s*fals_keff\\$K_eff_frob")
})

test_that("the results table k_eff comes from K_eff_strat", {
  src <- plan_src("plan_falsification.R")
  expect_match(src, "rows\\$k_eff\\s*<-\\s*fals_keff\\$K_eff_strat")
  expect_no_match(src, "rows\\$k_eff\\s*<-\\s*fals_keff\\$K_eff_frob")
})

test_that("fals_keff computes K_eff_strat from the matrix hd_keff_frob built", {
  # The body of fals_keff moved into fals_keff_compute() (#1198); the target
  # must call it, and the function must take the count from the matrix
  # hd_keff_frob built.
  expect_match(plan_src("plan_falsification.R"), "fals_keff_compute\\(")
  expect_match(plan_src("falsification_keff.R"), "hd_strat_keff_vertox\\(out\\$sigma", fixed = FALSE)
})

test_that("the upper-bound figure on the falsification page uses K_eff_strat", {
  src <- plan_src("plan_falsification_vignette.R")
  expect_match(src, "sqrt\\(2 \\* log\\(fals_keff\\$K_eff_strat\\)\\)")
  expect_no_match(src, "log\\(fals_keff\\$K_eff_frob\\)")
})

test_that("the sqrt(2 log K) figure is labelled an upper bound, not a 5% threshold (#1198)", {
  r_src <- plan_src("plan_falsification_vignette.R")
  qmd <- paste(
    readLines(here::here("docs", "falsification.qmd"), warn = FALSE),
    collapse = "\n"
  )
  for (txt in list(r_src, qmd)) {
    expect_no_match(txt, "Harvey threshold")
    expect_no_match(txt, "survive multiplicity correction")
    expect_no_match(txt, "multiplicity correction at the 5% level")
    expect_match(txt, "not a 5%")
  }
  expect_match(r_src, "Upper bound on expected largest t")
  expect_match(qmd, "Upper bound on the expected largest t-statistic")
})
