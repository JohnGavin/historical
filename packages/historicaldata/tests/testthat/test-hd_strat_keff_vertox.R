# Tests for hd_strat_keff_vertox() — Vertox K_eff_strat (#160 PR 2 of 4)
#
# The function is implicit (numerical inversion via Brent) and uses Monte
# Carlo. Tolerances reflect MC standard error at the default n_sim = 20000:
# - Boundary cases (identity, all-1s, all-(-1)s) → exact early-return, no tolerance
# - General cases → tol ≤ 0.10 (well above 1-sigma MC error)
# All tests use seed=1 for reproducibility.

test_that("identity matrix returns M exactly (no MC)", {
  for (M in c(2L, 5L, 10L)) {
    sigma <- diag(M)
    expect_equal(hd_strat_keff_vertox(sigma, n_sim = 1000L, seed = 1L), M)
  }
})

test_that("perfectly-correlated matrix returns 1 (boundary)", {
  for (M in c(2L, 5L, 10L)) {
    sigma <- matrix(1, M, M)
    expect_equal(hd_strat_keff_vertox(sigma, n_sim = 1000L, seed = 1L), 1)
  }
})

test_that("perfectly anti-correlated 2x2 returns 1", {
  sigma <- matrix(c(1, -1, -1, 1), 2, 2)
  expect_equal(hd_strat_keff_vertox(sigma, n_sim = 1000L, seed = 1L), 1)
})

test_that("M = 1 returns 1 without computation", {
  expect_equal(hd_strat_keff_vertox(matrix(1, 1, 1), n_sim = 100L, seed = 1L), 1)
})

test_that("block-diagonal (two perfectly-correlated blocks of 5) returns ~2", {
  block <- matrix(1, 5, 5)
  sigma <- rbind(
    cbind(block, matrix(0, 5, 5)),
    cbind(matrix(0, 5, 5), block)
  )
  k <- hd_strat_keff_vertox(sigma, n_sim = 20000L, seed = 1L)
  expect_gte(k, 1.5)
  expect_lte(k, 2.5)
})

test_that("monotonicity: adding an independent strategy weakly increases K_eff_strat", {
  sigma_4 <- diag(4)
  sigma_5 <- diag(5)
  k4 <- hd_strat_keff_vertox(sigma_4, n_sim = 5000L, seed = 1L)
  k5 <- hd_strat_keff_vertox(sigma_5, n_sim = 5000L, seed = 1L)
  expect_gte(k5, k4)
  expect_equal(k4, 4)
  expect_equal(k5, 5)
})

test_that("moderately correlated matrix gives K between 1 and M", {
  M <- 5L
  rho <- 0.5
  sigma <- matrix(rho, M, M)
  diag(sigma) <- 1
  k <- hd_strat_keff_vertox(sigma, n_sim = 20000L, seed = 1L)
  expect_gt(k, 1)
  expect_lt(k, M)
})

test_that("input validation: non-matrix input aborts with informative message", {
  expect_snapshot(error = TRUE, hd_strat_keff_vertox(c(1, 0.5, 0.5, 1)))
})

test_that("input validation: non-square matrix aborts", {
  expect_snapshot(error = TRUE, hd_strat_keff_vertox(matrix(1:6, 2, 3)))
})

test_that("input validation: empty matrix aborts", {
  expect_snapshot(error = TRUE, hd_strat_keff_vertox(matrix(numeric(0), 0, 0)))
})

test_that("input validation: non-symmetric matrix aborts", {
  bad <- matrix(c(1, 0.5, 0.3, 1), 2, 2)
  expect_snapshot(error = TRUE, hd_strat_keff_vertox(bad))
})

test_that("function signature is stable (catches API drift)", {
  expect_snapshot(args(hd_strat_keff_vertox))
})

# ── #1187: the count can no longer be understated ─────────────────────────────
# Helpers: correlation matrix of a set of unit-variance linear combinations.
keff_corr_from_loadings <- function(V) {
  # rows of V are loadings on independent standard normals
  V <- V / sqrt(rowSums(V^2))
  V %*% t(V)
}

test_that("an exact copy of a strategy leaves the count unchanged (rho = 1)", {
  s2 <- matrix(c(1, 0.5, 0.5, 1), 2, 2)
  s3 <- matrix(c(1, 0.5, 0.5,
                 0.5, 1, 1,
                 0.5, 1, 1), 3, 3)
  k2 <- hd_strat_keff_vertox(s2, n_sim = 20000L, seed = 1L, tol = 1e-10)
  k3 <- hd_strat_keff_vertox(s3, n_sim = 20000L, seed = 1L, tol = 1e-10)
  expect_equal(k3, k2, tolerance = 1e-8)
})

test_that("an exact negative copy of a strategy leaves the count unchanged (rho = -1)", {
  s2 <- matrix(c(1, 0.5, 0.5, 1), 2, 2)
  s3 <- matrix(c(1, 0.5, -0.5,
                 0.5, 1, -1,
                 -0.5, -1, 1), 3, 3)
  k2 <- hd_strat_keff_vertox(s2, n_sim = 20000L, seed = 1L, tol = 1e-10)
  k3 <- hd_strat_keff_vertox(s3, n_sim = 20000L, seed = 1L, tol = 1e-10)
  expect_equal(k3, k2, tolerance = 1e-8)
})

test_that("two independent strategies plus their equal blend count as more than 2 (not the rank)", {
  s <- keff_corr_from_loadings(rbind(c(1, 0), c(0, 1), c(1, 1)))
  k <- hd_strat_keff_vertox(s, n_sim = 20000L, seed = 1L)
  expect_gt(k, 2.1)
  expect_lt(k, 2.5)
})

test_that("20 long-short blends of two independent legs count between 2.6 and 2.95", {
  ang <- seq(0, pi, length.out = 21)[1:20]
  s <- keff_corr_from_loadings(cbind(cos(ang), sin(ang)))
  for (sd_i in 1:4) {
    k <- hd_strat_keff_vertox(s, n_sim = 20000L, seed = sd_i)
    expect_gte(k, 2.6)
    expect_lte(k, 2.95)
  }
})

test_that("appending a rank-deficient blend never lowers the count (fixed seed)", {
  s3 <- matrix(c(1, 0.3, 0.1,
                 0.3, 1, 0.2,
                 0.1, 0.2, 1), 3, 3)
  w <- c(1, 1, 0)
  cvec <- as.numeric(s3 %*% w) / sqrt(as.numeric(t(w) %*% s3 %*% w))
  s4 <- rbind(cbind(s3, cvec), c(cvec, 1))
  for (sd_i in 1:6) {
    k3 <- hd_strat_keff_vertox(s3, n_sim = 5000L, seed = sd_i)
    k4 <- hd_strat_keff_vertox(s4, n_sim = 5000L, seed = sd_i)
    expect_gte(k4, k3 - 1e-8)
  }
})

test_that("nested leading blocks of a full-rank matrix give a non-decreasing count", {
  s5 <- matrix(c(1, .5, .2, .1, .0,
                 .5, 1, .3, .4, .1,
                 .2, .3, 1, -.2, .3,
                 .1, .4, -.2, 1, .2,
                 .0, .1, .3, .2, 1), 5, 5)
  ks <- vapply(2:5, function(m) {
    hd_strat_keff_vertox(s5[1:m, 1:m], n_sim = 20000L, seed = 3L)
  }, numeric(1))
  # slack = the Brent root-finder tolerance (1e-3), not Monte Carlo noise:
  # the draws are shared across the blocks.
  expect_true(all(diff(ks) >= -1e-3))
})

test_that("full-rank output matches the pre-#1187 implementation to 1e-12", {
  s <- matrix(c(1, .5, .2, .1,
                .5, 1, .3, .4,
                .2, .3, 1, -.2,
                .1, .4, -.2, 1), 4, 4)
  # Reference value computed on commit 2131bb6 (before the rank shortcut was
  # removed), same matrix, n_sim = 20000, seed = 7.
  # Tolerance, not 16-digit identity: the last digits depend on the BLAS build.
  expect_equal(
    hd_strat_keff_vertox(s, n_sim = 20000L, seed = 7L),
    3.6234251985516432,
    tolerance = 1e-12
  )
})

test_that("a matrix that is not positive semi-definite aborts (could not decide)", {
  bad <- matrix(c(1, 0.9, 0.9,
                  0.9, 1, -0.9,
                  0.9, -0.9, 1), 3, 3)
  expect_error(hd_strat_keff_vertox(bad, seed = 1L), "positive semi-definite")
  # an "inconsistent copy": rho = 1 between columns 1 and 2, other correlations differ
  bad2 <- matrix(c(1, 1, 0.5,
                   1, 1, -0.5,
                   0.5, -0.5, 1), 3, 3)
  expect_error(hd_strat_keff_vertox(bad2, seed = 1L), "positive semi-definite")
})

test_that("a full-rank matrix a hair below semi-definite never leaks a raw chol() error (#1198 item b)", {
  s <- matrix(c(1, .5, .2, .1,
                .5, 1, .3, .4,
                .2, .3, 1, -.2,
                .1, .4, -.2, 1), 4, 4)
  e <- eigen(s, symmetric = TRUE)
  vals <- e$values
  vals[4] <- -1e-9
  m <- e$vectors %*% diag(vals) %*% t(e$vectors)
  m <- (m + t(m)) / 2
  dd <- 1 / sqrt(diag(m))
  m <- m * outer(dd, dd)           # unit diagonal again
  m <- (m + t(m)) / 2

  # The construction must reach the full-rank branch and defeat chol(), or the
  # test would pass for the wrong reason (a rank-deficient matrix already
  # returns a number).
  min_ev <- min(eigen(m, symmetric = TRUE, only.values = TRUE)$values)
  expect_lt(min_ev, -1e-10)
  expect_gt(min_ev, -1e-8)
  expect_error(chol(m))
  expect_error(chol(m + diag(1e-10, 4L)))
  expect_identical(qr(m, tol = 1e-10)$rank, nrow(m))

  warned <- character()
  res <- withCallingHandlers(
    hd_strat_keff_vertox(m, n_sim = 2000L, seed = 1L),
    warning = function(w) {
      warned <<- c(warned, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  expect_true(is.numeric(res) && length(res) == 1L && is.finite(res))
  expect_gte(res, 1)
  expect_lte(res, 4)
  # The caller is told the semi-definite factor was used, not only that the
  # diagonal was jittered (the jitter did not succeed here).
  expect_true(any(grepl("semi-definite factor", warned)))
})
