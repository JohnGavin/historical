# Tests for hd_keff_frob() and hd_delta_z() (#1187)

test_that("hd_keff_frob returns the sigma it used: symmetric, unit diagonal", {
  set.seed(1)
  m <- matrix(rnorm(200 * 4), 200, 4)
  out <- hd_keff_frob(m)
  expect_true(is.matrix(out$sigma))
  expect_equal(dim(out$sigma), c(4L, 4L))
  expect_equal(out$sigma, t(out$sigma))
  expect_equal(unname(diag(out$sigma)), rep(1, 4))
  expect_equal(out$frobenius_norm_sq, sum(out$sigma^2))
})

test_that("hd_keff_frob is a concentration measure, not a count: a copy lowers it", {
  set.seed(2)
  a <- rnorm(5000)
  b <- rnorm(5000)
  ab  <- hd_keff_frob(cbind(a, b))
  abb <- hd_keff_frob(cbind(a, b, b))
  expect_equal(ab$K_eff_frob, 2, tolerance = 0.01)
  expect_equal(abb$K_eff_frob, 1.8, tolerance = 0.01)
  expect_lt(abb$K_eff_frob, ab$K_eff_frob)
})

test_that("hd_delta_z is deterministic for a fixed seed and flags overfit consistently", {
  z_is  <- c(2.5, 1.0, 0.3, 3.1)
  z_oos <- c(0.2, 0.5, 0.1, 0.4)
  r1 <- hd_delta_z(z_is, z_oos, k_eff_count = 5.54, n_sim = 2000L, seed = 1L)
  r2 <- hd_delta_z(z_is, z_oos, k_eff_count = 5.54, n_sim = 2000L, seed = 1L)
  expect_identical(r1, r2)
  expect_named(r1, c("delta_z", "z_star_is", "z_star_oos", "threshold_99", "is_overfit"))
  expect_equal(r1$delta_z, 3.1 - 0.5)
  expect_equal(unname(r1$is_overfit), r1$delta_z > r1$threshold_99)
})

test_that("hd_delta_z rounds a fractional effective count UP (sceptical direction) (#1198)", {
  z_is  <- c(2.5, 1.0, 0.3, 3.1)
  z_oos <- c(0.2, 0.5, 0.1, 0.4)
  at <- function(k) hd_delta_z(z_is, z_oos, k_eff_count = k, n_sim = 2000L, seed = 7L)$threshold_99
  expect_equal(at(5.41), at(6))
  expect_false(isTRUE(all.equal(at(5), at(6))))
  expect_equal(at(0.3), at(1))
})

test_that("hd_delta_z interface is stable (snapshot)", {
  z_is  <- c(2.5, 1.0, 0.3, 3.1)
  z_oos <- c(0.2, 0.5, 0.1, 0.4)
  expect_snapshot(args(hd_delta_z))
  expect_snapshot(names(hd_delta_z(z_is, z_oos, k_eff_count = 5.41, n_sim = 200L, seed = 1L)))
})
