testthat::local_edition(3)

# Tests for hd_paired_sharpe_diff() (#991).
#
# Interval coverage of hd_interval_coverage() is NOT re-tested here: it is
# covered by qa_interval_coverage and test-calibration.R.

# Test-local exact two-sided sign-flip p, by explicit enumeration of all 2^n
# sign patterns (independent of the package implementation).
exact_signflip_p <- function(d) {
  n <- length(d)
  obs <- abs(sum(d))
  hits <- 0L
  for (k in 0:(2^n - 1)) {
    s <- ifelse(bitwAnd(k, bitwShiftL(1L, 0:(n - 1L))) > 0L, 1, -1)
    if (abs(sum(s * d)) >= obs - 1e-12) hits <- hits + 1L
  }
  hits / 2^n
}

# Test-local UNPAIRED bootstrap width: independent block indices for a and b.
unpaired_width <- function(a, b, n_draws, block_size, ann, seed) {
  set.seed(seed)
  n <- length(a)
  n_blocks <- ceiling(n / block_size)
  max_start <- n - block_size + 1L
  sh <- function(x) mean(x) / stats::sd(x) * sqrt(ann)
  idx_draw <- function() {
    starts <- sample.int(max_start, n_blocks, replace = TRUE)
    unlist(lapply(starts, function(s) s:(s + block_size - 1L)))[seq_len(n)]
  }
  draws <- vapply(seq_len(n_draws), function(i) {
    ia <- idx_draw()
    ib <- idx_draw()
    sh(a[ia]) - sh(b[ib])
  }, numeric(1))
  q <- stats::quantile(draws, c(0.05, 0.95))
  unname(q[2] - q[1])
}

make_pair <- function(n, shift, seed, noise = 0.002) {
  set.seed(seed)
  b <- stats::rnorm(n, 0.005, 0.04)
  a <- b + shift + stats::rnorm(n, 0, noise)
  list(a = a, b = b)
}

test_that("sign-flip p matches exact enumeration on an enumerable case", {
  # d = a - b is all positive with n = 4: only the all-plus and all-minus
  # patterns reach |sum| = 0.1, so p = 2/16.
  d <- c(0.01, 0.02, 0.03, 0.04)
  set.seed(11)
  b <- stats::rnorm(4, 0.005, 0.04)
  a <- b + d
  expected <- exact_signflip_p(d)
  expect_equal(expected, 0.125)
  res <- hd_paired_sharpe_diff(a, b, min_n = 4L, n_draws = 2000L, seed = 1L)
  # 2^4 = 16 <= 2000, so the function enumerates and the p is exact.
  expect_equal(res$p_signflip, expected)
  expect_true(is.na(res$reason))
})

test_that("Monte Carlo sign-flip agrees with enumeration within tolerance", {
  # n = 10 gives 1024 patterns > n_draws = 500, forcing the Monte Carlo path.
  set.seed(5)
  d <- stats::rnorm(10, 0.01, 0.02)
  b <- stats::rnorm(10, 0.005, 0.04)
  a <- b + d
  expected <- exact_signflip_p(d)
  res <- hd_paired_sharpe_diff(a, b, min_n = 10L, block_size = 2L,
                               n_draws = 500L, seed = 3L)
  # Monte Carlo SE <= sqrt(0.25 / 500) = 0.022; allow about 3 SE.
  expect_lt(abs(res$p_signflip - expected), 0.07)
})

test_that("identical series give diff 0 and p = 1", {
  # NOTE: d is identically 0 here, so this checks the degenerate end of the
  # test only; it does NOT exercise the sign-flip logic itself.
  set.seed(2)
  b <- stats::rnorm(60, 0.005, 0.04)
  res <- hd_paired_sharpe_diff(b, b, n_draws = 300L, seed = 1L)
  expect_equal(res$diff, 0)
  expect_equal(res$p_signflip, 1)
})

test_that("a known shift is detected: diff > 0, CI excludes 0, p < 0.05", {
  p <- make_pair(120, shift = 0.01, seed = 4)
  res <- hd_paired_sharpe_diff(p$a, p$b, n_draws = 1000L, seed = 7L)
  expect_gt(res$diff, 0)
  expect_gt(res$ci_lo, 0)
  expect_lt(res$p_signflip, 0.05)
})

test_that("paired CI is narrower than an unpaired one for a correlated pair", {
  p <- make_pair(120, shift = 0.01, seed = 4, noise = 0.005)
  res <- hd_paired_sharpe_diff(p$a, p$b, n_draws = 1000L, block_size = 3L,
                               seed = 7L)
  width_paired <- res$ci_hi - res$ci_lo
  width_unpaired <- unpaired_width(p$a, p$b, 1000L, 3L, 12L, seed = 7L)
  expect_gt(width_unpaired, width_paired)
})

test_that("disagree keeps differing periods and drops equal ones", {
  set.seed(8)
  b <- stats::rnorm(50, 0.02, 0.01)            # almost always up
  a <- b
  a[26:50] <- b[26:50] + 0.005                 # both up, but different
  res <- hd_paired_sharpe_diff(a, b, disagree_only = TRUE, min_n = 5L,
                               n_draws = 200L, seed = 1L)
  expect_equal(res$n, 25L)

  flag <- rep(c(TRUE, FALSE), length.out = 50)
  res2 <- hd_paired_sharpe_diff(a, b, disagree = flag, min_n = 5L,
                                n_draws = 200L, seed = 1L)
  expect_equal(res2$n, 25L)
})

test_that("too few observations returns NA with a reason, not an error", {
  set.seed(9)
  b <- stats::rnorm(5, 0.005, 0.04)
  res <- hd_paired_sharpe_diff(b + 0.01, b)
  expect_equal(res$n, 5L)
  expect_true(is.na(res$diff))
  expect_true(is.na(res$p_signflip))
  expect_true(nzchar(res$reason))
})

test_that("mismatched lengths abort", {
  expect_snapshot(
    hd_paired_sharpe_diff(c(0.01, 0.02, 0.03), c(0.01, 0.02)),
    error = TRUE
  )
})

test_that("non-finite input aborts", {
  expect_error(hd_paired_sharpe_diff(c(0.01, NA, 0.03), c(0.01, 0.02, 0.03)),
               "finite")
})

test_that("caller RNG state is restored when seed is supplied", {
  p <- make_pair(40, shift = 0.01, seed = 6)
  set.seed(99)
  before <- .Random.seed
  hd_paired_sharpe_diff(p$a, p$b, n_draws = 100L, seed = 1L)
  expect_identical(.Random.seed, before)
})
