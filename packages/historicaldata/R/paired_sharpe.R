# Paired Sharpe-difference test (#991)
#
# Two return series a and b observed over the same periods (two strategies,
# or a strategy and its benchmark) are NOT independent samples.  Comparing
# their Sharpe ratios through two separate intervals ignores the pairing and
# is too wide when the series are positively correlated.  This helper resamples
# the SAME block indices for both series, and adds a sign-flip test on the
# per-period difference.

# ── Internal: arithmetic annualised Sharpe ──────────────────────────────────

.hd_arith_sharpe <- function(x, ann) {
  s <- stats::sd(x)
  if (length(x) < 2L || !is.finite(s) || s <= 0) return(NA_real_)
  mean(x) / s * sqrt(ann)
}

# ── Internal: two-sided sign-flip p-value on d ──────────────────────────────
#
# Statistic: |sum(d)| under random sign changes.  Exact enumeration of all 2^n
# patterns when 2^n <= n_draws; otherwise Monte Carlo with the
# (count + 1) / (n_draws + 1) convention.

.hd_signflip_p <- function(d, n_draws) {
  n <- length(d)
  obs <- abs(sum(d))
  # Relative slack so that float rounding does not drop the observed pattern
  slack <- 1e-12 * max(1, sum(abs(d)))
  if (n <= 30L && 2^n <= n_draws) {
    signs <- as.matrix(expand.grid(rep(list(c(-1, 1)), n)))
    stat <- abs(as.vector(signs %*% d))
    return(mean(stat >= obs - slack))
  }
  count <- 0L
  for (i in seq_len(n_draws)) {
    s <- sample(c(-1, 1), n, replace = TRUE)
    if (abs(sum(s * d)) >= obs - slack) count <- count + 1L
  }
  (count + 1) / (n_draws + 1)
}

# ── Internal: NA result with a reason ───────────────────────────────────────

.hd_paired_na <- function(n, reason) {
  tibble::tibble(
    n = as.integer(n), diff = NA_real_, ci_lo = NA_real_, ci_hi = NA_real_,
    p_signflip = NA_real_, reason = reason
  )
}

#' Paired block-bootstrap difference of two Sharpe ratios
#'
#' Tests whether the Sharpe ratio of series \code{a} differs from that of
#' series \code{b} when both were observed over the same periods.  Returns the
#' point difference, a paired block-bootstrap percentile interval, and a
#' sign-flip p-value on the per-period difference \code{d = a - b}.
#'
#' **Sharpe definition.** The Sharpe ratio here is the arithmetic mean divided
#' by the standard deviation of the supplied per-period returns, annualised by
#' \code{sqrt(periods_per_year)}.  There is no risk-free argument: the caller
#' must pass returns on the same basis for both arms (both in excess of the
#' risk-free rate, or both total).  Returns at or below -1 are allowed, since
#' the arithmetic form does not need \code{1 + r > 0}.  This differs from
#' \code{\link{hd_block_boot_sharpe_ci}}, which uses a geometric (CAGR-based)
#' Sharpe, so the two are not directly comparable.
#'
#' **Pairing.** Each bootstrap draw resamples contiguous blocks of row
#' positions once and applies the same positions to both series, so the
#' correlation between the arms is preserved.  The series must be
#' calendar-contiguous and aligned by position.
#'
#' **Sign-flip test.** The null is that \code{d} is symmetric about zero.  The
#' statistic is \code{|sum(d)|} under random sign changes of each element, and
#' the p-value is two-sided.  When \code{2^n <= n_draws} all \code{2^n} sign
#' patterns are enumerated and the p-value is exact (the share of patterns
#' whose statistic is at least the observed one).  Otherwise \code{n_draws}
#' random sign patterns are drawn and the p-value is
#' \code{(count + 1) / (n_draws + 1)}.
#'
#' @section Exchangeability caveat:
#' The sign-flip test assumes the elements of \code{d} are exchangeable under
#' the null.  Autocorrelated differences violate this and make the p-value too
#' small.  Treat the block-bootstrap interval as the primary result and the
#' p-value as a secondary check.
#'
#' @section Degenerate input:
#' If fewer than \code{min_n} observations remain after subsetting, or fewer
#' than \code{block_size}, the result has \code{NA} values and a non-empty
#' \code{reason}; no error is raised and no p-value is computed from a handful
#' of points.  A bootstrap draw in which either arm has zero standard
#' deviation gives \code{NA} for that draw.  Such draws are dropped; if more
#' than 5\% are dropped the result is \code{NA} with
#' \code{reason = "degenerate bootstrap draws"}.
#'
#' @param a,b Numeric vectors of per-period returns (decimals), same length,
#'   same basis, aligned by position.  Non-finite values abort.
#' @param periods_per_year Integer.  Annualisation factor.  Default \code{12L}.
#' @param block_size Integer.  Periods per bootstrap block.  Default \code{3L}.
#' @param n_draws Integer.  Bootstrap draws and sign-flip draws.  Default
#'   \code{2000L}.
#' @param disagree Optional logical vector, same length as \code{a}.  Periods
#'   where it is \code{TRUE} (the arms held different positions) are kept; the
#'   others are dropped before any statistic is computed.  \code{NULL} keeps
#'   all periods unless \code{disagree_only = TRUE}.
#' @param disagree_only Logical.  When \code{TRUE} and \code{disagree} is
#'   \code{NULL}, keep only periods where \code{abs(a - b) > 1e-12}.
#' @param min_n Integer.  Minimum observations after subsetting.  Default
#'   \code{20L}.
#' @param seed Integer or \code{NULL}.  If supplied, the RNG is seeded and the
#'   caller's RNG state is restored on exit.
#' @param conf Numeric in (0, 1).  Interval level.  Default \code{0.90}.
#'
#' @return A one-row tibble with \code{n} (observations used), \code{diff}
#'   (Sharpe of \code{a} minus Sharpe of \code{b}), \code{ci_lo}, \code{ci_hi},
#'   \code{p_signflip} and \code{reason} (\code{NA_character_} when the result
#'   is valid, otherwise why the values are \code{NA}).
#'
#' @examples
#' set.seed(1)
#' b <- stats::rnorm(120, 0.005, 0.04)
#' a <- b + stats::rnorm(120, 0.01, 0.01)
#' hd_paired_sharpe_diff(a, b, n_draws = 500L, seed = 42L)
#'
#' @family calibration
#' @export
hd_paired_sharpe_diff <- function(a, b, periods_per_year = 12L,
                                  block_size = 3L, n_draws = 2000L,
                                  disagree = NULL, disagree_only = FALSE,
                                  min_n = 20L, seed = NULL, conf = 0.90) {
  if (!is.numeric(a) || !is.numeric(b)) {
    cli::cli_abort(c("x" = "{.arg a} and {.arg b} must be numeric vectors."))
  }
  if (length(a) != length(b)) {
    cli::cli_abort(c(
      "x" = "{.arg a} and {.arg b} must have the same length.",
      "i" = "{.arg a} has {length(a)}, {.arg b} has {length(b)}.",
      "i" = "Series are paired by position; align them before calling."
    ))
  }
  if (any(!is.finite(a)) || any(!is.finite(b))) {
    cli::cli_abort(c(
      "x" = "{.arg a} and {.arg b} must contain only finite values.",
      "i" = "Drop or fix {sum(!is.finite(a)) + sum(!is.finite(b))} non-finite value{?s} first."
    ))
  }
  if (!is.null(disagree)) {
    if (!is.logical(disagree) || length(disagree) != length(a) ||
        anyNA(disagree)) {
      cli::cli_abort(c(
        "x" = "{.arg disagree} must be a logical vector of length {length(a)} with no {.code NA}."
      ))
    }
  }
  if (!is.numeric(conf) || length(conf) != 1L || is.na(conf) ||
      conf <= 0 || conf >= 1) {
    cli::cli_abort(c("x" = "{.arg conf} must be a single number in (0, 1)."))
  }

  a <- as.numeric(a)
  b <- as.numeric(b)
  keep <- if (!is.null(disagree)) {
    disagree
  } else if (isTRUE(disagree_only)) {
    abs(a - b) > 1e-12
  } else {
    rep(TRUE, length(a))
  }
  a <- a[keep]
  b <- b[keep]
  n <- length(a)

  if (n < min_n || n < max(block_size, 2L)) {
    return(.hd_paired_na(
      n, sprintf("too few observations: %d (need at least %d)",
                 n, as.integer(max(min_n, block_size, 2L)))
    ))
  }

  if (!is.null(seed)) {
    if (exists(".Random.seed", envir = globalenv(), inherits = FALSE)) {
      old_seed <- get(".Random.seed", envir = globalenv(), inherits = FALSE)
      on.exit(assign(".Random.seed", old_seed, envir = globalenv()), add = TRUE)
    } else {
      on.exit(suppressWarnings(rm(".Random.seed", envir = globalenv())), add = TRUE)
    }
    set.seed(seed)
  }

  ann <- as.integer(periods_per_year)
  point <- .hd_arith_sharpe(a, ann) - .hd_arith_sharpe(b, ann)
  if (is.na(point)) {
    return(.hd_paired_na(n, "zero-variance series"))
  }

  n_blocks <- ceiling(n / block_size)
  max_start <- n - block_size + 1L
  n_draws <- as.integer(n_draws)

  draws <- vapply(seq_len(n_draws), function(i) {
    starts <- sample.int(max_start, n_blocks, replace = TRUE)
    idx <- unlist(lapply(starts, function(s) s:(s + block_size - 1L)))
    idx <- idx[seq_len(n)]
    .hd_arith_sharpe(a[idx], ann) - .hd_arith_sharpe(b[idx], ann)
  }, numeric(1))

  n_bad <- sum(is.na(draws))
  if (n_bad / n_draws > 0.05) {
    return(.hd_paired_na(n, "degenerate bootstrap draws"))
  }
  draws <- draws[!is.na(draws)]
  tail_p <- (1 - conf) / 2
  ci <- unname(stats::quantile(draws, c(tail_p, 1 - tail_p)))

  tibble::tibble(
    n = as.integer(n), diff = point, ci_lo = ci[1], ci_hi = ci[2],
    p_signflip = .hd_signflip_p(a - b, n_draws), reason = NA_character_
  )
}
