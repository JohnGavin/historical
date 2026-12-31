# Falsification framework: HAC inference + null-environment rejection rates
#
# Exports tools for testing whether a strategy's alpha survives under
# statistically rigorous null distributions.  All sigma parameters are
# ANNUAL; functions convert to daily via /sqrt(252) internally.
#
# Each null generator creates T_obs+1 values and discards the first
# observation to enforce t+1 execution.  The GARCH family adds 500 warmup
# observations.

# ── 1. HAC t-statistic ────────────────────────────────────────────────────────

#' Newey-West HAC t-statistic for mean(r) == 0
#'
#' Computes a heteroskedasticity- and autocorrelation-consistent t-statistic
#' for the hypothesis that the population mean return is zero, using the
#' Bartlett kernel with automatic bandwidth selection.
#'
#' @param r Numeric vector of returns.
#'
#' @return Named list with components:
#'   \describe{
#'     \item{t_stat}{HAC t-statistic (NA if \code{length(r) < 10}).}
#'     \item{se_hac}{HAC standard error.}
#'     \item{mean_r}{Sample mean of \code{r}.}
#'     \item{T}{Number of observations after removing NAs.}
#'     \item{lag_nw}{Newey-West bandwidth (number of lags).}
#'   }
#'
#' @family falsification
#' @export
hd_hac_tstat <- function(r) {
  r <- r[!is.na(r)]
  T <- length(r)

  na_result <- list(t_stat = NA_real_, se_hac = NA_real_,
                    mean_r = NA_real_, T = T, lag_nw = NA_integer_)
  if (T < 10L) return(na_result)

  lag_nw <- floor(4 * (T / 100)^(2 / 9))
  lag_nw <- max(lag_nw, 1L)

  mu <- mean(r)
  e  <- r - mu

  # Variance estimate (lag 0)
  gamma0 <- sum(e^2) / T

  # Bartlett-weighted autocovariances
  nw_sum <- 0
  for (j in seq_len(lag_nw)) {
    w_j    <- 1 - j / (lag_nw + 1)
    gamma_j <- sum(e[(j + 1):T] * e[1:(T - j)]) / T
    nw_sum  <- nw_sum + 2 * w_j * gamma_j
  }

  v_hac  <- (gamma0 + nw_sum) / T
  se_hac <- sqrt(max(v_hac, .Machine$double.eps))
  t_stat <- mu / se_hac

  list(t_stat = t_stat, se_hac = se_hac, mean_r = mu, T = T, lag_nw = lag_nw)
}


# ── 2. HAC Sharpe wrapper ─────────────────────────────────────────────────────

#' HAC-adjusted Sharpe ratio for a return series
#'
#' A convenience wrapper around \code{\link{hd_hac_tstat}} that also reports
#' the annualised mean, annualised volatility, and naive Sharpe ratio.
#'
#' @param r Numeric vector of returns.
#' @param ann_factor Integer. Annualisation factor (default 252 for daily).
#'
#' @return Named list with components \code{hac_tstat}, \code{annualised_mean},
#'   \code{annualised_vol}, \code{naive_sharpe}, \code{lag_nw}, \code{T}.
#'
#' @family falsification
#' @export
hd_hac_sharpe <- function(r, ann_factor = 252) {
  r   <- r[!is.na(r)]
  hac <- hd_hac_tstat(r)

  ann_mean <- mean(r) * ann_factor
  ann_vol  <- stats::sd(r) * sqrt(ann_factor)
  naive_sr <- if (ann_vol > 0) ann_mean / ann_vol else NA_real_

  list(
    hac_tstat       = hac$t_stat,
    annualised_mean = ann_mean,
    annualised_vol  = ann_vol,
    naive_sharpe    = naive_sr,
    lag_nw          = hac$lag_nw,
    T               = hac$T
  )
}


# ── 3. White-noise null ───────────────────────────────────────────────────────

#' Generate iid N(0, sigma_daily) null series
#'
#' Produces \code{M} independent, identically distributed Gaussian return
#' series of length \code{T_obs}, enforcing t+1 execution by generating
#' one extra observation and discarding the first.
#'
#' @param T_obs Integer. Target series length (post-discard).
#' @param M Integer. Number of null series to generate (default 100).
#' @param sigma_annual Numeric. Annualised volatility (default 0.20).
#' @param seed Integer. Random seed for reproducibility (default 42).
#'
#' @return List of \code{M} numeric vectors each of length \code{T_obs}.
#'
#' @family falsification
#' @export
hd_null_env_white_noise <- function(T_obs, M = 100, sigma_annual = 0.20, seed = 42L) {
  set.seed(seed)
  sigma_daily <- sigma_annual / sqrt(252)
  lapply(seq_len(M), function(i) {
    x <- stats::rnorm(T_obs + 1L, mean = 0, sd = sigma_daily)
    x[-1L]  # discard first observation (t+1 execution)
  })
}


# ── 4. Two-state Markov-switching volatility null ─────────────────────────────

#' Generate two-state Markov regime-switching null series
#'
#' Simulates returns under a two-state volatility regime model with no alpha.
#' Transitions follow a first-order Markov chain.
#'
#' @param T_obs Integer. Target series length (post-discard).
#' @param M Integer. Number of null series (default 100).
#' @param p_stay Numeric. Probability of remaining in the current regime
#'   (default 0.98).
#' @param sigma_low Numeric. Annualised volatility in the low-vol regime
#'   (default 0.10).
#' @param sigma_high Numeric. Annualised volatility in the high-vol regime
#'   (default 0.30).
#' @param seed Integer. Random seed (default 42).
#'
#' @return List of \code{M} numeric vectors each of length \code{T_obs}.
#'
#' @family falsification
#' @export
hd_null_env_regime_vol <- function(T_obs, M = 100, p_stay = 0.98,
                                    sigma_low = 0.10, sigma_high = 0.30,
                                    seed = 42L) {
  set.seed(seed)
  n_gen  <- T_obs + 1L
  sig_lo <- sigma_low  / sqrt(252)
  sig_hi <- sigma_high / sqrt(252)

  lapply(seq_len(M), function(i) {
    state  <- 1L  # start in low-vol regime
    r      <- numeric(n_gen)
    for (t in seq_len(n_gen)) {
      sigma_t <- if (state == 1L) sig_lo else sig_hi
      r[t]    <- stats::rnorm(1L, mean = 0, sd = sigma_t)
      # Transition
      state <- if (stats::runif(1) < p_stay) state else (3L - state)  # 1->2 or 2->1
    }
    r[-1L]
  })
}


# ── 5. MA(1) bid-ask bounce null ──────────────────────────────────────────────

#' Generate MA(1) bid-ask bounce null series
#'
#' Simulates the well-known bid-ask microstructure effect where observed
#' returns exhibit negative first-order autocorrelation.
#'
#' @param T_obs Integer. Target series length (post-discard).
#' @param M Integer. Number of null series (default 100).
#' @param theta Numeric. MA(1) parameter (default \code{-0.5}).
#' @param sigma_annual Numeric. Annualised innovation volatility (default 0.20).
#' @param seed Integer. Random seed (default 42).
#'
#' @return List of \code{M} numeric vectors each of length \code{T_obs}.
#'
#' @family falsification
#' @export
hd_null_env_ma1 <- function(T_obs, M = 100, theta = -0.5,
                              sigma_annual = 0.20, seed = 42L) {
  set.seed(seed)
  sigma_daily <- sigma_annual / sqrt(252)
  n_gen       <- T_obs + 1L

  lapply(seq_len(M), function(i) {
    eps <- stats::rnorm(n_gen + 1L, mean = 0, sd = sigma_daily)
    r   <- eps[-1L] + theta * eps[-(n_gen + 1L)]  # r_t = eps_t + theta*eps_{t-1}
    r[-1L]  # discard first (t+1 execution)
  })
}


# ── 6. Factor null environment (zero alpha) ───────────────────────────────────

#' Generate factor null series with zero alpha
#'
#' Simulates \code{r = beta * f + epsilon} where \code{f} is an iid Gaussian
#' factor and \code{epsilon} is idiosyncratic noise.  By construction, alpha
#' is zero.
#'
#' @param T_obs Integer. Target series length (post-discard).
#' @param M Integer. Number of null series (default 100).
#' @param beta Numeric. Factor loading (default 1.0).
#' @param sigma_f Numeric. Annualised factor volatility (default 0.20).
#' @param sigma_e Numeric. Annualised idiosyncratic volatility (default 0.10).
#' @param seed Integer. Random seed (default 42).
#'
#' @return List of \code{M} numeric vectors each of length \code{T_obs}.
#'
#' @family falsification
#' @export
hd_null_env_factor_null <- function(T_obs, M = 100, beta = 1.0,
                                     sigma_f = 0.20, sigma_e = 0.10,
                                     seed = 42L) {
  set.seed(seed)
  sf_d <- sigma_f / sqrt(252)
  se_d <- sigma_e / sqrt(252)
  n_gen <- T_obs + 1L

  lapply(seq_len(M), function(i) {
    f <- stats::rnorm(n_gen, mean = 0, sd = sf_d)
    e <- stats::rnorm(n_gen, mean = 0, sd = se_d)
    r <- beta * f + e
    r[-1L]
  })
}


# ── 7. GARCH(1,1) null ────────────────────────────────────────────────────────

#' Generate GARCH(1,1) null series with zero mean
#'
#' Simulates a GARCH(1,1) process with 500 warmup observations.  The
#' unconditional variance is determined by the GARCH parameters and
#' \code{sigma_annual}.  Alpha is zero by construction.
#'
#' @param T_obs Integer. Target series length (post-discard).
#' @param M Integer. Number of null series (default 100).
#' @param alpha_arch Numeric. ARCH parameter (default 0.10).
#' @param beta_garch Numeric. GARCH parameter (default 0.85).
#' @param sigma_annual Numeric. Annualised unconditional volatility (default 0.20).
#' @param seed Integer. Random seed (default 42).
#'
#' @return List of \code{M} numeric vectors each of length \code{T_obs}.
#'
#' @family falsification
#' @export
hd_null_env_garch11 <- function(T_obs, M = 100, alpha_arch = 0.10,
                                  beta_garch = 0.85, sigma_annual = 0.20,
                                  seed = 42L) {
  set.seed(seed)
  n_warmup <- 500L
  n_total  <- T_obs + 1L + n_warmup

  # omega from unconditional variance: var = omega / (1 - alpha - beta)
  var_unc <- (sigma_annual / sqrt(252))^2
  omega   <- var_unc * (1 - alpha_arch - beta_garch)
  if (omega <= 0) omega <- 1e-8

  lapply(seq_len(M), function(i) {
    h <- rep(var_unc, n_total)
    z <- stats::rnorm(n_total)
    r <- numeric(n_total)
    r[1] <- sqrt(h[1]) * z[1]
    for (t in 2:n_total) {
      h[t] <- omega + alpha_arch * r[t - 1]^2 + beta_garch * h[t - 1]
      r[t] <- sqrt(max(h[t], .Machine$double.eps)) * z[t]
    }
    # Discard warmup and first post-warmup observation (t+1 execution)
    r[(n_warmup + 2L):n_total]  # length = T_obs
  })
}


# ── 8. GJR-GARCH null ─────────────────────────────────────────────────────────

#' Generate GJR-GARCH null series with asymmetric leverage effect
#'
#' Extends GARCH(1,1) with a leverage effect: negative innovations increase
#' next-period conditional variance more than positive innovations of equal
#' magnitude.  Alpha is zero by construction.
#'
#' Variance equation:
#' \deqn{h_t = \omega + (\alpha + \gamma \cdot I(e_{t-1} < 0)) e_{t-1}^2 + \beta h_{t-1}}
#'
#' @param T_obs Integer. Target series length (post-discard).
#' @param M Integer. Number of null series (default 100).
#' @param alpha_arch Numeric. ARCH parameter (default 0.05).
#' @param beta_garch Numeric. GARCH parameter (default 0.85).
#' @param gamma_gjr Numeric. Leverage parameter (default 0.10).
#' @param sigma_annual Numeric. Annualised unconditional volatility (default 0.20).
#' @param seed Integer. Random seed (default 42).
#'
#' @return List of \code{M} numeric vectors each of length \code{T_obs}.
#'
#' @family falsification
#' @export
hd_null_env_gjr_garch <- function(T_obs, M = 100, alpha_arch = 0.05,
                                    beta_garch = 0.85, gamma_gjr = 0.10,
                                    sigma_annual = 0.20, seed = 42L) {
  set.seed(seed)
  n_warmup <- 500L
  n_total  <- T_obs + 1L + n_warmup

  # Unconditional variance: E[h] = omega / (1 - alpha - gamma/2 - beta)
  # (since E[I(e<0)] = 0.5 for symmetric z)
  eff_alpha <- alpha_arch + gamma_gjr / 2
  var_unc   <- (sigma_annual / sqrt(252))^2
  omega     <- var_unc * (1 - eff_alpha - beta_garch)
  if (omega <= 0) omega <- 1e-8

  lapply(seq_len(M), function(i) {
    h <- rep(var_unc, n_total)
    z <- stats::rnorm(n_total)
    r <- numeric(n_total)
    r[1] <- sqrt(h[1]) * z[1]
    for (t in 2:n_total) {
      lev   <- if (r[t - 1] < 0) gamma_gjr else 0
      h[t]  <- omega + (alpha_arch + lev) * r[t - 1]^2 + beta_garch * h[t - 1]
      r[t]  <- sqrt(max(h[t], .Machine$double.eps)) * z[t]
    }
    r[(n_warmup + 2L):n_total]
  })
}


# ── 8b. Merton jump-diffusion null ────────────────────────────────────────────

#' Generate Merton jump-diffusion null series
#'
#' Simulates returns under a jump-diffusion model: continuous GBM + compound
#' Poisson jumps.  No alpha — the drift is zero.
#'
#' @param T_obs Integer. Target series length (post-discard).
#' @param M Integer. Number of null series (default 100).
#' @param lambda_annual Numeric. Expected number of jumps per year (default 5).
#' @param mu_jump Numeric. Mean log jump size (default 0).
#' @param sigma_jump_annual Numeric. Annualised jump size volatility
#'   (default 0.10).
#' @param sigma_annual Numeric. Annualised diffusion volatility (default 0.20).
#' @param seed Integer. Random seed (default 42).
#'
#' @return List of \code{M} numeric vectors each of length \code{T_obs}.
#'
#' @family falsification
#' @export
hd_null_env_jump_diffusion <- function(T_obs, M = 100, lambda_annual = 5,
                                         mu_jump = 0, sigma_jump_annual = 0.10,
                                         sigma_annual = 0.20, seed = 42L) {
  set.seed(seed)
  sigma_daily <- sigma_annual / sqrt(252)
  sigma_j     <- sigma_jump_annual / sqrt(252)
  lambda_daily <- lambda_annual / 252

  lapply(seq_len(M), function(i) {
    # Diffusion component
    diffusion <- stats::rnorm(T_obs + 1L, mean = 0, sd = sigma_daily)
    # Jump component: number of jumps per day ~ Poisson
    n_jumps <- stats::rpois(T_obs + 1L, lambda = lambda_daily)
    # Jump sizes: sum of n_jumps Gaussian jumps per day
    jumps <- vapply(n_jumps, function(nj) {
      if (nj == 0L) 0 else sum(stats::rnorm(nj, mean = mu_jump, sd = sigma_j))
    }, double(1L))
    r <- diffusion + jumps
    r[-1L]  # discard first observation (t+1 execution)
  })
}


# ── 9. Null rejection rate ────────────────────────────────────────────────────

#' Compute rejection rate of a strategy function under a null environment
#'
#' Applies \code{strategy_fn} to each series in \code{null_series} and
#' counts how often the returned t-statistic exceeds the critical value
#' implied by \code{alpha_level} under the standard normal.
#'
#' @param strategy_fn Function taking a numeric vector and returning a
#'   numeric t-statistic (or \code{NA}).
#' @param null_series List of numeric vectors (from any \code{hd_null_env_*}
#'   function).
#' @param alpha_level Numeric. One-sided significance level (default 0.05).
#'
#' @return Named list:
#'   \describe{
#'     \item{rejection_rate}{Fraction of null series that reject H0.}
#'     \item{n_valid}{Number of series with non-NA t-statistics.}
#'     \item{threshold_binomial}{Exact binomial 95th-percentile threshold for
#'       the number of rejections under H0 (used to flag inflated Type I error).}
#'     \item{passes}{Logical: is the rejection rate <= \code{alpha_level * 1.5}?}
#'     \item{t_stats}{Numeric vector of all t-statistics.}
#'   }
#'
#' @family falsification
#' @export
hd_null_rejection_rate <- function(strategy_fn, null_series, alpha_level = 0.05) {
  t_stats <- vapply(null_series, function(r) {
    tryCatch(strategy_fn(r), error = function(e) NA_real_)
  }, numeric(1L))

  crit    <- stats::qnorm(1 - alpha_level)
  valid   <- t_stats[!is.na(t_stats)]
  n_valid <- length(valid)

  if (n_valid == 0L) {
    return(list(rejection_rate = NA_real_, n_valid = 0L,
                threshold_binomial = NA_integer_, passes = NA,
                t_stats = t_stats))
  }

  n_reject   <- sum(valid > crit)
  rej_rate   <- n_reject / n_valid
  # Binomial 95th percentile: how many rejections to expect at most by chance
  threshold  <- stats::qbinom(0.95, n_valid, alpha_level)

  list(
    rejection_rate     = rej_rate,
    n_valid            = n_valid,
    threshold_binomial = threshold,
    passes             = rej_rate <= alpha_level * 1.5,
    t_stats            = t_stats
  )
}


# ── 10. Effective number of independent tests ─────────────────────────────────

#' Effective number of independent strategies (K_eff_frob)
#'
#' A concentration (diversification) measure of a correlation matrix of
#' strategy returns, the participation ratio:
#' \deqn{K_{\text{eff,frob}} = K^2 / \|\Sigma\|_F^2}
#' where \eqn{\|\Sigma\|_F^2} is the squared Frobenius norm of the
#' correlation matrix.
#'
#' This is NOT a number of tests: it falls when a copy of a strategy is added
#' (two independent strategies give 2, the same two plus a copy of one give
#' 1.8), so it must not be used to discount a multiple-testing threshold. For
#' an effective number of tests use [hd_strat_keff_vertox()].
#'
#' @param returns_mat Numeric matrix where columns are strategy return series
#'   (rows are time periods).
#'
#' @return Named list:
#'   \describe{
#'     \item{K_eff_frob}{Concentration measure (not a number of tests).}
#'     \item{K}{Total number of strategies (columns).}
#'     \item{frobenius_norm_sq}{Squared Frobenius norm of the correlation
#'       matrix.}
#'     \item{sigma}{The correlation matrix the measure was computed from
#'       (symmetric, unit diagonal; missing correlations set to 0).}
#'   }
#'
#' @family falsification
#' @export
hd_keff_frob <- function(returns_mat) {
  if (!is.matrix(returns_mat)) returns_mat <- as.matrix(returns_mat)
  K     <- ncol(returns_mat)
  sigma <- stats::cor(returns_mat, use = "pairwise.complete.obs")
  # Replace NA correlations with 0 (unknown = assume independent)
  sigma[is.na(sigma)] <- 0
  diag(sigma) <- 1  # ensure diagonal is 1
  frob2 <- sum(sigma^2)
  K_eff_frob <- K^2 / frob2

  list(K_eff_frob = K_eff_frob, K = K, frobenius_norm_sq = frob2, sigma = sigma)
}


# ── 11. Delta-Z over-fitting test ─────────────────────────────────────────────

#' Test for in-sample over-fitting via ΔZ
#'
#' Computes ΔZ = max(z_IS) - max(z_OOS) and compares it against the null
#' distribution of the same quantity when there is no true alpha.  A large
#' positive ΔZ suggests the in-sample best strategy was selected by luck.
#'
#' @param z_is Numeric vector of in-sample HAC t-statistics across strategies.
#' @param z_oos Numeric vector of out-of-sample HAC t-statistics (same order
#'   as \code{z_is}).
#' @param k_eff_count Numeric. Effective number of independent tests, for
#'   example from \code{\link{hd_strat_keff_vertox}} (correlation-aware
#'   count). Do not pass \code{\link{hd_keff_frob}}: that is a concentration
#'   measure, not a number of tests. Bare `K_eff` is reserved — always pass a
#'   method-suffixed value. The count is rounded UP to the next integer (and
#'   to at least 1) before simulating, because the 99th percentile of the
#'   null ΔZ falls as the number of tests rises, so rounding down would make
#'   \code{threshold_99} too high and flag over-fitting less often. A count
#'   that is an integer only up to solver tolerance (for example 5.0000x)
#'   therefore rounds up to the next integer; this is the conservative
#'   direction.
#' @param n_sim Integer. Number of simulations for the null distribution
#'   (default 5000).
#' @param seed Integer. Random seed (default 42).
#'
#' @return Named list:
#'   \describe{
#'     \item{delta_z}{Observed ΔZ = max(z_IS) - max(z_OOS).}
#'     \item{z_star_is}{max(z_IS).}
#'     \item{z_star_oos}{max(z_OOS).}
#'     \item{threshold_99}{99th-percentile of simulated ΔZ under H0.}
#'     \item{is_overfit}{Logical: is delta_z > threshold_99?}
#'   }
#'
#' @family falsification
#' @export
hd_delta_z <- function(z_is, z_oos, k_eff_count, n_sim = 5000L, seed = 42L) {
  set.seed(seed)
  K_int   <- max(1L, ceiling(k_eff_count))
  z_star_is  <- max(z_is,  na.rm = TRUE)
  z_star_oos <- max(z_oos, na.rm = TRUE)
  delta_z    <- z_star_is - z_star_oos

  # Null: simulate max(z_IS) - max(z_OOS) when both are iid standard normal
  null_deltas <- replicate(n_sim, {
    sim_is  <- max(stats::rnorm(K_int))
    sim_oos <- max(stats::rnorm(K_int))
    sim_is - sim_oos
  })

  threshold_99 <- stats::quantile(null_deltas, 0.99)

  list(
    delta_z      = delta_z,
    z_star_is    = z_star_is,
    z_star_oos   = z_star_oos,
    threshold_99 = as.numeric(threshold_99),
    is_overfit   = delta_z > threshold_99
  )
}


# ── 11b. Tail-weighted regime-conditional K_eff_frob ───────────────────────────────

#' Tail-weighted regime-conditional independence test
#'
#' Partitions the returns matrix into \emph{crisis} and \emph{calm} regimes
#' and computes K_eff_frob separately for each.  A strategy portfolio that claims
#' diversification must show that K_eff_frob does not collapse in the crisis regime
#' (i.e., strategies remain independent precisely when it matters most).
#'
#' The K_eff_frob figures returned here are concentration measures of the
#' correlation structure, as in [hd_keff_frob()]. They are not numbers of
#' tests, and they must not be used to discount a multiple-testing threshold.
#' For an effective number of tests use [hd_strat_keff_vertox()].
#'
#' The crisis subset is defined as any row where at least one strategy's return
#' falls below its empirical \code{q}-quantile.  The calm subset is the
#' complement.
#'
#' @param returns_mat Numeric matrix where columns are strategy return series
#'   and rows are time periods.  Must have complete cases (no NA rows).
#' @param q Numeric scalar in (0, 1).  Quantile threshold defining the
#'   lower tail (default 0.05 = bottom 5\%).
#'
#' @return Named list with components:
#'   \describe{
#'     \item{K_eff_frob_crisis}{Concentration measure of the correlation
#'       structure in the crisis regime (lower = more correlated = less
#'       diversification; not a number of tests).}
#'     \item{K_eff_frob_calm}{Concentration measure in the calm regime (not a
#'       number of tests).}
#'     \item{n_crisis_days}{Number of crisis-regime observations.}
#'     \item{n_calm_days}{Number of calm-regime observations.}
#'     \item{correlation_crisis}{Correlation matrix estimated from crisis days.}
#'     \item{correlation_calm}{Correlation matrix estimated from calm days.}
#'   }
#'
#' @family falsification
#' @export
hd_tail_keff_frob <- function(returns_mat, q = 0.05) {
  if (!is.matrix(returns_mat)) returns_mat <- as.matrix(returns_mat)
  returns_mat <- returns_mat[stats::complete.cases(returns_mat), , drop = FALSE]

  K <- ncol(returns_mat)
  n <- nrow(returns_mat)

  # Compute per-column q-quantile thresholds
  thresholds <- apply(returns_mat, 2, stats::quantile, probs = q, na.rm = TRUE)

  # Crisis day: any strategy return falls below its q-quantile
  in_crisis <- apply(
    sweep(returns_mat, 2, thresholds, FUN = "<"),
    1,
    any
  )

  crisis_mat <- returns_mat[in_crisis,  , drop = FALSE]
  calm_mat   <- returns_mat[!in_crisis, , drop = FALSE]

  compute_keff <- function(mat) {
    if (nrow(mat) < (K + 1L)) return(NA_real_)
    sigma <- stats::cor(mat, use = "pairwise.complete.obs")
    sigma[is.na(sigma)] <- 0
    diag(sigma) <- 1
    K^2 / sum(sigma^2)
  }

  cor_mat <- function(mat) {
    if (nrow(mat) < (K + 1L)) {
      m <- matrix(NA_real_, nrow = K, ncol = K)
      dimnames(m) <- list(colnames(returns_mat), colnames(returns_mat))
      return(m)
    }
    sigma <- stats::cor(mat, use = "pairwise.complete.obs")
    sigma[is.na(sigma)] <- 0
    diag(sigma) <- 1
    sigma
  }

  list(
    K_eff_frob_crisis       = compute_keff(crisis_mat),
    K_eff_frob_calm         = compute_keff(calm_mat),
    n_crisis_days      = nrow(crisis_mat),
    n_calm_days        = nrow(calm_mat),
    correlation_crisis = cor_mat(crisis_mat),
    correlation_calm   = cor_mat(calm_mat)
  )
}


# ── 11c. Empirical lower tail dependence ────────────────────────────────────

#' Empirical lower tail dependence coefficient
#'
#' Estimates the lower tail dependence coefficient (lambda_L) for a pair of
#' return series: the conditional probability that Y falls below its
#' \code{q}-quantile given that X falls below its \code{q}-quantile.
#'
#' Under independence, lambda_L converges to \code{q} as the sample grows.
#' Values substantially above \code{q} indicate tail co-movement —
#' strategies tend to lose simultaneously in the worst periods.
#'
#' @param x Numeric vector of returns for the first strategy.
#' @param y Numeric vector of returns for the second strategy.
#' @param q Numeric scalar in (0, 1).  Quantile threshold for the lower tail
#'   (default 0.05 = bottom 5\%).
#'
#' @return Named list with components:
#'   \describe{
#'     \item{lambda_L}{Empirical lower tail dependence coefficient,
#'       \eqn{P(Y < Q_Y(q) \mid X < Q_X(q))}.  Under independence this
#'       equals \code{q}.}
#'     \item{q}{The quantile threshold used.}
#'     \item{n_pairs}{Number of joint tail observations
#'       (days where both X and Y are below their respective quantiles).}
#'   }
#'
#' @family falsification
#' @export
hd_tail_dependence <- function(x, y, q = 0.05) {
  keep <- !is.na(x) & !is.na(y)
  x <- x[keep]
  y <- y[keep]

  qx <- stats::quantile(x, probs = q)
  qy <- stats::quantile(y, probs = q)

  in_x_tail <- x < qx
  n_x_tail  <- sum(in_x_tail)

  if (n_x_tail == 0L) {
    return(list(lambda_L = NA_real_, q = q, n_pairs = 0L))
  }

  n_joint <- sum(in_x_tail & (y < qy))

  list(
    lambda_L = n_joint / n_x_tail,
    q        = q,
    n_pairs  = n_joint
  )
}


# ── 11d. Pairwise drawdown overlap ──────────────────────────────────────────

#' Pairwise drawdown overlap matrix
#'
#' For each strategy in \code{returns_mat}, identifies drawdown periods —
#' contiguous stretches where the cumulative return is below the running
#' maximum (underwater).  For each pair of strategies, computes the fraction
#' of days that are simultaneously in a drawdown.
#'
#' A high overlap fraction indicates that strategies tend to be underwater at
#' the same time, reducing the practical diversification benefit.
#'
#' @param returns_mat Numeric matrix where columns are strategy return series
#'   and rows are time periods.  Rows with any NA are removed before
#'   computing cumulative returns.
#'
#' @return Symmetric numeric matrix of dimension \code{K × K} (where K is the
#'   number of strategies / columns).  Element \code{[i, j]} is the fraction
#'   of days that both strategy \code{i} and strategy \code{j} are
#'   simultaneously in a drawdown.  The diagonal is the fraction of days each
#'   strategy is in its own drawdown.
#'
#' @family falsification
#' @export
hd_drawdown_overlap <- function(returns_mat) {
  if (!is.matrix(returns_mat)) returns_mat <- as.matrix(returns_mat)
  returns_mat <- returns_mat[stats::complete.cases(returns_mat), , drop = FALSE]

  K   <- ncol(returns_mat)
  nms <- colnames(returns_mat)
  n   <- nrow(returns_mat)

  # Identify drawdown days (cumulative return below running max)
  is_drawdown <- function(r) {
    cum_r   <- cumprod(1 + r) - 1          # cumulative return (approximate)
    run_max <- cummax(cum_r)
    cum_r < run_max                        # TRUE on every underwater day
  }

  dd_flags <- apply(returns_mat, 2, is_drawdown)  # n × K logical matrix

  # Pairwise overlap fractions
  overlap <- matrix(NA_real_, nrow = K, ncol = K,
                    dimnames = list(nms, nms))

  for (i in seq_len(K)) {
    for (j in seq_len(K)) {
      overlap[i, j] <- sum(dd_flags[, i] & dd_flags[, j]) / n
    }
  }

  overlap
}


# ── 12. Factor null regression (FF alpha) ────────────────────────────────────

#' OLS factor regression with HAC t-statistic on alpha
#'
#' Regresses excess strategy returns on Fama-French factors and estimates
#' alpha with a Newey-West HAC standard error.
#'
#' @param strategy_daily Data frame with columns \code{date} and
#'   \code{strategy_ret}.
#' @param rf_daily Data frame with columns \code{date} and \code{rf}
#'   (risk-free rate, same frequency as \code{strategy_daily}).
#' @param factors_daily Data frame with columns \code{date},
#'   \code{factor_name}, \code{value} (already in decimal form).
#'
#' @return A \code{\link[tibble]{tibble}} with one row: \code{alpha_annual}, \code{alpha_tstat_hac},
#'   \code{r_squared}, \code{n_obs} (rows the fit used), \code{n_dropped} (rows of
#'   \code{strategy_daily} lost at the joins or NA filter), then \code{beta_<factor>} per factor.
#'
#' @family falsification
#' @export
hd_factor_null_test <- function(strategy_daily, rf_daily, factors_daily) {
  # Duplicated dates would fan the joins out, so n_dropped could go negative (#1288).
  date_cols <- list(strategy_daily = strategy_daily[["date"]], rf_daily = rf_daily[["date"]])
  for (arg in names(date_cols)) {
    dates <- date_cols[[arg]]
    if (anyDuplicated(dates) > 0L) {
      cli::cli_abort(c(
        "x" = "{.arg {arg}} has duplicated dates.",
        "i" = "{sum(duplicated(dates))} duplicated row{?s}; the joins would fan out and {.field n_dropped} would be wrong."
      ))
    }
  }

  # Pivot factors wide
  factors_wide <- tidyr::pivot_wider(
    factors_daily,
    id_cols    = "date",
    names_from  = "factor_name",
    values_from = "value"
  )

  # Join strategy, rf, factors
  d <- dplyr::inner_join(strategy_daily, rf_daily, by = "date") |>
    dplyr::inner_join(factors_wide, by = "date") |>
    dplyr::filter(!is.na(strategy_ret), !is.na(rf))

  factor_names <- setdiff(names(d), c("date", "strategy_ret", "rf"))
  # Sanitise column names: Mkt-RF -> Mkt_RF (hyphens break R formulas)
  clean_names <- gsub("-", "_", factor_names)
  names(d)[match(factor_names, names(d))] <- clean_names
  factor_names <- clean_names
  d[["excess_ret"]] <- d[["strategy_ret"]] - d[["rf"]]

  # Build and fit OLS model
  fmla_str <- paste("excess_ret ~", paste(factor_names, collapse = " + "))
  fit      <- stats::lm(stats::as.formula(fmla_str), data = d)
  resid_v  <- stats::residuals(fit)
  alpha_ols <- stats::coef(fit)[["(Intercept)"]]

  # HAC t-stat on alpha: treat intercept residuals = residuals + alpha,
  # then test mean of that series == 0 (equivalent to H0: alpha == 0)
  alpha_series <- resid_v + alpha_ols
  hac          <- hd_hac_tstat(alpha_series)

  alpha_annual <- alpha_ols * 252
  r_squared    <- summary(fit)$r.squared

  betas <- stats::coef(fit)[factor_names]
  names(betas) <- paste0("beta_", factor_names)

  n_obs <- stats::nobs(fit)  # rows lm used (an NA in one factor drops its row too)

  out <- tibble::tibble(
    alpha_annual      = alpha_annual,
    alpha_tstat_hac   = hac$t_stat,
    r_squared         = r_squared,
    n_obs             = n_obs,
    n_dropped         = nrow(strategy_daily) - n_obs
  )
  for (nm in names(betas)) out[[nm]] <- betas[[nm]]
  out
}


# ── 13. Deflated Sharpe Ratio (DSR) ─────────────────────────────────────────

#' Deflated Sharpe Ratio
#'
#' Adjusts the Sharpe ratio for non-normality (skewness, kurtosis) and
#' multiple testing (number of strategies tried).  Based on Lopez de Prado
#' (2018), "The Deflated Sharpe Ratio".
#'
#' The DSR tests H0: true Sharpe <= 0, accounting for the fact that:
#' (1) returns are non-normal (fat tails inflate naive Sharpe), and
#' (2) the best of K strategies has an inflated expected Sharpe
#' even under pure noise (the "haircut").
#'
#' @section Variance-aware hurdle (#558):
#' The expected-maximum-Sharpe hurdle E[max SR] that the "haircut" subtracts
#' depends on TWO things, not one: the trial COUNT \code{K_trials} (the
#' "logarithmic blessing" -- adding trials raises the hurdle only slowly) and
#' the trial-population VARIANCE V -- how dispersed the Sharpe ratios of the
#' \code{K_trials} candidates were. A pool containing low-trade, erratic
#' "junk" strategies has a wide Sharpe dispersion and therefore a much higher
#' honest hurdle than a clean pool of the same size, even though
#' \code{K_trials} is identical. Bailey, Borwein, Lopez de Prado & Zhu (2014)
#' write this as \eqn{E[\max SR] \approx \sqrt{V}\cdot E[\max Z]} where
#' \eqn{E[\max Z]} is the expected maximum of \code{K_trials} unit-variance
#' trial Z-scores. This implementation computes \eqn{E[\max Z]} exactly by
#' quadrature (\code{\link{hd_expected_max_normal}}). (Before #931 it used the
#' asymptotic Euler-Mascheroni approximation, which overstated
#' \eqn{E[\max Z]} by 9-31\% for \code{K_trials} in 2..5000, so the hurdle
#' was too strict.)
#'
#' @section Two conventions for V (#959):
#' V can be supplied in one of two units, through two separately named
#' arguments; supplying both is an error.
#' \describe{
#'   \item{\code{trial_sharpe_var} (multiplier; the default)}{V is a
#'     dimensionless multiplier on the null dispersion of the per-period
#'     Sharpe, so the hurdle is
#'     \eqn{E[\max Z]\sqrt{V}/\sqrt{T}}. \code{V = 1} gives the null sd
#'     \eqn{1/\sqrt{T}} exactly. This is the convention every published
#'     number in this package uses.}
#'   \item{\code{trial_sharpe_var_stat} (statistic units; for external
#'     reporting)}{V is the variance of the trial Sharpe ratios in the SAME
#'     units as the statistic being tested -- here the per-period Sharpe --
#'     so the hurdle is \eqn{E[\max Z]\sqrt{V}} with no \eqn{1/\sqrt{T}}.
#'     This is the Bailey et al. form as usually quoted.}
#' }
#' The two agree exactly when \code{trial_sharpe_var_stat =
#' trial_sharpe_var / T}. To convert an ANNUALISED trial-Sharpe variance (what
#' \code{\link{hd_trial_sharpe_var}} returns) to the per-period variance that
#' \code{trial_sharpe_var_stat} expects, divide by \code{ann_factor}:
#' \code{V_annual / ann_factor}. The result field \code{hurdle_convention}
#' (\code{"multiplier"} or \code{"statistic-units"}) names the convention
#' used, so a table can label it.
#'
#' @param r Numeric vector of returns (daily or monthly).
#' @param K_trials Integer. Number of strategies tested (default 1 = no
#'   multiple-testing adjustment).
#' @param ann_factor Integer. Annualisation factor (252 for daily, 12 for
#'   monthly). Default 252.
#' @param trial_sharpe_var Numeric scalar > 0. V in the multiplier convention
#'   (see the "Two conventions for V" section for units and the hurdle).
#'   Default \code{1}, the implicit assumption of every call before #558.
#'   Do NOT pass \code{var()} of annualised Sharpes here; use
#'   \code{trial_sharpe_var_stat} for that.
#' @param trial_sharpe_var_stat Numeric scalar > 0 or \code{NULL} (default).
#'   V in the statistic-units convention (see the "Two conventions for V"
#'   section, which also gives the conversion from an annualised variance).
#'   When supplied, \code{trial_sharpe_var} must be left at its default.
#'
#' @return Named list:
#'   \describe{
#'     \item{dsr}{Deflated Sharpe Ratio (annualised).}
#'     \item{dsr_pvalue}{p-value for H0: true Sharpe <= 0.}
#'     \item{naive_sharpe}{Uncorrected annualised Sharpe.}
#'     \item{haircut_pct}{Percentage reduction from naive to deflated.}
#'     \item{skewness}{Sample skewness of returns.}
#'     \item{kurtosis}{Sample excess kurtosis of returns.}
#'     \item{K_trials}{Number of strategies tested.}
#'     \item{trial_sharpe_var}{Echoed multiplier-convention input.}
#'     \item{trial_sharpe_var_stat}{Echoed statistic-units input;
#'       \code{NA_real_} when it was not supplied.}
#'     \item{hurdle_convention}{\code{"multiplier"} or
#'       \code{"statistic-units"} (see the "Two conventions for V"
#'       section).}
#'     \item{T}{Number of observations.}
#'   }
#'
#' @references
#' Lopez de Prado, M. (2018). "The Deflated Sharpe Ratio: Correcting for
#' Selection Bias, Backtest Overfitting, and Non-Normality."
#' \emph{Journal of Portfolio Management}, 40(5), 94-107.
#'
#' Bailey, D. H., Borwein, J. M., Lopez de Prado, M., & Zhu, Q. J. (2014).
#' "Pseudo-Mathematics and Financial Charlatanism: The Effects of Backtest
#' Overfitting on Out-of-Sample Performance." \emph{Notices of the AMS},
#' 61(5), 458-471. (Trial-population-variance form of E[max SR].)
#'
#' @family falsification
#' @export
hd_deflated_sharpe <- function(r, K_trials = 1L, ann_factor = 252L,
                                trial_sharpe_var = 1,
                                trial_sharpe_var_stat = NULL) {
  if (!is.numeric(trial_sharpe_var) || length(trial_sharpe_var) != 1L ||
      is.na(trial_sharpe_var) || !is.finite(trial_sharpe_var) ||
      trial_sharpe_var <= 0) {
    cli::cli_abort(c(
      "x" = "{.arg trial_sharpe_var} must be a single positive finite number.",
      "i" = "Got {.val {trial_sharpe_var}}.",
      "i" = "It is the variance of the Sharpe ratios across the {.arg K_trials} trial population (V); see {.fn hd_deflated_sharpe} Details."
    ))
  }
  use_stat <- !is.null(trial_sharpe_var_stat)
  if (use_stat) {
    if (!is.numeric(trial_sharpe_var_stat) || length(trial_sharpe_var_stat) != 1L ||
        is.na(trial_sharpe_var_stat) || !is.finite(trial_sharpe_var_stat) ||
        trial_sharpe_var_stat <= 0) {
      cli::cli_abort(c(
        "x" = "{.arg trial_sharpe_var_stat} must be NULL or a single positive finite number.",
        "i" = "Got {.val {trial_sharpe_var_stat}}.",
        "i" = "It is V in the statistic's units; see the {.emph Two conventions for V} section of {.fn hd_deflated_sharpe}."
      ), class = "hd_deflated_sharpe_bad_v_stat")
    }
    if (trial_sharpe_var != 1) {
      cli::cli_abort(c(
        "x" = "Supply either {.arg trial_sharpe_var} or {.arg trial_sharpe_var_stat}, not both.",
        "i" = "Got {.arg trial_sharpe_var} = {.val {trial_sharpe_var}} and {.arg trial_sharpe_var_stat} = {.val {trial_sharpe_var_stat}}.",
        "i" = "They are two conventions for the same V; see the {.emph Two conventions for V} section of {.fn hd_deflated_sharpe}."
      ), class = "hd_deflated_sharpe_conflicting_v")
    }
  }
  hurdle_convention <- if (use_stat) "statistic-units" else "multiplier"
  v_stat_echo <- if (use_stat) trial_sharpe_var_stat else NA_real_
  r <- r[!is.na(r)]
  T_obs <- length(r)
  if (T_obs < 10L) {
    return(list(dsr = NA_real_, dsr_pvalue = NA_real_,
                naive_sharpe = NA_real_, haircut_pct = NA_real_,
                skewness = NA_real_, kurtosis = NA_real_,
                K_trials = K_trials, trial_sharpe_var = trial_sharpe_var,
                trial_sharpe_var_stat = v_stat_echo,
                hurdle_convention = hurdle_convention,
                T = T_obs))
  }

  mu    <- mean(r)
  sigma <- stats::sd(r)
  sr    <- if (sigma > 0) mu / sigma else 0

  # Annualised naive Sharpe
  naive_sr <- sr * sqrt(ann_factor)

  # Sample moments
  n   <- T_obs
  m3  <- sum((r - mu)^3) / n / sigma^3  # skewness
  m4  <- sum((r - mu)^4) / n / sigma^4  # kurtosis (not excess)
  ek  <- m4 - 3  # excess kurtosis

  # Variance of the Sharpe ratio estimator (Lo, 2002):
  # Var(SR) ≈ (1 - m3*SR + (m4-1)/4 * SR^2) / T
  var_sr <- (1 - m3 * sr + (m4 - 1) / 4 * sr^2) / T_obs

  # Expected maximum Sharpe under K independent trials, scaled by
  # sqrt(trial_sharpe_var) for a trial population that is not unit-variance
  # (#558 -- see the "Variance-aware hurdle" roxygen section):
  # E[max(SR)] = sqrt(V) * E[max of K iid N(0,1)], the latter computed exactly
  # by quadrature in hd_expected_max_normal() (#931; the former closed-form
  # approximation z - (gamma + log(pi/2)) / (2z) overstated it by 9-31%).
  # For K=1: E[max] = 0 regardless of V (no multiple-testing hurdle to widen)
  if (K_trials > 1L) {
    e_max_sr <- hd_expected_max_normal(K_trials)
    if (use_stat) {
      # Statistic-units convention (#959): V is already the variance of the
      # per-period trial Sharpes, so no 1/sqrt(T_obs).
      e_max_sr <- e_max_sr * sqrt(trial_sharpe_var_stat)
    } else {
      e_max_sr <- e_max_sr * sqrt(trial_sharpe_var)
      # Scale to per-period SR (not annualised)
      e_max_sr <- e_max_sr / sqrt(T_obs)
    }
  } else {
    e_max_sr <- 0
  }

  # Deflated SR: test H0: SR <= E[max(SR)]
  # DSR = (SR - E[max]) / sqrt(Var(SR))
  se_sr <- sqrt(max(var_sr, .Machine$double.eps))
  dsr_stat <- (sr - e_max_sr) / se_sr

  # p-value (one-sided)
  dsr_pvalue <- 1 - stats::pnorm(dsr_stat)

  # Annualised DSR
  dsr_ann <- dsr_stat * sqrt(ann_factor / T_obs)

  # Haircut
  haircut <- if (abs(naive_sr) > 0.001) {
    (1 - dsr_ann / naive_sr) * 100
  } else NA_real_

  list(
    dsr           = dsr_ann,
    dsr_pvalue    = dsr_pvalue,
    naive_sharpe  = naive_sr,
    haircut_pct   = haircut,
    skewness      = m3,
    kurtosis      = ek,
    K_trials      = K_trials,
    trial_sharpe_var = trial_sharpe_var,
    trial_sharpe_var_stat = v_stat_echo,
    hurdle_convention = hurdle_convention,
    T             = T_obs
  )
}


# ── 13a2. Trial-population screen for hd_deflated_sharpe()'s V (#558 Gap G2) ──

#' Minimum trades/observations for a trial to enter a deflated-Sharpe trial
#' population (#558 Gap G2)
#'
#' \code{\link{hd_deflated_sharpe}}'s \code{var_sr} line estimates the
#' sampling variance of a Sharpe ratio from the SAME sample's skewness
#' (\code{m3}) and kurtosis (\code{m4}). Both sample moments are themselves
#' noisy estimators: the standard error of sample skewness is approximately
#' \eqn{\sqrt{6/n}} and of sample (excess) kurtosis approximately
#' \eqn{\sqrt{24/n}} (standard large-sample theory, e.g. Kendall & Stuart).
#' At \code{n = 10} -- \code{\link{hd_deflated_sharpe}}'s own \code{T_obs <
#' 10} computability floor, which exists only to avoid degenerate division,
#' not to certify reliability -- those standard errors are approximately
#' 0.77 and 1.55: the moments feeding \code{var_sr} are themselves almost
#' pure noise. At \code{n = 30} they fall to approximately 0.45 and 0.89 --
#' still wide, but the point at which this package's other asymptotic-normal
#' Sharpe machinery (\code{\link{hd_detection_power}}'s own normal-returns
#' simplification) is already treated as usable. \code{30} is also strictly
#' above the two ad hoc per-family gates already embedded in this package's
#' multiverse/specification-curve runners (R/plan_drif_v2.R's \code{n <
#' 12L} monthly floor, R/plan_avoid_worst_v2.R's \code{n < 60L} daily
#' floor) -- neither of those was designed to protect a shared trial
#' population VARIANCE estimate from one noisy contributor; they only
#' guarantee a Sharpe can be COMPUTED at all, not that it is stable enough
#' to inform every OTHER trial's multiple-testing hurdle. See
#' \code{backtest-robustness.md}'s "junk-variance trap" and issue #558.
#'
#' @noRd
HD_MIN_TRIAL_TRADES <- 30L

#' Screen a trial population for low-trade "junk" and compute its Sharpe
#' variance (V) for \code{\link{hd_deflated_sharpe}} (#558 Gap G2)
#'
#' Bailey, Borwein, Lopez de Prado & Zhu (2014)'s variance-aware hurdle
#' (implemented by \code{\link{hd_deflated_sharpe}}) is calibrated from the DISPERSION of a trial population's
#' Sharpe ratios. A trial that ran on too few trades or return observations
#' cannot have produced a reliable Sharpe estimate -- its noise inflates
#' that dispersion and therefore overstates (or understates, depending on
#' where it happens to land) the honest hurdle for every OTHER trial in the
#' same population. \code{backtest-robustness.md} names this the
#' "junk-variance trap" and requires screening the population BEFORE
#' computing V from it, not merely reporting the exclusion afterward. This
#' function is that screen.
#'
#' @param sharpe Numeric vector. One (annualised) Sharpe ratio per trial in
#'   the population -- e.g. a specification-curve/multiverse runner's
#'   \code{oos_sharpe} column, one row per parameter combination tried
#'   (\code{drif_multiverse}/\code{aw_multiverse}, R/plan_drif_v2.R /
#'   R/plan_avoid_worst_v2.R).
#' @param n_obs Numeric vector, the SAME length as \code{sharpe}. The number
#'   of trades or return observations underlying EACH trial's Sharpe (e.g.
#'   that runner's own \code{n_months}/\code{n_switches} column). Must be
#'   in whatever unit makes a value below \code{min_trades} mean "this
#'   trial did not do enough to trust its Sharpe" for that family --
#'   \code{hd_trial_sharpe_var()} itself is unit-agnostic.
#' @param min_trades Integer scalar > 0. Minimum trades/observations a
#'   trial must have to enter the population \code{V} is computed from.
#'   Default \code{HD_MIN_TRIAL_TRADES} (30) -- see that constant's roxygen
#'   (this file) for the derivation.
#'
#' @section Fewer than 2 survivors:
#' A variance needs at least 2 points. When fewer than 2 trials survive the
#' screen, \code{trial_sharpe_var} is \code{NA_real_} -- an explicit,
#' documented "cannot compute" result (fail-loud-not-null.md Required
#' Pattern 2), NOT a silent default back to \code{1}. A caller MUST decide
#' how to handle this (e.g. fall back to a documented default with its own
#' justification, or abort) before passing it on to
#' \code{\link{hd_deflated_sharpe}}, which itself rejects a non-finite
#' \code{trial_sharpe_var}.
#'
#' @return Named list:
#'   \describe{
#'     \item{trial_sharpe_var}{\code{var(sharpe[included])}, in the units of
#'       \code{sharpe} (annualised if \code{sharpe} is). It is NOT passed
#'       as-is to \code{\link{hd_deflated_sharpe}}: for annualised
#'       \code{sharpe}, divide by \code{ann_factor} and pass the result as
#'       \code{trial_sharpe_var_stat}; see that function's "Two conventions
#'       for V" section. \code{NA_real_} when fewer than 2 trials survive
#'       the screen (see Details).}
#'     \item{min_trades}{Echoed input floor.}
#'     \item{n_total}{Number of trials passed in (\code{length(sharpe)}).}
#'     \item{n_included}{Number of trials that survived the screen.}
#'     \item{n_excluded}{\code{n_total - n_included}.}
#'     \item{n_excluded_na}{Of the excluded trials, how many had a
#'       missing/non-finite \code{sharpe} or \code{n_obs}.}
#'     \item{n_excluded_min_trades}{Of the excluded trials, how many had
#'       valid (finite, non-NA) values but \code{n_obs < min_trades}.}
#'     \item{included}{Logical vector, length \code{n_total}: \code{TRUE}
#'       for every trial that survived the screen, in the SAME order as
#'       \code{sharpe}/\code{n_obs} -- use it to subset the caller's own
#'       trial table for further reporting.}
#'   }
#'
#' @references
#' Bailey, D. H., Borwein, J. M., Lopez de Prado, M., & Zhu, Q. J. (2014).
#' "Pseudo-Mathematics and Financial Charlatanism: The Effects of Backtest
#' Overfitting on Out-of-Sample Performance." \emph{Notices of the AMS},
#' 61(5), 458-471.
#'
#' @family falsification
#' @export
hd_trial_sharpe_var <- function(sharpe, n_obs, min_trades = HD_MIN_TRIAL_TRADES) {
  if (!is.numeric(sharpe) || !is.numeric(n_obs)) {
    cli::cli_abort(c(
      "x" = "{.arg sharpe} and {.arg n_obs} must both be numeric vectors.",
      "i" = "Got {.cls {class(sharpe)}} and {.cls {class(n_obs)}}."
    ))
  }
  if (length(sharpe) != length(n_obs)) {
    cli::cli_abort(c(
      "x" = "{.arg sharpe} and {.arg n_obs} must be the same length.",
      "i" = "Got length {length(sharpe)} and length {length(n_obs)}."
    ))
  }
  if (length(sharpe) == 0L) {
    cli::cli_abort(c(
      "x" = "{.arg sharpe} and {.arg n_obs} must have at least one trial.",
      "i" = "Got a zero-length vector."
    ))
  }
  if (!is.numeric(min_trades) || length(min_trades) != 1L || is.na(min_trades) ||
      !is.finite(min_trades) || min_trades <= 0) {
    cli::cli_abort(c(
      "x" = "{.arg min_trades} must be a single positive finite number.",
      "i" = "Got {.val {min_trades}}."
    ))
  }

  n_total <- length(sharpe)
  valid <- !is.na(sharpe) & !is.na(n_obs) & is.finite(sharpe) & is.finite(n_obs)
  passes_floor <- valid & n_obs >= min_trades
  n_excluded_na         <- sum(!valid)
  n_excluded_min_trades <- sum(valid & !passes_floor)
  n_included <- sum(passes_floor)
  n_excluded <- n_total - n_included

  if (n_excluded > 0L) {
    cli::cli_warn(c(
      "!" = paste0(
        "hd_trial_sharpe_var(): excluded ", n_excluded, " of ", n_total,
        " trial(s) from the population used to compute V (",
        n_excluded_na, " missing/non-finite, ", n_excluded_min_trades,
        " below min_trades = ", min_trades, ")."
      ),
      "i" = "See backtest-robustness.md's junk-variance trap (#558 Gap G2)."
    ))
  }

  trial_sharpe_var <- if (n_included >= 2L) {
    stats::var(sharpe[passes_floor])
  } else {
    NA_real_
  }

  list(
    trial_sharpe_var      = trial_sharpe_var,
    min_trades            = min_trades,
    n_total               = n_total,
    n_included            = n_included,
    n_excluded            = n_excluded,
    n_excluded_na         = n_excluded_na,
    n_excluded_min_trades = n_excluded_min_trades,
    included              = passes_floor
  )
}


# ── 13b. Harvey-Liu Sharpe haircut (multiple-testing p-value correction) ────

#' Harvey-Liu multiple-testing "haircut" for a reported Sharpe ratio
#'
#' Adjusts a single reported Sharpe ratio for the number of strategies tested
#' (\code{n_tests}) and their average pairwise correlation (\code{rho}), using
#' one of three named family-wise/false-discovery corrections from the
#' multiple-testing literature that Harvey & Liu (2014) apply to trading
#' strategies: Bonferroni, Holm (step-down FWER), and Benjamini-Hochberg-
#' Yekutieli ("BHY", false-discovery rate under general dependence).
#'
#' @section Relationship to deflated Sharpe and K_eff (#490 Gap 1):
#' This repo already guards against multiple testing via
#' \code{\link{hd_deflated_sharpe}} (Lopez de Prado's Deflated Sharpe Ratio,
#' DSR) parameterised by \code{K_trials} = \code{\link{hd_strat_keff_vertox}}
#' (Vertox \code{K_eff}, a correlation-aware effective-strategy count derived
#' from the full pairwise correlation matrix). \code{hd_sharpe_haircut()} is a
#' second, independent view of the same underlying question -- "how much of
#' this Sharpe ratio survives once I account for how many things I tried?" --
#' built on different machinery:
#' \describe{
#'   \item{DSR (\code{hd_deflated_sharpe})}{Tests H0: true Sharpe <= the
#'     expected maximum Sharpe among \code{K_trials} noise trials, using an
#'     extreme-value-theory approximation to that expected maximum and the
#'     sampling variance of the Sharpe estimator (Lo, 2002). Non-normality
#'     (skew/kurtosis) enters directly.}
#'   \item{Haircut (\code{hd_sharpe_haircut})}{Converts the reported Sharpe to
#'     a two-sided normal p-value, then applies a NAMED multiple-testing
#'     correction (Bonferroni / Holm / BHY) via \code{\link[stats]{p.adjust}}
#'     to that p-value, and reports the Sharpe ratio that would have produced
#'     the corrected p-value on its own. It answers "which of the standard,
#'     citable correction procedures does this Sharpe survive, and by how
#'     much is it haircut under each?" -- a complementary, more
#'     conservative-by-name-recognition check next to the DSR figure.}
#' }
#' The two are expected to broadly agree in DIRECTION (more effective tests
#' -> bigger haircut) but not in MAGNITUDE (different tail approximations,
#' different treatment of correlation) -- reporting them side by side, per
#' #490 Gap 1, is itself the point: a strategy whose edge only survives one
#' of the two methods is exactly the case worth flagging to a reader.
#'
#' \code{K_eff} enters this function through \code{n_tests}: pass the SAME
#' correlation-aware effective count already used for DSR (e.g.
#' \code{k_eff_leaderboard} in \code{R/plan_leaderboard.R}) as \code{n_tests},
#' and \code{rho = 0} -- the correlation adjustment has already been folded
#' into \code{n_tests} by \code{\link{hd_strat_keff_vertox}}, so applying it a
#' second time via \code{rho} would double-count it. \code{rho} remains
#' meaningful for a caller supplying a RAW (not correlation-adjusted) test
#' count -- see Details.
#'
#' @details
#' Given the annualised \code{sharpe} and its sample size \code{T_obs}, the
#' per-period Sharpe is reconstructed as \code{sharpe / sqrt(ann_factor)} and
#' converted to a t-statistic \code{t = sharpe/sqrt(ann_factor) *
#' sqrt(T_obs)}. A two-sided normal p-value is computed for H0: true Sharpe ==
#' 0 (two-sided, not one-sided, matching the Harvey-Liu/Harvey-Liu-Zhu
#' convention that a "significant" factor could show up as either a long or a
#' short signal -- their well-known "two-sigma is not enough" result is
#' precisely this two-sided threshold moving from ~2.0 to ~3.0 once multiple
#' testing is corrected for).
#'
#' \code{n_tests} and \code{rho} are combined into an effective number of
#' independent tests using the equicorrelated-family approximation
#' \eqn{M_{eff} = n_{tests} / (1 + (n_{tests} - 1) \cdot \rho)} (\code{rho =
#' 0} gives \eqn{M_{eff} = n_{tests}}, fully independent; \code{rho -> 1}
#' gives \eqn{M_{eff} -> 1}, fully redundant). \code{max(1, round(M_eff))} --
#' matching the \code{round(k_eff)} convention already used for
#' \code{K_trials} in \code{\link{hd_deflated_sharpe}} callers -- is then
#' passed as \code{n} to \code{\link[stats]{p.adjust}} with the single
#' original p-value, which -- because a length-1 \code{p} is algebraically the
#' rank-1 (most significant) case for all three of \code{p.adjust}'s
#' \code{"bonferroni"}, \code{"holm"} and \code{"BY"} methods -- reproduces
#' the textbook formulas exactly:
#' \describe{
#'   \item{bonferroni}{\eqn{p_{adj} = \min(1, M_{eff} \cdot p)}.}
#'   \item{holm}{Identical to Bonferroni for a single (rank-1) p-value; Holm's
#'     extra power over Bonferroni only shows up across a full vector of
#'     hypotheses, which this scalar-summary function does not have access
#'     to.}
#'   \item{bhy}{Mapped to \code{p.adjust(method = "BY")} (Benjamini &
#'     Yekutieli, 2001) -- controls the false discovery rate under arbitrary
#'     (including positive) dependence, at the cost of an extra harmonic-sum
#'     factor \eqn{H_{M_{eff}} = \sum_{i=1}^{M_{eff}} 1/i}, making it MORE
#'     conservative than Bonferroni/Holm for \eqn{M_{eff} > 1}. This is the
#'     "BHY" of Harvey & Liu (2014) and the article this issue cites.}
#' }
#'
#' The \strong{haircut Sharpe} is then the Sharpe ratio whose OWN naive
#' (single-test, \code{n_tests = 1}) p-value equals the multiple-testing-
#' adjusted \code{p_value_adj} -- i.e. inverting the two-sided normal test in
#' the other direction: \code{t_adj <- qnorm(1 - p_value_adj / 2) *
#' sign(t)}, then rescaling back to an annualised Sharpe. This is directly
#' analogous to \code{hd_deflated_sharpe()}'s \code{haircut_pct}: "how much of
#' the reported edge would a reader be left with, if only the corrected
#' significance level were honoured."
#'
#' @param sharpe Numeric scalar. The annualised Sharpe ratio to haircut
#'   (e.g. \code{naive_sharpe} from \code{\link{hd_deflated_sharpe}}).
#' @param n_tests Numeric scalar >= 1. Number of tests in the family. May be
#'   the RAW count of strategies tried, or an already correlation-adjusted
#'   effective count (e.g. \code{k_eff_leaderboard}) -- see
#'   "Relationship to deflated Sharpe and K_eff" above for which to use with
#'   \code{rho}. Need not be an integer (rounded to nearest internally via
#'   \code{round()} after the \code{rho} adjustment, like the \code{K_trials}
#'   convention of its callers; see issue #1224 for the open rounding
#'   decision).
#' @param rho Numeric scalar in \verb{[0, 1)}. Average pairwise correlation
#'   among the \code{n_tests} trials, used to shrink \code{n_tests} to an
#'   effective count \code{M_eff}. Pass \code{0} when \code{n_tests} is
#'   already correlation-adjusted (see above).
#' @param T_obs Numeric scalar >= 2. Number of return observations underlying
#'   \code{sharpe} (used to reconstruct the per-period t-statistic).
#' @param ann_factor Integer. Annualisation factor (252 for daily, 12 for
#'   monthly). Default 252, matching \code{\link{hd_deflated_sharpe}}.
#' @param method One of \code{"bonferroni"}, \code{"holm"}, \code{"bhy"}.
#'
#' @return Named list:
#'   \describe{
#'     \item{haircut_sharpe}{Multiple-testing-adjusted Sharpe ratio
#'       (annualised, same sign as \code{sharpe}).}
#'     \item{haircut_pct}{Percentage reduction from \code{sharpe} to
#'       \code{haircut_sharpe} (\code{NA} when \code{sharpe} is
#'       approximately zero, matching \code{hd_deflated_sharpe}'s
#'       convention).}
#'     \item{p_value}{Naive (single-test) two-sided p-value.}
#'     \item{p_value_adj}{Multiple-testing-adjusted p-value.}
#'     \item{M_eff}{Effective number of tests after the \code{rho}
#'       adjustment.}
#'     \item{n_tests}{Echoed input.}
#'     \item{rho}{Echoed input.}
#'     \item{method}{Echoed input.}
#'     \item{T_obs}{Echoed input.}
#'   }
#'
#' @references
#' Harvey, C. R., & Liu, Y. (2014). "Evaluating Trading Strategies."
#' \emph{The Journal of Portfolio Management}, 40(5), 108-118.
#'
#' Harvey, C. R., Liu, Y., & Zhu, H. (2016). "...and the Cross-Section of
#' Expected Returns." \emph{The Review of Financial Studies}, 29(1), 5-68.
#'
#' Benjamini, Y., & Yekutieli, D. (2001). "The Control of the False Discovery
#' Rate in Multiple Testing under Dependency." \emph{The Annals of
#' Statistics}, 29(4), 1165-1188.
#'
#' Holm, S. (1979). "A Simple Sequentially Rejective Multiple Test
#' Procedure." \emph{Scandinavian Journal of Statistics}, 6(2), 65-70.
#'
#' @family falsification
#' @export
hd_sharpe_haircut <- function(sharpe, n_tests, rho, T_obs, ann_factor = 252L,
                                method = c("bonferroni", "holm", "bhy")) {
  method <- match.arg(method)

  if (!is.numeric(sharpe) || length(sharpe) != 1L || is.na(sharpe) ||
      !is.finite(sharpe)) {
    cli::cli_abort(c(
      "x" = "{.arg sharpe} must be a single finite numeric value.",
      "i" = "Got {.val {sharpe}}."
    ))
  }
  if (!is.numeric(n_tests) || length(n_tests) != 1L || is.na(n_tests) ||
      !is.finite(n_tests) || n_tests < 1) {
    cli::cli_abort(c(
      "x" = "{.arg n_tests} must be a single finite number >= 1.",
      "i" = "Got {.val {n_tests}}.",
      "i" = paste(
        "Typically the leaderboard-wide effective strategy count",
        "(k_eff_leaderboard); see {.fn hd_strat_keff_vertox}."
      )
    ))
  }
  if (!is.numeric(rho) || length(rho) != 1L || is.na(rho) ||
      !is.finite(rho) || rho < 0 || rho >= 1) {
    cli::cli_abort(c(
      "x" = "{.arg rho} must be a single finite number in [0, 1).",
      "i" = "Got {.val {rho}}.",
      "i" = paste(
        "It is the average pairwise correlation among the {.arg n_tests}",
        "tested strategies; pass 0 when {.arg n_tests} is already",
        "correlation-adjusted (see {.fn hd_sharpe_haircut} Details)."
      )
    ))
  }
  if (!is.numeric(T_obs) || length(T_obs) != 1L || is.na(T_obs) ||
      !is.finite(T_obs) || T_obs < 2) {
    cli::cli_abort(c(
      "x" = "{.arg T_obs} must be a single finite number >= 2.",
      "i" = "Got {.val {T_obs}}.",
      "i" = "It is the number of return observations underlying {.arg sharpe}."
    ))
  }
  if (!is.numeric(ann_factor) || length(ann_factor) != 1L ||
      is.na(ann_factor) || !is.finite(ann_factor) || ann_factor <= 0) {
    cli::cli_abort(c(
      "x" = "{.arg ann_factor} must be a single positive finite number.",
      "i" = "Got {.val {ann_factor}}."
    ))
  }

  # Reconstruct the per-period t-statistic implied by the annualised Sharpe
  # (inverse of hd_deflated_sharpe()'s naive_sr <- sr * sqrt(ann_factor)):
  sr_period <- sharpe / sqrt(ann_factor)
  t_orig <- sr_period * sqrt(T_obs)

  # Two-sided p-value under H0: true Sharpe == 0 (normal approximation).
  p_orig <- 2 * stats::pnorm(-abs(t_orig))

  # Effective number of independent tests from the average pairwise
  # correlation rho among the n_tests trial population:
  #   M_eff = n_tests / (1 + (n_tests - 1) * rho)
  M_eff <- n_tests / (1 + (n_tests - 1) * rho)
  M_eff <- max(1, M_eff)

  adjust_method <- switch(method,
    bonferroni = "bonferroni",
    holm       = "holm",
    bhy        = "BY"
  )
  p_adj <- stats::p.adjust(p_orig, method = adjust_method, n = max(1, round(M_eff)))
  p_adj <- min(p_adj, 1)

  # Haircut Sharpe: the Sharpe ratio whose OWN naive (single-test) p-value
  # equals the multiple-testing-adjusted p-value p_adj.
  t_adj <- if (p_adj >= 1) 0 else stats::qnorm(1 - p_adj / 2) * sign(t_orig)
  sr_period_adj <- t_adj / sqrt(T_obs)
  haircut_sharpe <- sr_period_adj * sqrt(ann_factor)

  haircut_pct <- if (abs(sharpe) > 0.001) {
    (1 - haircut_sharpe / sharpe) * 100
  } else {
    NA_real_
  }

  list(
    haircut_sharpe = haircut_sharpe,
    haircut_pct    = haircut_pct,
    p_value        = p_orig,
    p_value_adj    = p_adj,
    M_eff          = M_eff,
    n_tests        = n_tests,
    rho            = rho,
    method         = method,
    T_obs          = T_obs
  )
}


# ── 14. Signal-null rank (generalised placebo test, #718) ────────────────────

#' Rank a strategy's real metric within a distribution of signal-null metrics
#'
#' Generic statistical layer for signal-null falsification tests (#718,
#' generalising the strategy-specific placebo test that previously existed
#' only for \code{mom_prepeak} -- see \code{.mom_prepeak_random_peak_signal()}
#' in \code{R/plan_mom_prepeak_gauntlet.R}, the reference implementation).
#'
#' A DATA null (\code{hd_null_env_*} in this file) asks whether performance is
#' distinguishable from the same strategy run on a synthetic series with no
#' edge. A SIGNAL null asks a narrower, complementary question: on REAL data,
#' holding every other piece of machinery fixed (costs, sizing, execution),
#' is performance distinguishable from the same machinery with the claimed
#' edge-carrying signal corrupted or randomised? A strategy can pass every
#' data null while harvesting a structural property of real markets rather
#' than its stated signal -- the signal null is designed to catch that case.
#'
#' This function performs only the comparison: given the real strategy's
#' metric and a vector of the same metric computed on N signal-corrupted
#' variants, it returns a rank statistic ("k of N corrupted variants beat the
#' real strategy"), mirroring Heger (2026)'s "0 of 80" construction without
#' any distributional assumption. HOW to corrupt a given strategy's signal is
#' declared per strategy -- see \code{.mom_prepeak_random_peak_signal()}
#' (mom_prepeak), \code{olmar_backtest(signal_null = TRUE)} (OLMAR-1,
#' cross-sectional shuffle of the predicted price relative), and
#' \code{.mf_signal_null_signs()} (managed futures, random trend sign) --
#' and is intentionally NOT automated here.
#'
#' @param actual_metric Numeric scalar. The real strategy's metric (e.g.
#'   annualised Sharpe) computed with its real, uncorrupted signal.
#' @param null_metrics Numeric vector. The same metric computed on each of
#'   N signal-corrupted variants. May contain `NA` (e.g. a variant with too
#'   few observations to compute a Sharpe); these are excluded before
#'   ranking. Length 1 is a valid degenerate case (a single corrupted
#'   replicate, as the pre-#718 mom_prepeak test used).
#' @param dominance_threshold Numeric scalar in `[0, 1]`. Fraction of valid
#'   null variants that must perform at least as well as `actual_metric` for
#'   `null_dominates` to be `TRUE`. Default `0.5` (a majority).
#'
#' @return Named list:
#'   \describe{
#'     \item{actual_metric}{The input `actual_metric`, unchanged.}
#'     \item{n_beat}{Count of valid null variants with metric `>= actual_metric`.
#'       `NA_integer_` when indeterminate (see below).}
#'     \item{n_valid}{Count of null variants with a non-`NA` metric.}
#'     \item{n_total}{`length(null_metrics)`, including any `NA`s.}
#'     \item{rank_pct}{`n_beat / n_valid`. `NA_real_` when indeterminate.}
#'     \item{null_dominates}{Logical: is `rank_pct >= dominance_threshold`?
#'       `NA` -- never coerced to `FALSE` -- when `actual_metric` is `NA` or
#'       `n_valid == 0`, per \code{checks-must-distinguish-unknown}: an
#'       unmeasurable verdict must not look like a passing one.}
#'   }
#'
#' @family falsification
#' @export
hd_signal_null_rank <- function(actual_metric, null_metrics,
                                 dominance_threshold = 0.5) {
  if (!is.numeric(actual_metric) || length(actual_metric) != 1L) {
    cli::cli_abort(c(
      "x" = "{.arg actual_metric} must be a numeric scalar.",
      "i" = "Got {.cls {class(actual_metric)}} of length {length(actual_metric)}."
    ))
  }
  if (!is.numeric(null_metrics)) {
    cli::cli_abort(c(
      "x" = "{.arg null_metrics} must be a numeric vector.",
      "i" = "Got {.cls {class(null_metrics)}}."
    ))
  }
  if (!is.numeric(dominance_threshold) || length(dominance_threshold) != 1L ||
      is.na(dominance_threshold) ||
      dominance_threshold < 0 || dominance_threshold > 1) {
    cli::cli_abort(c(
      "x" = "{.arg dominance_threshold} must be a single numeric in [0, 1].",
      "i" = "Got {.val {dominance_threshold}}."
    ))
  }

  n_total <- length(null_metrics)
  valid   <- null_metrics[!is.na(null_metrics)]
  n_valid <- length(valid)

  if (is.na(actual_metric) || n_valid == 0L) {
    return(list(
      actual_metric  = actual_metric,
      n_beat         = NA_integer_,
      n_valid        = n_valid,
      n_total        = n_total,
      rank_pct       = NA_real_,
      null_dominates = NA
    ))
  }

  n_beat   <- sum(valid >= actual_metric)
  rank_pct <- n_beat / n_valid

  list(
    actual_metric  = actual_metric,
    n_beat         = n_beat,
    n_valid        = n_valid,
    n_total        = n_total,
    rank_pct       = rank_pct,
    null_dominates = rank_pct >= dominance_threshold
  )
}
