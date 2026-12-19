# Monthly alignment and the effective-number-of-tests input for the
# falsification page (Refs #1198 item 2, #1187).
#
# Needs `align_period()` from R/utils_align.R (sourced first) and
# `hd_keff_frob()` / `hd_strat_keff_vertox()` from the historicaldata package.

#' Put several return series on one monthly grid over one common window
#'
#' Three of the six falsification strategies report daily returns and three
#' report monthly returns. A join on date pairs each monthly return with the one
#' daily return on the same date, which is not a like-for-like correlation. This
#' compounds every series to calendar months with [align_period()] and keeps only
#' months in which every series has a value, so each pair is correlated over the
#' same months.
#'
#' @param series Named list of tibbles with columns `date` and `strategy_ret`.
#' @param label Name of the calling target, used in the error message.
#' @param min_months Minimum complete months required.
#' @return List with `mat` (numeric matrix, one row per complete month, one
#'   column per name in `series`) and `dates` (the month anchor dates).
#' @noRd
fals_align_monthly <- function(series, label, min_months = 24L) {
  aligned <- align_period(
    series    = series,
    to_period = "month",
    anchor    = "end_bizday",
    method    = "compound",
    value_col = "strategy_ret",
    min_obs   = 1L
  )

  strategies <- names(series)
  mat <- as.matrix(aligned[, strategies])
  keep <- stats::complete.cases(mat)
  mat <- mat[keep, , drop = FALSE]
  dates <- aligned$date[keep]

  if (nrow(mat) < min_months) {
    cli::cli_abort(c(
      "x" = "{label}: only {nrow(mat)} aligned monthly observations.",
      "i" = "Need >= {min_months}. Check input series ranges and {.fn align_period} configuration."
    ))
  }

  list(mat = mat, dates = dates)
}

#' Effective number of tests for the falsification strategies
#'
#' Correlation of monthly returns over the common window (see
#' [fals_align_monthly()]), then the concentration measure `K_eff_frob` and the
#' simulated count `K_eff_strat`. The count is approximate: the correlation of
#' monthly returns stands in for the correlation of test statistics that are
#' each computed on their own sample.
#'
#' @param series Named list of tibbles with columns `date` and `strategy_ret`.
#' @return The list from `hd_keff_frob()` plus `K_eff_strat`, `n_obs`, `period`,
#'   `date_start` and `date_end`.
#' @noRd
fals_keff_compute <- function(series) {
  aligned <- fals_align_monthly(series, label = "fals_keff")

  # K_eff_frob is a concentration measure; the number of tests is the
  # simulated K_eff_strat (#1187).
  out <- hd_keff_frob(aligned$mat)
  out$K_eff_strat <- hd_strat_keff_vertox(out$sigma, n_sim = 20000L, seed = 160L)
  out$n_obs      <- nrow(aligned$mat)
  out$period     <- "month"
  out$date_start <- min(aligned$dates)
  out$date_end   <- max(aligned$dates)
  out
}
