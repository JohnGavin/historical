# CMR cost sensitivity (#1105, part A): is CMR's negative leaderboard result a statement
# about its edge, or about the leaderboard's cost model?
#
# CMR (commodity mean reversion, the pre-OOS chosen lookback) earns Watch. Its leaderboard
# net CAGR is negative while its own-cost series is positive, and the plan's T2 allowance
# (R/plan_managed_futures.R, T0) is undefined for it (no pre-registered E, r_leg, w_leg).
# This target reports the same gross series on four cost bases and the cost at which its
# net CAGR is zero, so the reader sees how much of the sign is the cost basis.
#
# Nothing of the cost formula is re-implemented here: the leaderboard's own functions
# (.strategy_turnover_cost_basis(), .period_cost(), .calc_cost_metrics() in
# R/plan_leaderboard.R) produce every cost, and the target ABORTS unless the leaderboard
# basis reproduces the leaderboard's own CMR net_cagr (the calibration).
#
# The four bases (all on the leaderboard's monthly GROSS series, strat_returns_gross_wide):
#   own_cost           the series CMR itself deducts, 20 bps a trade (strat_returns_wide)
#   leaderboard        turnover x 0.5% x 4 legs-multiplier + 3% a year borrow, on the
#                      hand-typed turnover the leaderboard uses for CMR
#   leaderboard_no_borrow   the same without the borrow term (a futures book borrows no stock)
#   measured_no_borrow      the MEASURED turnover (strategy_realised_turnover) with no borrow
#                      term. That turnover understates (exits are not counted, #567 A2), so
#                      this basis is a lower bound on cost.

#' Net CAGR of CMR on four cost bases, and the break-even cost
#'
#' @param gross Numeric: CMR's monthly gross returns (`strat_returns_gross_wide$cmr`).
#' @param net Numeric: CMR's monthly own-cost returns (`strat_returns_wide$cmr`).
#' @param strategy_names_tbl The `strategy_names` target.
#' @param realised_tbl The `strategy_realised_turnover` target.
#' @param leaderboard_net_cagr The leaderboard's CMR Full Period `net_cagr`: the calibration.
#' @param code The strategy's `code_name`.
#' @param tol Largest allowed gap to the calibration.
#' @return Tibble, one row per basis: basis, label, cost_monthly, cost_turnover,
#'   borrow_included, net_cagr, n_months, and a `breakeven` row (the monthly cost at which
#'   net CAGR is zero; NA with a reason when the gross CAGR is not positive).
#' @noRd
.cmr_cost_sensitivity <- function(gross, net, strategy_names_tbl, realised_tbl,
                                  leaderboard_net_cagr, code = "cmr", tol = 1e-9) {
  if (!is.numeric(leaderboard_net_cagr) || length(leaderboard_net_cagr) != 1L ||
      !is.finite(leaderboard_net_cagr)) {
    cli::cli_abort(c(
      "x" = "{.arg leaderboard_net_cagr} must be one finite number (the leaderboard's CMR net_cagr).",
      "i" = "The calibration cannot be checked without it."
    ))
  }
  cb <- .strategy_turnover_cost_basis(strategy_names_tbl, realised_tbl)
  b  <- cb[cb$code_name == code, , drop = FALSE]
  sn <- strategy_names_tbl[strategy_names_tbl$code_name == code, , drop = FALSE]
  rt <- realised_tbl[realised_tbl$code_name == code, , drop = FALSE]
  if (nrow(b) != 1L || nrow(sn) != 1L || nrow(rt) != 1L) {
    cli::cli_abort(c("x" = "Need exactly one {.val {code}} row in each of the three tables.",
                     "i" = "cost basis {nrow(b)}, strategy_names {nrow(sn)}, realised turnover {nrow(rt)}."))
  }
  if (!identical(b$cost_basis, "leaderboard")) {
    cli::cli_abort(c("x" = "{.val {code}} is not charged the leaderboard cost ({.val {b$cost_basis}})."))
  }
  if (is.na(rt$turnover_realised)) {
    cli::cli_abort(c("x" = "{.val {code}} has no measured turnover: {.val {rt$na_reason}}.",
                     "i" = "The measured basis needs one."))
  }

  net_cagr <- function(cost) .calc_cost_metrics(gross, cost_per_month = cost)$net_cagr
  n_months <- sum(!is.na(gross))
  d <- as.character(sn$directionality)
  cost_lb        <- b$monthly_cost
  cost_lb_nb     <- .period_cost(b$turnover, d, borrow_rate_annual = 0)
  cost_meas_nb   <- .period_cost(rt$turnover_realised, d, borrow_rate_annual = 0)

  lb_cagr <- net_cagr(cost_lb)
  if (abs(lb_cagr - leaderboard_net_cagr) > tol) {
    cli::cli_abort(c(
      "x" = "Calibration failed: the leaderboard basis gives {lb_cagr}, the leaderboard shows {leaderboard_net_cagr}.",
      "i" = "The gross series or the cost basis differs from the leaderboard's; nothing is reported (#1105)."
    ))
  }

  g0 <- net_cagr(0)
  breakeven <- NA_real_
  be_note <- NA_character_
  if (!is.finite(g0) || g0 <= 0) {
    be_note <- "gross CAGR is not positive: no cost makes it break even"
  } else {
    hi <- 0.01
    while (net_cagr(hi) > 0 && hi < 1) hi <- hi * 2
    if (net_cagr(hi) > 0) {
      be_note <- "net CAGR stays positive up to a 100% monthly cost"
    } else {
      breakeven <- stats::uniroot(net_cagr, c(0, hi), tol = 1e-12)$root
    }
  }

  tibble::tibble(
    basis = c("own_cost", "leaderboard", "leaderboard_no_borrow", "measured_no_borrow", "breakeven"),
    label = c("CMR's own cost (20 bps a trade)",
              "Leaderboard cost (hand-typed turnover, with the 3% borrow term)",
              "Leaderboard cost without the borrow term",
              "Measured turnover x 0.5% x 4, no borrow term (turnover understated)",
              "Break-even monthly cost"),
    cost_monthly = c(NA_real_, cost_lb, cost_lb_nb, cost_meas_nb, breakeven),
    cost_turnover = c(NA_real_, b$turnover, b$turnover, rt$turnover_realised, NA_real_),
    borrow_included = c(NA, TRUE, FALSE, FALSE, NA),
    net_cagr = c(.calc_cost_metrics(net, cost_per_month = 0)$net_cagr, lb_cagr,
                 net_cagr(cost_lb_nb), net_cagr(cost_meas_nb),
                 if (is.na(breakeven)) NA_real_ else net_cagr(breakeven)),
    n_months = n_months,
    note = c(NA_character_, NA_character_, NA_character_, NA_character_, be_note)
  )
}

plan_cmr_cost_sensitivity <- function() {
  list(
    targets::tar_target(cmr_cost_sensitivity, {
      lb <- leaderboard[leaderboard$strategy == "CMR" & leaderboard$period == "Full Period", ]
      if (nrow(lb) != 1L) {
        cli::cli_abort(c("x" = "The leaderboard has {nrow(lb)} CMR Full Period row{?s}; need exactly one."))
      }
      .cmr_cost_sensitivity(
        gross = strat_returns_gross_wide[["cmr"]],
        net = strat_returns_wide[["cmr"]],
        strategy_names_tbl = strategy_names,
        realised_tbl = strategy_realised_turnover,
        leaderboard_net_cagr = lb$net_cagr
      )
    })
  )
}
