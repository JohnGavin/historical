# Research harness, part 1 (#1270): the report of one study run. Markdown and CSV only; no
# page is published. Every number here is computed from the run, none is typed.
#
# Per trial and arm (strategy, benchmark), for Testing, Holdout and the whole window: net
# return, volatility, Sharpe, HAC Sharpe, max drawdown, turnover, n. Per trial: the paired
# Sharpe difference against its benchmark. For the primary trial: calendar years, the
# plateau check over the look-back values, power, and the deflated Sharpe.
#
# Source R/glossary.R, R/plan_partitions.R and R/hl_cob_inputs.R before this file.

# Days a year: the venue trades every day.
.HX_ANN <- 365L

#' Partition label of each date (Training, Testing or Holdout); a date in Validation aborts
#' @noRd
hx_partition_label <- function(dates, parts = bt_partition_dates()$equity) {
  dates <- as.Date(dates)
  lab <- ifelse(dates <= parts$train_end, "Training",
         ifelse(dates <= parts$test_end, "Testing",
         ifelse(dates <= parts$holdout_end, "Holdout", "Validation")))
  if (any(lab == "Validation")) {
    cli::cli_abort(c("x" = "{sum(lab == 'Validation')} date{?s} fall in the sealed Validation partition.",
                     "i" = "The harness never reads or reports them."))
  }
  lab
}

#' Metrics of one daily net-return series
#' @param ret Daily net returns (simple).
#' @param turnover Daily sum of |change in weight| (or NA).
#' @return One-row tibble: n, total_return, cagr, vol, sharpe, sharpe_hac, max_dd,
#'   turnover_annual. Fewer than 10 days: only n.
#' @noRd
hx_metrics <- function(ret, turnover = rep(NA_real_, length(ret)), ann = .HX_ANN) {
  n <- length(ret)
  out <- tibble::tibble(n = n, total_return = NA_real_, cagr = NA_real_, vol = NA_real_,
                        sharpe = NA_real_, sharpe_hac = NA_real_, max_dd = NA_real_,
                        turnover_annual = NA_real_)
  if (n < 10L) return(out)
  eq <- cumprod(1 + ret)
  years <- n / ann
  s <- stats::sd(ret)
  out$total_return <- eq[n] - 1
  out$cagr <- if (eq[n] > 0) eq[n]^(1 / years) - 1 else NA_real_
  out$vol <- s * sqrt(ann)
  if (s > 0) {
    out$sharpe <- mean(ret) / s * sqrt(ann)
    out$sharpe_hac <- hd_hac_tstat(ret)$t_stat * sqrt(ann / n)
  }
  path <- c(1, eq)
  out$max_dd <- min(path / cummax(path) - 1)
  out$turnover_annual <- sum(turnover) / years
  out
}

#' The study's decision, from the primary trial only
#'
#' One quantity: the paired net Sharpe difference (strategy minus benchmark).
#' supported = interval lower bound above 0 AND plateau verdict "plateau" ("indeterminate"
#' is not a plateau); refuted = interval upper bound below 0; otherwise
#' inconclusive-underpowered. An interval that could not be computed gives status NA.
#' @param paired One row from the paired table (diff, ci_lo, ci_hi, reason).
#' @param plateau Result of hd_param_neighbourhood().
#' @return List: status (NA when undecidable) and reason (one line).
#' @noRd
hx_decide <- function(paired, plateau, level = inference_params_list()$ci_level) {
  if (is.na(paired$ci_lo) || is.na(paired$ci_hi)) {
    return(list(status = NA_character_,
                reason = paste0("the interval could not be computed: ", paired$reason)))
  }
  status <- if (paired$ci_lo > 0 && identical(plateau$verdict, "plateau")) {
    "supported"
  } else if (paired$ci_hi < 0) {
    "refuted"
  } else {
    "inconclusive-underpowered"
  }
  list(status = status, reason = sprintf(
    "paired net Sharpe difference %.3f, %g%% interval [%.3f, %.3f]; plateau verdict %s (%s)",
    paired$diff, 100 * level, paired$ci_lo, paired$ci_hi, plateau$verdict, plateau$reason))
}

#' The report of one run
#'
#' @param study,trials As read and expanded.
#' @param run From [hx_run_study()].
#' @param panel From [hx_build_panel()].
#' @param ip Inference parameters (interval level, draws, seed): [inference_params_list()].
#' @param code_version 40-character commit hash of the code, from [hx_code_version()]; it is
#'   shown in the report and kept in the log rows, and is not part of any trial id or hash.
#' @return List: metrics (long), paired, years, plateau (table), plateau_check, power, dsr,
#'   decision, log_metrics (one row per trial, whole window), facts, primary_id, code_version.
#' @noRd
hx_report <- function(study, trials, run, panel, ip = inference_params_list(),
                      code_version = hx_code_version()) {
  .hx_check_code_version(code_version)
  dates <- run$dates
  part <- hx_partition_label(dates)
  slices <- list(Testing = part == "Testing", Holdout = part == "Holdout",
                 `Whole window` = rep(TRUE, length(dates)))
  K <- nrow(trials)
  rows <- list(); paired <- list()
  for (i in seq_len(K)) {
    id <- trials$trial_id[i]
    arms <- list(strategy = run$strategy[[id]]$daily,
                 benchmark = run$benchmark[[run$bench_key[i]]]$daily)
    for (arm in names(arms)) {
      for (p in names(slices)) {
        sel <- slices[[p]]
        rows[[length(rows) + 1L]] <- dplyr::bind_cols(
          tibble::tibble(trial_id = id, arm = arm, partition = p),
          hx_metrics(arms[[arm]]$net[sel], arms[[arm]]$turnover[sel]))
      }
    }
    pd <- hd_paired_sharpe_diff(arms$strategy$net, arms$benchmark$net,
                                periods_per_year = .HX_ANN,
                                block_size = as.integer(study$block_length),
                                n_draws = ip$n_draws, min_n = ip$min_n,
                                seed = ip$seed, conf = ip$ci_level)
    paired[[i]] <- dplyr::bind_cols(tibble::tibble(trial_id = id), pd)
  }
  metrics <- dplyr::bind_rows(rows)
  paired <- dplyr::bind_rows(paired)

  pid <- hx_primary_id(study, trials)
  pidx <- match(pid, trials$trial_id)
  prim <- trials$settings[[pidx]]
  # plateau: the net Sharpe of the strategy over the look-back values, other settings as primary
  same <- trials$horizon == prim$horizon & trials$cost == prim$cost & trials$delay == prim$delay
  pl <- trials[same, , drop = FALSE]
  pl <- pl[order(pl$lookback), , drop = FALSE]
  pl_sharpe <- vapply(pl$trial_id, function(id) {
    metrics$sharpe[metrics$trial_id == id & metrics$arm == "strategy" &
                     metrics$partition == "Whole window"]
  }, numeric(1))
  plateau <- tibble::tibble(lookback = pl$lookback, net_sharpe = unname(pl_sharpe))
  plateau_check <- hd_param_neighbourhood(plateau$lookback, plateau$net_sharpe,
                                          centre = prim$lookback)

  pstrat <- run$strategy[[pid]]$daily
  pbench <- run$benchmark[[run$bench_key[pidx]]]$daily
  yr <- format(dates, "%Y")
  years <- dplyr::bind_rows(lapply(unique(yr), function(y) {
    sel <- yr == y
    dplyr::bind_rows(
      dplyr::bind_cols(tibble::tibble(year = y, arm = "strategy"),
                       hx_metrics(pstrat$net[sel], pstrat$turnover[sel])),
      dplyr::bind_cols(tibble::tibble(year = y, arm = "benchmark"),
                       hx_metrics(pbench$net[sel], pbench$turnover[sel])))
  }))
  power <- hd_detection_power(study$expected_effect, n_obs = length(dates),
                              ann_factor = .HX_ANN, alpha = ip$alpha,
                              target_power = ip$target_power,
                              n_tests = K, correction = "bonferroni")
  dsr <- hd_deflated_sharpe(pstrat$net, K_trials = K, ann_factor = .HX_ANN)
  decision <- hx_decide(paired[paired$trial_id == pid, ], plateau_check, ip$ci_level)

  whole <- metrics[metrics$arm == "strategy" & metrics$partition == "Whole window", ]
  log_metrics <- dplyr::left_join(
    tibble::tibble(trial_id = whole$trial_id,
                   partition = if (all(part == "Holdout")) "Holdout" else "Full Period",
                   n_obs = whole$n, cagr = whole$cagr, sharpe_hac = whole$sharpe_hac,
                   max_dd = whole$max_dd, turnover_annual = whole$turnover_annual,
                   sharpe_net = whole$sharpe),
    dplyr::rename_with(paired, ~ paste0("paired_", .x), -trial_id), by = "trial_id")
  facts <- list(
    n_trials = K, n_days = length(dates), window = c(format(min(dates)), format(max(dates))),
    n_eligible = panel$n_eligible,
    months_below_3 = sum(panel$n_eligible < 3L),
    missing_funding_days = sum(panel$missing_funding),
    partial_funding_days = sum(panel$partial_funding),
    gap_days = sum(panel$gaps),
    n_exits = sum(vapply(run$strategy, function(r) nrow(r$exits), integer(1))),
    n_skipped = sum(vapply(run$strategy, function(r) sum(r$daily$n_skipped), numeric(1))),
    n_unfilled = sum(vapply(run$strategy, function(r) sum(r$daily$n_unfilled), numeric(1))),
    primary_exits = nrow(run$strategy[[pid]]$exits),
    primary_skipped = sum(run$strategy[[pid]]$daily$n_skipped),
    primary_unfilled = sum(run$strategy[[pid]]$daily$n_unfilled),
    testing_days = sum(part == "Testing"), holdout_days = sum(part == "Holdout")
  )
  list(metrics = metrics, paired = paired, years = years, plateau = plateau,
       plateau_check = plateau_check, power = power, dsr = dsr, decision = decision,
       log_metrics = log_metrics, facts = facts, primary_id = pid, code_version = code_version)
}

# Fixed-width number for the markdown (deterministic text).
.hx_fmt <- function(x, d = 3L) ifelse(is.na(x), "NA", formatC(x, digits = d, format = "f"))

#' The report as markdown lines
#' @noRd
hx_report_markdown <- function(report, study) {
  r <- report; f <- r$facts
  prim <- r$paired[r$paired$trial_id == r$primary_id, ]
  w <- r$metrics[r$metrics$trial_id == r$primary_id & r$metrics$partition == "Whole window", ]
  c(
    paste0("# Study ", study$name),
    "",
    paste0("Claim: ", study$claim),
    "",
    paste0("Window ", f$window[1], " to ", f$window[2], " (", f$n_days, " days); ",
           f$n_trials, " trials; dataset version `", study$version, "`; code version `",
           r$code_version, "`."),
    if (f$testing_days == 0L) {
      "Testing rows: none. The whole window lies in the Holdout partition (observed, not sealed)."
    } else paste0("Testing days: ", f$testing_days, "; Holdout days: ", f$holdout_days, "."),
    "",
    "## Decision (primary trial only)",
    "",
    paste0("Status: ", if (is.na(r$decision$status)) "undecided (stays testing)" else r$decision$status),
    "",
    paste0("Reason: ", r$decision$reason),
    "",
    "## Primary trial, whole window",
    "",
    "| arm | days | net return (whole window) | volatility (annual) | Sharpe (annual) | HAC Sharpe (annual) | max drawdown (whole window) | turnover (a year) |",
    "|---|---|---|---|---|---|---|---|",
    sprintf("| %s | %d | %s | %s | %s | %s | %s | %s |", w$arm, w$n, .hx_fmt(w$total_return),
            .hx_fmt(w$vol), .hx_fmt(w$sharpe), .hx_fmt(w$sharpe_hac), .hx_fmt(w$max_dd),
            .hx_fmt(w$turnover_annual)),
    "",
    paste0("Net return and max drawdown are for the whole window; volatility, Sharpe and ",
           "turnover are annual. HAC Sharpe is the Sharpe ratio adjusted for day-to-day ",
           "correlation in the returns (HAC: heteroskedasticity and autocorrelation consistent)."),
    "",
    paste0("Paired Sharpe difference: ", .hx_fmt(prim$diff), ", interval [", .hx_fmt(prim$ci_lo),
           ", ", .hx_fmt(prim$ci_hi), "]. Separate test, of the average daily return and not of ",
           "the Sharpe ratio: sign-flip p ", .hx_fmt(prim$p_signflip), " for the mean daily return ",
           "of the strategy minus that of the benchmark."),
    "",
    "## Beside the decision (not in the rule)",
    "",
    paste0("- Deflated Sharpe at K = ", f$n_trials, ": ", .hx_fmt(r$dsr$dsr), " (p ",
           .hx_fmt(r$dsr$dsr_pvalue), "). The deflated Sharpe is a test of the primary trial's ",
           "Sharpe ratio that allows for the ", f$n_trials, " variants tried (the best of many ",
           "tries looks good by luck) and for skew and fat tails in the returns."),
    paste0("- Years needed to detect an annual Sharpe of ", study$expected_effect, ": ",
           .hx_fmt(r$power$min_n_years, 2L), " (", .hx_fmt(r$power$min_n_years_corrected, 2L),
           " with Bonferroni over ", f$n_trials, " trials); the window has ",
           .hx_fmt(f$n_days / .HX_ANN, 2L),
           " years. The expected effect is treated as the Sharpe of the paired difference."),
    paste0("- Plateau over ", paste(r$plateau$lookback, collapse = ", "), ": ",
           r$plateau_check$verdict, " (", r$plateau_check$reason, ")."),
    "",
    "## Data and kill-criterion facts",
    "",
    paste0("- Eligible markets at each month start: ",
           paste(names(f$n_eligible), f$n_eligible, sep = " = ", collapse = "; "), "."),
    paste0("- Month starts with fewer than 3 eligible: ", f$months_below_3, "."),
    paste0("- Days with no funding row: ", f$missing_funding_days, "; partial funding days: ",
           f$partial_funding_days, "; gaps in bars: ", f$gap_days,
           " (all counted over the study window only, summed over the markets ever eligible)."),
    paste0("- Of those days with no funding row, none fell while a market was held: the run ",
           "stops with an error when a held market has no funding row, so this report exists ",
           "only if there were none."),
    paste0("- Forced exits (market stopped trading while held), summed over the ", f$n_trials,
           " trials: ", f$n_exits, " (primary trial: ", f$primary_exits, "). Weights not filled ",
           "because the market had stopped trading, summed over the ", f$n_trials, " trials: ",
           f$n_unfilled, " (primary trial: ", f$primary_unfilled, "). Trades skipped under the ",
           "venue minimum, summed over the ", f$n_trials, " trials: ", f$n_skipped,
           " (primary trial: ", f$primary_skipped, ")."),
    "",
    "Assumptions (not estimates):",
    paste0("- ", study$assumptions)
  )
}

#' Write the report: report.md and four CSV files
#' @return Invisibly, the paths.
#' @noRd
hx_write_report <- function(report, study, dir) {
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  paths <- file.path(dir, c("report.md", "metrics.csv", "paired.csv", "years.csv", "plateau.csv"))
  writeLines(hx_report_markdown(report, study), paths[1])
  utils::write.csv(report$metrics, paths[2], row.names = FALSE)
  utils::write.csv(report$paired, paths[3], row.names = FALSE)
  utils::write.csv(report$years, paths[4], row.names = FALSE)
  utils::write.csv(report$plateau, paths[5], row.names = FALSE)
  invisible(paths)
}
