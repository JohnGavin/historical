# Plan: Falsification Vignette Targets
#
# Pre-computed plots, tables, and captions for docs/falsification.qmd.
# Depends on plan_falsification.R targets (fals_summary, fals_keff, etc.).
#
# Strategy names: single source of truth via fals_vig_names target.
# All tables/plots/captions reference this target for consistent naming.

plan_falsification_vignette <- function() {

  # GH repo base URL for source links
  gh_base <- "https://github.com/JohnGavin/historical/blob/main"

  list(

    # ── Strategy names: filtered view of unified strategy_names target ──
    targets::tar_target(fals_vig_names, {
      strategy_names |>
        dplyr::filter(
          code_name %in% c("avoid_worst", "drif", "fac_max", "rsc", "ltr", "tom")
        )
    }),


    # ── Scorecard table ──────────────────────────────────────────────
    targets::tar_target(fals_vig_scorecard, {
      library(dplyr)

      nms <- fals_vig_names
      summary <- fals_summary

      summary |>
        dplyr::mutate(
          # One home for this rule: falsification_verdict() /
          # STRATEGY_VERDICT_RULE in R/strategy_verdict.R (also feeds the
          # Keep/Watch/Failed strategy verdict).
          Verdict = factor(
            falsification_verdict(ff_alpha_tstat, ff_r_squared),
            levels = STRATEGY_VERDICT_RULE$fals_levels,
            ordered = TRUE
          ),
          Strategy = nms$long_name,
          `HAC t` = round(hac_tstat, 2),
          `Naive Sharpe` = round(hac_sharpe, 2),
          `Alpha (%)` = round(ff_alpha_annual * 100, 0),
          `Alpha t` = round(ff_alpha_tstat, 2),
          `R² (%)` = round(ff_r_squared * 100, 1)
        ) |>
        dplyr::arrange(Verdict) |>
        dplyr::select(Verdict, Strategy, `HAC t`, `Naive Sharpe`,
                       `Alpha (%)`, `Alpha t`, `R² (%)`)
    }),

    targets::tar_target(fals_vig_scorecard_caption, {
      nms <- fals_vig_names
      summary <- fals_summary

      fv <- falsification_verdict(summary$ff_alpha_tstat, summary$ff_r_squared)
      lv <- STRATEGY_VERDICT_RULE$fals_levels
      alpha_names <- nms$long_name[fv %in% lv[1]]
      border_names <- nms$long_name[fv %in% lv[2]]
      beta_names <- nms$long_name[fv %in% lv[3]]

      gh <- "https://github.com/JohnGavin/historical/blob/main"
      a_ <- function(text, url) paste0('<a href="', url, '" target="_blank" rel="noopener noreferrer">', text, '</a>')

      parts <- c(
        "Strategy falsification scorecard. ",
        paste0(paste(alpha_names, collapse = " and "),
               " show genuine alpha (Alpha t > ",
               STRATEGY_VERDICT_RULE$fals_genuine_alpha_t_above, ", R² < ",
               STRATEGY_VERDICT_RULE$fals_genuine_r2_below * 100, "%). "),
        if (length(border_names) > 0) paste0(
          paste(border_names, collapse = " and "), " are borderline. "
        ) else NULL,
        if (length(beta_names) > 0) paste0(
          paste(beta_names, collapse = " and "),
          " are explained by factor exposure (no alpha). "
        ) else NULL,
        "Columns: HAC t = Newey-West corrected t-statistic; ",
        "Alpha (%) = annualised Fama-French 5-factor + Momentum intercept; ",
        "Alpha t = HAC t-statistic on the alpha; ",
        "R² (%) = variance explained by known factors. ",
        "Source: ", a_("plan_falsification.R", paste0(gh, "/R/plan_falsification.R#L72")), ", ",
        "M = ", fals_params$M, " null simulations per environment."
      )
      paste0(parts, collapse = "")
    }),


    # ── Null rejection rate heatmap ──────────────────────────────────
    targets::tar_target(fals_vig_null_heatmap, {
      library(dplyr)
      library(tidyr)
      library(ggplot2)

      nms <- fals_vig_names
      summary <- fals_summary
      alpha_pct <- fals_params$alpha_level * 100

      rej_long <- summary |>
        dplyr::select(strategy, starts_with("rej_rate_")) |>
        tidyr::pivot_longer(-strategy, names_to = "null_env", values_to = "rejection_rate") |>
        dplyr::mutate(
          null_env = gsub("rej_rate_", "", null_env),
          null_env = factor(null_env,
            levels = c("wn", "rv", "ma1", "fn", "garch", "gjr"),
            labels = c("White Noise", "Regime Vol", "MA(1)", "Factor Null",
                       "GARCH(1,1)", "GJR-GARCH")
          ),
          strategy = factor(strategy,
            levels = nms$code_name,
            labels = nms$short_name
          ),
          pct = rejection_rate * 100
        )

      # #774: the previous scale used fixed limits = c(0, 100) with
      # midpoint = 8, but observed rejection rates cluster in a narrow band
      # (typically 1-10%, see fals_vig_null_heatmap_caption's Range: text).
      # Squeezing that band into a 0-100 domain collapsed every cell to a
      # near-identical colour near the midpoint hue, and the legend still
      # advertised a red maximum at 100 that no cell could ever reach.
      # Fix: let the fill scale's limits follow the observed data (ggplot's
      # default when `limits` is omitted), and anchor the midpoint at alpha
      # — the rate a well-calibrated test rejects at by chance under the
      # null — so cells near alpha read as "as expected", and departure in
      # either direction is visually distinct.
      half_range <- max(abs(range(rej_long$pct) - alpha_pct))
      half_range <- max(half_range, 1e-6)  # guard: all-identical-to-alpha edge case
      rej_long$text_col <- ifelse(
        abs(rej_long$pct - alpha_pct) / half_range > 0.5, "#ffffff", "#000000"
      )

      ggplot(rej_long, aes(x = null_env, y = strategy, fill = pct)) +
        geom_tile(color = "#333") +
        geom_text(aes(label = round(pct, 0), colour = text_col),
                  size = 4.5, fontface = "bold", show.legend = FALSE) +
        scale_colour_identity() +
        # Colour-blind-safe diverging palette (ColorBrewer PuOr — safe under
        # deuteranopia/protanopia/tritanopia; a red/green pair, used here
        # previously, is not — see the accessibility rule). Midpoint = alpha
        # (dynamic, not hardcoded) so the neutral colour marks "as expected
        # under the null" rather than an arbitrary fixed percentage.
        scale_fill_gradient2(
          low = "#998ec3", mid = "#f7f7f7", high = "#f1a340",
          midpoint = alpha_pct,
          name = "Rejection (%)"
        ) +
        labs(
          title = "Null Environment Rejection Rates",
          subtitle = paste0(
            "Purple (low) = replicable under null. Orange (high) = genuine signal. ",
            "Midpoint = alpha (", round(alpha_pct, 1), "%)."
          ),
          x = "Null Environment", y = NULL
        ) +
        theme_minimal(base_size = 14) +
        theme(
          plot.background = element_rect(fill = "black", color = NA),
          panel.background = element_rect(fill = "black", color = NA),
          text = element_text(color = "#e0e0e0"),
          axis.text = element_text(color = "#e0e0e0"),
          axis.text.x = element_text(angle = 30, hjust = 1),
          legend.position = "right",
          legend.background = element_rect(fill = "black"),
          legend.text = element_text(color = "#e0e0e0"),
          panel.grid = element_blank()
        )
    }),

    targets::tar_target(fals_vig_null_heatmap_caption, {
      summary <- fals_summary
      max_rej <- max(unlist(summary[, grep("rej_rate_", names(summary))]))
      min_rej <- min(unlist(summary[, grep("rej_rate_", names(summary))]))
      # hd_null_rejection_rate()'s `passes` flag is rej_rate <= alpha_level * 1.5;
      # reuse that threshold here instead of a hardcoded "<8%" so the caption
      # cannot drift from the code if alpha_level ever changes.
      pass_threshold_pct <- round(fals_params$alpha_level * 1.5 * 100, 1)

      gh <- "https://github.com/JohnGavin/historical/blob/main"
      a_ <- function(text, url) paste0('<a href="', url, '" target="_blank" rel="noopener noreferrer">', text, '</a>')

      paste0(
        "Rejection rates across 6 null environments (M = ",
        fals_params$M, " simulations each). ",
        "Values show rejection rate (%), coloured on a scale centred on alpha ",
        "(", round(fals_params$alpha_level * 100, 1), "%): purple = below alpha ",
        "(replicable under null), orange = above alpha (null cannot explain the returns). ",
        "A rate below ", pass_threshold_pct, "% means the strategy's t-statistic is easily ",
        "replicated under the null. ",
        "Range: ", round(min_rej * 100, 0), "%-", round(max_rej * 100, 0), "%. ",
        "Null environments: White Noise (iid), Regime Vol (high/low vol switching), ",
        "MA(1) (autocorrelation friction), Factor Null (random factor exposure), ",
        "GARCH(1,1) (volatility clustering), GJR-GARCH (asymmetric leverage). ",
        "Source: ", a_("hd_null_rejection_rate()", paste0(gh, "/packages/historicaldata/R/falsification.R#L403")), ", alpha = ",
        fals_params$alpha_level, "."
      )
    }),


    # ── Null rejection rate table ────────────────────────────────────
    targets::tar_target(fals_vig_null_table, {
      library(dplyr)

      nms <- fals_vig_names
      summary <- fals_summary
      summary |>
        dplyr::mutate(
          Strategy = nms$long_name,
          `White Noise (%)` = round(rej_rate_wn * 100, 0),
          `Regime Vol (%)` = round(rej_rate_rv * 100, 0),
          `MA(1) (%)` = round(rej_rate_ma1 * 100, 0),
          `Factor (%)` = round(rej_rate_fn * 100, 0),
          `GARCH (%)` = round(rej_rate_garch * 100, 0),
          `GJR (%)` = round(rej_rate_gjr * 100, 0)
        ) |>
        dplyr::select(Strategy, `White Noise (%)`, `Regime Vol (%)`, `MA(1) (%)`,
                       `Factor (%)`, `GARCH (%)`, `GJR (%)`)
    }),


    # ── HAC vs Naive comparison ──────────────────────────────────────
    targets::tar_target(fals_vig_hac_comparison, {
      library(dplyr)

      nms <- fals_vig_names
      hac_results <- list(
        fals_hac_avoid_worst, fals_hac_drif, fals_hac_fac_max,
        fals_hac_rsc, fals_hac_ltr, fals_hac_tom
      )

      # Naive t-stat = naive_sharpe * sqrt(T / ann_factor)
      naive_t <- sapply(seq_along(hac_results), function(i) {
        hac_results[[i]]$naive_sharpe * sqrt(hac_results[[i]]$T / nms$ann_factor[i])
      })

      tibble::tibble(
        Strategy = nms$long_name,
        `Naive Sharpe` = round(sapply(hac_results, `[[`, "naive_sharpe"), 2),
        `Ann Mean (%)` = round(sapply(hac_results, `[[`, "annualised_mean") * 100, 1),
        `Ann Vol (%)` = round(sapply(hac_results, `[[`, "annualised_vol") * 100, 1),
        `Naive t` = round(naive_t, 2),
        `HAC t` = round(sapply(hac_results, `[[`, "hac_tstat"), 2),
        `NW Lag` = as.integer(sapply(hac_results, `[[`, "lag_nw")),
        `T (obs)` = as.integer(sapply(hac_results, `[[`, "T"))
      )
    }),

    targets::tar_target(fals_vig_hac_caption, {
      nms <- fals_vig_names
      hac_results <- list(
        fals_hac_avoid_worst, fals_hac_drif, fals_hac_fac_max,
        fals_hac_rsc, fals_hac_ltr, fals_hac_tom
      )
      hac_t <- sapply(hac_results, `[[`, "hac_tstat")
      all_pass <- all(hac_t > 2.0)
      min_t <- round(min(hac_t), 2)
      min_name <- nms$long_name[which.min(hac_t)]
      max_t <- round(max(hac_t), 2)
      max_name <- nms$long_name[which.max(hac_t)]
      avg_lag <- round(mean(sapply(hac_results, `[[`, "lag_nw")), 1)

      gh <- "https://github.com/JohnGavin/historical/blob/main"
      a_ <- function(text, url) paste0('<a href="', url, '" target="_blank" rel="noopener noreferrer">', text, '</a>')

      paste0(
        "Strategy performance with Newey-West HAC correction. ",
        "Columns: Naive Sharpe = uncorrected annualised Sharpe; ",
        "Ann Mean/Vol (%) = annualised return and volatility; ",
        "Naive t = t-statistic assuming iid returns; ",
        "HAC t = t-statistic corrected for serial correlation (GARCH persistence); ",
        "NW Lag = Newey-West bandwidth (Bartlett kernel, auto: ",
        "floor(4*(T/100)^(2/9))), average lag: ", avg_lag, ". ",
        if (all_pass) paste0(
          "All 6 strategies exceed the HAC t > 2.0 threshold, ",
          "ranging from ", min_name, " (t = ", min_t, ") to ",
          max_name, " (t = ", max_t, "). "
        ) else paste0(
          "HAC t ranges from ", min_t, " to ", max_t, ". "
        ),
        "Source: ", a_("hd_hac_sharpe()", paste0(gh, "/packages/historicaldata/R/falsification.R#L80")), ", ",
        a_("Ken French Data Library", "https://mba.tuck.dartmouth.edu/pages/faculty/ken.french/data_library.html"), "."
      )
    }),


    # ── Factor regression details ────────────────────────────────────
    targets::tar_target(fals_vig_ff_table, {
      library(dplyr)

      nms <- fals_vig_names
      ff_results <- list(
        fals_ff_avoid_worst, fals_ff_drif, fals_ff_fac_max,
        fals_ff_rsc, fals_ff_ltr, fals_ff_tom
      )

      factor_names <- c("Mkt_RF", "SMB", "HML", "RMW", "CMA", "Mom")

      rows <- lapply(seq_along(ff_results), function(i) {
        ff <- ff_results[[i]]
        betas <- setNames(
          sapply(paste0("beta_", factor_names), function(b) {
            if (b %in% names(ff)) round(ff[[b]][[1]], 3) else NA_real_
          }),
          factor_names
        )
        tibble::tibble(
          Strategy = nms$long_name[i],
          `Alpha (%)` = round(ff$alpha_annual * 100, 1),
          `Alpha t` = round(ff$alpha_tstat_hac, 2),
          `R² (%)` = round(ff$r_squared * 100, 1),
          `Mkt-RF` = betas["Mkt_RF"],
          SMB = betas["SMB"],
          HML = betas["HML"],
          RMW = betas["RMW"],
          CMA = betas["CMA"],
          Mom = betas["Mom"]
        )
      })
      dplyr::bind_rows(rows)
    }),

    targets::tar_target(fals_vig_ff_caption, {
      nms <- fals_vig_names
      ff_results <- list(
        fals_ff_avoid_worst, fals_ff_drif, fals_ff_fac_max,
        fals_ff_rsc, fals_ff_ltr, fals_ff_tom
      )

      r2_vals <- sapply(ff_results, `[[`, "r_squared")
      highest_r2_idx <- which.max(r2_vals)
      highest_r2_name <- nms$long_name[highest_r2_idx]
      highest_r2_pct <- round(r2_vals[highest_r2_idx] * 100, 1)

      alpha_t <- sapply(ff_results, `[[`, "alpha_tstat_hac")
      best_alpha_idx <- which.max(alpha_t)
      best_alpha_name <- nms$long_name[best_alpha_idx]
      best_alpha_t <- round(alpha_t[best_alpha_idx], 2)

      gh <- "https://github.com/JohnGavin/historical/blob/main"
      a_ <- function(text, url) paste0('<a href="', url, '" target="_blank" rel="noopener noreferrer">', text, '</a>')

      paste0(
        "Fama-French 5-Factor + Momentum regression: ",
        "r_excess = Alpha + beta_Mkt-RF + beta_SMB + beta_HML + ",
        "beta_RMW + beta_CMA + beta_Mom + epsilon. ",
        "Columns: Alpha (%) = annualised intercept; Alpha t = HAC t-statistic; ",
        "R² (%) = variance explained by the 6 factors; ",
        "Mkt-RF through Mom = factor betas. ",
        highest_r2_name, " has the highest factor exposure (R² = ", highest_r2_pct, "%). ",
        best_alpha_name, " has the strongest alpha (t = ", best_alpha_t, "). ",
        "Source: ", a_("hd_factor_null_test()", paste0(gh, "/packages/historicaldata/R/falsification.R#L752")), ", ",
        "daily factor data from ",
        a_("Ken French Data Library", "https://mba.tuck.dartmouth.edu/pages/faculty/ken.french/data_library.html"), "."
      )
    }),


    # ── K_eff_strat, K_eff_frob and Delta-Z (#1187) ───────────────────────
    # The number of tests is the simulated K_eff_strat. K_eff_frob is a
    # concentration measure that falls when a copy is added, so it is shown
    # on its own row and never feeds the upper-bound figure.
    targets::tar_target(fals_vig_multiplicity, {
      max_t_bound <- round(sqrt(2 * log(fals_keff$K_eff_strat)), 2)

      tibble::tibble(
        Metric = c(
          "K (strategies tested)",
          "Effective number of tests (K_eff_strat)",
          "Independence ratio (K_eff_strat/K)",
          "Concentration (K_eff_frob, not a number of tests)",
          "Best IS t-stat", "Best OOS t-stat",
          "Delta-Z (IS-OOS gap)",
          "Upper bound on expected largest t under no skill (sqrt(2*log(K_eff_strat)); not a 5% threshold)"
        ),
        Value = as.character(c(
          6,
          round(fals_keff$K_eff_strat, 2),
          round(fals_keff$K_eff_strat / 6, 2),
          round(fals_keff$K_eff_frob, 2),
          round(fals_delta_z$z_star_is, 2),
          round(fals_delta_z$z_star_oos, 2),
          round(fals_delta_z$delta_z, 2),
          max_t_bound
        ))
      )
    }),

    targets::tar_target(fals_vig_multiplicity_caption, {
      keff <- round(fals_keff$K_eff_strat, 2)
      frob <- round(fals_keff$K_eff_frob, 2)
      dz   <- round(fals_delta_z$delta_z, 2)
      max_t_bound <- round(sqrt(2 * log(fals_keff$K_eff_strat)), 2)
      n_strat <- ncol(fals_keff$sigma)

      gh <- "https://github.com/JohnGavin/historical/blob/main"
      a_ <- function(text, url) paste0('<a href="', url, '" target="_blank" rel="noopener noreferrer">', text, '</a>')

      paste0(
        "Multiple testing adjustment. ",
        "K_eff_strat = ", keff,
        " is the effective number of tests: the number of independent strategies ",
        "whose expected largest squared z-score equals that of the ", n_strat, " tested, ",
        "found by simulation from their correlation matrix. ",
        "The correlation is of monthly returns over the ", fals_keff$n_obs,
        " months from ", format(fals_keff$date_start, "%Y-%m"), " to ",
        format(fals_keff$date_end, "%Y-%m"),
        " in which all ", n_strat, " strategies have a value (daily series are compounded to months first). ",
        "The count is approximate: monthly returns stand in for the test statistics, ",
        "which are each computed on their own sample, and it moves by a few tenths with the ",
        "simulation draw and the choice of window. ",
        "K_eff_frob = ", frob,
        " is a concentration measure only (it falls when a copy of a strategy is added), ",
        "so it is not used to count tests. ",
        "Delta-Z = ", dz, " measures the gap between the best in-sample and best ",
        "out-of-sample t-statistics. ",
        "Upper bound on the expected largest t-statistic under no skill = sqrt(2*log(K_eff_strat)) = ", max_t_bound,
        ": a reference level, not a 5% critical value (with ", n_strat, " strategies it is below 1.96), ",
        "so exceeding it does not establish significance. ",
        "Source: ", a_("hd_strat_keff_vertox()", paste0(gh, "/packages/historicaldata/R/hd_strat_keff_vertox.R#L66")), ", ",
        a_("hd_keff_frob()", paste0(gh, "/packages/historicaldata/R/falsification.R#L463")), ", ",
        a_("hd_delta_z()", paste0(gh, "/packages/historicaldata/R/falsification.R#L508")), "."
      )
    }),


    # ── Crisis-vs-calm tail independence (#624) ──────────────────────────
    # fals_tail_independence is computed on every pipeline run but was never
    # surfaced. Formats it as a Metric/Value table for the existing
    # "Multiplicity Correction" tabset, following the fals_vig_multiplicity
    # pattern above.
    targets::tar_target(fals_vig_tail_table, {
      tk <- fals_tail_independence$tail_keff
      ratio <- if (!is.na(tk$K_eff_frob_calm) && tk$K_eff_frob_calm != 0) {
        tk$K_eff_frob_crisis / tk$K_eff_frob_calm
      } else {
        NA_real_
      }

      td <- fals_tail_independence$tail_dependence
      mean_lambda_l <- mean(td$lambda_L, na.rm = TRUE)

      dd <- fals_tail_independence$drawdown_overlap
      mean_dd_overlap <- mean(dd[upper.tri(dd)], na.rm = TRUE)

      tibble::tibble(
        Metric = c(
          "K_eff_frob (calm regime)",
          "K_eff_frob (crisis regime)",
          "Collapse ratio (crisis / calm)",
          "N calm-regime months",
          "N crisis-regime months",
          "Mean lower tail dependence (lambda_L)",
          "Mean pairwise drawdown overlap"
        ),
        Value = as.character(c(
          round(tk$K_eff_frob_calm, 2),
          round(tk$K_eff_frob_crisis, 2),
          round(ratio, 2),
          tk$n_calm_days,
          tk$n_crisis_days,
          round(mean_lambda_l, 3),
          round(mean_dd_overlap, 3)
        ))
      )
    }),

    targets::tar_target(fals_vig_tail_caption, {
      tk <- fals_tail_independence$tail_keff
      ratio <- if (!is.na(tk$K_eff_frob_calm) && tk$K_eff_frob_calm != 0) {
        tk$K_eff_frob_crisis / tk$K_eff_frob_calm
      } else {
        NA_real_
      }
      collapse_pct <- round((1 - ratio) * 100, 0)

      verdict <- if (is.na(ratio)) {
        paste0(
          "too few crisis-regime months (", tk$n_crisis_days,
          ") to draw a conclusion"
        )
      } else if (ratio < 0.85) {
        paste0(
          "diversification is failing exactly when it matters most: K_eff_frob falls by ",
          collapse_pct, "% from the calm to the crisis regime"
        )
      } else {
        "diversification holds up in the crisis regime -- no material collapse detected"
      }

      gh <- "https://github.com/JohnGavin/historical/blob/main"
      a_ <- function(text, url) paste0('<a href="', url, '" target="_blank" rel="noopener noreferrer">', text, '</a>')

      paste0(
        "Regime-conditional independence test. ",
        "The 6-strategy return matrix is split into a crisis regime (any strategy below its own 5% monthly-return quantile) ",
        "and the complementary calm regime, and K_eff_frob is recomputed within each. ",
        "K_eff_frob (calm) = ", round(tk$K_eff_frob_calm, 2),
        " vs K_eff_frob (crisis) = ", round(tk$K_eff_frob_crisis, 2),
        " across ", tk$n_calm_days, " calm and ", tk$n_crisis_days, " crisis months: ",
        verdict, ". ",
        "Mean lower tail dependence (lambda_L) across the 15 strategy pairs is ",
        round(mean(fals_tail_independence$tail_dependence$lambda_L, na.rm = TRUE), 3),
        " -- under independence this converges to the 0.05 quantile used to define the tail. ",
        "Source: ", a_("hd_tail_keff_frob()", paste0(gh, "/packages/historicaldata/R/falsification.R#L572")), ", ",
        a_("hd_tail_dependence()", paste0(gh, "/packages/historicaldata/R/falsification.R#L652")), ", ",
        a_("hd_drawdown_overlap()", paste0(gh, "/packages/historicaldata/R/falsification.R#L701")), "."
      )
    }),


    # ── HAC dot chart (Cleveland style) ─────────────────────────────
    targets::tar_target(fals_vig_hac_plot, {
      library(ggplot2)

      nms <- fals_vig_names
      hac_results <- list(
        fals_hac_avoid_worst, fals_hac_drif, fals_hac_fac_max,
        fals_hac_rsc, fals_hac_ltr, fals_hac_tom
      )

      naive_t <- sapply(seq_along(hac_results), function(i) {
        hac_results[[i]]$naive_sharpe * sqrt(hac_results[[i]]$T / nms$ann_factor[i])
      })
      hac_t <- sapply(hac_results, `[[`, "hac_tstat")

      df_long <- data.frame(
        strategy = factor(rep(nms$short_name, 2), levels = rev(nms$short_name)),
        type = factor(rep(c("Naive t", "HAC t"), each = 6),
                      levels = c("Naive t", "HAC t")),
        t_stat = c(naive_t, hac_t)
      )

      ggplot(df_long, aes(x = t_stat, y = strategy, colour = type, shape = type)) +
        geom_vline(xintercept = 2.0, color = "#e74c3c", linetype = "dashed",
                   linewidth = 0.8) +
        geom_vline(xintercept = 0, color = "#666", linewidth = 0.5) +
        geom_point(size = 5, position = position_dodge(width = 0.5)) +
        annotate("text", x = 2.2, y = 0.5, label = "t = 2.0",
                 color = "#e74c3c", hjust = 0, size = 4) +
        scale_colour_manual(values = c("Naive t" = "#4a90d9", "HAC t" = "#69d4a0")) +
        scale_shape_manual(values = c("Naive t" = 16, "HAC t" = 17)) +
        labs(
          title = "Naive vs HAC t-Statistics (Cleveland Dot Plot)",
          subtitle = "HAC correction accounts for GARCH persistence in returns",
          x = "t-statistic", y = NULL, colour = NULL, shape = NULL
        ) +
        theme_minimal(base_size = 14) +
        theme(
          plot.background = element_rect(fill = "black", color = NA),
          panel.background = element_rect(fill = "black", color = NA),
          text = element_text(color = "#e0e0e0"),
          axis.text = element_text(color = "#e0e0e0", size = 13),
          legend.position = "top",
          legend.background = element_rect(fill = "black"),
          legend.text = element_text(color = "#e0e0e0"),
          panel.grid.major.x = element_line(color = "#333"),
          panel.grid.minor = element_blank(),
          panel.grid.major.y = element_line(color = "#222")
        )
    }),


    # ── FF alpha scatter plot ────────────────────────────────────────
    targets::tar_target(fals_vig_ff_alpha_plot, {
      library(ggplot2)

      nms <- fals_vig_names
      ff_results <- list(
        fals_ff_avoid_worst, fals_ff_drif, fals_ff_fac_max,
        fals_ff_rsc, fals_ff_ltr, fals_ff_tom
      )

      df <- data.frame(
        strategy = factor(nms$short_name, levels = nms$short_name),
        alpha_annual = sapply(ff_results, `[[`, "alpha_annual") * 100,
        alpha_t      = sapply(ff_results, `[[`, "alpha_tstat_hac"),
        r_squared    = sapply(ff_results, `[[`, "r_squared") * 100
      )

      df$verdict <- ifelse(df$alpha_t > 2.0, "Genuine alpha", "No alpha (beta)")

      ggplot(df, aes(x = r_squared, y = alpha_annual, color = verdict)) +
        geom_point(size = 6) +
        # #351: check_overlap hides colliding labels; vjust positions above point
        geom_text(aes(label = strategy), vjust = -1.2, size = 4,
                  color = "#e0e0e0", check_overlap = FALSE) +
        geom_hline(yintercept = 0, color = "#666", linetype = "dashed") +
        geom_vline(xintercept = 15, color = "#666", linetype = "dashed") +
        scale_color_manual(values = c("Genuine alpha" = "#69d4a0",
                                       "No alpha (beta)" = "#e74c3c")) +
        # #351: expand y axis so top labels (e.g., LTR) aren't clipped at plot edge
        scale_y_continuous(expand = expansion(mult = c(0.08, 0.18))) +
        scale_x_continuous(expand = expansion(mult = c(0.05, 0.08))) +
        labs(
          title = "Alpha (%) vs Factor Exposure R² (%)",
          subtitle = "Genuine alpha = top-left (low R², positive Alpha). Beta = right (high R²).",
          x = "R² (%)", y = "Alpha (%)",
          color = "Verdict"
        ) +
        theme_minimal(base_size = 14) +
        theme(
          plot.background = element_rect(fill = "black", color = NA),
          panel.background = element_rect(fill = "black", color = NA),
          text = element_text(color = "#e0e0e0"),
          axis.text = element_text(color = "#e0e0e0"),
          # #351: legend at bottom frees the top of the panel for labels
          legend.position = "bottom",
          legend.background = element_rect(fill = "black"),
          legend.text = element_text(color = "#e0e0e0"),
          panel.grid.major = element_line(color = "#333"),
          panel.grid.minor = element_blank(),
          plot.margin = margin(10, 15, 10, 10)
        )
    }),


    # ── CMR: Commodities Mean Reversion (#138) ───────────────────────────
    # Separate section appended to falsification.qmd.
    # Uses fals_cmr_summary (from plan_falsification.R) and
    # cmr_vs_mom_compare (from plan_commodities_mean_reversion.R).

    targets::tar_target(fals_vig_cmr_table, {
      library(dplyr)

      fals_cmr_summary |>
        dplyr::transmute(
          Lookback   = lookback,
          `HAC t`    = round(hac_tstat, 2),
          `Naive Sharpe` = round(hac_sharpe, 2),
          `WN rej`   = round(rej_rate_wn, 3),
          `RV rej`   = round(rej_rate_rv, 3),
          `MA1 rej`  = round(rej_rate_ma1, 3),
          `FN rej`   = round(rej_rate_fn, 3),
          `GARCH rej` = round(rej_rate_garch, 3),
          `GJR rej`  = round(rej_rate_gjr, 3),
          DSR        = round(dsr, 3),
          `DSR p`    = round(dsr_pvalue, 3)
        )
    }),

    # #1058: caption text built by helpers so every quoted Sharpe comes from
    # the column of the table it captions (see the helpers at file end).
    targets::tar_target(fals_vig_cmr_caption, {
      .fals_vig_cmr_caption_text(fals_cmr_summary, cmr_vs_mom_compare)
    }),

    targets::tar_target(fals_vig_cmr_head_to_head, {
      library(dplyr)

      cmr_vs_mom_compare |>
        dplyr::transmute(
          Configuration = lookback,
          Type          = type,
          Sharpe        = sharpe,
          `Max DD (%)`  = max_dd
        )
    }),

    targets::tar_target(fals_vig_cmr_head_to_head_caption, {
      .fals_vig_cmr_head_to_head_caption_text(cmr_vs_mom_compare)
    })

  )
}


#' Best-MR / momentum figures straight from the head-to-head table (#1058)
#'
#' Reads the SAME column the table \code{fals_vig_cmr_head_to_head} shows
#' (\code{cmr_vs_mom_compare$sharpe}), so a caption built from it cannot
#' disagree with that table, and the verdict compares two numbers on one
#' estimator (geometric \code{sharpe_ratio_rf()}, 252 bars/year, for both).
#'
#' @param compare \code{cmr_vs_mom_compare}: columns lookback, type, sharpe.
#' @return List: best_lookback (label without the " (MR)" suffix), best_mr,
#'   mom, verdict ("outperforms" / "does not outperform").
#' @noRd
.fals_vig_cmr_compare_stats <- function(compare) {
  need <- c("lookback", "type", "sharpe")
  if (!is.data.frame(compare) || !all(need %in% names(compare))) {
    cli::cli_abort(c(
      "x" = "{.arg compare} must be a data frame with columns {.field {need}}.",
      "i" = "Pass {.code cmr_vs_mom_compare} (#1058)."
    ))
  }
  mr  <- compare[compare$type == "mean_reversion" & !is.na(compare$sharpe), ]
  mom <- compare$sharpe[compare$type == "momentum"][1]
  if (nrow(mr) == 0L || is.na(mom)) {
    cli::cli_abort(c(
      "x" = "{.arg compare} lacks a non-NA mean-reversion row or momentum row.",
      "i" = "A verdict needs both Sharpe figures (#1058)."
    ))
  }
  i <- which.max(mr$sharpe)
  list(
    best_lookback = sub(" \\(MR\\)$", "", mr$lookback[i]),
    best_mr       = mr$sharpe[i],
    mom           = mom,
    verdict       = if (mr$sharpe[i] > mom) "outperforms" else "does not outperform"
  )
}

#' Caption for the CMR falsification scorecard table (#1058)
#'
#' The table \code{fals_vig_cmr_table} has a "Naive Sharpe" column
#' (\code{hac_sharpe}, rounded to 2 dp): the caption quotes that column only,
#' labelled as the naive HAC-test Sharpe, and gives the head-to-head
#' figures (geometric Sharpe) from \code{cmr_vs_mom_compare} under their own
#' label so the two estimators are never mixed in one number.
#'
#' @param fals_cmr_summary Tibble with lookback, hac_sharpe.
#' @param compare \code{cmr_vs_mom_compare}.
#' @return Single string.
#' @noRd
.fals_vig_cmr_caption_text <- function(fals_cmr_summary, compare) {
  naive_best_lb <- fals_cmr_summary$lookback[which.max(fals_cmr_summary$hac_sharpe)]
  naive_best    <- round(max(fals_cmr_summary$hac_sharpe, na.rm = TRUE), 2)
  st <- .fals_vig_cmr_compare_stats(compare)
  paste0(
    "Commodities Mean Reversion falsification scorecard (Issue #138). ",
    "Three lookback windows (1m, 3m, 6m); long-losers / short-winners, ",
    "0.2% transaction cost, daily observations (ann_factor = 252). ",
    "Best lookback by the naive (HAC-test input) Sharpe in the table's ",
    "Naive Sharpe column: ", naive_best_lb, " (", naive_best, "). ",
    "On the head-to-head table's geometric Sharpe (same estimator for both ",
    "strategies, 252 bars/year) the best MR lookback is ", st$best_lookback,
    " (", st$best_mr, ") and the commodity momentum baseline (12-bar lookback) ",
    "is ", st$mom, " (Issue #134). ",
    "Columns: HAC t = Newey-West t-statistic; ",
    "WN/RV/MA1/FN/GARCH/GJR = null-environment rejection rates ",
    "(ideally <= 0.075); DSR = Deflated Sharpe Ratio (K=3 lookbacks). ",
    "FF alpha omitted: Fama-French equity factors are not appropriate for ",
    "the commodity universe."
  )
}

#' Caption for the CMR-vs-momentum head-to-head table (#1058)
#'
#' Every Sharpe quoted, and the verdict, come from \code{compare}, the data
#' behind the table \code{fals_vig_cmr_head_to_head}; the estimator is named.
#'
#' @param compare \code{cmr_vs_mom_compare}.
#' @param gh_base Base URL for the source link.
#' @return Single string.
#' @noRd
.fals_vig_cmr_head_to_head_caption_text <- function(
    compare, gh_base = "https://github.com/JohnGavin/historical/blob/main") {
  st <- .fals_vig_cmr_compare_stats(compare)
  paste0(
    "Head-to-head: Commodities Mean Reversion (1m/3m/6m lookbacks) vs ",
    "Commodity Momentum (12-bar baseline, Issue #134). ",
    "Best MR Sharpe (", st$best_lookback, "): ", st$best_mr, "; ",
    "Momentum baseline Sharpe: ", st$mom,
    " (both the geometric rf-adjusted Sharpe, sharpe_ratio_rf(), ",
    "annualised with 252 bars/year, as shown in the table). ",
    "Mean reversion ", st$verdict, " momentum in this commodity universe. ",
    "Source: ", gh_base, "/R/plan_commodities_mean_reversion.R",
    " | Transaction costs: 0.2% one-way for both strategies."
  )
}
