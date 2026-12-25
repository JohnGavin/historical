# Plan: Kalshi release distributions as a sizing input (#1215, Step 1; replaces the #47 live snapshot)
#
# Kalshi lists a ladder of "above X" markets for each scheduled US release (Fed rate decision,
# CPI, unemployment in the jobs report, GDP). scripts/kalshi_events.R, run weekly by
# .github/workflows/kalshi-events.yml, turns every settled event into ONE derived row (mean and
# standard deviation s of the implied distribution, quality columns, a usable flag, settled value
# and calibration sums) and publishes it to the public Hugging Face dataset. Raw prices are never
# stored or published. Nothing here calls the Kalshi API: the old live-API targets (cue = always,
# not reproducible, read by nothing) are gone.
#
# Step 1 ends with three reports that decide whether Step 2 (the pooled test of "s predicts the
# size of the release-day move") may run. They feed no trading gate:
#   kalshi_gate         per release type, both results shown. Original: at least 20 distinct s
#                       values (rounded to 0.01) and no value shared by more than 25% of events.
#                       Revised (Revision 1, the one that decides): no value shared by more than
#                       25% of events, and at most 25% of events with 8 priors tie the prior
#                       median of s. A type failing the revised gate drops out
#   kalshi_calibration  Brier score and recalibration slope per type, event-clustered intervals
#   kalshi_power        usable event days after the gate and the 8-prior rule, the smallest
#                       detectable correlation, and the minimum-N rule (80 event days)
#
# Step 2 (the one pre-registered pooled test of #1215, Revision 1 included) is gated on
# kalshi_step2$runs: kalshi_step2_inputs reads the FRED series and BTC, kalshi_step2_result runs
# hd_kalshi_step2() (u coefficient on the normalised release-day move, month-clustered; the
# managed against the unmanaged basket) and kalshi_step2_caption states the result in prose.
#
# Produces:
#   kalshi_params        configuration (the pre-registered thresholds, written once)
#   kalshi_events        the derived per-event table read from the published file
#   kalshi_gate          per-type gate report
#   kalshi_calibration   per-type calibration report
#   kalshi_power         power restatement
#   kalshi_events_step2, kalshi_gate_step2, kalshi_power_step2
#                        the frozen Step 2 sample (events up to kalshi_params$step2_sample_end)
#   kalshi_step2         the decision: does Step 2 run, and why
#   kalshi_summary       counts for prose
#   kalshi_caption       dynamic prose caption
#   kalshi_step2_inputs  FRED series and BTC close (only when Step 2 runs)
#   kalshi_step2_result  the pooled test, its robustness lines and the verdict
#   kalshi_step2_caption dynamic prose caption of the Step 2 result

plan_kalshi <- function() {
  list(

    # ── Parameters: the pre-registered thresholds of #1215 ────────────────
    targets::tar_target(kalshi_params, {
      list(
        min_distinct  = 20L,   # original gate only (dropped by Revision 1): distinct values of s
        max_share     = 0.25,  # largest share of events at one value of s
        digits        = 2L,    # 0.01 of the series' unit
        min_event_days = 80L,  # below this Step 2 does not run
        prior_min     = 8L,    # prior events per type before Step 2's percentile exists
        alpha         = 0.05,
        power         = 0.8,
        # recorded result of #1215 Step 2; later events are monitoring only
        step2_sample_end = as.Date("2026-12-10")
      )
    }),

    # ── The stored derived table (published weekly; a refresh costs one small file) ──
    targets::tar_target(kalshi_events, {
      hd_kalshi_events_read()
    }, cue = targets::tar_cue(mode = "always")),

    # ── Gate on the raw measure s, per type ───────────────────────────────
    targets::tar_target(kalshi_gate, {
      hd_kalshi_gate(kalshi_events,
                     min_distinct = kalshi_params$min_distinct,
                     max_share = kalshi_params$max_share,
                     digits = kalshi_params$digits,
                     prior_min = kalshi_params$prior_min)
    }),

    # ── Calibration at the snapshot, per type ─────────────────────────────
    targets::tar_target(kalshi_calibration, {
      hd_kalshi_calibration(kalshi_events, usable_only = TRUE)
    }),

    # ── Power restatement from the usable count ───────────────────────────
    targets::tar_target(kalshi_power, {
      hd_kalshi_power(kalshi_events, kalshi_gate,
                      min_n = kalshi_params$min_event_days,
                      prior_min = kalshi_params$prior_min,
                      alpha = kalshi_params$alpha,
                      power = kalshi_params$power)
    }),

    # ── The frozen Step 2 sample: events up to kalshi_params$step2_sample_end ──
    targets::tar_target(kalshi_events_step2, {
      .kalshi_freeze(kalshi_events, kalshi_params$step2_sample_end)
    }),

    targets::tar_target(kalshi_gate_step2, {
      hd_kalshi_gate(kalshi_events_step2,
                     min_distinct = kalshi_params$min_distinct,
                     max_share = kalshi_params$max_share,
                     digits = kalshi_params$digits,
                     prior_min = kalshi_params$prior_min)
    }),

    targets::tar_target(kalshi_power_step2, {
      hd_kalshi_power(kalshi_events_step2, kalshi_gate_step2,
                      min_n = kalshi_params$min_event_days,
                      prior_min = kalshi_params$prior_min,
                      alpha = kalshi_params$alpha,
                      power = kalshi_params$power)
    }),

    # ── The decision, with its reason (on the frozen sample) ──────────────
    targets::tar_target(kalshi_step2, {
      decisive <- kalshi_power_step2[kalshi_power_step2$decisive, ]
      passing <- kalshi_gate_step2$type[kalshi_gate_step2$pass]
      runs <- length(passing) > 0L && isTRUE(decisive$meets_min)
      reason <- if (length(passing) == 0L) {
        "no release type passed the gate on s"
      } else if (!isTRUE(decisive$meets_min)) {
        sprintf("%d usable event days after the 8-prior rule, below the minimum of %d",
                decisive$n_event_days, kalshi_params$min_event_days)
      } else {
        sprintf("%d usable event days after the 8-prior rule, at or above the minimum of %d",
                decisive$n_event_days, kalshi_params$min_event_days)
      }
      list(runs = runs, reason = reason, passing_types = passing,
           n_event_days = decisive$n_event_days, detectable_r = decisive$detectable_r)
    }),

    # ── Counts for prose ──────────────────────────────────────────────────
    targets::tar_target(kalshi_summary, {
      by_type <- stats::setNames(
        vapply(sort(unique(kalshi_events$type)), function(ty) sum(kalshi_events$type == ty), integer(1)),
        sort(unique(kalshi_events$type)))
      usable_by_type <- stats::setNames(
        vapply(names(by_type), function(ty) sum(kalshi_events$type == ty & kalshi_events$usable), integer(1)),
        names(by_type))
      list(
        n_events        = nrow(kalshi_events),
        n_usable        = sum(kalshi_events$usable),
        events_by_type  = by_type,
        usable_by_type  = usable_by_type,
        newest_release  = max(kalshi_events$release_date),
        oldest_release  = min(kalshi_events$release_date)
      )
    }),

    # ── Dynamic prose caption ─────────────────────────────────────────────
    targets::tar_target(kalshi_caption, {
      s <- kalshi_summary
      gate <- kalshi_gate
      per_type <- paste0(names(s$usable_by_type), " ", s$usable_by_type, " of ", s$events_by_type,
                         collapse = ", ")
      gate_txt <- paste0(gate$type, " ", ifelse(gate$pass, "passes", "fails"), collapse = ", ")
      paste0(
        "Kalshi release distributions (Fed rate decision, CPI, unemployment, GDP): ",
        s$n_events, " settled events from ", format(s$oldest_release), " to ", format(s$newest_release),
        ", of which ", s$n_usable, " are usable (", per_type, "). ",
        "The gate on the standard deviation s of the implied distribution: ", gate_txt, ". ",
        "Usable event days after the gate and the ", kalshi_params$prior_min, "-prior rule: ",
        kalshi_step2$n_event_days, ", smallest detectable correlation ",
        ifelse(is.na(kalshi_step2$detectable_r), "not defined", format(round(kalshi_step2$detectable_r, 2), nsmall = 2)),
        ". Step 2 (sample frozen at ", format(kalshi_params$step2_sample_end), ") ",
        ifelse(kalshi_step2$runs, "runs", "does not run"), ": ", kalshi_step2$reason, ". ",
        "Source: derived per-event rows built weekly from the Kalshi public API ",
        "(api.elections.kalshi.com), published to the finance-data dataset on Hugging Face; ",
        "raw prices are not stored. Prices are risk-neutral probabilities, not forecasts."
      )
    }),

    # ── Step 2: inputs, the pooled test, its caption (all gated on kalshi_step2$runs) ──
    targets::tar_target(kalshi_step2_inputs, {
      if (!isTRUE(kalshi_step2$runs)) {
        NULL
      } else {
        list(
          macro = hd_macro(c("SP500", "DGS2", "DGS10", "DCOILWTICO", "DTWEXBGS")),
          btc = dplyr::select(hd_ohlcv("BTC", dataset = "crypto_daily"), date, close)
        )
      }
    }, cue = targets::tar_cue(mode = "always")),

    targets::tar_target(kalshi_step2_result, {
      if (!isTRUE(kalshi_step2$runs)) {
        list(ran = FALSE, reason = kalshi_step2$reason)
      } else {
        c(list(ran = TRUE, reason = kalshi_step2$reason),
          hd_kalshi_step2(kalshi_events_step2, kalshi_gate_step2, kalshi_step2_inputs$macro, kalshi_step2_inputs$btc,
                          prior_min = kalshi_params$prior_min, digits = kalshi_params$digits,
                          alpha = kalshi_params$alpha))
      }
    }),

    targets::tar_target(kalshi_step2_caption, {
      r <- kalshi_step2_result
      if (!isTRUE(r$ran)) {
        paste0("Kalshi Step 2 did not run: ", r$reason, ".")
      } else {
        m <- r$model
        b <- r$book
        bp <- function(x) format(round(1e4 * x, 1), nsmall = 1)
        paste0(
          "Kalshi Step 2, one pre-registered pooled test on ", r$counts$n_event_days, " event days (",
          format(r$counts$first_day), " to ", format(r$counts$last_day), "; sample frozen at ",
          format(kalshi_params$step2_sample_end), ", later events are monitoring only; ",
          paste0(names(r$counts$n_events_by_type), " ", as.integer(r$counts$n_events_by_type), collapse = ", "),
          "). Slope of the normalised absolute release-day move on u (event-type effects, standard errors ",
          "clustered by calendar month): ", format(round(m$coef, 3), nsmall = 3), " (SE ",
          format(round(m$se, 3), nsmall = 3), ", one-sided p ", format(round(m$p_one_sided, 3), nsmall = 3),
          ", ", m$n_clusters, " months, ", m$n_obs, " observations). Halving an equal-risk basket on ",
          b$n_halve, " above-median days over ", b$n_days, " days: Sharpe ratio after a ",
          format(round(1e4 * b$cost, 1), nsmall = 1), " bp cost ", format(round(b$sharpe_managed, 2), nsmall = 2), " managed against ",
          format(round(b$sharpe_unmanaged, 2), nsmall = 2), " unmanaged; mean daily basket return ",
          bp(b$mean_ret_halve), " bp on halve days against ", bp(b$mean_ret_other), " bp on the other ",
          b$n_other_event_days, " event days. Verdict: ", ifelse(r$verdict$pass, "PASS", "FAIL"),
          " (coefficient ", ifelse(r$verdict$coef_ok, "positive at 5%", "not positive at 5%"), "; Sharpe ",
          ifelse(r$verdict$sharpe_ok, "not lowered", "lowered"), "). Oil and the dollar index are dropped on ",
          r$counts$n_dropped_fed / 2, " Fed days (observation time not confirmed from a committed source). ",
          "Robustness lines are in kalshi_step2_result and never change the verdict."
        )
      }
    })

  )
}
