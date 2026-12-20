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
# Produces:
#   kalshi_params        configuration (the pre-registered thresholds, written once)
#   kalshi_events        the derived per-event table read from the published file
#   kalshi_gate          per-type gate report
#   kalshi_calibration   per-type calibration report
#   kalshi_power         power restatement
#   kalshi_step2         the decision: does Step 2 run, and why
#   kalshi_summary       counts for prose
#   kalshi_caption       dynamic prose caption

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
        power         = 0.8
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

    # ── The decision, with its reason ─────────────────────────────────────
    targets::tar_target(kalshi_step2, {
      decisive <- kalshi_power[kalshi_power$decisive, ]
      passing <- kalshi_gate$type[kalshi_gate$pass]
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
        ". Step 2 ", ifelse(kalshi_step2$runs, "runs", "does not run"), ": ", kalshi_step2$reason, ". ",
        "Source: derived per-event rows built weekly from the Kalshi public API ",
        "(api.elections.kalshi.com), published to the finance-data dataset on Hugging Face; ",
        "raw prices are not stored. Prices are risk-neutral probabilities, not forecasts."
      )
    })

  )
}
