# The Hyperliquid quality report: which checks run on which table, and what they return
# (Refs #1099). Pure: it takes the frames already read and reads no file and makes no network
# call. scripts/hl_quality_gate.R reads the tables and hands them in; it prints the counts table.
# Needs R/hl_quality.R (the checks and HLQ_STATUS) sourced first.

# The bar tables and their grain. One home.
HL_GATE_BARS <- data.frame(
  table = c("perp_daily", "perp_hourly", "perp_15m", "perp_4h",
            "spot_daily", "spot_hourly", "spot_15m", "spot_4h"),
  grain = c("1d", "1h", "15m", "4h", "1d", "1h", "15m", "4h"),
  stringsAsFactors = FALSE
)

# What a check can say in the report. `shown` lists a result and never decides a verdict.
HLQ_REPORT_STATUS <- c(HLQ_STATUS, "NOT RUN", "shown")

# The checks, one home. `label` is the string of the job-log table (unchanged); `role`: gate =
# blocks the publish, report = judged and does not block, shown = listed, never decides.
# `levels`: the row levels the results file keeps for the check. `value_col` / `value_name`:
# the per-market column that becomes the file's one raw number, and its name.
HLQ_CHECKS <- data.frame(
  check_id = c("Q1", "Q2", "Q3", "G_NA", "G_FUTURE", "GATE", "Q4", "Q5", "Q6", "Q7", "Q8",
               "Q9", "Q9P", "Q10", "EXU"),
  label = c("Q1 gaps", "Q2 duplicates", "Q3 bar consistency", "missing values",
            "future-dated bars", "gate verdict", "Q4 grains agree", "Q5 stale prices",
            "Q6 zero-volume bars", "Q7 peg outliers", "Q8 trades vs bars", "Q9 freshness",
            "Q9 pair age", "Q10 pre-listing bars", "exempted untraded bars"),
  role = c("report", "gate", "gate", "gate", "gate", "gate", "report", "shown", "shown",
           "shown", "shown", "report", "report", "shown", "shown"),
  levels = c("table,market", "market", "market", "market", "market", "table", "group,market",
             "table,market", "table,market", "group,market", "group,market", "table", "market",
             "table,market", "table"),
  value_col = c(NA, NA, NA, NA, NA, NA, NA, NA, "share_zero_volume", "n_real_depeg_days", NA,
                NA, "age_days", "n_prelisting", NA),
  value_name = c(NA, NA, NA, NA, NA, NA, NA, NA, "share_zero_volume", "n_real_depeg_days", NA,
                 NA, "age_days", "n_prelisting", "n_excepted"),
  stringsAsFactors = FALSE
)

# Each gate rule belongs to one gate check (the five Q3 rules, and the three the gate adds).
HLQ_GATE_RULE_CHECK <- c(
  low_above_open_or_close = "Q3", high_below_open_or_close = "Q3", low_above_high = "Q3",
  low_not_positive = "Q3", volume_negative = "Q3",
  duplicate_key = "Q2", na_value = "G_NA", future_date = "G_FUTURE")

# The kinds of reason a table can fail to publish, in rank order (the highest ranking is the
# `detail_class` of the gate verdict row): an open rule violation, another message of
# validate_perp_daily(), a table or row that could not be judged.
HLQ_GATE_REASON_KINDS <- c("rule", "other", "undecided")

# The check id of a label of the job-log table. A label that is not listed is a mistake in the
# code, not a result: it aborts.
hlq_check_id <- function(label) {
  i <- match(label, HLQ_CHECKS$label)
  if (is.na(i)) {
    cli::cli_abort(c("x" = "{.val {label}} is not a check label of HLQ_CHECKS",
                     "i" = "Known labels: {.val {HLQ_CHECKS$label}}"),
                   class = "hl_quality_unknown_check")
  }
  HLQ_CHECKS$check_id[i]
}

# One row of the counts table (the job log and the step summary).
.gate_count_row <- function(check, table, result, note = "", counts = NULL) {
  n <- function(nm) if (is.null(counts)) NA_integer_ else as.integer(counts[[nm]])
  data.frame(check = check, table = table, result = result, n_markets = n("n_markets"),
             n_pass = n("n_pass"), n_fail = n("n_fail"), n_undecided = n("n_indeterminate"),
             note = note, stringsAsFactors = FALSE)
}

# The markets a table is judged on: its coins, no NA.
hlq_markets_of <- function(d) unique(as.character(d$coin[!is.na(d$coin)]))

# Q9 pair age rows against the exchange's own last bar (a pure function; #1239). `rows`: the
# per_market of hl_q9_pair_age() of one table of grain `grain`. `flags`: list(data, why) as
# hl_gate_read_flags() returns it (data = market, is_delisted, pair_name), or NULL. `exchange`:
# list(data, why) as hl_gate_read_exchange() returns it, or NULL (= no record was read); data has
# one row per listed market and interval (instrument_type, coin, interval, is_delisted, outcome,
# exchange_last, asked_at, reason). `now`: the judging time.
#
# One decision per pair, the first rule that matches (the status `shown` is set here, not in the
# check, because hl_q_result() allows PASS, FAIL and INDETERMINATE only):
#   1 our newest bar opens after now               FAIL           future
#   2 no usable record                             INDETERMINATE  not_asked
#   3 delisted (table flag, or the record's row when fresh)   shown   retired
#   4 not in the exchange's list (a record whose newest row is older than the limit, or
#     timeless, retires nothing: INDETERMINATE not_asked)      shown   retired
#   5 no row for (pair, grain), row older than HLQ_EXCHANGE_ASKED_MAX_HOURS, outcome failed or
#     not_asked, an unknown outcome word, or answered with no bar   INDETERMINATE  not_asked
#   6 answered, exchange last bar E, ours L: E > L FAIL behind; E == L PASS quiet (age above
#     HLQ_PAIR_STALE_MAX_DAYS) or current; E < L INDETERMINATE undecided
#   7 empty reply (the exchange keeps a limited number of bars per interval): settled by the same
#     pair's 1d row; none usable gives INDETERMINATE undecided; 1d later than ours is `shown` lost
# No path ends in PASS when the truth is unknown. `detail_class` carries a word of HLQ_Q9P_CLASSES.
# A pair the exchange answered for that our table lacks entirely is added as a FAIL row (behind).
hl_qr_apply_exchange <- function(rows, flags, exchange, grain, now, is_spot = FALSE) {
  if (nrow(rows) == 0L) return(rows)
  hl_q_check_grain(grain)
  itype <- if (is_spot) "spot" else "perp"
  fl <- if (is.null(flags)) NULL else flags$data
  rec <- if (is.null(exchange)) NULL else exchange$data
  why <- if (is.null(exchange)) "no exchange record was read" else exchange$why
  if (is.null(why) && !is.data.frame(rec)) why <- "the exchange record holds no data"
  usable <- is.null(why)
  rt <- if (usable) rec[rec$instrument_type %in% itype, , drop = FALSE] else NULL
  step <- HLQ_STEP_SECS[[grain]]
  max_s <- HLQ_EXCHANGE_ASKED_MAX_HOURS * 3600
  now_s <- as.numeric(now)
  as_chr <- function(sec) format(as.POSIXct(sec, origin = "1970-01-01", tz = "UTC"),
                                 if (grain == "1d") "%Y-%m-%d" else "%Y-%m-%d %H:%M", tz = "UTC")
  as_day <- function(sec) format(as.POSIXct(sec, origin = "1970-01-01", tz = "UTC"), "%Y-%m-%d", tz = "UTC")
  fresh <- function(r) !is.na(r$asked_at) && now_s - as.numeric(r$asked_at) <= max_s
  # A record row older than the limit, or with no time, cannot retire a pair; the record as a whole
  # is as old as its newest row (rule 4 has no row of its own to judge).
  row_fresh <- if (usable) !is.na(rt$asked_at) & now_s - as.numeric(rt$asked_at) <= max_s else logical(0)
  rec_fresh <- any(row_fresh)
  row_of <- function(m, itv) rt[rt$coin %in% m & rt$interval %in% itv, , drop = FALSE]
  res <- function(status, cls, reason) list(status = status, cls = cls, reason = reason)
  not_asked <- function(reason) res("INDETERMINATE", "not_asked", reason)

  rows$pair_name <- rows$market
  if (!is.null(fl) && "pair_name" %in% names(fl)) {
    pn <- fl$pair_name[match(rows$market, fl$market)]
    rows$pair_name <- ifelse(is.na(pn) | !nzchar(pn), rows$market, pn)
  }
  rows$detail_class <- NA_character_

  decide <- function(i) {
    m <- rows$market[i]
    L <- as.numeric(rows$last_bar[i])
    day <- as_day(L)
    if (isTRUE(rows$age_days[i] < 0)) return(res("FAIL", "future", rows$reason[i]))             # 1
    if (!usable) return(not_asked(why))                                                         # 2
    flag <- if (is.null(fl)) NA else fl$is_delisted[match(m, fl$market)]
    rec_del <- any(rt$is_delisted[rt$coin %in% m & row_fresh] %in% TRUE)
    if (isTRUE(flag) || rec_del) {                                                              # 3
      return(res("shown", "retired", paste0("retired: delisted; last bar ", day)))
    }
    if (!m %in% rt$coin) {                                                                      # 4
      if (!rec_fresh) {
        return(not_asked(sprintf("the record is older than %s hours or has no time",
                                 HLQ_EXCHANGE_ASKED_MAX_HOURS)))
      }
      return(res("shown", "retired", paste0("retired: not in the exchange's list; last bar ", day)))
    }
    r <- row_of(m, grain)                                                                       # 5
    if (nrow(r) == 0L) return(not_asked("the record has no row for this pair and interval"))
    if (nrow(r) > 1L) return(not_asked("the record has more than one row for this pair and interval"))
    if (!r$outcome %in% HLQ_ASK_OUTCOMES) {
      return(not_asked(paste0("the record holds an unknown outcome word: ", r$outcome)))
    }
    if (r$outcome %in% c("failed", "not_asked")) {
      return(not_asked(paste0("the exchange was not asked (", r$outcome, ")",
                              if (!is.na(r$reason) && nzchar(r$reason)) paste0(": ", r$reason) else "")))
    }
    if (!fresh(r)) {
      return(not_asked(sprintf("the record row is older than %s hours or has no time",
                               HLQ_EXCHANGE_ASKED_MAX_HOURS)))
    }
    if (r$outcome == "answered") {                                                              # 6
      E <- as.numeric(r$exchange_last)
      if (is.na(E)) return(not_asked("the exchange's reply held only bars still in progress"))
      if (E > L) {
        n <- round((E - L) / step)
        return(res("FAIL", "behind", sprintf("%d bar(s) behind the exchange (exchange %s, ours %s)",
                                             as.integer(n), as_chr(E), as_chr(L))))
      }
      if (E < L) return(res("INDETERMINATE", "undecided", "our last bar is newer than the exchange's reply"))
      if (isTRUE(rows$age_days[i] > HLQ_PAIR_STALE_MAX_DAYS)) {
        return(res("PASS", "quiet", paste0("quiet since ", day)))
      }
      return(res("PASS", "current", ""))
    }
    # 7: outcome "empty"
    d1 <- if (grain == "1d") rt[0, , drop = FALSE] else row_of(m, "1d")
    ok1 <- nrow(d1) == 1L && d1$outcome %in% "answered" && !is.na(d1$exchange_last) && fresh(d1)
    if (!ok1) {
      return(res("INDETERMINATE", "undecided",
                 "the exchange returned no bars for this interval and its daily record cannot settle it"))
    }
    day_l <- floor(L / 86400) * 86400
    day_e <- as.numeric(d1$exchange_last)
    if (day_e <= day_l) {
      return(res("PASS", "quiet",
                 paste0("quiet since ", day,
                        " (judged at day resolution: the exchange no longer serves this interval that far back)")))
    }
    res("shown", "lost",
        sprintf("bars between %s and %s are no longer served by the exchange (it keeps a limited number of bars per interval); see Q1",
                as_chr(L), as_day(day_e)))
  }

  for (i in seq_len(nrow(rows))) {
    d <- decide(i)
    rows$status[i] <- d$status
    rows$n_problem[i] <- as.integer(d$status == "FAIL")
    rows$detail_class[i] <- d$cls
    rows$reason[i] <- d$reason
  }

  # A pair the exchange answered with bars that this table lacks entirely: a FAIL row.
  if (usable) {
    miss <- rt[rt$interval %in% grain & rt$outcome %in% "answered" & !is.na(rt$exchange_last) &
                 !rt$is_delisted %in% TRUE & !rt$coin %in% rows$market &
                 !is.na(rt$asked_at) & now_s - as.numeric(rt$asked_at) <= max_s, , drop = FALSE]
    miss <- miss[!duplicated(miss$coin), , drop = FALSE]
    if (nrow(miss) > 0L) {
      add <- data.frame(
        market = as.character(miss$coin), status = "FAIL", n_problem = 1L,
        reason = sprintf("the exchange has bars (last %s) but this table has none for the pair",
                         vapply(as.numeric(miss$exchange_last), as_chr, character(1))),
        last_bar = as.POSIXct(rep(NA_real_, nrow(miss)), origin = "1970-01-01", tz = "UTC"),
        age_days = NA_real_, stale = FALSE, pair_name = as.character(miss$coin),
        detail_class = "behind", stringsAsFactors = FALSE)
      rows <- rbind(rows[names(add)], add)
      rownames(rows) <- NULL
    }
  }
  rows
}

# The status and reason of a set of per-market rows (non-empty): any FAIL is FAIL, else any
# INDETERMINATE is INDETERMINATE, else PASS; `shown` rows never decide. The reason counts match
# hl_q_result(): "n of N market(s) failed|undecided", N counting every row.
hl_qr_rows_verdict <- function(pm) {
  st <- if (any(pm$status == "FAIL")) "FAIL" else
    if (any(pm$status == "INDETERMINATE")) "INDETERMINATE" else "PASS"
  why <- if (st == "PASS") "" else
    sprintf("%d of %d market(s) %s", sum(pm$status == st), nrow(pm),
            if (st == "FAIL") "failed" else "undecided")
  list(status = st, reason = why)
}

# `frames`: a named list, one list(data, why) per table of HL_GATE_BARS (as hl_gate_read()
# returns it: `why` non-NULL = the table could not be read). `q7`: NULL or function(keep) that
# returns a check result or aborts; `q8`: NULL or function() likewise. A NULL check is NOT RUN.
# `exchange`: list(data, why) of the fetch's exchange_last_bar.parquet (hl_gate_read_exchange), or
# NULL (no record read): Q9 pair age is then INDETERMINATE for every pair, never PASS (#1239).
# Returns list(status, counts, results): status 3 when any check could not run, else 0; counts is
# the table of the job log; results (only with `keep_results`) is a list of one entry per check
# and scope, for the quality results file. Collecting results never adds a counts row and never
# changes the status.
hl_quality_report <- function(frames, now, q7 = NULL, q8 = NULL, keep_results = FALSE,
                              flags = NULL, exchange = NULL) {
  rows <- list()
  results <- list()
  failed <- FALSE
  add <- function(row) rows[[length(rows) + 1L]] <<- row
  # One entry of `results`. `value` is a table-level number (EXU only).
  record <- function(check, scope, grain, status, reason, per_market = NULL, expected = NULL,
                     details = NULL, prelisting_only = character(), value = NA_real_) {
    if (!keep_results) return(invisible())
    results[[length(results) + 1L]] <<- list(
      check_id = hlq_check_id(check), scope = scope, grain = grain, status = status,
      reason = reason, per_market = per_market, expected = expected, details = details,
      prelisting_only = prelisting_only, value = value)
    invisible()
  }
  grain_of <- function(table) HL_GATE_BARS$grain[match(table, HL_GATE_BARS$table)]
  run <- function(check, table, expr, note, grain = grain_of(table), expected = NULL,
                  keep_details = FALSE, prelisting_only = character()) {
    hlq_check_id(check)
    r <- tryCatch(expr, error = function(e) e)
    if (inherits(r, "error")) {
      failed <<- TRUE
      add(.gate_count_row(check, table, "NOT RUN", conditionMessage(r)))
      record(check, table, grain, "NOT RUN", conditionMessage(r))
    } else {
      txt <- note(r)
      add(.gate_count_row(check, table, r$status, txt, r$counts))
      record(check, table, grain, r$status, txt, r$per_market, expected,
             if (keep_details) r$details, prelisting_only)
    }
  }
  not_run <- function(check, table, why, grain = grain_of(table)) {
    hlq_check_id(check)
    failed <<- TRUE
    add(.gate_count_row(check, table, "NOT RUN", why))
    record(check, table, grain, "NOT RUN", why)
  }
  now_s <- as.numeric(now)
  # One listing boundary per venue, from its daily table (Q10, and the exclusion before Q1, Q5).
  first_traded <- list(); ft_why <- list()
  for (venue in c("perp", "spot")) {
    t <- paste0(venue, "_daily")
    if (is.null(frames[[t]]$why)) {
      ft <- tryCatch(hl_q_first_traded_day(frames[[t]]$data), error = function(e) e)
      if (inherits(ft, "error")) ft_why[[venue]] <- conditionMessage(ft) else first_traded[[venue]] <- ft
    } else {
      ft_why[[venue]] <- frames[[t]]$why
    }
  }
  keep <- list()                         # the grains Q4 and Q7 use
  for (t in HL_GATE_BARS$table) {
    grain <- grain_of(t)
    got <- frames[[t]]
    if (!is.null(got$why)) {
      for (ck in c("Q1 gaps", "Q10 pre-listing bars", "Q5 stale prices", "Q6 zero-volume bars",
                   "Q9 freshness", "exempted untraded bars")) {
        not_run(ck, t, got$why)
      }
      record("Q9 pair age", t, grain, "NOT RUN", got$why)   # results only: no counts row
      next
    }
    d <- got$data
    markets <- hlq_markets_of(d)
    ft <- first_traded[[sub("_.*$", "", t)]]
    dd <- d; excl <- "pre-listing bars not excluded"
    wholly_names <- character()
    if (is.null(ft)) {
      not_run("Q10 pre-listing bars", t,
              paste0("the daily table of this venue is unavailable: ",
                     ft_why[[sub("_.*$", "", t)]] %||% "no reason recorded"))
    } else {
      dropped <- tryCatch(hl_q_drop_prelisting(d, grain, ft), error = function(e) e)
      # Markets with no bar left after the drop vanish from Q1 and Q5; Q10 says how many.
      wholly <- 0L
      if (!inherits(dropped, "error")) {
        dd <- dropped; excl <- "pre-listing bars excluded"
        wholly_names <- setdiff(hlq_markets_of(d), hlq_markets_of(dd))
        wholly <- length(wholly_names)
      } else {
        excl <- paste0("pre-listing bars not excluded: ", conditionMessage(dropped))
      }
      run("Q10 pre-listing bars", t, hl_q10_prelisting(d, grain, ft),
          function(r) paste0(sprintf("%d bar(s) in %d market(s)", sum(r$per_market$n_prelisting),
                                     sum(r$per_market$n_prelisting > 0L)),
                             if (wholly > 0L) sprintf(", %d market(s) wholly pre-listing", wholly) else ""),
          expected = markets)
    }
    run("Q1 gaps", t, hl_q1_gaps(dd, grain),
        function(r) sprintf("%d missing bar(s); %s", sum(r$details$n_missing), excl),
        expected = markets, prelisting_only = wholly_names)
    run("Q5 stale prices", t, hl_q5_stale_prices(dd, grain),
        function(r) sprintf("shown, not blocking: %d run(s) over the market's own limit; %s",
                            sum(r$details$exceeds), excl),
        expected = markets, prelisting_only = wholly_names)
    run("Q6 zero-volume bars", t, hl_q6_zero_volume(d, grain),
        function(r) sprintf("%d of %d bar(s) have zero volume", sum(r$per_market$n_zero), nrow(d)),
        expected = markets)
    if (grain == "1d") {
      through <- as.Date(format(now, "%Y-%m-%d", tz = "UTC")) - 1L
      lag_max <- HLQ_FRESH_MAX_LAG_STEPS
    } else {
      step <- HLQ_STEP_SECS[[grain]]
      through <- as.POSIXct(floor(now_s / step) * step, origin = "1970-01-01", tz = "UTC")
      lag_max <- 86400 / step            # 24 hours' worth of bars
    }
    run("Q9 freshness", t, hl_q9_freshness(d, grain, through, max_lag_steps = lag_max),
        function(r) r$reason)
    if (keep_results) {
      # Q9 pair age: in the results file only. It adds no counts row and never sets `failed`.
      age <- tryCatch(hl_q9_pair_age(d, grain, now), error = function(e) e)
      if (inherits(age, "error")) {
        record("Q9 pair age", t, grain, "NOT RUN", conditionMessage(age))
      } else {
        pm <- hl_qr_apply_exchange(age$per_market, flags[[t]], exchange, grain, now,
                                   is_spot = startsWith(t, "spot"))
        # the entry's status and reason come from the rows AFTER the exchange's last bar was applied
        sr <- if (nrow(pm) == 0L) list(status = age$status, reason = age$reason) else hl_qr_rows_verdict(pm)
        record("Q9 pair age", t, grain, sr$status, sr$reason, pm, expected = markets)
      }
    }
    ex <- tryCatch(sum(hl_q3_bar_consistency(d, grain, exempt_untraded = TRUE)$per_market$n_exempted),
                   error = function(e) e)
    if (inherits(ex, "error")) {
      not_run("exempted untraded bars", t, conditionMessage(ex))
    } else {
      add(.gate_count_row("exempted untraded bars", t, "shown", sprintf("%d bar(s)", ex)))
      record("exempted untraded bars", t, grain, "shown", sprintf("%d bar(s)", ex), value = ex)
    }
    if (grain %in% c("15m", "1h", "1d")) {
      cols <- c("coin", if (grain == "1d") "date" else "time", "high", "volume_base",
                if (startsWith(t, "spot")) c("low", "close"))
      keep[[t]] <- d[cols]
    }
  }
  # The markets Q4 judges, per comparison: those of the parent grain's table (time not NA).
  q4_expected <- function(tabs) {
    by_grain <- stats::setNames(tabs, c("15m", "1h", "1d"))
    parts <- lapply(seq_len(nrow(HLQ_Q4_COMPARISONS)), function(i) {
      cp <- HLQ_Q4_COMPARISONS[i, ]
      pa <- keep[[by_grain[[cp$parent]]]]
      tcol <- if (cp$parent == "1d") "date" else "time"
      m <- unique(as.character(pa$coin[!is.na(pa[[tcol]])]))
      data.frame(market = m, comparison = rep(cp$id, length(m)), stringsAsFactors = FALSE)
    })
    dplyr::bind_rows(parts)
  }
  for (venue in c("perp", "spot")) {
    tabs <- paste0(venue, c("_15m", "_hourly", "_daily"))
    label <- paste(venue, "15m/1h/1d")
    miss <- setdiff(tabs, names(keep))
    if (length(miss) > 0L) {
      not_run("Q4 grains agree", label, paste("unavailable:", paste(miss, collapse = ", ")),
              grain = "15m/1h/1d")
      next
    }
    run("Q4 grains agree", label, hl_q4_grains(keep[[tabs[1]]], keep[[tabs[2]]], keep[[tabs[3]]]),
        function(r) "counts are market x comparison", grain = "15m/1h/1d",
        expected = if (keep_results) q4_expected(tabs))
  }
  if (is.null(q7)) {
    not_run("Q7 peg outliers", "spot 15m/1h/1d", "no Q7 function was supplied", grain = "15m/1h/1d")
  } else {
    run("Q7 peg outliers", "spot 15m/1h/1d", q7(keep), function(r) {
      pm <- r$per_market
      sprintf("%d data-error day(s), %d real-depeg day(s); not judged: %d absent, %d not 1:1, %d not cross-checkable",
              sum(pm$n_problem[pm$kind == "judged"]), sum(pm$n_real_depeg_days, na.rm = TRUE),
              sum(pm$kind == "absent"), sum(pm$kind == "not_1to1"),
              sum(pm$kind == "judged" & pm$status == "INDETERMINATE"))
    }, grain = "15m/1h/1d", keep_details = TRUE)
  }
  if (is.null(q8)) {
    not_run("Q8 trades vs bars", "spot 15m", "no Q8 function was supplied", grain = "15m")
  } else {
    run("Q8 trades vs bars", "spot 15m", q8(), function(r) {
      pm <- r$per_market
      sprintf("%d bar(s) compared, %d differ; shortfall %d, excess %d, no trades %d, not collected %d (the %d whole UTC days before the newest ledger)",
              sum(pm$judged), sum(pm$failed), sum(pm$shortfall), sum(pm$excess), sum(pm$no_trades),
              sum(pm$not_collected), HLQ_Q8_WINDOW_DAYS)
    }, grain = "15m")
  }
  list(status = if (failed) 3L else 0L, counts = dplyr::bind_rows(rows),
       results = if (keep_results) results)
}
