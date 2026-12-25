# Frozen merge: a refresh must not move stored history (#1246).
#
# The weekly commodity fetch (scripts/fetch_commodities.R) used to overwrite
# data/raw/commodities.parquet from the live reply. Two consecutive replies differ
# in about 6% of past values by single-precision float noise (32-bit float
# rounding, at most about 5e-07 relative), and occasionally by a real change: a
# fund re-basing its adjusted prices, a vendor revision, or a reply that lost
# almost all of a series' history. This file merges a fresh reply into the stored
# table one series at a time, so stored past values stay put unless a rule says
# otherwise. It is pure: no file or network I/O except fm_read_tolerance() and
# fm_refresh_check(), which read one small text file each.
#
# A series is the pair (series_id, source); rows are keyed by (series_id, source,
# date). "Relative difference" is abs(fresh - stored) / abs(stored). A stored value
# of exactly 0 equals a reply only when the reply is also exactly 0; any other
# reply on that date is outside the tolerance, and a stored 0 never enters the
# ratio of rule D. Shared dates are the stored dates, other than the latest stored
# date, that the reply also has. The latest stored date is always replaceable (a
# part-day bar is often replaced the next week) and is never a revision. New dates
# are every reply date absent from the stored series (older back-filled dates
# included).
#
# Rules, tested in this order, first match:
#   A  the reply has no rows for a stored series: HOLD (stored rows kept). Verdict
#      INDETERMINATE, label "no reply". The other series merge as normal.
#   invalid  the reply for the series holds a value that is NaN, infinite, or 0
#      where the stored value on that date is not also 0: HOLD (nothing of that
#      series is written; a series new to the table is not added). Verdict FAIL,
#      label "invalid value".
#   B  the reply has fewer than half the stored rows: HOLD (stored rows kept,
#      nothing appended or replaced). Verdict FAIL, label "collapse".
#   C  every shared value is within the tolerance: keep stored values, replace the
#      latest stored date, append new dates. Stored dates the reply no longer has
#      are kept and counted as "not returned". Verdict PASS.
#   D  a prefix re-basing: on every shared date up to the last one outside the
#      tolerance, fresh/stored is within the tolerance of the MEDIAN of those
#      ratios, every later shared date is within the tolerance of 1, the median is
#      greater than 0 and differs from 1 by more than the tolerance, and at least
#      FM_REBASE_MIN_DATES shared dates are re-based. REPLACE the series from the
#      reply. Stored dates the reply no longer has are kept (counted as "not
#      returned"): one before the break date is multiplied by the ratio, so the
#      whole series stays on one basis; one on or after it is kept as stored.
#      Verdict PASS, label "re-based", with the ratio and the break date (the first
#      shared date back at a ratio of 1; empty when every shared date is re-based,
#      and then every kept date is multiplied by the ratio).
#   E  anything else: HOLD. Verdict FAIL, label "revised", with the rows, the
#      largest relative change and the first and last revised date.
# A series new to the stored table is added whole (label "new", PASS).
#
# Accepting a held revision by hand: a series id passed in `accept` replaces that
# series whole from the reply, only when it is in rule E this run (label
# "accepted", PASS). Named in rule A, invalid or B it is refused; in rule C, D or
# new it is not needed.
#
# Accepting a held revision automatically (fm_confirm(), the weekly fetch): a rule-E
# reply is kept as a pending revision (verdict PENDING, label "revision pending")
# with the date it was first seen. A later reply, at least FM_CONFIRM_MIN_DAYS days
# after that date (so a retry the same weekend never counts), confirms it when every
# date on which that later reply differs from stored beyond the tolerance (the
# latest stored date exempt, as in rule C) is in the pending reply and within the
# tolerance of the pending value. A confirmed series is replaced from the later
# reply through the same path as a hand accept (label "auto-accepted", PASS, accept
# "auto"), and one row is appended to the revision ledger. Old enough but not
# confirmed: label "revision changed again", FAIL, and the pending revision is
# replaced by the new reply with its first-seen date reset. A pending series whose
# reply matches stored again (rule C) is cleared, label "revision withdrawn", PASS;
# one in rule D or new is cleared; one in rule A, invalid or B keeps its pending
# revision. A hand accept clears the pending revision and writes a "manual" ledger
# row.
#
# The tolerance has one home, data/data_tolerance.tsv (read by fm_read_tolerance()).

FM_COLS <- c("date", "value", "series_id", "source")
FM_TOL_COLS <- c("dataset", "rel_tolerance", "reason")
# Row verdicts. PENDING is a row verdict only; the check status is PASS, FAIL or
# INDETERMINATE (fm_refresh_check()).
FM_VERDICTS <- c("PASS", "FAIL", "INDETERMINATE", "PENDING")
# Rule D needs at least this many re-based shared dates before the break.
FM_REBASE_MIN_DATES <- 2L
# A pending revision is confirmed only by a reply at least this many days after it
# was first seen (the weekly run is 7 days apart; retries the same weekend are not).
FM_CONFIRM_MIN_DAYS <- 6L
FM_REPORT_COLS <- c(
  "run_started_at", "run_id", "dataset", "rel_tolerance",
  "series_id", "source", "rule", "verdict", "label", "accept",
  "rows_stored", "rows_reply", "rows_shared", "rows_within_tol", "rows_revised",
  "rows_added", "rows_not_returned", "rows_written", "max_rel_change",
  "first_revised_date", "last_revised_date", "ratio", "break_date", "confirm_from"
)
# The pending-revision store: the held reply rows plus the date first seen.
FM_PENDING_COLS <- c(FM_COLS, "first_seen")
# The revision ledger: one row per accepted revision, automatic or by hand.
FM_LEDGER_COLS <- c(
  "accepted_at", "run_id", "series_id", "source", "how", "first_seen",
  "rows_revised", "max_rel_change", "first_revised_date", "last_revised_date"
)

# Message text is passed through "{...}" so a brace in a path or a series id is
# printed, never interpolated.
.fm_abort <- function(msg, class, info = NULL) {
  bullets <- if (is.null(info)) c("x" = "{msg}") else c("x" = "{msg}", "i" = "{info}")
  cli::cli_abort(bullets, class = c(class, "fm_error"), call = NULL)
}

# ── The tolerance ──────────────────────────────────────────────────

# The relative tolerance for `dataset`, read from its one home. Aborts (class
# fm_tolerance_malformed) when the file is missing, lacks a column, has no row or
# several rows for the dataset, or the value is not one positive finite number.
fm_read_tolerance <- function(path, dataset) {
  if (!is.character(path) || length(path) != 1L || !file.exists(path)) {
    .fm_abort("The tolerance file is missing", "fm_tolerance_malformed", as.character(path))
  }
  d <- utils::read.delim(path, colClasses = "character", na.strings = character(),
                         quote = "", comment.char = "")
  miss <- setdiff(FM_TOL_COLS, names(d))
  if (length(miss) > 0L) {
    .fm_abort("The tolerance file lacks column(s)", "fm_tolerance_malformed",
              paste(miss, collapse = ", "))
  }
  row <- d[d$dataset == dataset, , drop = FALSE]
  if (nrow(row) != 1L) {
    .fm_abort(sprintf("The tolerance file has %d rows for dataset '%s', expected 1",
                      nrow(row), dataset), "fm_tolerance_malformed", path)
  }
  txt <- trimws(row$rel_tolerance)
  ok <- grepl("^[0-9]*[.]?[0-9]+([eE][-+]?[0-9]+)?$", txt)
  tol <- if (ok) as.numeric(txt) else NA_real_
  if (!ok || !is.finite(tol) || tol <= 0) {
    .fm_abort(sprintf("The tolerance for '%s' is not a positive number: '%s'", dataset, txt),
              "fm_tolerance_malformed", path)
  }
  if (!nzchar(trimws(row$reason))) {
    .fm_abort(sprintf("The tolerance for '%s' has no reason", dataset),
              "fm_tolerance_malformed", path)
  }
  tol
}

# ── Input checks ───────────────────────────────────────────────────

.fm_check_tol <- function(rel_tol) {
  if (!is.numeric(rel_tol) || length(rel_tol) != 1L || !is.finite(rel_tol) || rel_tol <= 0) {
    .fm_abort("rel_tol must be one positive finite number", "fm_bad_input")
  }
  invisible(rel_tol)
}

# A plain data frame of FM_COLS. Aborts (class fm_bad_input) on a missing column,
# a date column that is not Date, a non-numeric or missing value, a missing key or
# a duplicated (series_id, source, date). With `allow_nan`, a NaN value passes (the
# reply: a NaN or infinite value holds only its series, rule invalid).
.fm_check_frame <- function(d, what, allow_nan = FALSE) {
  if (!is.data.frame(d)) .fm_abort(sprintf("The %s table is not a data frame", what), "fm_bad_input")
  miss <- setdiff(FM_COLS, names(d))
  if (length(miss) > 0L) {
    .fm_abort(sprintf("The %s table lacks column(s)", what), "fm_bad_input",
              paste(miss, collapse = ", "))
  }
  d <- as.data.frame(d)[FM_COLS]
  if (!inherits(d$date, "Date")) {
    .fm_abort(sprintf("The %s table's date column is not of class Date", what), "fm_bad_input")
  }
  if (!is.numeric(d$value)) {
    .fm_abort(sprintf("The %s table's value column is not numeric", what), "fm_bad_input")
  }
  if (!is.character(d$series_id) || !is.character(d$source)) {
    .fm_abort(sprintf("The %s table's series_id and source must be text", what), "fm_bad_input")
  }
  if (anyNA(d$date) || anyNA(d$series_id) || anyNA(d$source)) {
    .fm_abort(sprintf("The %s table has a missing key (series_id, source or date)", what),
              "fm_bad_input")
  }
  missing <- if (allow_nan) is.na(d$value) & !is.nan(d$value) else is.na(d$value)
  if (any(missing)) .fm_abort(sprintf("The %s table has a missing value", what), "fm_bad_input")
  dup <- duplicated(paste(d$series_id, d$source, as.integer(d$date), sep = "\r"))
  if (any(dup)) {
    .fm_abort(sprintf("The %s table has %d duplicated (series_id, source, date) row(s)",
                      what, sum(dup)), "fm_bad_input",
              sprintf("first: %s %s %s", d$series_id[dup][1], d$source[dup][1],
                      format(d$date[dup][1])))
  }
  d
}

.fm_key <- function(d) paste(d$series_id, d$source, sep = "\r")

.fm_sort <- function(d) {
  d[order(d$source, d$series_id, d$date, method = "radix"), , drop = FALSE]
}

# ── One series ─────────────────────────────────────────────────────

# Relative difference of `fv` from the reference `sv`: abs(fv - sv) / abs(sv); a
# reference of exactly 0 equals only a value of exactly 0 (0), anything else Inf.
.fm_rel <- function(fv, sv) {
  rel <- abs(fv - sv) / abs(sv)
  zero <- sv == 0
  rel[zero] <- ifelse(fv[zero] == 0, 0, Inf)
  rel
}

# x: stored rows of one series, y: reply rows of the same series, both sorted by
# date. Returns the rule, verdict, label and the counts of the report.
.fm_classify <- function(x, y, rel_tol) {
  r <- list(rule = NA_character_, verdict = NA_character_, label = NA_character_,
            rows_stored = nrow(x), rows_reply = nrow(y), rows_shared = 0L,
            rows_within_tol = 0L, rows_revised = 0L, max_rel_change = NA_real_,
            first_revised_date = NA_character_, last_revised_date = NA_character_,
            ratio = NA_real_, break_date = NA_character_)
  set <- function(rule, verdict, label) {
    r$rule <- rule; r$verdict <- verdict; r$label <- label
    r
  }
  if (nrow(y) == 0L) return(set("A", "INDETERMINATE", "no reply"))
  # a reply value that is NaN, infinite, or a 0 not already stored on that date
  xv <- x$value[match(as.integer(y$date), as.integer(x$date))]
  bad <- !is.finite(y$value) | (y$value == 0 & (is.na(xv) | xv != 0))
  if (any(bad)) return(set("invalid", "FAIL", "invalid value"))
  if (nrow(x) == 0L) return(set("new", "PASS", "new"))
  if (nrow(y) < 0.5 * nrow(x)) return(set("B", "FAIL", "collapse"))

  latest <- max(x$date)
  xs <- x[x$date != latest, , drop = FALSE]
  m <- match(as.integer(xs$date), as.integer(y$date))   # day numbers: matching Dates is slow
  ok <- !is.na(m)
  sv <- xs$value[ok]
  fv <- y$value[m[ok]]
  dts <- xs$date[ok]
  r$rows_shared <- length(sv)
  if (length(sv) == 0L) return(set("C", "PASS", "merged"))
  # a stored 0 equals only a reply of exactly 0 (relative difference 0); any other
  # reply on that date is outside the tolerance (Inf)
  zero <- sv == 0
  rel <- .fm_rel(fv, sv)
  within <- rel <= rel_tol
  r$rows_within_tol <- sum(within)
  r$rows_revised <- sum(!within)
  r$max_rel_change <- max(rel)
  if (all(within)) return(set("C", "PASS", "merged"))

  r$first_revised_date <- format(min(dts[!within]))
  r$last_revised_date <- format(max(dts[!within]))
  if (any(zero & !within)) return(set("E", "FAIL", "revised"))
  last_bad <- max(which(!within))
  idx <- seq_len(last_bad)
  idx <- idx[!zero[idx]]                     # a stored 0 never enters the ratio
  pre <- fv[idx] / sv[idx]
  k <- if (length(pre) > 0L) stats::median(pre) else NA_real_
  if (length(pre) >= FM_REBASE_MIN_DATES && is.finite(k) && k > 0 &&
      all(abs(pre - k) / abs(k) <= rel_tol) && abs(k - 1) > rel_tol) {
    r$ratio <- k
    if (last_bad < length(dts)) r$break_date <- format(dts[last_bad + 1L])
    return(set("D", "PASS", "re-based"))
  }
  set("E", "FAIL", "revised")
}

# ── The merge ──────────────────────────────────────────────────────

#' Merge a fresh reply into the stored table, one series at a time
#'
#' @param stored,fresh data frames with columns date (Date), value (numeric),
#'   series_id, source. `stored` may have zero rows (first run).
#' @param rel_tol the relative tolerance (from fm_read_tolerance()).
#' @param accept series ids whose rule-E revision is accepted this run.
#' @return list(data, report, accept_unknown): `data` the merged table (sorted by
#'   source, series_id, date); `report` one row per series; `accept_unknown` the ids
#'   in `accept` that match no series.
fm_merge <- function(stored, fresh, rel_tol, accept = character()) {
  .fm_check_tol(rel_tol)
  stored <- .fm_check_frame(stored, "stored")
  fresh <- .fm_check_frame(fresh, "fresh", allow_nan = TRUE)
  accept <- unique(accept[!is.na(accept) & nzchar(accept)])

  sk <- .fm_key(stored)
  fk <- .fm_key(fresh)
  si <- split(seq_len(nrow(stored)), sk)
  fi <- split(seq_len(nrow(fresh)), fk)
  keys <- sort(union(names(si), names(fi)), method = "radix")

  parts <- vector("list", length(keys))
  rows <- vector("list", length(keys))
  for (j in seq_along(keys)) {
    k <- keys[[j]]
    x <- stored[if (is.null(si[[k]])) integer() else si[[k]], , drop = FALSE]
    y <- fresh[if (is.null(fi[[k]])) integer() else fi[[k]], , drop = FALSE]
    x <- x[order(x$date), , drop = FALSE]
    y <- y[order(y$date), , drop = FALSE]
    cl <- .fm_classify(x, y, rel_tol)
    id <- if (nrow(x) > 0L) x$series_id[1] else y$series_id[1]
    src <- if (nrow(x) > 0L) x$source[1] else y$source[1]

    acc <- NA_character_
    if (id %in% accept) {
      acc <- switch(cl$rule, E = "applied", A = , invalid = , B = "refused", "not needed")
    }
    if (identical(acc, "applied")) {
      cl$verdict <- "PASS"
      cl$label <- "accepted"
    }

    xd <- as.integer(x$date)
    yd <- as.integer(y$date)
    y_new <- !(yd %in% xd)
    if (cl$rule == "new" || identical(acc, "applied")) {
      out <- y
      added <- sum(y_new)
    } else if (cl$rule == "D") {
      # the reply, plus the stored dates it no longer has: before the break date on
      # the reply's basis (times the ratio), on or after it as stored
      kept <- x[!(xd %in% yd), , drop = FALSE]
      cut <- if (is.na(cl$break_date)) Inf else as.integer(as.Date(cl$break_date))
      pre <- as.integer(kept$date) < cut
      kept$value[pre] <- kept$value[pre] * cl$ratio
      out <- rbind(y, kept)
      out <- out[order(out$date), , drop = FALSE]
      added <- sum(y_new)
    } else if (cl$rule == "C") {
      latest <- max(xd)
      i <- match(latest, yd)
      if (!is.na(i)) x$value[xd == latest] <- y$value[i]
      out <- rbind(x, y[y_new, , drop = FALSE])
      added <- sum(y_new)
    } else {
      out <- x
      added <- 0L
    }
    not_returned <- sum(!(xd %in% yd))

    parts[[j]] <- out
    rows[[j]] <- data.frame(
      series_id = id, source = src, rule = cl$rule, verdict = cl$verdict, label = cl$label,
      accept = acc, rows_stored = cl$rows_stored, rows_reply = cl$rows_reply,
      rows_shared = cl$rows_shared, rows_within_tol = cl$rows_within_tol,
      rows_revised = cl$rows_revised, rows_added = as.integer(added),
      rows_not_returned = as.integer(not_returned), rows_written = nrow(out),
      max_rel_change = cl$max_rel_change, first_revised_date = cl$first_revised_date,
      last_revised_date = cl$last_revised_date, ratio = cl$ratio, break_date = cl$break_date,
      confirm_from = NA_character_, stringsAsFactors = FALSE
    )
  }
  data <- if (length(parts) > 0L) do.call(rbind, parts) else stored[0, , drop = FALSE]
  data <- .fm_sort(data)
  rownames(data) <- NULL
  report <- if (length(rows) > 0L) do.call(rbind, rows) else NULL
  known_ids <- unique(c(stored$series_id, fresh$series_id))
  list(data = data, report = report, accept_unknown = setdiff(accept, known_ids))
}

# ── Pending revisions: accepted once a later reply repeats them ─────

# A zero-row pending table with the right column types.
fm_empty_pending <- function() {
  data.frame(date = as.Date(character()), value = numeric(), series_id = character(),
             source = character(), first_seen = as.Date(character()), stringsAsFactors = FALSE)
}

# A valid pending table (FM_PENDING_COLS), or NULL treated as none. Aborts (class
# fm_pending_malformed) on anything .fm_check_frame() refuses, a value that is not
# finite, a first_seen that is not one Date per series, or a missing first_seen.
fm_check_pending <- function(pending) {
  if (is.null(pending)) return(fm_empty_pending())
  if (!is.data.frame(pending) || !"first_seen" %in% names(pending)) {
    .fm_abort("The pending table is not a data frame with a first_seen column",
              "fm_pending_malformed")
  }
  core <- tryCatch(.fm_check_frame(pending, "pending"), fm_bad_input = function(e) {
    cli::cli_abort(c("x" = "The pending table is malformed"),
                   class = c("fm_pending_malformed", "fm_error"), parent = e, call = NULL)
  })
  fs <- as.data.frame(pending)$first_seen
  if (!inherits(fs, "Date") || anyNA(fs)) {
    .fm_abort("The pending table's first_seen must be a Date with no missing value",
              "fm_pending_malformed")
  }
  if (!all(is.finite(core$value))) {
    .fm_abort("The pending table has a value that is not finite", "fm_pending_malformed")
  }
  n_fs <- tapply(as.integer(fs), .fm_key(core), function(v) length(unique(v)))
  if (any(n_fs != 1L)) {
    .fm_abort("The pending table has more than one first_seen for a series",
              "fm_pending_malformed")
  }
  out <- data.frame(core, first_seen = fs, stringsAsFactors = FALSE)
  out <- .fm_sort(out)
  rownames(out) <- NULL
  out[FM_PENDING_COLS]
}

# TRUE when the reply `y` confirms the pending reply `p` for a series stored as `x`
# (all three sorted by date): every shared date (latest stored date exempt) on which
# `y` differs from stored beyond the tolerance is in `p` and within the tolerance
# of the pending value there.
.fm_confirms <- function(x, y, p, rel_tol) {
  latest <- max(x$date)
  xs <- x[x$date != latest, , drop = FALSE]
  m <- match(as.integer(xs$date), as.integer(y$date))
  ok <- !is.na(m)
  fv <- y$value[m[ok]]
  out <- .fm_rel(fv, xs$value[ok]) > rel_tol
  if (!any(out)) return(FALSE)
  rev_dates <- as.integer(xs$date[ok][out])
  mp <- match(rev_dates, as.integer(p$date))
  if (anyNA(mp)) return(FALSE)
  all(.fm_rel(fv[out], p$value[mp]) <= rel_tol)
}

#' Merge a fresh reply, accepting a held revision once a later reply repeats it
#'
#' Wraps fm_merge(): see the header of this file for the rules.
#' @param stored,fresh,rel_tol,accept as fm_merge(); `accept` is the hand override.
#' @param pending the pending-revision table (FM_PENDING_COLS), or NULL for none.
#' @param run_date the run's date (Date, UTC).
#' @param min_days the least number of days between first sight and confirmation.
#' @param run_id recorded in the ledger rows.
#' @return list(data, report, pending, ledger, accept_unknown): `pending` the table
#'   to store for the next run (possibly zero rows); `ledger` the rows to append
#'   (FM_LEDGER_COLS, all text, possibly zero rows).
fm_confirm <- function(stored, fresh, pending, rel_tol, run_date,
                       min_days = FM_CONFIRM_MIN_DAYS, accept = character(), run_id = "local") {
  .fm_check_tol(rel_tol)
  if (!inherits(run_date, "Date") || length(run_date) != 1L || is.na(run_date)) {
    .fm_abort("run_date must be one Date", "fm_bad_input")
  }
  if (!is.numeric(min_days) || length(min_days) != 1L || !is.finite(min_days) || min_days < 0) {
    .fm_abort("min_days must be one non-negative number", "fm_bad_input")
  }
  pending <- fm_check_pending(pending)
  stored <- .fm_check_frame(stored, "stored")
  fresh <- .fm_check_frame(fresh, "fresh", allow_nan = TRUE)
  manual <- unique(accept[!is.na(accept) & nzchar(accept)])

  m0 <- fm_merge(stored, fresh, rel_tol, accept = manual)
  r0 <- m0$report
  rk <- .fm_key(r0)
  pk <- .fm_key(pending)
  sk <- .fm_key(stored)
  fk <- .fm_key(fresh)
  by_date <- function(d) d[order(d$date), , drop = FALSE]

  drop_keys <- character()
  add <- list()
  confirmed <- character()
  ledger <- list()
  over <- list()   # key -> list(verdict, label, confirm_from)
  ledger_row <- function(j, how, fs) {
    data.frame(accepted_at = format(run_date), run_id = as.character(run_id),
               series_id = r0$series_id[j], source = r0$source[j], how = how,
               first_seen = if (is.na(fs)) NA_character_ else format(fs),
               rows_revised = as.character(r0$rows_revised[j]),
               max_rel_change = .fm_num_text(r0$max_rel_change[j], 6L),
               first_revised_date = r0$first_revised_date[j],
               last_revised_date = r0$last_revised_date[j], stringsAsFactors = FALSE)
  }
  as_pending <- function(k) {
    y <- fresh[fk == k, FM_COLS, drop = FALSE]
    data.frame(y, first_seen = rep(run_date, nrow(y)), stringsAsFactors = FALSE)
  }

  for (j in seq_len(NROW(r0))) {
    k <- rk[j]
    has_p <- k %in% pk
    p <- by_date(pending[pk == k, , drop = FALSE])
    fs <- if (has_p) p$first_seen[1] else as.Date(NA)
    rule <- r0$rule[j]
    if (identical(r0$accept[j], "applied")) {
      drop_keys <- c(drop_keys, k)
      ledger[[length(ledger) + 1L]] <- ledger_row(j, "manual", fs)
      next
    }
    if (rule == "E") {
      if (!has_p) {
        add[[k]] <- as_pending(k)
        over[[k]] <- list("PENDING", "revision pending", format(run_date + min_days))
      } else if (as.numeric(run_date - fs) < min_days) {
        over[[k]] <- list("PENDING", "revision pending", format(fs + min_days))
      } else if (.fm_confirms(by_date(stored[sk == k, , drop = FALSE]),
                              by_date(fresh[fk == k, , drop = FALSE]), p, rel_tol)) {
        drop_keys <- c(drop_keys, k)
        confirmed <- c(confirmed, k)
        ledger[[length(ledger) + 1L]] <- ledger_row(j, "auto", fs)
      } else {
        drop_keys <- c(drop_keys, k)
        add[[k]] <- as_pending(k)
        over[[k]] <- list("FAIL", "revision changed again", format(run_date + min_days))
      }
    } else if (has_p && rule %in% c("C", "D", "new")) {
      drop_keys <- c(drop_keys, k)
      if (rule == "C") over[[k]] <- list("PASS", "revision withdrawn", NA_character_)
    }
  }

  m <- m0
  if (length(confirmed) > 0L) {
    ids <- r0$series_id[match(confirmed, rk)]
    m <- fm_merge(stored, fresh, rel_tol, accept = union(manual, ids))
    applied <- .fm_key(m$report)[m$report$accept %in% "applied"]
    stray <- setdiff(applied, c(confirmed, rk[r0$accept %in% "applied"]))
    if (length(stray) > 0L) {
      .fm_abort("A confirmed series id is shared by another held series in a different source",
                "fm_bad_input", paste(sub("\r", " ", stray, fixed = TRUE), collapse = ", "))
    }
  }
  report <- m$report
  k2 <- .fm_key(report)
  if (length(confirmed) > 0L) {
    i <- match(confirmed, k2)
    report$label[i] <- "auto-accepted"
    report$accept[i] <- "auto"
  }
  for (k in names(over)) {
    i <- match(k, k2)
    report$verdict[i] <- over[[k]][[1]]
    report$label[i] <- over[[k]][[2]]
    report$confirm_from[i] <- over[[k]][[3]]
  }

  keep <- pending[!(pk %in% drop_keys), , drop = FALSE]
  pend <- do.call(rbind, c(list(keep), unname(add)))
  pend <- .fm_sort(pend)
  rownames(pend) <- NULL
  led <- if (length(ledger) > 0L) do.call(rbind, ledger) else {
    stats::setNames(as.data.frame(replicate(length(FM_LEDGER_COLS), character(), simplify = FALSE),
                                  stringsAsFactors = FALSE), FM_LEDGER_COLS)
  }
  list(data = m$data, report = report, pending = pend[FM_PENDING_COLS],
       ledger = led[FM_LEDGER_COLS], accept_unknown = m0$accept_unknown)
}

# ── The refresh report ─────────────────────────────────────────────

.fm_num_text <- function(x, digits) {
  ifelse(is.na(x), NA_character_, trimws(formatC(x, digits = digits, format = "g")))
}

# The report as written to disk: every column text, stamped with the run and the
# tolerance used, in FM_REPORT_COLS order.
fm_report_table <- function(report, dataset, rel_tol, run_id, run_started_at) {
  out <- data.frame(
    run_started_at = run_started_at, run_id = run_id, dataset = dataset,
    rel_tolerance = as.character(rel_tol), report, stringsAsFactors = FALSE
  )
  for (nm in c("rows_stored", "rows_reply", "rows_shared", "rows_within_tol", "rows_revised",
               "rows_added", "rows_not_returned", "rows_written")) {
    out[[nm]] <- as.character(out[[nm]])
  }
  out$max_rel_change <- .fm_num_text(out$max_rel_change, 6L)
  out$ratio <- .fm_num_text(out$ratio, 10L)
  out[FM_REPORT_COLS]
}

# ── Reading the report back: the check ─────────────────────────────

# Reads a refresh report and answers PASS / FAIL / INDETERMINATE. Never aborts.
#   INDETERMINATE: the report is missing, unreadable, empty or lacks a column; it
#     is not from run `run_id` (when given); it has a verdict word outside
#     FM_VERDICTS; or a series is INDETERMINATE and none is FAIL.
#   FAIL: a series is FAIL; or (when `rel_tol` is given) the tolerance recorded in
#     the report is not the tolerance in the file, so the stored file was merged
#     under a different tolerance.
#   PASS otherwise. A PENDING series (a revision waiting for its confirming reply)
#     does not lower a PASS; it is listed in `pending`.
# Returns list(status, reason, rebased, failed, pending, series); `series` holds only
# text columns (dates as text).
fm_refresh_check <- function(report_path, rel_tol = NULL, run_id = NULL) {
  res <- function(status, reason, d = NULL) {
    if (is.null(d)) {
      return(list(status = status, reason = reason, rebased = character(),
                  failed = character(), pending = character(), series = NULL))
    }
    list(status = status, reason = reason,
         rebased = d$series_id[d$rule == "D" & d$verdict == "PASS"],
         failed = d$series_id[d$verdict == "FAIL"],
         pending = d$series_id[d$verdict == "PENDING"],
         series = d[c("series_id", "source", "rule", "verdict", "label", "accept",
                      "first_revised_date", "last_revised_date", "ratio", "break_date",
                      "rows_not_returned", "confirm_from")])
  }
  named <- function(i) paste(sprintf("%s (%s)", d$series_id[i], d$label[i]), collapse = ", ")
  if (!file.exists(report_path)) {
    return(res("INDETERMINATE", sprintf("the refresh report %s does not exist", report_path)))
  }
  d <- tryCatch(utils::read.csv(report_path, colClasses = "character", na.strings = ""),
                error = function(e) e)
  if (inherits(d, "error")) {
    return(res("INDETERMINATE", sprintf("the refresh report cannot be read: %s",
                                         conditionMessage(d))))
  }
  miss <- setdiff(FM_REPORT_COLS, names(d))
  if (length(miss) > 0L || nrow(d) == 0L) {
    return(res("INDETERMINATE", if (length(miss) > 0L) {
      sprintf("the refresh report lacks column(s): %s", paste(miss, collapse = ", "))
    } else {
      "the refresh report has no row"
    }))
  }
  if (!is.null(run_id)) {
    got <- unique(d$run_id)
    if (!identical(got, as.character(run_id))) {
      return(res("INDETERMINATE", sprintf("the refresh report is from run %s, not this run (%s)",
                                           paste(got, collapse = ", "), run_id)))
    }
  }
  bad <- setdiff(unique(d$verdict), FM_VERDICTS)
  if (length(bad) > 0L) {
    return(res("INDETERMINATE", sprintf("the refresh report has unknown verdict(s): %s",
                                         paste(bad, collapse = ", ")), d))
  }
  if (!is.null(rel_tol)) {
    used <- unique(d$rel_tolerance)
    if (!identical(used, as.character(rel_tol))) {
      return(res("FAIL", sprintf(
        "the stored file was merged under tolerance %s but the tolerance file says %s",
        paste(used, collapse = ", "), as.character(rel_tol)), d))
    }
  }
  n_fail <- sum(d$verdict == "FAIL")
  if (n_fail > 0L) {
    return(res("FAIL", sprintf("%d series held (%s)", n_fail,
                               paste(d$series_id[d$verdict == "FAIL"], collapse = ", ")), d))
  }
  und <- which(d$verdict == "INDETERMINATE")
  if (length(und) > 0L) {
    return(res("INDETERMINATE", sprintf("%d series undecided: %s", length(und), named(und)), d))
  }
  pend <- which(d$verdict == "PENDING")
  if (length(pend) > 0L) {
    return(res("PASS", sprintf(paste0(
      "%d series, %d PASS and %d holding a revision that waits for a confirming weekly reply (%s)"),
      nrow(d), nrow(d) - length(pend), length(pend), paste(d$series_id[pend], collapse = ", ")), d))
  }
  res("PASS", sprintf("%d series, all PASS", nrow(d)), d)
}

# The exit code of a check status: 0 PASS, 1 FAIL, 3 INDETERMINATE.
fm_status_code <- function(status) {
  switch(status, PASS = 0L, FAIL = 1L, 3L)
}

# Called in the target, so a FAIL or INDETERMINATE shows in the build output. PASS
# is silent. Returns its argument unchanged and never aborts.
fm_refresh_check_warn <- function(chk) {
  if (!identical(chk$status, "PASS")) {
    cli::cli_warn(c("!" = "Commodity refresh check is {chk$status}",
                    "i" = "{chk$reason}"))
  }
  chk
}
