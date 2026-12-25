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
# date). "Relative difference" is abs(fresh - stored) / abs(stored); a stored value
# of exactly 0 cannot be compared and aborts (class fm_zero_stored). Shared dates
# are the stored dates, other than the latest stored date, that the reply also
# has. The latest stored date is always replaceable (a part-day bar is often
# replaced the next week) and is never a revision. New dates are every reply date
# absent from the stored series (older back-filled dates included).
#
# Rules, tested in this order, first match:
#   A  the reply has no rows for a stored series. Nothing is written for ANY series
#      this run; fm_merge() returns status 3 and the caller writes nothing.
#      Verdict INDETERMINATE.
#   B  the reply has fewer than half the stored rows: HOLD (stored rows kept,
#      nothing appended or replaced). Verdict FAIL, label "collapse".
#   C  every shared value is within the tolerance: keep stored values, replace the
#      latest stored date, append new dates. Stored dates the reply no longer has
#      are kept and counted as "not returned". Verdict PASS.
#   D  a prefix re-basing: on every shared date up to the last one outside the
#      tolerance, fresh/stored is within the tolerance of the MEDIAN of those
#      ratios, every later shared date is within the tolerance of 1, and the median
#      differs from 1 by more than the tolerance. REPLACE the series whole from the
#      reply. Verdict PASS, label "re-based", with the ratio and the break date (the
#      first shared date back at a ratio of 1; empty when every shared date is
#      re-based).
#   E  anything else: HOLD. Verdict FAIL, label "revised", with the rows, the
#      largest relative change and the first and last revised date.
# A series new to the stored table is added whole (label "new", PASS).
#
# Accepting a held revision: a series id passed in `accept` replaces that series
# whole from the reply, only when it is in rule E this run (label "accepted",
# PASS). Named in rule A or B it is refused; in rule C, D or new it is not needed.
#
# The tolerance has one home, data/data_tolerance.tsv (read by fm_read_tolerance()).

FM_COLS <- c("date", "value", "series_id", "source")
FM_TOL_COLS <- c("dataset", "rel_tolerance", "reason")
FM_VERDICTS <- c("PASS", "FAIL", "INDETERMINATE")
FM_REPORT_COLS <- c(
  "run_started_at", "run_id", "dataset", "rel_tolerance",
  "series_id", "source", "rule", "verdict", "label", "accept",
  "rows_stored", "rows_reply", "rows_shared", "rows_within_tol", "rows_revised",
  "rows_added", "rows_not_returned", "rows_written", "max_rel_change",
  "first_revised_date", "last_revised_date", "ratio", "break_date"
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
# a duplicated (series_id, source, date).
.fm_check_frame <- function(d, what) {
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
  if (anyNA(d$value)) .fm_abort(sprintf("The %s table has a missing value", what), "fm_bad_input")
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
  if (nrow(x) == 0L) return(set("new", "PASS", "new"))
  if (nrow(y) == 0L) return(set("A", "INDETERMINATE", "no reply"))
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
  if (any(sv == 0)) {
    .fm_abort("A stored value of exactly 0 cannot be compared by relative difference",
              "fm_zero_stored",
              sprintf("%s %s %s", x$series_id[1], x$source[1], format(dts[sv == 0][1])))
  }
  rel <- abs(fv - sv) / abs(sv)
  within <- rel <= rel_tol
  r$rows_within_tol <- sum(within)
  r$rows_revised <- sum(!within)
  r$max_rel_change <- max(rel)
  if (all(within)) return(set("C", "PASS", "merged"))

  r$first_revised_date <- format(min(dts[!within]))
  r$last_revised_date <- format(max(dts[!within]))
  last_bad <- max(which(!within))
  pre <- fv[seq_len(last_bad)] / sv[seq_len(last_bad)]
  k <- stats::median(pre)
  if (is.finite(k) && k != 0 && all(abs(pre - k) / abs(k) <= rel_tol) && abs(k - 1) > rel_tol) {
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
#' @return list(data, report, status, accept_unknown): `data` the merged table
#'   (sorted by source, series_id, date); `report` one row per series; `status` 3
#'   when any series is rule A (write nothing), else 0; `accept_unknown` the ids in
#'   `accept` that match no series.
fm_merge <- function(stored, fresh, rel_tol, accept = character()) {
  .fm_check_tol(rel_tol)
  stored <- .fm_check_frame(stored, "stored")
  fresh <- .fm_check_frame(fresh, "fresh")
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
      acc <- switch(cl$rule, E = "applied", A = , B = "refused", "not needed")
    }
    if (identical(acc, "applied")) {
      cl$verdict <- "PASS"
      cl$label <- "accepted"
    }

    xd <- as.integer(x$date)
    yd <- as.integer(y$date)
    y_new <- !(yd %in% xd)
    if (cl$rule %in% c("new", "D") || identical(acc, "applied")) {
      out <- y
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
      stringsAsFactors = FALSE
    )
  }
  data <- if (length(parts) > 0L) do.call(rbind, parts) else stored[0, , drop = FALSE]
  data <- .fm_sort(data)
  rownames(data) <- NULL
  report <- if (length(rows) > 0L) do.call(rbind, rows) else NULL
  known_ids <- unique(c(stored$series_id, fresh$series_id))
  list(data = data, report = report,
       status = if (!is.null(report) && any(report$rule == "A")) 3L else 0L,
       accept_unknown = setdiff(accept, known_ids))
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
#   PASS otherwise.
# Returns list(status, reason, rebased, failed, series); `series` holds only text
# columns (dates as text).
fm_refresh_check <- function(report_path, rel_tol = NULL, run_id = NULL) {
  res <- function(status, reason, d = NULL) {
    if (is.null(d)) {
      return(list(status = status, reason = reason, rebased = character(),
                  failed = character(), series = NULL))
    }
    list(status = status, reason = reason,
         rebased = d$series_id[d$rule == "D" & d$verdict == "PASS"],
         failed = d$series_id[d$verdict == "FAIL"],
         series = d[c("series_id", "source", "rule", "verdict", "label", "accept",
                      "first_revised_date", "last_revised_date", "ratio", "break_date")])
  }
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
  if (any(d$verdict == "INDETERMINATE")) {
    return(res("INDETERMINATE", "a series had no reply", d))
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
