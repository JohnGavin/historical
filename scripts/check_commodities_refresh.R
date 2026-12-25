#!/usr/bin/env Rscript
# Read the commodity refresh report and answer PASS / FAIL / INDETERMINATE (#1246).
#
# Run by the `commodities-refresh-verdict` job of .github/workflows/data-poll.yml
# after the poll, against the report the commodity poll leg just committed. That job
# is the red signal: the fetch itself exits 0 when it wrote a consistent file, even
# when a series is held.
#
# Usage:
#   Rscript scripts/check_commodities_refresh.R [--report=PATH] [--run-id=ID] [--tolerance=PATH]
#     --report     default data/raw/commodities_refresh.csv
#     --run-id     the report must come from this workflow run (else INDETERMINATE)
#     --tolerance  also require the tolerance recorded in the report to equal the
#                  one in this file (else FAIL)
#
# Exit codes: 0 every series PASS or PENDING; 1 a series is held (FAIL) or the
# tolerance differs; 2 usage; 3 the report is missing, unreadable, or not from this
# run, or (with no FAIL) a stored series had no reply (rule A, held as
# INDETERMINATE). A re-based series (rule D) stays green and is named on a
# ::notice:: line. A revision waiting for its confirming weekly reply (PENDING)
# stays green and is named on a ::warning:: line with the earliest date a reply can
# confirm it.

.ccr_root <- function() {
  # --file names the running script only when this file is run by Rscript; when it
  # is source()d (tests), --file may name another script, so fall back to here().
  from_file <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  if (length(from_file) > 0L && basename(sub("^--file=", "", from_file[1])) == "check_commodities_refresh.R") {
    return(normalizePath(file.path(dirname(sub("^--file=", "", from_file[1])), ".."),
                         mustWork = FALSE))
  }
  if (requireNamespace("here", quietly = TRUE)) return(here::here())
  getwd()
}

source(file.path(.ccr_root(), "R", "frozen_merge.R"))

.ccr_usage <- paste(
  "Usage: Rscript scripts/check_commodities_refresh.R",
  "[--report=PATH] [--run-id=ID] [--tolerance=PATH]"
)

# Labels of a series held by rule E: "revised" (fm_merge() alone) and "revision
# changed again" (fm_confirm(): the vendor's revision moved between weekly replies).
CCR_REVISED_LABELS <- c("revised", "revision changed again")

# What the operator can do about each held series, by the rule that held it. A
# series held by rule E waits again for a weekly reply that repeats its revision and
# is then accepted automatically; the accept_revision input is an override, never a
# required step. The merge refuses the accept for a collapse or an invalid value,
# which clear when the vendor's reply is valid again.
ccr_hold_hint <- function(series) {
  held <- series[series$verdict == "FAIL", , drop = FALSE]
  revised <- held$series_id[held$label %in% CCR_REVISED_LABELS]
  stuck <- held$series_id[!held$label %in% CCR_REVISED_LABELS]
  parts <- character()
  if (length(revised) > 0L) {
    parts <- c(parts, sprintf(paste0(
      "%s: held because the vendor's revision of past values changed again between weekly ",
      "replies; it is accepted automatically once a later weekly reply, at least %d days on, ",
      "repeats it within the tolerance. Override only if you want it accepted now: dispatch ",
      "this workflow with source=commodities and accept_revision=<series id>"),
      paste(revised, collapse = ", "), FM_CONFIRM_MIN_DAYS))
  }
  if (length(stuck) > 0L) {
    why <- paste0(stuck, " (", held$label[match(stuck, held$series_id)], ")")
    parts <- c(parts, sprintf(paste0(
      "%s: this hold cannot be accepted and clears only when the vendor's reply is valid again"),
      paste(why, collapse = ", ")))
  }
  if (length(parts) == 0L) return("No series is held; the reason is above.")
  paste0(paste(parts, collapse = ". "), ".")
}

ccr_main <- function(args = commandArgs(trailingOnly = TRUE), out = function(...) cat(..., "\n", sep = "")) {
  opts <- list(report = file.path(.ccr_root(), "data", "raw", "commodities_refresh.csv"),
               `run-id` = NULL, tolerance = NULL)
  for (a in args) {
    key <- sub("^--([^=]+)=.*$", "\\1", a)
    if (!grepl("^--[^=]+=", a) || !key %in% names(opts)) {
      out(.ccr_usage)
      out("unknown argument: ", a)
      return(2L)
    }
    opts[[key]] <- sub("^--[^=]+=", "", a)
  }
  rel_tol <- NULL
  if (!is.null(opts$tolerance)) {
    rel_tol <- tryCatch(fm_read_tolerance(opts$tolerance, "commodities"), error = function(e) e)
    if (inherits(rel_tol, "error")) {
      out("::error::INDETERMINATE: ", conditionMessage(rel_tol))
      return(3L)
    }
  }
  chk <- fm_refresh_check(opts$report, rel_tol = rel_tol, run_id = opts$`run-id`)
  if (!is.null(chk$series)) {
    s <- chk$series
    for (i in seq_len(nrow(s))) {
      out(sprintf("%-14s %-9s rule %-3s %-13s %s", s$series_id[i], s$source[i], s$rule[i],
                  s$verdict[i], s$label[i]))
    }
  }
  for (id in chk$rebased) {
    i <- which(chk$series$series_id == id & chk$series$rule == "D")[1]
    out(sprintf(paste0("::notice::%s was re-based by the vendor and replaced from the vendor's reply; ",
                       "%s stored date(s) the reply lacks were kept (those before the break on the new basis) ",
                       "(ratio %s, break date %s)"),
                id, chk$series$rows_not_returned[i], chk$series$ratio[i],
                if (is.na(chk$series$break_date[i])) "none: every shared date re-based"
                else chk$series$break_date[i]))
  }
  for (id in chk$pending) {
    i <- which(chk$series$series_id == id & chk$series$verdict == "PENDING")[1]
    out(sprintf(paste0("::warning::%s (%s) holds a vendor revision of its stored history, ",
                       "waiting for a confirming weekly reply: a reply on or after %s that ",
                       "repeats it within the tolerance accepts it automatically ",
                       "(revised dates %s to %s)"),
                id, chk$series$source[i], chk$series$confirm_from[i],
                chk$series$first_revised_date[i], chk$series$last_revised_date[i]))
  }
  if (chk$status == "FAIL") {
    out("::error::FAIL: ", chk$reason, ". ", ccr_hold_hint(chk$series))
  } else if (chk$status == "INDETERMINATE") {
    out("::error::INDETERMINATE: ", chk$reason)
  } else {
    out("PASS: ", chk$reason)
  }
  fm_status_code(chk$status)
}

if (sys.nframe() == 0L) {
  quit(save = "no", status = ccr_main())
}
