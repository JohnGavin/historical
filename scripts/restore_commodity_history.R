#!/usr/bin/env Rscript
# Restore the lost history of one commodity series from an earlier commit (#1246).
#
# On 19 December 2026 the stored cocoa series (CC=F) fell from 6,758 rows to 2:
# Yahoo answered the weekly fetch with a near-empty reply, and the merge
# protection (R/frozen_merge.R, rule B "collapse") did not exist yet. Cocoa is in
# the commodity mean-reversion universe, so the universe silently lost a
# commodity. Yahoo still returns a near-empty reply, so the history is taken from
# the last good commit.
#
# What it does, and what it never does:
#   * adds only the dates of the old series that the stored series does not have;
#   * never changes a stored value;
#   * refuses (exit 1, nothing written) when a date both have differs by more than
#     the tolerance of data/data_tolerance.tsv (dataset "commodities"), when an
#     old value is not finite and positive, or when the old commit has no rows for
#     the series;
#   * stops with exit 3 (could not decide, nothing written) when the stored rows of
#     the series exist but share no date with the old rows, because then nothing
#     shows that the two are the same series on the same scale; pass
#     --allow-no-overlap once the owner has judged that they are;
#   * writes nothing when there is nothing to add (re-running is safe).
# The revision ledger (data/raw/commodities_revisions.csv) records ACCEPTED
# REVISIONS of values that were stored; a restore changes no stored value, so it
# is documented in docs/DATA_SOURCES.md instead of being forced into that schema.
#
# Usage (repo root):
#   Rscript scripts/restore_commodity_history.R --series=CC=F --from-commit=0e740f6e
#   add --dry-run to report without writing, and --allow-no-overlap to restore
#   when the stored rows share no date with the old rows.
#
# Exit codes: 0 done (rows added, or nothing to add); 1 refused by a check;
#             2 usage; 3 could not decide (git or file error, or no shared date
#             without --allow-no-overlap).

suppressPackageStartupMessages({
  library(cli)
})

.rc_root <- function() {
  from_file <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  if (length(from_file) > 0L &&
      basename(sub("^--file=", "", from_file[1])) == "restore_commodity_history.R") {
    return(normalizePath(file.path(dirname(sub("^--file=", "", from_file[1])), ".."),
                         mustWork = FALSE))
  }
  if (requireNamespace("here", quietly = TRUE)) return(here::here())
  getwd()
}

source(file.path(.rc_root(), "R", "frozen_merge.R"))

#' The pure part: what a restore would do
#'
#' @param stored,old Tables with `date` (Date), `value`, `series_id`, `source`.
#' @param series The series id to restore.
#' @param rel_tol The relative tolerance for a date both tables have.
#' @param allow_no_overlap When FALSE (default) and the stored rows of the series
#'   exist but share no date with the old rows, nothing is restored ("undecided").
#' @return list(status, reason, data, added, shared, max_rel). `status` is
#'   "ok", "refused" or "undecided"; `data` is the stored table plus the added rows
#'   (sorted), or `stored` unchanged when refused or undecided.
rc_restore <- function(stored, old, series, rel_tol, allow_no_overlap = FALSE) {
  .fm_check_tol(rel_tol)
  stored <- .fm_check_frame(stored, "stored")
  old <- .fm_check_frame(old, "old")
  refuse <- function(reason, status = "refused") {
    list(status = status, reason = reason, data = stored, added = stored[0, ],
         shared = 0L, max_rel = NA_real_)
  }
  o <- old[old$series_id == series, , drop = FALSE]
  if (nrow(o) == 0L) return(refuse(sprintf("the old commit has no rows for %s", series)))
  if (!all(is.finite(o$value)) || any(o$value <= 0)) {
    return(refuse("an old value is not finite and positive"))
  }
  srcs <- unique(o$source)
  if (length(srcs) != 1L) {
    return(refuse(sprintf("the old rows of %s come from %d sources, expected 1", series, length(srcs))))
  }
  s <- stored[stored$series_id == series & stored$source == srcs, , drop = FALSE]
  m <- match(as.integer(o$date), as.integer(s$date))
  shared <- !is.na(m)
  max_rel <- NA_real_
  if (any(shared)) {
    rel <- .fm_rel(o$value[shared], s$value[m[shared]])
    max_rel <- max(rel)
    if (any(rel > rel_tol)) {
      return(refuse(sprintf(
        "%d shared date(s) differ by more than the tolerance %s (largest %s, first on %s)",
        sum(rel > rel_tol), format(rel_tol), format(signif(max_rel, 3)),
        format(o$date[shared][which(rel > rel_tol)[1L]]))))
    }
  }
  if (nrow(s) > 0L && !any(shared) && !isTRUE(allow_no_overlap)) {
    return(refuse(sprintf(
      "the %d stored row(s) of %s share no date with the old rows, so nothing shows they are on the same scale; pass --allow-no-overlap to restore anyway",
      nrow(s), series), status = "undecided"))
  }
  add <- o[!shared, , drop = FALSE]
  data <- if (nrow(add) > 0L) rbind(stored, add) else stored
  data <- .fm_sort(data)
  rownames(data) <- NULL
  list(status = "ok", reason = "", data = data, added = add, shared = sum(shared),
       max_rel = max_rel)
}

# The old table: data/raw/commodities.parquet as of `commit`, read with git.
rc_read_old <- function(root, commit) {
  tmp <- tempfile(fileext = ".parquet")
  on.exit(unlink(tmp), add = TRUE)
  status <- suppressWarnings(system2(
    "git", c("-C", shQuote(root), "show", shQuote(paste0(commit, ":data/raw/commodities.parquet"))),
    stdout = tmp, stderr = FALSE))
  if (!identical(status, 0L) || !file.exists(tmp) || file.size(tmp) == 0L) {
    cli_abort(c("x" = "git could not show data/raw/commodities.parquet at {.val {commit}}."),
              class = "rc_git_failed")
  }
  d <- as.data.frame(arrow::read_parquet(tmp))
  d$date <- as.Date(d$date)
  d[FM_COLS]
}

rc_parse_args <- function(args) {
  get <- function(key) {
    hit <- grep(paste0("^--", key, "="), args, value = TRUE)
    if (length(hit) == 1L) sub(paste0("^--", key, "="), "", hit) else NA_character_
  }
  known <- grepl("^--(series|from-commit)=.+$", args) | args %in% c("--dry-run", "--allow-no-overlap")
  list(series = get("series"), commit = get("from-commit"),
       dry_run = "--dry-run" %in% args,
       allow_no_overlap = "--allow-no-overlap" %in% args, unknown = args[!known])
}

rc_main <- function(args = commandArgs(TRUE), root = .rc_root()) {
  a <- rc_parse_args(args)
  if (is.na(a$series) || is.na(a$commit) || length(a$unknown) > 0L) {
    message("usage: restore_commodity_history.R --series=ID --from-commit=SHA [--dry-run] [--allow-no-overlap]")
    return(2L)
  }
  stored_path <- file.path(root, "data", "raw", "commodities.parquet")
  tryCatch({
    rel_tol <- fm_read_tolerance(file.path(root, "data", "data_tolerance.tsv"), "commodities")
    stored <- as.data.frame(arrow::read_parquet(stored_path))
    stored$date <- as.Date(stored$date)
    stored <- stored[FM_COLS]
    old <- rc_read_old(root, a$commit)
    r <- rc_restore(stored, old, a$series, rel_tol, allow_no_overlap = a$allow_no_overlap)
    if (identical(r$status, "undecided")) {
      message("INDETERMINATE: ", r$reason, "; nothing written")
      return(3L)
    }
    if (identical(r$status, "refused")) {
      cli_alert_danger("REFUSED: {r$reason}; nothing written")
      return(1L)
    }
    cli_inform(c(
      "i" = "{a$series}: {nrow(stored[stored$series_id == a$series, ])} stored row{?s}, {r$shared} shared date{?s}, {nrow(r$added)} to add.",
      "i" = if (nrow(r$added) > 0L) "Added dates {format(min(r$added$date))} to {format(max(r$added$date))}." else "Nothing to add."
    ))
    if (nrow(r$added) == 0L || a$dry_run) return(0L)
    tmp <- tempfile(".commodities-", tmpdir = dirname(stored_path), fileext = ".parquet.tmp")
    on.exit(unlink(tmp), add = TRUE)
    arrow::write_parquet(r$data, tmp, compression = "zstd")
    if (!file.rename(tmp, stored_path)) {
      cli_abort("Could not move the new file into place: {.file {stored_path}}")
    }
    cli_inform(c("v" = "{nrow(r$data)} rows written to {.file {stored_path}}."))
    0L
  }, error = function(e) {
    message("INDETERMINATE: ", conditionMessage(e))
    3L
  })
}

if (sys.nframe() == 0L) {
  quit(save = "no", status = rc_main())
}
