# One-off branch check (#587 trust limit): research-log rows added on a branch must
# carry a `timestamp` that matches the commit that first adds their file.
#
# For each log file added on the branch (git diff --diff-filter=A <base>...HEAD),
# compare every row's `timestamp` with the committer date of the commit that first
# adds that file, as UTC instants: |diff| <= 3600 s AND the row is not later than
# the commit. This catches a backdated or future-dated row; it is not a seal.
#
# The log is append-only: the check also FAILs when any existing research-log file
# is modified or deleted on the branch (relative to the base).
#
# Exit codes: 0 PASS, 1 FAIL, 3 INDETERMINATE (cannot decide, e.g. no commit yet
# for an added file, unreadable file, git failure). 2 = usage.
#
# Run (repo root):
#   nix develop . --command Rscript scripts/rlog_new_rows_commit_check.R [base_ref [repo_dir]]
# base_ref defaults to origin/main; repo_dir defaults to ".".

# Pure decision: one row per (file, row). `row_ts` and `commit_ts` are POSIXct.
rlog_commit_check_rows <- function(files, row_ts, commit_ts, tol_secs = 3600) {
  stopifnot(length(files) == length(row_ts), length(files) == length(commit_ts))
  diff_s <- as.numeric(difftime(row_ts, commit_ts, units = "secs"))
  verdict <- ifelse(
    is.na(diff_s), "INDETERMINATE",
    ifelse(abs(diff_s) <= tol_secs & diff_s <= 0, "PASS", "FAIL")
  )
  data.frame(file = files, diff_secs = diff_s, verdict = verdict,
             stringsAsFactors = FALSE)
}

rlog_commit_check_main <- function(base = "origin/main", repo = ".", tol_secs = 3600) {
  git <- function(...) system2("git", c("-C", repo, ...), stdout = TRUE, stderr = FALSE)
  range <- paste0(base, "...HEAD")
  added <- tryCatch(
    git("diff", "--name-only", "--no-renames", "--diff-filter=A", range,
        "--", "inst/extdata/research_log"),
    error = function(e) NULL, warning = function(w) NULL
  )
  if (is.null(added)) {
    cat("INDETERMINATE: git diff against", base, "failed\n")
    return(3L)
  }
  changed <- tryCatch(
    git("diff", "--name-only", "--no-renames", "--diff-filter=MD", range,
        "--", "inst/extdata/research_log"),
    error = function(e) NULL, warning = function(w) NULL
  )
  if (is.null(changed)) {
    cat("INDETERMINATE: git diff (modified/deleted) against", base, "failed\n")
    return(3L)
  }
  if (length(changed) > 0L) {
    cat("FAIL: existing research-log file(s) modified or deleted (append-only):\n")
    cat(paste0("  ", changed), sep = "\n")
    return(1L)
  }
  added <- added[grepl("\\.parquet$", added)]
  if (length(added) == 0L) {
    cat("INDETERMINATE: no research-log files added on this branch\n")
    return(3L)
  }
  out <- list()
  for (f in added) {
    cdates <- git("log", "--diff-filter=A", "--format=%cI", "--", f)
    if (length(cdates) == 0L) {
      cat("INDETERMINATE:", f, "has no adding commit (uncommitted?)\n")
      return(3L)
    }
    # Earliest adding commit (git log lists newest first).
    ct <- min(as.POSIXct(cdates, format = "%Y-%m-%dT%H:%M:%S", tz = "UTC") -
                .tz_offset_secs(cdates))
    rows <- tryCatch(arrow::read_parquet(file.path(repo, f)), error = function(e) NULL)
    if (is.null(rows) || !"timestamp" %in% names(rows)) {
      cat("INDETERMINATE:", f, "unreadable or has no timestamp column\n")
      return(3L)
    }
    ts <- as.POSIXct(rows$timestamp, tz = "UTC")
    out[[length(out) + 1L]] <- rlog_commit_check_rows(
      rep(basename(f), length(ts)), ts, rep(ct, length(ts)), tol_secs)
  }
  res <- do.call(rbind, out)
  print(res, row.names = FALSE)
  if (any(res$verdict == "INDETERMINATE")) return(3L)
  if (any(res$verdict == "FAIL")) {
    cat("FAIL:", sum(res$verdict == "FAIL"), "row(s) outside tolerance\n")
    return(1L)
  }
  cat("PASS:", nrow(res), "row(s) in", length(added), "file(s) within", tol_secs,
      "s of their commit\n")
  0L
}

# ISO-8601 offsets ("+01:00", "Z") -> seconds to subtract to reach UTC.
.tz_offset_secs <- function(x) {
  vapply(x, function(s) {
    if (grepl("Z$", s)) return(0)
    o <- regmatches(s, regexpr("[+-][0-9]{2}:[0-9]{2}$", s))
    sg <- if (substr(o, 1, 1) == "-") -1 else 1
    sg * (as.numeric(substr(o, 2, 3)) * 3600 + as.numeric(substr(o, 5, 6)) * 60)
  }, numeric(1), USE.NAMES = FALSE)
}

if (!exists(".RLOG_CHECK_NO_MAIN")) {
  args <- commandArgs(trailingOnly = TRUE)
  quit(save = "no", status = rlog_commit_check_main(
    base = if (length(args) >= 1L) args[[1]] else "origin/main",
    repo = if (length(args) >= 2L) args[[2]] else "."))
}
