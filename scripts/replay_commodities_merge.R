#!/usr/bin/env Rscript
# Replay the frozen merge (R/frozen_merge.R, #1246) over the committed weekly
# versions of data/raw/commodities.parquet, read from git history.
#
# Each committed version is the live reply of that week (the fetch used to
# overwrite the file), so merging version i into version i-1 shows how each rule
# would have classed each series that week.
#   pair   every week merges into the previous committed version
#   chain  every week merges into the result of the previous merge (fm_merge()
#          alone); `accept` names a series to accept at one version
#   chain with pending carried (rcm_replay_confirm())  as the weekly fetch runs
#          now: fm_confirm() carries each held revision to the next week, which
#          accepts it when it repeats the revision
#
# Usage: Rscript scripts/replay_commodities_merge.R [END_REF]
#   END_REF  the last commit to replay up to (default HEAD)
# Exit codes: 0 replayed; 3 git history unavailable (shallow clone, no git, or an
# unknown END_REF).

.rcm_root <- function() {
  # --file names the running script only when this file is run by Rscript; when it
  # is source()d (tests), --file may name another script, so fall back to here().
  from_file <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  if (length(from_file) > 0L && basename(sub("^--file=", "", from_file[1])) == "replay_commodities_merge.R") {
    return(normalizePath(file.path(dirname(sub("^--file=", "", from_file[1])), ".."),
                         mustWork = FALSE))
  }
  if (requireNamespace("here", quietly = TRUE)) return(here::here())
  getwd()
}

source(file.path(.rcm_root(), "R", "frozen_merge.R"))

RCM_PATH <- "data/raw/commodities.parquet"

# NULL when the history can be read, else the reason it cannot.
rcm_history_problem <- function(root, end_ref) {
  git <- Sys.which("git")
  if (!nzchar(git)) return("git is not available")
  inside <- suppressWarnings(system2(git, c("-C", shQuote(root), "rev-parse", "--is-inside-work-tree"),
                                     stdout = TRUE, stderr = FALSE))
  if (!identical(inside, "true")) return(sprintf("%s is not a git work tree", root))
  shallow <- system2(git, c("-C", shQuote(root), "rev-parse", "--is-shallow-repository"),
                     stdout = TRUE, stderr = FALSE)
  if (identical(shallow, "true")) return("the clone is shallow, so older versions are absent")
  known <- system2(git, c("-C", shQuote(root), "cat-file", "-e", shQuote(paste0(end_ref, "^{commit}"))),
                   stdout = FALSE, stderr = FALSE)
  if (known != 0L) return(sprintf("commit %s is not in this clone", end_ref))
  NULL
}

# Length of the commit id in a version label. Fixed, never git's %h: %h grows with
# the number of objects in the clone (7 on one machine, 8 in a fresh CI clone), so
# labels built from it differ between machines (#1246, CI run 51774121987).
RCM_LABEL_SHA_CHARS <- 7L

# data.frame(sha, label) of every commit up to end_ref that changed the file, oldest
# first. %ad with --date=short is the author date in the commit's own recorded
# offset, so it does not depend on the TZ of the machine reading it.
rcm_versions <- function(root, end_ref) {
  lines <- system2("git", c("-C", shQuote(root), "log", "--reverse", "--date=short",
                            "--format=%H,%ad", end_ref, "--", RCM_PATH),
                   stdout = TRUE)
  p <- strsplit(lines, ",", fixed = TRUE)
  sha <- vapply(p, `[`, "", 1L)
  data.frame(sha = sha,
             label = paste(vapply(p, `[`, "", 2L), substr(sha, 1L, RCM_LABEL_SHA_CHARS), sep = "_"),
             stringsAsFactors = FALSE)
}

rcm_read_version <- function(root, sha, dir) {
  f <- file.path(dir, paste0(sha, ".parquet"))
  if (!file.exists(f)) {
    status <- system2("git", c("-C", shQuote(root), "show", paste0(sha, ":", RCM_PATH)), stdout = f)
    if (status != 0L) {
      cli::cli_abort("git show failed for {sha}", class = "rcm_git_failed")
    }
  }
  as.data.frame(arrow::read_parquet(f))
}

# Every committed version up to end_ref, oldest first: a named list (names are
# "<commit date>_<short sha>") of data frames, read once and shared by replays.
rcm_load_versions <- function(root, end_ref, dir = tempfile("rcm-")) {
  dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  v <- rcm_versions(root, end_ref)
  if (nrow(v) < 2L) cli::cli_abort("fewer than two versions to replay", class = "rcm_git_failed")
  stats::setNames(lapply(v$sha, rcm_read_version, root = root, dir = dir), v$label)
}

# One row per series per week: the report columns of fm_merge() plus `to` (the
# version merged in). `accept` is a named list: version label -> series ids.
# The merged table after the last week is attribute "state".
rcm_replay <- function(versions, rel_tol, mode = c("pair", "chain"), accept = list()) {
  mode <- match.arg(mode)
  labels <- names(versions)
  prev <- versions[[1]]
  state <- prev
  out <- vector("list", length(versions) - 1L)
  for (i in seq(2L, length(versions))) {
    cur <- versions[[i]]
    base <- if (mode == "pair") prev else state
    acc <- if (is.null(accept[[labels[i]]])) character() else accept[[labels[i]]]
    m <- fm_merge(base, cur, rel_tol, accept = acc)
    out[[i - 1L]] <- data.frame(to = labels[i], m$report, stringsAsFactors = FALSE)
    state <- m$data
    prev <- cur
  }
  r <- do.call(rbind, out)
  attr(r, "state") <- state
  r
}

# The chain as the weekly fetch now runs it: fm_confirm() with the pending
# revisions carried from week to week, each week's run date being the commit date
# in its label. One row per series per week as rcm_replay(); attributes "state"
# (the merged table after the last week), "pending" (what is still pending) and
# "ledger" (every acceptance, in order).
rcm_replay_confirm <- function(versions, rel_tol, min_days = FM_CONFIRM_MIN_DAYS) {
  labels <- names(versions)
  state <- versions[[1]]
  pending <- NULL
  ledger <- list()
  out <- vector("list", length(versions) - 1L)
  for (i in seq(2L, length(versions))) {
    m <- fm_confirm(state, versions[[i]], pending, rel_tol,
                    run_date = as.Date(substr(labels[i], 1L, 10L)), min_days = min_days,
                    run_id = labels[i])
    out[[i - 1L]] <- data.frame(to = labels[i], m$report, stringsAsFactors = FALSE)
    ledger[[i - 1L]] <- m$ledger
    state <- m$data
    pending <- m$pending
  }
  r <- do.call(rbind, out)
  attr(r, "state") <- state
  attr(r, "pending") <- pending
  attr(r, "ledger") <- do.call(rbind, ledger)
  r
}

if (sys.nframe() == 0L) {
  args <- commandArgs(trailingOnly = TRUE)
  end_ref <- if (length(args) > 0L) args[1] else "HEAD"
  root <- .rcm_root()
  why <- rcm_history_problem(root, end_ref)
  if (!is.null(why)) {
    message("INDETERMINATE: ", why)
    quit(save = "no", status = 3L)
  }
  status <- tryCatch({
    tol <- fm_read_tolerance(file.path(root, "data", "data_tolerance.tsv"), "commodities")
    versions <- rcm_load_versions(root, end_ref)
    for (mode in c("pair", "chain")) {
      r <- rcm_replay(versions, tol, mode)
      cat("\n=====", mode, "===== series-weeks:", nrow(r), "\n")
      print(table(rule = r$rule))
      print(r[r$rule != "C", c("to", "series_id", "rule", "label", "rows_stored", "rows_reply",
                               "rows_revised", "max_rel_change", "ratio", "break_date")],
            row.names = FALSE, digits = 10)
    }
    r <- rcm_replay_confirm(versions, tol)
    cat("\n===== chain with pending revisions carried ===== series-weeks:", nrow(r), "\n")
    print(table(rule = r$rule, label = r$label))
    print(r[r$rule != "C" | r$label != "merged",
            c("to", "series_id", "rule", "verdict", "label", "accept", "rows_revised",
              "max_rel_change", "confirm_from")], row.names = FALSE, digits = 10)
    cat("\nledger:\n")
    print(attr(r, "ledger"), row.names = FALSE)
    0L
  }, error = function(e) {
    message("INDETERMINATE: ", conditionMessage(e))
    3L
  })
  quit(save = "no", status = status)
}
