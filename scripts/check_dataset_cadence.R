#!/usr/bin/env Rscript
# Per-dataset age check against each dataset's declared update cadence (#863).
# Run on a schedule by the `dataset-cadence` job of
# .github/workflows/dashboard-freshness.yml (it fails the job on exit 1, 2 or 3).
# Unrelated to scripts/check_dashboard_freshness.R (that compares a page's
# render time with a target's build time; this reads the newest observation
# date in the data itself).
#
# For every entry of historicaldata::hd_datasets() it reads `expected_update_days`
# and `date_column` and prints one verdict:
#   WITHIN-CADENCE      newest date is no older than the cadence (plus a
#                       one-day grace, see CDC_GRACE_DAYS)
#   OLDER-THAN-CADENCE  newest date is older than the cadence and the cause is
#                       NOT known: the dataset names no refresh workflow, or the
#                       last check could not be read (the line says so: "last
#                       check unknown"). Never a pass.
#   CHECKED-NOTHING-NEW newest date is older than the cadence, but the dataset's
#                       refresh workflow (`refresh_workflow` in the registry): its
#                       latest completed SCHEDULED run on main succeeded, within the
#                       cadence (plus the grace): the source was asked and had
#                       nothing new. Not a failure.
#   CHECKED-NO-DATE-COLUMN  the dataset has a cadence and a refresh workflow but no
#                       date column, so only the workflow can be judged: its latest
#                       completed scheduled run on main succeeded, and its last
#                       success is within the cadence (plus the grace). Not a failure.
#   FETCH-BROKEN        newest date is older than the cadence AND either the
#                       latest completed scheduled run of its refresh workflow did
#                       not succeed (failure, cancelled, timed_out; the line names
#                       that run's date and conclusion), or the last successful
#                       scheduled run is older than the cadence (plus the grace):
#                       the fetch is not succeeding. The same two tests apply to a
#                       dataset without a date column (no newest date is needed).
#   ARCHIVED            registry says "archived": no refresh by decision; not
#                       judged
#   NO-SCHEDULED-REFRESH  registry says "no-scheduled-refresh" and gives the
#                       evidenced reason (`no_scheduled_refresh_reason`, printed):
#                       nothing refreshes it today, so nothing is judged. This
#                       records a fact, not a decision that it should stay so. A
#                       bare NA cadence is NOT this verdict (it is COULD-NOT-DECIDE),
#                       so a new dataset is never green by default.
#   COULD-NOT-DECIDE    no date column and no workflow to judge by, no declared
#                       cadence, "no-scheduled-refresh" without a reason, the data
#                       could not be read, the newest value is not a date or lies
#                       in the future (UTC), or (no date column) the workflow's runs
#                       could not be read; the reason is printed
# A dataset with a refresh workflow also prints `checked=`, the date of that last
# successful scheduled run on main (read with `gh run list`, GitHub's own record,
# asked for --event schedule --branch main with any outcome, then filtered again
# in R to completed runs). A manual (dispatch) run, a run on another branch and a
# run still queued or in progress is never a "check" and counts neither way. A workflow is set in the registry only where
# a green scheduled run proves the fetch ran and succeeded for every source.
#
# Usage: Rscript scripts/check_dataset_cadence.R [--today=YYYY-MM-DD]
#                                                [--datasets=a,b] [--no-gh]
# --no-gh: do not call gh. Every over-age dataset that names a refresh workflow is
# then OLDER-THAN-CADENCE with "last check unknown: gh was not asked (--no-gh)"
# (never CHECKED-NOTHING-NEW or FETCH-BROKEN), a dataset without a date column is
# COULD-NOT-DECIDE; datasets within cadence, archived, with no scheduled refresh
# or without a workflow are judged as usual.
# Exit status: 0 every dataset within cadence, checked, archived or without a
#                scheduled refresh
#              1 at least one OLDER-THAN-CADENCE or FETCH-BROKEN
#              2 usage error
#              3 none older, but at least one COULD-NOT-DECIDE
# Remote reads (hf://) install and load the httpfs extension first, once per run
# (cdc_ensure_httpfs()); a failure there makes each remote dataset COULD-NOT-DECIDE.
# Test seam: HD_USE_SAMPLE_DATA=1 reads the bundled sample fixtures
# (hd_dataset_source()); local paths need no extension and no network.

# Days of slack on top of the declared cadence: a bar dated D is published
# after D ends, so a healthy daily dataset legitimately shows a newest date
# one day behind the check.
CDC_GRACE_DAYS <- 1L

# One value as a Date, or NA when it is not a date. Accepted: a Date, a
# timestamp (read as UTC) and a string that starts with an ISO date. A bare
# number (for example epoch milliseconds) is NOT converted: no unit is guessed.
cdc_as_date <- function(x) {
  if (inherits(x, "Date")) return(x)
  if (inherits(x, "POSIXt")) return(as.Date(x, tz = "UTC"))
  if (is.character(x) && grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}", x)) {
    return(as.Date(substr(x, 1L, 10L), optional = TRUE))
  }
  as.Date(NA)
}

# The last-check reply of `read_last_check(workflow)`, made safe: an error, a
# non-list or a field of the wrong type becomes NA with a reason, never a date.
cdc_read_lc <- function(read_last_check, workflow) {
  lc <- tryCatch(read_last_check(workflow),
                 error = function(e) list(date = as.Date(NA), reason = conditionMessage(e)))
  if (!is.list(lc) || !inherits(lc$date, "Date") || length(lc$date) != 1L) {
    lc <- list(date = as.Date(NA), reason = "the check reader returned no date")
  }
  if (!inherits(lc$latest_date, "Date") || length(lc$latest_date) != 1L ||
      !is.character(lc$latest_conclusion) || length(lc$latest_conclusion) != 1L) {
    lc$latest_date <- as.Date(NA)
    lc$latest_conclusion <- NA_character_
  }
  lc
}

# Verdict for one dataset. `entry` is one element of hd_datasets();
# `read_newest(dataset, date_column)` returns the newest observation date (a
# Date, a timestamp or an ISO date string; see cdc_as_date()) and may signal an
# error; `today` is a Date (UTC). A newest value of another type, or later than
# `today`, is COULD-NOT-DECIDE.
# `read_last_check(workflow)` (optional) returns list(date, reason, latest_date,
# latest_conclusion): the date of the last successful scheduled run of `workflow`
# on main (NA with the reason when unknown), and the date and conclusion of the
# LATEST completed scheduled run on main (NA when none); see cdc_read_last_check_gh().
# Returns list(verdict, newest, age_days, reason, last_check).
cdc_judge <- function(name, entry, read_newest, today, read_last_check = NULL) {
  res <- function(verdict, newest = as.Date(NA), age = NA_real_, reason = "",
                  last_check = as.Date(NA)) {
    list(dataset = name, verdict = verdict, newest = newest,
         age_days = age, reason = reason, last_check = last_check)
  }
  cadence <- entry$expected_update_days
  if (is.null(cadence) || length(cadence) != 1L) {
    return(res("COULD-NOT-DECIDE", reason = "registry entry has no expected_update_days"))
  }
  if (identical(cadence, "archived")) {
    return(res("ARCHIVED", reason = "registry marks it archived (not judged)"))
  }
  if (identical(cadence, "no-scheduled-refresh")) {
    why <- entry$no_scheduled_refresh_reason
    if (!is.character(why) || length(why) != 1L || is.na(why) || !nzchar(trimws(why))) {
      return(res("COULD-NOT-DECIDE",
                 reason = "no-scheduled-refresh without a no_scheduled_refresh_reason"))
    }
    return(res("NO-SCHEDULED-REFRESH", reason = gsub("\\s+", " ", why)))
  }
  if (is.na(cadence)) {
    return(res("COULD-NOT-DECIDE", reason = "no update cadence declared (NA)"))
  }
  if (!is.numeric(cadence) || cadence < 0) {
    return(res("COULD-NOT-DECIDE",
               reason = paste0("expected_update_days is not a non-negative number: ",
                               format(cadence))))
  }
  col <- entry$date_column
  if (is.null(col) || length(col) != 1L || is.na(col)) {
    workflow <- entry$refresh_workflow
    if (is.null(read_last_check) || length(workflow) != 1L || is.na(workflow) ||
        !nzchar(workflow)) {
      return(res("COULD-NOT-DECIDE", reason = "no date column (date_column is NA)"))
    }
    return(cdc_judge_workflow_only(res, cadence, workflow, read_last_check, today))
  }
  raw <- tryCatch(
    read_newest(name, col),
    error = function(e) structure(conditionMessage(e), class = "cdc_read_error")
  )
  if (inherits(raw, "cdc_read_error")) {
    return(res("COULD-NOT-DECIDE",
               reason = paste0("could not read: ", gsub("\\s+", " ", raw))))
  }
  if (length(raw) != 1L || is.na(raw)) {
    return(res("COULD-NOT-DECIDE",
               reason = paste0("no usable value in column '", col, "'")))
  }
  newest <- cdc_as_date(raw)
  if (is.na(newest)) {
    return(res("COULD-NOT-DECIDE",
               reason = paste0("newest value in column '", col,
                               "' is not a date, a timestamp or an ISO date string (",
                               class(raw)[1], ": ", substr(format(raw), 1L, 30L), ")")))
  }
  if (newest > today) {
    return(res("COULD-NOT-DECIDE", newest = newest,
               reason = paste0("newest value in column '", col, "' (", format(newest),
                               ") is later than today (", format(today), ", UTC)")))
  }
  age <- as.numeric(today - newest)
  workflow <- entry$refresh_workflow
  has_wf <- !is.null(read_last_check) && length(workflow) == 1L && !is.na(workflow) &&
    nzchar(workflow)
  lc <- list(date = as.Date(NA), reason = "", latest_date = as.Date(NA),
             latest_conclusion = NA_character_)
  if (has_wf) lc <- cdc_read_lc(read_last_check, workflow)
  last <- lc$date
  if (age <= cadence + CDC_GRACE_DAYS) {
    return(res("WITHIN-CADENCE", newest, age,
               sprintf("cadence %d d (+%d d grace)", as.integer(cadence), CDC_GRACE_DAYS),
               last_check = last))
  }
  base <- sprintf("cadence %d d (+%d d grace)", as.integer(cadence), CDC_GRACE_DAYS)
  if (!has_wf) {
    return(res("OLDER-THAN-CADENCE", newest, age,
               paste0(base, "; cause unknown (no refresh workflow named)")))
  }
  if (!is.na(lc$latest_conclusion) && !identical(lc$latest_conclusion, "success")) {
    return(res("FETCH-BROKEN", newest, age,
               sprintf("%s; latest completed scheduled run of %s was %s and ended '%s' (last success %s)",
                       base, workflow,
                       if (is.na(lc$latest_date)) "of unknown date" else format(lc$latest_date),
                       lc$latest_conclusion,
                       if (is.na(last)) "not in the reply" else format(last)),
               last_check = last))
  }
  if (is.na(last) || last > today) {
    why <- if (is.na(last)) lc$reason else paste0("last run dated ", format(last), ", later than today")
    return(res("OLDER-THAN-CADENCE", newest, age,
               paste0(base, "; last check unknown: ", gsub("\\s+", " ", why)),
               last_check = as.Date(NA)))
  }
  last_age <- as.numeric(today - last)
  if (last_age <= cadence + CDC_GRACE_DAYS) {
    res("CHECKED-NOTHING-NEW", newest, age,
        sprintf("%s; %s ran OK on %s (%d d ago), the source had nothing new", base,
                workflow, format(last), as.integer(last_age)),
        last_check = last)
  } else {
    res("FETCH-BROKEN", newest, age,
        sprintf("%s; last successful scheduled run of %s was %s (%d d ago)", base,
                workflow, format(last), as.integer(last_age)),
        last_check = last)
  }
}

# A dataset with a cadence and a refresh workflow but no date column (for example
# hl_perp_markets): judged on the workflow's scheduled runs on main alone, with the
# same rules as the dated path. The latest completed run not `success` is
# FETCH-BROKEN; otherwise a last success within the cadence (plus the grace) is
# CHECKED-NO-DATE-COLUMN and an older one FETCH-BROKEN. A reply that could not be
# read, or that holds no completed run, is COULD-NOT-DECIDE, never a pass and never
# OLDER-THAN-CADENCE.
cdc_judge_workflow_only <- function(res, cadence, workflow, read_last_check, today) {
  lc <- cdc_read_lc(read_last_check, workflow)
  last <- lc$date
  base <- sprintf("no date column; cadence %d d (+%d d grace)", as.integer(cadence),
                  CDC_GRACE_DAYS)
  if (!is.na(lc$latest_conclusion) && !identical(lc$latest_conclusion, "success")) {
    return(res("FETCH-BROKEN",
               reason = sprintf("%s; latest completed scheduled run of %s was %s and ended '%s' (last success %s)",
                                base, workflow,
                                if (is.na(lc$latest_date)) "of unknown date" else format(lc$latest_date),
                                lc$latest_conclusion,
                                if (is.na(last)) "not in the reply" else format(last)),
               last_check = last))
  }
  if (is.na(last) || last > today) {
    why <- if (is.na(last)) lc$reason else paste0("last run dated ", format(last), ", later than today")
    return(res("COULD-NOT-DECIDE",
               reason = paste0(base, "; last check unknown: ", gsub("\\s+", " ", why))))
  }
  last_age <- as.numeric(today - last)
  if (last_age <= cadence + CDC_GRACE_DAYS) {
    res("CHECKED-NO-DATE-COLUMN",
        reason = sprintf("%s; %s ran OK on %s (%d d ago); the data itself is not dated, so only the run is judged",
                         base, workflow, format(last), as.integer(last_age)),
        last_check = last)
  } else {
    res("FETCH-BROKEN",
        reason = sprintf("%s; last successful scheduled run of %s was %s (%d d ago)",
                         base, workflow, format(last), as.integer(last_age)),
        last_check = last)
  }
}

# Exit status from a list of verdict records.
cdc_status <- function(results) {
  v <- vapply(results, function(r) r$verdict, character(1))
  if (any(v %in% c("OLDER-THAN-CADENCE", "FETCH-BROKEN"))) return(1L)
  if (any(v == "COULD-NOT-DECIDE")) return(3L)
  0L
}

# Default reader: the package's own read path (hd_dataset_source(), so the
# HD_USE_SAMPLE_DATA seam and the hf:// URL both work), newest value only.
cdc_read_newest_pkg <- function(dataset, date_column) {
  path <- historicaldata:::hd_dataset_source(dataset)
  if (length(path) != 1L || is.na(path)) {
    stop("no file source (API-only dataset)", call. = FALSE)
  }
  cdc_newest_from_path(path, date_column)
}

# A remote source (hf://, https://, s3://, ...) needs the httpfs extension, and
# DuckDB cannot load it on its own in a fresh environment: the CI runner's first
# dispatch run (run 52810402149) failed every remote read with 'Extension "httpfs"
# not found ... Install it first using "INSTALL httpfs"'.
# Done once per run, on the connection duckplyr reads through, with exactly the two
# statements the raw-SQL matcher treats as built in. The executor parameter is
# deliberately named `dbExecute` (the matcher keys on the call name) and is
# injectable for tests. A failure is remembered and raised on every remote read, so
# each remote dataset is COULD-NOT-DECIDE with the error, never silently skipped.
cdc_httpfs_state <- new.env(parent = emptyenv())
cdc_httpfs_state$done <- FALSE
cdc_httpfs_state$error <- NULL

cdc_is_remote <- function(path) {
  is.character(path) && length(path) == 1L && !is.na(path) &&
    grepl("^[A-Za-z][A-Za-z0-9+.-]*://", path)
}

cdc_ensure_httpfs <- function(path, dbExecute = function(sql) duckplyr::db_exec(sql),
                              state = cdc_httpfs_state) {
  if (!cdc_is_remote(path)) return(invisible(FALSE))
  if (!is.null(state$error)) stop(state$error, call. = FALSE)
  if (isTRUE(state$done)) return(invisible(TRUE))
  tryCatch({
    dbExecute("INSTALL httpfs")
    dbExecute("LOAD httpfs")
  }, error = function(e) {
    state$error <- paste0("httpfs could not be installed or loaded: ",
                          gsub("\\s+", " ", conditionMessage(e)))
    stop(state$error, call. = FALSE)
  })
  state$done <- TRUE
  invisible(TRUE)
}

# Newest value of one column of a Parquet file or URL. Separate from the
# registry lookup so a test can point it at a local file.
cdc_newest_from_path <- function(path, date_column) {
  cdc_ensure_httpfs(path)
  col <- rlang::sym(date_column)
  src <- duckplyr::read_parquet_duckdb(path)
  newest <- (src |>
    dplyr::summarise(newest = max(!!col, na.rm = TRUE)) |>
    dplyr::collect())$newest[[1]]
  if (is.character(newest)) {
    # DuckDB 1.5.1 answers max() of a text column from truncated Parquet
    # statistics (23-character values come back as 8). Do not trust it: take
    # the maximum of the distinct values in R. Date and timestamp columns keep
    # the fast path (perp_funding has millions of rows).
    vals <- (src |>
      dplyr::distinct(value = !!col) |>
      dplyr::collect())$value
    vals <- vals[!is.na(vals)]
    newest <- if (length(vals)) sort(vals, method = "radix", decreasing = TRUE)[[1]] else NA_character_
  }
  newest
}

# The `gh` arguments that define a "check": a run of the workflow started by its
# schedule, on main, of ANY outcome (a failed newer run must be visible). The reply
# is filtered again in R (cdc_last_check()).
cdc_gh_args <- function(workflow, repo = NULL) {
  c("run", "list", paste0("--workflow=", workflow), "--event", "schedule",
    "--branch", "main", "--limit", "20",
    "--json", "createdAt,event,headBranch,status,conclusion",
    if (!is.null(repo)) c("--repo", repo))
}

# The last check from a `gh run list --json createdAt,event,headBranch,status,
# conclusion` reply. Pure. Only rows with event "schedule" on branch "main" and
# status "completed" count (queued and in-progress runs count neither way).
# Returns list(date, reason, latest_date, latest_conclusion): `date` is the newest
# successful run (NA with a reason when none); `latest_*` the newest completed run.
# A reply that lacks any of the five fields could not be read: NA, never a pass.
cdc_last_check <- function(json_text) {
  none <- function(reason) list(date = as.Date(NA), reason = reason,
                                latest_date = as.Date(NA), latest_conclusion = NA_character_)
  rows <- tryCatch(jsonlite::fromJSON(json_text, simplifyVector = TRUE),
                   error = function(e) NULL)
  need <- c("createdAt", "event", "headBranch", "status", "conclusion")
  if (!is.data.frame(rows) || !all(need %in% names(rows))) {
    if (is.list(rows) && length(rows) == 0L) {
      return(none("no completed scheduled run on main in the reply"))
    }
    return(none("the gh reply could not be read"))
  }
  rows <- rows[rows$event == "schedule" & rows$headBranch == "main" &
                 rows$status == "completed", , drop = FALSE]
  rows$when <- as.Date(substr(rows$createdAt, 1L, 10L), optional = TRUE)
  rows <- rows[!is.na(rows$when), , drop = FALSE]
  if (nrow(rows) == 0L) {
    return(none("no completed scheduled run on main in the reply"))
  }
  latest <- rows[order(rows$createdAt, decreasing = TRUE)[1L], ]
  ok <- rows[rows$conclusion == "success", , drop = FALSE]
  list(date = if (nrow(ok)) max(ok$when) else as.Date(NA),
       reason = if (nrow(ok)) "" else "no successful scheduled run on main in the reply",
       latest_date = latest$when, latest_conclusion = as.character(latest$conclusion))
}

# Default reader: GitHub's record through `gh`. `runner(args)` runs gh and returns
# list(status, output); injectable for tests. A missing gh, a non-zero exit or an
# unreadable reply gives NA with the reason, never a date.
cdc_read_last_check_gh <- function(workflow, runner = cdc_run_gh, repo = NULL) {
  out <- runner(cdc_gh_args(workflow, repo))
  if (!identical(out$status, 0L)) {
    return(list(date = as.Date(NA), latest_date = as.Date(NA), latest_conclusion = NA_character_,
                reason = paste0("gh failed (", substr(paste(out$output, collapse = " "), 1L, 120L), ")")))
  }
  cdc_last_check(paste(out$output, collapse = "\n"))
}

cdc_run_gh <- function(args) {
  if (!nzchar(Sys.which("gh"))) return(list(status = 127L, output = "gh is not installed"))
  out <- suppressWarnings(system2("gh", args, stdout = TRUE, stderr = TRUE))
  st <- attr(out, "status")
  list(status = if (is.null(st)) 0L else as.integer(st), output = as.character(out))
}

cdc_run <- function(registry, read_newest, today, datasets = names(registry),
                    read_last_check = NULL) {
  unknown <- setdiff(datasets, names(registry))
  if (length(unknown)) {
    cat("Unknown dataset(s): ", paste(unknown, collapse = ", "), "\n", sep = "")
    return(2L)
  }
  results <- lapply(datasets, function(nm) {
    cdc_judge(nm, registry[[nm]], read_newest, today, read_last_check)
  })
  for (r in results) {
    cat(sprintf("%-22s %-22s newest=%-10s checked=%-10s age=%-5s %s\n",
                r$dataset, r$verdict,
                if (is.na(r$newest)) "-" else format(r$newest),
                if (is.na(r$last_check)) "-" else format(r$last_check),
                if (is.na(r$age_days)) "-" else format(r$age_days),
                r$reason))
  }
  status <- cdc_status(results)
  cat(switch(as.character(status),
             "0" = "CADENCE OK: every dataset within cadence, checked, archived or without a scheduled refresh\n",
             "1" = "CADENCE EXCEEDED: at least one dataset is older than its cadence (OLDER-THAN-CADENCE: cause unknown; FETCH-BROKEN: its scheduled refresh is not succeeding)\n",
             "3" = "CADENCE INDETERMINATE: none older, but at least one could not be decided\n"))
  status
}

if (sys.nframe() == 0L) {
  args <- commandArgs(TRUE)
  known <- grepl("^--(today|datasets)=", args) | args == "--no-gh"
  if (any(!known)) {
    cat("Usage: Rscript scripts/check_dataset_cadence.R [--today=YYYY-MM-DD] [--datasets=a,b] [--no-gh]\n")
    quit(save = "no", status = 2L)
  }
  get_arg <- function(name) {
    hit <- grep(paste0("^--", name, "="), args, value = TRUE)
    if (length(hit) == 0L) NULL else sub(paste0("^--", name, "="), "", hit[1])
  }
  today_arg <- get_arg("today")
  today <- if (is.null(today_arg)) as.Date(Sys.time(), tz = "UTC") else as.Date(today_arg, optional = TRUE)
  if (is.na(today)) {
    cat("Usage: --today must be YYYY-MM-DD\n")
    quit(save = "no", status = 2L)
  }
  suppressPackageStartupMessages(
    pkgload::load_all(here::here("packages", "historicaldata"), quiet = TRUE)
  )
  reg <- hd_datasets()
  ds_arg <- get_arg("datasets")
  sel <- if (is.null(ds_arg)) names(reg) else strsplit(ds_arg, ",", fixed = TRUE)[[1]]
  quit(save = "no", status = cdc_run(reg, cdc_read_newest_pkg, today, sel,
                                      read_last_check = if ("--no-gh" %in% args) {
                                        function(workflow) {
                                          list(date = as.Date(NA), reason = "gh was not asked (--no-gh)")
                                        }
                                      } else cdc_read_last_check_gh))
}
