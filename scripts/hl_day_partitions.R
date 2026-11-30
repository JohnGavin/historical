#!/usr/bin/env Rscript
# One file per UTC day for the 1-minute and 5-minute Hyperliquid candles (#1103)
#
# WHAT THIS IS
#   `perp_1m` and `perp_5m` are published as ONE parquet file per UTC day,
#       hyperliquid/perp_1m/date=<D>/part.parquet     hyperliquid/perp_5m/date=<D>/part.parquet
#   never as a whole-table file: the API keeps only the last 5,000 bars per interval, so these
#   tables grow for ever, and a whole-table rewrite (hl_upsert, as perp_15m's 72 MB shows) grows
#   with them. A day file is written once the day is over and is only ever extended.
#
#   scripts/hf_upload_commit.sh OVERWRITES a staged path, so it protects nothing. The protection
#   is here, in four steps. A run PUBLISHES NOTHING (nothing is staged) unless all four pass:
#     1. EXISTENCE, per day file: the day's folder is listed (`hf_list(dirname(path))`, the
#        drain's own function). Only an HTTP 404 means "no such day yet"; any other listing
#        error is exit 3. The download attempt is never the existence test: hf_download aborts
#        with one class for every status.
#     2. For every day file that exists, it is downloaded and read: unreadable = exit 3.
#     3. Merge by (dex, coin, time), the new bars winning, then guard each day: new rows >= old
#        rows and every old key present in the merged file, else exit 1. A day that already
#        holds MORE bars than the new fetch keeps them (the merge is a union).
#     4. The upload and its read-back (hf_upload_commit.sh compares every file on the hub with
#        the staged copy).
#
# Subcommands (every path is given, none is guessed):
#   publish --table=perp_1m --from=DIR --stage=S [--work=W]
#       DIR holds <table>.parquet written by fetch_hyperliquid.R; stages the merged day files
#       under S/hyperliquid/<table>/date=<D>/part.parquet
#   stage-tables --from=DIR --to=DIR2
#       copies DIR's *.parquet to DIR2 EXCEPT the partitioned tables (the weekly job must never
#       stage them as whole-table files)
#   start-date --table=perp_5m
#       prints the --start for the fetcher: today less the days the API keeps (one home)
#
# Exit status: 0 PASS | 1 FAIL (a guard violation) | 2 usage | 3 INDETERMINATE (a listing or
#   download error, an unreadable existing day, nothing fetched). 1 outranks 3. 3 is never 0.

suppressPackageStartupMessages({
  library(dplyr)
  library(arrow)
  library(cli)
})

.part_find <- function(name) {
  from_file <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  cands <- character()
  if (length(from_file) > 0L) {
    cands <- c(cands, file.path(dirname(normalizePath(sub("^--file=", "", from_file[1]),
                                                       mustWork = FALSE)), name))
  }
  cands <- c(cands, file.path("scripts", name))
  if (requireNamespace("here", quietly = TRUE)) cands <- c(cands, here::here("scripts", name))
  hit <- cands[file.exists(cands)]
  if (length(hit) == 0L) {
    cli::cli_abort(c("x" = "Cannot locate {.file scripts/{name}}", "i" = "tried: {.file {cands}}"))
  }
  hit[1]
}
# The Hugging Face read client is the drain's own; HL_INTERVALS and HL_CANDLE_PAGE_MAX are the
# fetcher's (sourced by the drain): one home each.
source(.part_find("drain_hl_ctx_kv.R"))

# Partitioned table -> candle interval. One home.
HL_PART_TABLES <- c(perp_1m = "1m", perp_5m = "5m")
HL_PART_FILE <- "part.parquet"
HL_PART_KEY <- c("dex", "coin", "time")

.part_check_table <- function(table) {
  if (!is.character(table) || length(table) != 1L || !table %in% names(HL_PART_TABLES)) {
    cli::cli_abort(c("x" = "Not a partitioned table: {.val {table}}",
                     "i" = "allowed: {.val {names(HL_PART_TABLES)}}"), class = "hl_part_bad_table")
  }
  invisible(table)
}

# Bars the API keeps per market, as days (5,000 bars): 1m is 3.47 days, 5m is 17.4 days.
hl_part_retention_days <- function(table) {
  .part_check_table(table)
  HL_CANDLE_PAGE_MAX * HL_INTERVALS[[HL_PART_TABLES[[table]]]] / 86400000
}

# The fetcher's --start: today less the whole days the API keeps, rounded up (5m: 18 days).
hl_part_start_date <- function(table, today = as.Date(format(Sys.time(), "%Y-%m-%d", tz = "UTC"))) {
  as.Date(today) - ceiling(hl_part_retention_days(table))
}

hl_part_path <- function(table, day, root = HL_DRAIN_HF_ROOT) {
  .part_check_table(table)
  sprintf("%s/%s/date=%s/%s", root, table, day, HL_PART_FILE)
}

.part_day <- function(time) format(as.POSIXct(time, tz = "UTC"), "%Y-%m-%d", tz = "UTC")

# New rows win over old rows with the same key; the result holds the union, ordered by the key.
hl_part_merge <- function(new, old) {
  dplyr::bind_rows(new, old) |>
    dplyr::distinct(dplyr::across(dplyr::all_of(HL_PART_KEY)), .keep_all = TRUE) |>
    dplyr::arrange(dplyr::across(dplyr::all_of(HL_PART_KEY)))
}

# The day file's guard: character vector of violations (empty = PASS). New rows >= old rows, every
# old key in the merged file, and every key of the new fetch in it too (a merge that drops fetched
# bars is as wrong as one that drops old ones).
hl_part_guard <- function(old, merged, new = old[0, , drop = FALSE]) {
  why <- character()
  if (nrow(merged) < nrow(old)) why <- c(why, sprintf("rows fell from %d to %d", nrow(old), nrow(merged)))
  missing_from <- function(a) nrow(dplyr::anti_join(dplyr::distinct(a[HL_PART_KEY]),
                                                    dplyr::distinct(merged[HL_PART_KEY]), by = HL_PART_KEY))
  lost <- missing_from(old)
  if (lost > 0L) why <- c(why, sprintf("%d old key(s) are not in the merged file", lost))
  dropped <- missing_from(new)
  if (dropped > 0L) why <- c(why, sprintf("%d fetched key(s) are not in the merged file", dropped))
  why
}

.part_write <- function(df, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  tmp <- paste0(path, ".tmp")
  arrow::write_parquet(df, tmp)
  file.rename(tmp, path)
  invisible(path)
}

# One day file. Existence is decided by the day-folder LISTING (steps 1 and 2 of the header): only
# a listing without the file means "no such day yet". Returns list(exists, data). Aborts with class
# hl_part_listing_error (any listing failure other than 404), hl_part_read_error (the download or
# the read failed, or the key columns are missing); the caller turns both into INDETERMINATE.
hl_part_read_day <- function(client, table, day, work_dir = tempfile("hl_part_")) {
  rel <- hl_part_path(table, day)
  listed <- tryCatch(client$hf_list(dirname(rel)), error = function(e) e)
  if (inherits(listed, "error")) {
    msg <- conditionMessage(listed)
    cli::cli_abort(c("x" = "the listing failed ({msg})"), class = "hl_part_listing_error")
  }
  if (!(rel %in% listed)) return(list(exists = FALSE, data = NULL))
  dest <- file.path(work_dir, rel)
  got <- tryCatch({
    client$hf_download(rel, dest)
    as.data.frame(arrow::read_parquet(dest))
  }, error = function(e) e)
  if (inherits(got, "error")) {
    msg <- conditionMessage(got)
    cli::cli_abort(c("x" = "the existing day file cannot be read ({msg})"), class = "hl_part_read_error")
  }
  if (!all(HL_PART_KEY %in% names(got))) {
    cli::cli_abort(c("x" = "the existing day file cannot be read (it lacks key columns)"),
                   class = "hl_part_read_error")
  }
  list(exists = TRUE, data = got)
}

# `new`: bars (time, dex, coin, ...) of one table. Returns list(status, days, why).
#   status 0 every day passed and the changed day files are in `stage_dir`;
#   status 1 a guard violation, status 3 undecided: in BOTH, NOTHING was staged.
# `merge_fn` is injectable so a test can plant a merge that drops rows.
hl_part_publish <- function(client, new, table, stage_dir, work_dir = tempfile("hl_part_"),
                            merge_fn = hl_part_merge) {
  .part_check_table(table)
  out <- function(status, why, days = data.frame()) list(status = status, why = why, days = days)
  need <- HL_PART_KEY
  if (!is.data.frame(new) || !all(need %in% names(new)) || !inherits(new$time, "POSIXct")) {
    return(out(3L, "no bars to publish: the fetch left no usable table"))
  }
  if (nrow(new) == 0L) return(out(3L, "no bars to publish: the fetch returned no rows"))
  if (anyNA(new[need])) return(out(1L, "the new bars have a missing dex, coin or time"))
  new$.day <- .part_day(new$time)
  days <- sort(unique(new$.day))

  # Steps 1 and 2: decide existence per day by the day-folder listing; read what exists.
  undecided <- character()
  old <- list()
  for (d in days) {
    got <- tryCatch(hl_part_read_day(client, table, d, work_dir), error = function(e) e)
    if (inherits(got, "error")) {
      undecided <- c(undecided, sprintf("%s: %s", d, conditionMessage(got)))
    } else if (got$exists) {
      old[[d]] <- got$data
    }
  }
  if (length(undecided) > 0L) return(out(3L, paste(undecided, collapse = "; ")))

  # Step 3: merge, then guard each day. Nothing is written until every day passes.
  merged <- list()
  rows <- list()
  violations <- character()
  for (d in days) {
    nw <- new[new$.day == d, setdiff(names(new), ".day"), drop = FALSE]
    o <- old[[d]]
    m <- if (is.null(o)) merge_fn(nw, nw[0, , drop = FALSE]) else merge_fn(nw, o)
    why <- hl_part_guard(if (is.null(o)) nw[0, , drop = FALSE] else o, m, nw)
    if (length(why) > 0L) violations <- c(violations, sprintf("%s: %s", d, paste(why, collapse = "; ")))
    changed <- is.null(o) || nrow(m) != nrow(o) || !setequal(names(m), names(o)) || {
      a <- as.data.frame(m)
      b <- as.data.frame(dplyr::arrange(o[names(m)], dplyr::across(dplyr::all_of(HL_PART_KEY))))
      !isTRUE(all.equal(a, b, check.attributes = FALSE))
    }
    merged[[d]] <- if (changed) m else NULL
    rows[[d]] <- data.frame(day = d, existed = !is.null(o), old_rows = if (is.null(o)) 0L else nrow(o),
                            new_rows = nrow(m), staged = changed,
                            verdict = if (length(why) > 0L) "FAIL" else "PASS", stringsAsFactors = FALSE)
  }
  tbl <- dplyr::bind_rows(rows)
  if (length(violations) > 0L) return(out(1L, paste(violations, collapse = "; "), tbl))

  # Staging: only now. (Step 4, the upload and read-back, is hf_upload_commit.sh.)
  for (d in names(merged)) .part_write(merged[[d]], file.path(stage_dir, hl_part_path(table, d)))
  out(0L, "", tbl)
}

# Copies *.parquet of `from` into `to`, except the partitioned tables. Returns the copied names.
hl_part_stage_tables <- function(from, to) {
  f <- list.files(from, pattern = "\\.parquet$", full.names = TRUE)
  skip <- paste0(names(HL_PART_TABLES), ".parquet")
  f <- f[!basename(f) %in% skip]
  dir.create(to, recursive = TRUE, showWarnings = FALSE)
  file.copy(f, to, overwrite = TRUE)
  basename(f)
}

# ── Command line ────────────────────────────────────────────────────────────
.part_usage <- paste0("usage: hl_day_partitions.R publish --table=T --from=D --stage=S [--work=W] | ",
                      "stage-tables --from=D --to=D2 | start-date --table=T")
.part_required <- list(publish = c("table", "from", "stage"), `stage-tables` = c("from", "to"),
                       `start-date` = "table")
.part_optional <- list(publish = "work")

.part_main <- function(args = commandArgs(trailingOnly = TRUE), client = NULL,
                       today = as.Date(format(Sys.time(), "%Y-%m-%d", tz = "UTC"))) {
  cmd <- if (length(args) > 0L) args[1] else ""
  opts <- args[-1]
  need <- .part_required[[cmd]]
  if (is.null(need)) { message(.part_usage); return(2L) }
  allowed <- c(need, .part_optional[[cmd]])
  bad <- opts[!grepl(paste0("^--(", paste(allowed, collapse = "|"), ")=.+$"), opts)]
  get <- function(n) {
    hit <- grep(paste0("^--", n, "="), opts, value = TRUE)
    if (length(hit) == 0L) NA_character_ else sub(paste0("^--", n, "="), "", hit[1])
  }
  val <- vapply(need, get, character(1))
  if (length(bad) > 0L || anyNA(val)) {
    message(.part_usage, "\nmissing or unknown argument(s)", if (length(bad) > 0L) paste(":", paste(bad, collapse = " ")))
    return(2L)
  }
  if (cmd %in% c("publish", "start-date") && !val[["table"]] %in% names(HL_PART_TABLES)) {
    message(.part_usage, "\nunknown table: ", val[["table"]])
    return(2L)
  }
  if (cmd == "start-date") {
    cat(format(hl_part_start_date(val[["table"]], today), "%Y-%m-%d"), "\n", sep = "")
    return(0L)
  }
  if (cmd == "stage-tables") {
    copied <- hl_part_stage_tables(val[["from"]], val[["to"]])
    cat("staged tables:", paste(copied, collapse = ", "), "\n")
    return(0L)
  }
  # publish
  src <- file.path(val[["from"]], paste0(val[["table"]], ".parquet"))
  new <- if (file.exists(src)) tryCatch(as.data.frame(arrow::read_parquet(src)), error = function(e) e) else NULL
  if (inherits(new, "error")) { message("INDETERMINATE: ", src, " is unreadable: ", conditionMessage(new)); return(3L) }
  if (is.null(new)) { message("INDETERMINATE: ", src, " does not exist: the fetch left no table"); return(3L) }
  if (is.null(client)) client <- hl_drain_hf_client()
  work <- get("work")
  res <- hl_part_publish(client, new, val[["table"]], val[["stage"]],
                         work_dir = if (is.na(work)) tempfile("hl_part_") else work)
  if (nrow(res$days) > 0L) print(res$days, row.names = FALSE)
  if (res$status == 1L) message("FAIL: ", res$why, "; nothing is staged")
  if (res$status == 3L) message("INDETERMINATE: ", res$why, "; nothing is staged")
  res$status
}

if (sys.nframe() == 0L) {
  quit(save = "no", status = .part_main())
}
