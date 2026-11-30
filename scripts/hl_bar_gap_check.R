#!/usr/bin/env Rscript
# Gap check for the 1-minute candles on Hugging Face (#1103)
#
# For every market in trade_set.json and every COMPLETE UTC day of the last --days days (default
# HL_BARGAP_WINDOW_DAYS), the number of one-minute bars on the hub against the 1,440 due, as
# PASS / FAIL / INDETERMINATE:
#   FAIL            more than HL_BARGAP_FAIL_FRACTION of the day's due minutes are missing (a day
#                   with no bars at all, after the market's first day, is 100% missing)
#   INDETERMINATE   "first day, partial": the market's first day in the data does not start at
#                   00:00, so it may simply have joined the set mid-day; the minutes before its
#                   first bar are not judged (a hole AFTER the first bar still counts and can FAIL)
#   PASS            otherwise
# Today (UTC) is not over and is not judged. Days before a market's first bar are not judged.
# A market that left the trade set and re-joined shows FAIL for the days it was out: the table
# says so, and it is not silenced.
#
# Overall exit: 1 if any FAIL; else 3 if a cell is indeterminate for a reason other than the two
# expected ones (first partial day) or nothing could be judged at all; else 0.
# HL_BARGAP_FAIL_FRACTION is provisional (1%): no minute is known to be absent from a liquid
# market on a day it traded, so the first weeks of data decide whether it is too loose or too tight.
#
# Usage: Rscript scripts/hl_bar_gap_check.R [--days=7]
# Exit status: 0 PASS | 1 FAIL | 2 usage | 3 INDETERMINATE (the trade set or a day file could not
#   be read, a listing failed, or nothing could be judged). The hub is read without a token.

suppressPackageStartupMessages({
  library(dplyr)
  library(arrow)
  library(cli)
})

.bargap_find <- function(name) {
  from_file <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  cands <- character()
  if (length(from_file) > 0L) {
    cands <- c(cands, file.path(dirname(normalizePath(sub("^--file=", "", from_file[1]),
                                                       mustWork = FALSE)), name))
  }
  cands <- c(cands, file.path("scripts", name))
  if (requireNamespace("here", quietly = TRUE)) cands <- c(cands, here::here("scripts", name))
  hit <- cands[file.exists(cands)]
  if (length(hit) == 0L) cli::cli_abort(c("x" = "Cannot locate {.file scripts/{name}}"))
  hit[1]
}
source(.bargap_find("hl_trade_set.R"))         # the market list, and the Hugging Face client
source(.bargap_find("hl_day_partitions.R"))    # one reader of a day file, one existence rule

HL_BARGAP_FAIL_FRACTION <- 0.01
HL_BARGAP_WINDOW_DAYS <- 7L
HL_BARGAP_MINUTES_PER_DAY <- 1440L

# bars: data.frame(coin, time). `now` a POSIXct. Returns data.frame(coin, day, bars, due, missing,
# verdict, why, expected) with one row per market and judged day; `expected` is TRUE for an
# INDETERMINATE that is the known first-partial-day case.
hl_bargap_judge <- function(bars, coins, days, now, fail_fraction = HL_BARGAP_FAIL_FRACTION) {
  today <- format(as.POSIXct(now, tz = "UTC"), "%Y-%m-%d", tz = "UTC")
  days <- sort(days[days < today])
  bars$day <- format(as.POSIXct(bars$time, tz = "UTC"), "%Y-%m-%d", tz = "UTC")
  bars$minute <- as.integer(format(as.POSIXct(bars$time, tz = "UTC"), "%H", tz = "UTC")) * 60L +
    as.integer(format(as.POSIXct(bars$time, tz = "UTC"), "%M", tz = "UTC"))
  rows <- list()
  for (cn in coins) {
    b <- bars[bars$coin == cn, , drop = FALSE]
    if (nrow(b) == 0L) {
      rows[[length(rows) + 1L]] <- data.frame(coin = cn, day = NA_character_, bars = 0L, due = NA_integer_,
                                              missing = NA_integer_, verdict = "INDETERMINATE",
                                              why = "no bars in the window", expected = FALSE,
                                              stringsAsFactors = FALSE)
      next
    }
    first_seen <- min(b$day)
    for (d in days[days >= first_seen]) {
      m <- unique(b$minute[b$day == d])
      lead <- if (d == first_seen && length(m) > 0L) min(m) else 0L
      due <- HL_BARGAP_MINUTES_PER_DAY - lead
      missing <- due - length(m)
      frac <- missing / due
      verdict <- "PASS"; why <- ""; expected <- FALSE
      if (frac > fail_fraction) {
        verdict <- "FAIL"
        why <- sprintf("%d of %d due minutes missing (%.1f%%)", missing, due, 100 * frac)
      } else if (lead > 0L) {
        verdict <- "INDETERMINATE"; expected <- TRUE
        why <- sprintf("first day in the data, partial: starts at %02d:%02d", lead %/% 60L, lead %% 60L)
      }
      rows[[length(rows) + 1L]] <- data.frame(coin = cn, day = d, bars = length(m), due = due,
                                              missing = missing, verdict = verdict, why = why,
                                              expected = expected, stringsAsFactors = FALSE)
    }
  }
  if (length(rows) == 0L) {
    return(data.frame(coin = character(), day = character(), bars = integer(), due = integer(),
                      missing = integer(), verdict = character(), why = character(),
                      expected = logical(), stringsAsFactors = FALSE))
  }
  dplyr::bind_rows(rows)
}

# 0 / 1 / 3 from a judged table (see the header).
hl_bargap_status <- function(tbl) {
  if (any(tbl$verdict == "FAIL")) return(1L)
  if (!any(tbl$verdict == "PASS")) return(3L)
  if (any(tbl$verdict == "INDETERMINATE" & !tbl$expected)) return(3L)
  0L
}

# Reads the day files of the window through the shared reader (a listing or read error aborts) and
# judges them. Returns list(status, table, why).
hl_bargap_run <- function(client, coins, now = Sys.time(), days = HL_BARGAP_WINDOW_DAYS,
                          table = "perp_1m", work_dir = tempfile("hl_bargap_"),
                          fail_fraction = HL_BARGAP_FAIL_FRACTION) {
  today <- as.Date(format(as.POSIXct(now, tz = "UTC"), "%Y-%m-%d", tz = "UTC"))
  window <- format(today - rev(seq_len(days)), "%Y-%m-%d")        # the complete days before today
  got <- tryCatch(lapply(window, function(d) hl_part_read_day(client, table, d, work_dir)),
                  error = function(e) e)
  if (inherits(got, "error")) return(list(status = 3L, table = NULL, why = conditionMessage(got)))
  bars <- dplyr::bind_rows(lapply(got, function(g) {
    if (g$exists) g$data[c("coin", "time")] else NULL
  }))
  if (nrow(bars) == 0L) bars <- data.frame(coin = character(), time = as.POSIXct(character(), tz = "UTC"))
  tbl <- hl_bargap_judge(bars, coins, window, now, fail_fraction)
  list(status = hl_bargap_status(tbl), table = tbl, why = "")
}

.bargap_main <- function(args = commandArgs(trailingOnly = TRUE), client = NULL, now = Sys.time()) {
  bad <- args[!grepl("^--days=[0-9]+$", args)]
  if (length(bad) > 0L) {
    message("usage: hl_bar_gap_check.R [--days=7]\nunknown or malformed argument(s): ", paste(bad, collapse = " "))
    return(2L)
  }
  days <- if (length(args) > 0L) as.integer(sub("^--days=", "", args[1])) else HL_BARGAP_WINDOW_DAYS
  if (days < 1L) { message("--days must be at least 1"); return(2L) }
  if (is.null(client)) client <- hl_drain_hf_client()
  set <- tryCatch(hl_ts_fetch_prior(client), error = function(e) e)
  if (inherits(set, "error")) { message("INDETERMINATE: the trade set could not be read: ", conditionMessage(set)); return(3L) }
  if (is.null(set)) { message("INDETERMINATE: there is no trade_set.json on Hugging Face yet"); return(3L) }
  res <- hl_bargap_run(client, set$members$coin, now, days)
  if (res$status == 3L && is.null(res$table)) { message("INDETERMINATE: ", res$why); return(3L) }
  print(res$table, row.names = FALSE)
  if (res$status == 1L) message("FAIL: bars are missing from a complete day")
  if (res$status == 3L) message("INDETERMINATE: a cell could not be decided, or nothing could be judged")
  res$status
}

if (sys.nframe() == 0L) {
  quit(save = "no", status = .bargap_main())
}
