#!/usr/bin/env Rscript
# trade_set.json: the liquid set of Hyperliquid markets that the 1-minute job collects (#1103)
#
# WHAT THIS IS
#   `hyperliquid/trade_set.json` on the public Hugging Face dataset is the ONE home of the
#   liquid set L (#1103 v5). Every collector reads it from there; nothing else lists it. This
#   script writes it, weekly, from the history tables the weekly job has just fetched.
#
#   The ranking is NOT re-implemented here. `hl_liquid_set()` (R/hl_cob_inputs.R) ranks the live
#   perps by their 30-day median traded value and always includes the strategy legs of #1105;
#   this file adds the rules that need history:
#     * a market JOINS on entering the top HL_TS_JOIN_RANK (the top-N of hl_liquid_set);
#     * a market LEAVES after HL_TS_LEAVE_WEEKS consecutive weekly reads outside the top
#       HL_TS_LEAVE_RANK; a strategy leg never leaves;
#     * the set holds at most HL_TS_CAP markets (15 x 3 snapshots + at most 4 other requests = 49, under
#       the free Worker limit of 50). At the cap the strategy legs are kept first; the remaining slots go to the
#       members and candidates ranked by 30-day median traded value, so a holdover is displaced
#       by a stronger newcomer only when the cap binds. If the legs alone exceed the cap, that is
#       an owner decision: exit 3, nothing written.
#   The per-market count of weeks outside lives INSIDE trade_set.json (one file, one commit).
#   Reads are keyed by ISO week (`last_counted_week`), so running the writer twice in one week
#   counts that week once.
#
# Subcommands (every directory is given, none is guessed):
#   write --dir=D --stage=S   D holds perp_daily.parquet and perp_markets.parquet (a missing one
#                             is downloaded from Hugging Face); writes S/hyperliquid/trade_set.json
#   coins [--file=F]          prints the coins of the published trade_set.json (or of F), comma
#                             separated, for scripts/fetch_hyperliquid.R --coins=
#
# Exit status: 0 PASS | 1 FAIL (the computed set breaks its own invariants) | 2 usage |
#   3 INDETERMINATE (inputs missing or unreadable, the previous trade_set.json unreadable, a
#   Hugging Face error, or the legs alone exceed the cap). 1 outranks 3. 3 is never 0.

suppressPackageStartupMessages({
  library(dplyr)
  library(arrow)
  library(cli)
  library(jsonlite)
})

.ts_find <- function(...) {
  parts <- c(...)
  from_file <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  cands <- character()
  if (length(from_file) > 0L) {
    here_dir <- dirname(normalizePath(sub("^--file=", "", from_file[1]), mustWork = FALSE))
    cands <- c(cands, file.path(here_dir, parts[length(parts)]), do.call(file.path, as.list(c(here_dir, "..", parts))))
  }
  cands <- c(cands, do.call(file.path, as.list(parts)))
  if (requireNamespace("here", quietly = TRUE)) cands <- c(cands, do.call(here::here, as.list(parts)))
  hit <- cands[file_test("-f", cands)]
  if (length(hit) == 0L) {
    cli::cli_abort(c("x" = "Cannot locate {.file {paste(parts, collapse = '/')}}", "i" = "tried: {.file {cands}}"))
  }
  hit[1]
}
# The Hugging Face client (listing, download) is the drain's own: one client, not two.
source(.ts_find("scripts", "drain_hl_ctx_kv.R"))
# The ranking: one home.
source(.ts_find("R", "hl_cob_inputs.R"))

# |L| at most. A Worker run makes 2 non-snapshot requests (trade-set read, D1 write), 3 when the
# read failed (a D1 read too), and a Hugging Face redirect may count as one more: at most 4.
# 15 x 3 snapshots + 4 = 49, under the free Worker limit of 50 (16 x 3 + 4 = 52 would not fit).
HL_TS_CAP <- 15L
HL_TS_LEAVE_RANK <- 15L     # a member is "outside" when its rank is worse than this
HL_TS_LEAVE_WEEKS <- 4L     # consecutive weekly reads outside before a member leaves
HL_TS_VERSION <- 1L
HL_TS_FILE <- "trade_set.json"
HL_TS_REL <- paste0(HL_DRAIN_HF_ROOT, "/", HL_TS_FILE)
# Join rank: the top-N of hl_liquid_set, one home (.HL_COB_TOP_N).

# The shape the other collectors read (pinned by a test): a top-level "markets" array whose elements
# have coin ("dex:COIN" or "COIN"), leg (TRUE for a #1105 strategy leg) and rank (1 = highest
# 30-day median traded value); the hysteresis counter, iso_week and generated_at sit beside it.

# ISO 8601 week of a date, "2026-W49" (the ISO year, not the calendar year).
hl_ts_iso_week <- function(date) format(as.Date(date), "%G-W%V")

.ts_abort <- function(msg, class, ...) {
  cli::cli_abort(c("x" = msg, ...), class = c(class, "hl_ts_error"))
}

# ── The new set (pure) ──────────────────────────────────────────────────────
# `ranked` hl_liquid_set(..., n_top = Inf): every live perp, with dex, coin, traded_value_median_usd,
#         rank. `prior` the previous members (data.frame: dex, coin, weeks_outside,
#         last_counted_week) or NULL. `week` the ISO week of this read.
# Returns list(members, dropped, legs_missing): `dropped` says why each previous member or candidate
# is not in the new set.
hl_ts_next <- function(ranked, prior, week, legs = .HL_COB_LEG_COINS, cap = HL_TS_CAP,
                       join_rank = .HL_COB_TOP_N, leave_rank = HL_TS_LEAVE_RANK,
                       leave_weeks = HL_TS_LEAVE_WEEKS) {
  leg_rows <- ranked[ranked$coin %in% legs, , drop = FALSE]
  legs_missing <- setdiff(legs, ranked$coin)
  if (nrow(leg_rows) > cap) {
    .ts_abort(sprintf("the strategy legs alone (%d) exceed the cap of %d", nrow(leg_rows), cap),
              "hl_ts_legs_exceed_cap",
              "i" = "an owner decision: drop a leg or raise the cap (the Worker limit is 50 requests a run)")
  }
  dropped <- data.frame(coin = character(), reason = character(), stringsAsFactors = FALSE)
  drop <- function(coin, reason) {
    dropped <<- rbind(dropped, data.frame(coin = coin, reason = reason, stringsAsFactors = FALSE))
  }

  # Previous members that are not legs: count this week's read once.
  kept <- data.frame(coin = character(), weeks_outside = integer(),
                     last_counted_week = character(), stringsAsFactors = FALSE)
  if (!is.null(prior) && nrow(prior) > 0L) {
    for (i in seq_len(nrow(prior))) {
      cn <- prior$coin[i]
      if (cn %in% legs) next
      row <- ranked[ranked$coin == cn, , drop = FALSE]
      if (nrow(row) == 0L) {
        drop(cn, "no longer a live market")
        next
      }
      wo <- as.integer(prior$weeks_outside[i])
      counted <- prior$last_counted_week[i]
      if (row$rank[1] <= leave_rank) {
        wo <- 0L
        counted <- week
      } else if (!identical(counted, week)) {
        wo <- wo + 1L
        counted <- week
      }
      if (wo >= leave_weeks) {
        drop(cn, sprintf("%d consecutive weekly reads outside the top %d", wo, leave_rank))
        next
      }
      kept <- rbind(kept, data.frame(coin = cn, weeks_outside = wo, last_counted_week = counted,
                                     stringsAsFactors = FALSE))
    }
  }

  # Candidates: the kept members and the markets now in the join rank.
  joiners <- ranked$coin[ranked$rank <= join_rank & !(ranked$coin %in% legs) & !(ranked$coin %in% kept$coin)]
  cand <- data.frame(coin = c(kept$coin, joiners),
                     weeks_outside = c(kept$weeks_outside, rep(0L, length(joiners))),
                     last_counted_week = c(kept$last_counted_week, rep(week, length(joiners))),
                     origin = c(rep("member", nrow(kept)), rep("joined", length(joiners))),
                     stringsAsFactors = FALSE)
  cand <- merge(cand, ranked[c("coin", "dex", "rank", "traded_value_median_usd")], by = "coin", sort = FALSE)
  cand <- cand[order(-cand$traded_value_median_usd, cand$rank, cand$coin), , drop = FALSE]
  slots <- cap - nrow(leg_rows)
  if (nrow(cand) > slots) {
    for (cn in cand$coin[-seq_len(slots)]) {
      drop(cn, sprintf("the cap of %d binds: ranked below the markets kept by 30-day median traded value", cap))
    }
    cand <- cand[seq_len(slots), , drop = FALSE]
  }

  members <- rbind(
    data.frame(dex = leg_rows$dex, coin = leg_rows$coin, leg = rep(TRUE, nrow(leg_rows)),
               selection = rep("strategy leg", nrow(leg_rows)), rank = leg_rows$rank, traded_value_median_usd = leg_rows$traded_value_median_usd,
               weeks_outside = 0L, last_counted_week = week, stringsAsFactors = FALSE),
    data.frame(dex = cand$dex, coin = cand$coin, leg = rep(FALSE, nrow(cand)),
               selection = rep("member", nrow(cand)), rank = cand$rank,
               traded_value_median_usd = cand$traded_value_median_usd,
               weeks_outside = cand$weeks_outside, last_counted_week = cand$last_counted_week,
               stringsAsFactors = FALSE)
  )
  members <- members[order(members$rank, members$coin), , drop = FALSE]
  rownames(members) <- NULL
  list(members = members, dropped = dropped, legs_missing = legs_missing)
}

# The set's own invariants. Returns a character vector of violations (empty = PASS).
hl_ts_check <- function(members, legs_missing = character(), legs = .HL_COB_LEG_COINS,
                        cap = HL_TS_CAP) {
  why <- character()
  if (nrow(members) == 0L) why <- c(why, "the set is empty")
  if (nrow(members) > cap) why <- c(why, sprintf("%d markets, over the cap of %d", nrow(members), cap))
  if (anyDuplicated(members$coin) > 0L) why <- c(why, "a market is listed twice")
  absent <- setdiff(setdiff(legs, legs_missing), members$coin)
  if (length(absent) > 0L) why <- c(why, paste("a live strategy leg is missing:", paste(absent, collapse = ", ")))
  why
}

# ── The file ────────────────────────────────────────────────────────────────
hl_ts_json <- function(res, week, as_of, now, cap = HL_TS_CAP) {
  doc <- list(version = HL_TS_VERSION, iso_week = week, as_of = format(as.Date(as_of)),
              generated_at = format(as.POSIXct(now, tz = "UTC"), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
              cap = cap, legs_missing = as.list(res$legs_missing),
              dropped = lapply(seq_len(nrow(res$dropped)), function(i) as.list(res$dropped[i, , drop = FALSE])),
              markets = lapply(seq_len(nrow(res$members)), function(i) as.list(res$members[i, , drop = FALSE])))
  jsonlite::toJSON(doc, auto_unbox = TRUE, pretty = TRUE, digits = NA, null = "null")
}

# Reads and validates a trade_set.json. Aborts (class hl_ts_bad_file) on anything that is not
# exactly what the writer produces: a half-written or hand-edited file is never trusted.
hl_ts_read <- function(path, cap = HL_TS_CAP) {
  bad <- function(why) .ts_abort(sprintf("%s is not a valid trade set: %s", basename(path), why), "hl_ts_bad_file")
  x <- tryCatch(jsonlite::fromJSON(path, simplifyVector = FALSE), error = function(e) bad("not JSON"))
  if (!is.list(x) || !identical(as.integer(x$version), HL_TS_VERSION)) bad("unknown version")
  if (!is.character(x$iso_week) || !grepl("^[0-9]{4}-W[0-9]{2}$", x$iso_week)) bad("no ISO week")
  if (!is.list(x$markets) || length(x$markets) == 0L) bad("no markets")
  if (length(x$markets) > cap) bad(sprintf("%d markets, over the cap of %d", length(x$markets), cap))
  m <- lapply(x$markets, function(r) {
    ok <- is.character(r$coin) && length(r$coin) == 1L && nzchar(r$coin) &&
      is.character(r$dex) && length(r$dex) == 1L &&
      is.numeric(r$weeks_outside) && length(r$weeks_outside) == 1L && r$weeks_outside >= 0 &&
      is.character(r$last_counted_week) && length(r$last_counted_week) == 1L
    if (!ok) bad("a market entry is malformed")
    data.frame(dex = r$dex, coin = r$coin, selection = as.character(r$selection %||% NA_character_),
               weeks_outside = as.integer(r$weeks_outside), last_counted_week = r$last_counted_week,
               stringsAsFactors = FALSE)
  })
  members <- do.call(rbind, m)
  if (anyDuplicated(members$coin) > 0L) bad("a market is listed twice")
  list(iso_week = x$iso_week, members = members)
}

# The published file, or NULL when the dataset has none yet. A listing or download error aborts
# (INDETERMINATE): restarting the counters because the file could not be read would be silent.
hl_ts_fetch_prior <- function(client, work_dir = tempfile("hl_ts_")) {
  if (!(HL_TS_REL %in% client$hf_list(HL_DRAIN_HF_ROOT))) return(NULL)
  dest <- file.path(work_dir, HL_TS_FILE)
  client$hf_download(HL_TS_REL, dest)
  hl_ts_read(dest)
}

.ts_need <- c(daily = "perp_daily.parquet", markets = "perp_markets.parquet")

hl_ts_inputs <- function(client, dir) {
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  for (f in .ts_need) {
    p <- file.path(dir, f)
    if (!file.exists(p)) client$hf_download(paste0(HL_DRAIN_HF_ROOT, "/", f), p)
  }
  list(daily = as.data.frame(arrow::read_parquet(file.path(dir, .ts_need[["daily"]]),
                                                 col_select = dplyr::all_of(c("dex", "coin", "date", "close", "volume_base")))),
       markets = as.data.frame(arrow::read_parquet(file.path(dir, .ts_need[["markets"]]),
                                                   col_select = dplyr::all_of(c("dex", "coin", "is_delisted")))))
}

# The whole write. Returns list(status, members, dropped, legs_missing, week, why, path).
hl_ts_write <- function(client, dir, stage_dir, now = Sys.time(), legs = .HL_COB_LEG_COINS) {
  res <- function(status, why = "", ...) list(status = status, why = why, ...)
  prior <- tryCatch(hl_ts_fetch_prior(client), error = function(e) e)
  if (inherits(prior, "error")) {
    return(res(3L, paste("the previous trade_set.json could not be read:", conditionMessage(prior))))
  }
  inp <- tryCatch(hl_ts_inputs(client, dir), error = function(e) e)
  if (inherits(inp, "error")) return(res(3L, paste("inputs unavailable:", conditionMessage(inp))))
  ranked <- tryCatch(hl_liquid_set(inp$daily, inp$markets, n_top = .Machine$integer.max),
                  error = function(e) e)
  if (inherits(ranked, "error")) return(res(3L, paste("the ranking failed:", conditionMessage(ranked))))
  as_of <- max(inp$daily$date)
  week <- hl_ts_iso_week(as.Date(format(as.POSIXct(now, tz = "UTC"), "%Y-%m-%d", tz = "UTC")))
  nxt <- tryCatch(hl_ts_next(ranked, if (is.null(prior)) NULL else prior$members, week, legs = legs),
                  hl_ts_legs_exceed_cap = function(e) e)
  if (inherits(nxt, "error")) return(res(3L, conditionMessage(nxt)))
  why <- hl_ts_check(nxt$members, nxt$legs_missing, legs = legs)
  if (length(why) > 0L) return(res(1L, paste(why, collapse = "; "), members = nxt$members))
  out <- file.path(stage_dir, HL_DRAIN_HF_ROOT, HL_TS_FILE)
  dir.create(dirname(out), recursive = TRUE, showWarnings = FALSE)
  writeLines(hl_ts_json(nxt, week, as_of, now), out)
  # Read it back with the same reader every consumer uses.
  back <- tryCatch(hl_ts_read(out), error = function(e) e)
  if (inherits(back, "error") || !setequal(back$members$coin, nxt$members$coin)) {
    return(res(1L, "the written trade_set.json does not read back as the computed set"))
  }
  c(res(0L), list(members = nxt$members, dropped = nxt$dropped, legs_missing = nxt$legs_missing,
                  week = week, first_write = is.null(prior), path = out))
}

# ── Command line ────────────────────────────────────────────────────────────
.ts_usage <- "usage: hl_trade_set.R write --dir=D --stage=S | coins [--file=F]"
.ts_required <- list(write = c("dir", "stage"), coins = character())

.ts_main <- function(args = commandArgs(trailingOnly = TRUE), client = NULL, now = Sys.time()) {
  cmd <- if (length(args) > 0L) args[1] else ""
  opts <- args[-1]
  need <- .ts_required[[cmd]]
  if (is.null(need)) { message(.ts_usage); return(2L) }
  allowed <- if (cmd == "coins") "file" else need
  bad <- opts[!grepl(paste0("^--(", paste(allowed, collapse = "|"), ")=.+$"), opts)]
  get <- function(n) {
    hit <- grep(paste0("^--", n, "="), opts, value = TRUE)
    if (length(hit) == 0L) NA_character_ else sub(paste0("^--", n, "="), "", hit[1])
  }
  val <- vapply(need, get, character(1))
  if (length(bad) > 0L || anyNA(val)) {
    message(.ts_usage, "\nmissing or unknown argument(s)", if (length(bad) > 0L) paste(":", paste(bad, collapse = " ")))
    return(2L)
  }
  if (is.null(client)) client <- hl_drain_hf_client()
  if (cmd == "write") {
    r <- hl_ts_write(client, val[["dir"]], val[["stage"]], now)
    if (r$status == 0L) {
      cli::cli_alert_success("{nrow(r$members)} market{?s} in the trade set for {r$week}{if (r$first_write) ' (first write)' else ''}")
      print(r$members[c("coin", "selection", "rank", "weeks_outside")], row.names = FALSE)
      if (nrow(r$dropped) > 0L) { cat("dropped:\n"); print(r$dropped, row.names = FALSE) }
      if (length(r$legs_missing) > 0L) {
        cli::cli_alert_warning("strategy leg{?s} not live: {r$legs_missing}")
      }
    } else {
      message(if (r$status == 1L) "FAIL: " else "INDETERMINATE: ", r$why)
    }
    return(r$status)
  }
  # coins
  f <- get("file")
  coins <- tryCatch({
    path <- if (is.na(f)) {
      if (!(HL_TS_REL %in% client$hf_list(HL_DRAIN_HF_ROOT))) {
        .ts_abort("there is no trade_set.json on Hugging Face yet", "hl_ts_missing",
                  "i" = "run the weekly workflow with trade_set_only=true once")
      }
      p <- tempfile(fileext = ".json")
      client$hf_download(HL_TS_REL, p)
      p
    } else f
    hl_ts_read(path)$members$coin
  }, error = function(e) e)
  if (inherits(coins, "error")) { message("INDETERMINATE: ", conditionMessage(coins)); return(3L) }
  cat(paste(coins, collapse = ","), "\n", sep = "")
  0L
}

if (sys.nframe() == 0L) {
  quit(save = "no", status = .ts_main())
}
