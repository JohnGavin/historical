#!/usr/bin/env Rscript
# Fetch commodity price and volatility series (#68), merged into the stored file
# without moving stored history (#1246).
#
# Sources:
# - FRED: IMF commodity price indexes (monthly)
# - Yahoo Finance: futures ETFs (daily)
# - CBOE: commodity vol indices (already in fetch_cboe_vol.R)
#
# Usage: Rscript scripts/fetch_commodities.R
#
# Each run merges the live reply into data/raw/commodities.parquet one series at a
# time by the rules A to E in R/frozen_merge.R (stored past values within the
# tolerance are kept; a prefix re-basing replaces the series from the reply; an
# invalid value or a collapse holds the series; a stored series with no reply is
# held as INDETERMINATE while the others merge). Any other revision (rule E) is
# held as a pending revision and accepted automatically by fm_confirm() when a
# later weekly reply, at least FM_CONFIRM_MIN_DAYS days on, repeats it within the
# tolerance. Files beside the stored file:
#   commodities_refresh.csv    the per-series refresh report of this run
#   commodities_pending.parquet the held revisions waiting for their repeat
#                              (absent: none; zero rows once the last one clears)
#   commodities_revisions.csv  the ledger, one appended row per accepted revision
#                              (automatic or by hand); the old values stay in git
# The tolerance has one home, data/data_tolerance.tsv.
#
# Environment:
#   FRED_API_KEY      required
#   ACCEPT_REVISION   series ids (comma or space separated) whose held revision
#                     (rule E) is accepted this run, an override of the wait for a
#                     repeat; empty on scheduled runs
#   GITHUB_RUN_ID     recorded in the report and the ledger ("local" when unset)
#
# Exit codes:
#   0  the file and the report were written (a held series is a FAIL row, a
#      pending revision a PENDING row, and a stored series with no reply an
#      INDETERMINATE row, inside the report, read by
#      scripts/check_commodities_refresh.R; none of them fails here)
#   3  nothing was written: an error (including a malformed pending file or
#      ledger), or no series at all was fetched, so the workflow's retry ladder
#      polls again
# There is no exit 1: an error never shares an exit with a held series.

suppressPackageStartupMessages({
  library(dplyr)
  library(arrow)
  library(cli)
})

FC_DATASET <- "commodities"

.fc_root <- function() {
  # --file names the running script only when this file is run by Rscript; when it
  # is source()d (tests), --file may name another script, so fall back to here().
  from_file <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  if (length(from_file) > 0L && basename(sub("^--file=", "", from_file[1])) == "fetch_commodities.R") {
    return(normalizePath(file.path(dirname(sub("^--file=", "", from_file[1])), ".."),
                         mustWork = FALSE))
  }
  if (requireNamespace("here", quietly = TRUE)) return(here::here())
  getwd()
}

source(file.path(.fc_root(), "R", "frozen_merge.R"))
source(file.path(.fc_root(), "R", "fred_api.R"))   # one home for the FRED endpoint (#1227)

fc_paths <- function(root = .fc_root()) {
  list(stored = file.path(root, "data", "raw", "commodities.parquet"),
       report = file.path(root, "data", "raw", "commodities_refresh.csv"),
       pending = file.path(root, "data", "raw", "commodities_pending.parquet"),
       ledger = file.path(root, "data", "raw", "commodities_revisions.csv"),
       tolerance = file.path(root, "data", "data_tolerance.tsv"))
}

# ── FRED monthly IMF price indexes ─────────────────────────────
fred_series <- c(
  # Energy
  "POILBREUSDM",   # Brent crude ($/bbl, monthly)
  "POILWTIUSDM",   # WTI crude ($/bbl, monthly)
  "PNGASEUUSDM",   # Natural gas EU ($/mmbtu, monthly)
  "PNGASUSUSDM",   # Natural gas US ($/mmbtu, monthly)
  "PCOALAUUSDM",   # Coal AU ($/mt, monthly)


  # Metals
  "PGOLDUSDM",     # Gold ($/troy oz, monthly)
  "PSILVERUSDM",   # Silver ($/troy oz, monthly)
  "PCOPPUSDM",     # Copper ($/mt, monthly)
  "PAABORUSDM",    # Aluminium ($/mt, monthly)
  "PNICKUSDM",     # Nickel ($/mt, monthly)
  "PIRONUSDM",     # Iron ore ($/mt, monthly)

  # Grains
  "PWHEAMTUSDM",   # Wheat ($/mt, monthly)
  "PCORNGLUSDM",   # Corn ($/mt, monthly)
  "PSOYBUSDM",     # Soybeans ($/mt, monthly)
  "PRICEUSDM",     # Rice ($/mt, monthly)

  # Softs
  "PCOFFOTMUSDM",  # Coffee (¢/lb, monthly)
  "PSUGAISAUSDM",  # Sugar (¢/lb, monthly)
  "PCOCOUSDM",     # Cocoa ($/mt, monthly)
  "PCOTTINDUSDM",  # Cotton (¢/lb, monthly)

  # Livestock
  "PBEEFINDUSDM",  # Beef (¢/lb, monthly)
  "PPABORUSDM"     # Pork (¢/lb, monthly)  # Note: may not exist
)

# ── Yahoo Finance: commodity futures ETFs (daily) ──────────────
yahoo_tickers <- c(
  "CL=F",   # WTI Crude futures
  "BZ=F",   # Brent Crude futures
  "NG=F",   # Natural Gas futures
  "GC=F",   # Gold futures
  "SI=F",   # Silver futures
  "HG=F",   # Copper futures
  "PL=F",   # Platinum futures
  "PA=F",   # Palladium futures
  "ZW=F",   # Wheat futures
  "ZC=F",   # Corn futures
  "ZS=F",   # Soybeans futures
  "KC=F",   # Coffee futures
  "SB=F",   # Sugar futures
  "CC=F",   # Cocoa futures
  "CT=F",   # Cotton futures
  "LE=F",   # Live Cattle futures
  "HE=F",   # Lean Hogs futures
  "DBA",    # Agriculture ETF
  "DBB",    # Base Metals ETF
  "DBC",    # Commodities Broad ETF
  "USO",    # US Oil ETF
  "GLD",    # Gold ETF
  "SLV",    # Silver ETF
  "PDBC"    # Diversified Commodity ETF
)

# One FRED series through R/fred_api.R (the one home of the endpoint, #1227). Same
# rows and types as before: date, value, series_id, source "fred_imf", rows with a
# missing value dropped. A failure warns with the key removed from the message and
# returns NULL, so the series is left to fm_merge() rule A as before. `fetch` is
# injectable for tests.
fc_fetch_fred_series <- function(series_id, api_key, fetch = fred_fetch_series) {
  tryCatch({
    d <- fetch(series_id, api_key)
    if (is.null(d) || nrow(d) == 0L) return(NULL)
    d$source <- "fred_imf"
    d <- d[!is.na(d$value), c("date", "value", "series_id", "source"), drop = FALSE]
    tibble::as_tibble(d)
  }, error = function(e) {
    msg <- fred_redact(conditionMessage(e), api_key)
    cli_warn("Failed: {series_id}: {msg}")
    NULL
  })
}

# The live reply: one data frame (date, value, series_id, source) for every series
# that answered. Network calls happen only here.
fc_fetch_all <- function() {
  # Bootstrap nix store packages (duckplyr needed by historicaldata)
  for (pkg in c("duckplyr")) {
    if (!requireNamespace(pkg, quietly = TRUE)) {
      paths <- Sys.glob(sprintf("/nix/store/*-r-%s-*/library", pkg))
      paths <- paths[file.exists(file.path(paths, pkg))]
      if (length(paths) > 0) {
        closure <- system2("nix-store", c("-qR", dirname(paths[[1]])),
                           stdout = TRUE, stderr = FALSE)
        r_libs <- closure[file.exists(file.path(closure, "library"))]
        .libPaths(c(.libPaths(), file.path(r_libs, "library")))
      }
    }
  }

  pkgload::load_all(
    file.path(.fc_root(), "packages/historicaldata"),
    quiet = TRUE
  )

  cli_inform(c("i" = "Fetching {length(fred_series)} FRED commodity series..."))

  # Use fredr or direct FRED API
  fred_key <- Sys.getenv("FRED_API_KEY")
  if (nchar(fred_key) == 0) {
    cli_abort("Set FRED_API_KEY environment variable. Get one at: https://fred.stlouisfed.org/docs/api/api_key.html",
              class = "fc_no_fred_key")
  }

  fetch_fred <- function(series_id) fc_fetch_fred_series(series_id, fred_key)

  fred_data <- lapply(fred_series, function(s) {
    Sys.sleep(0.5)  # rate limit
    fetch_fred(s)
  })
  fred_data <- bind_rows(Filter(Negate(is.null), fred_data))
  cli_inform(c("v" = "FRED: {nrow(fred_data)} rows, {n_distinct(fred_data$series_id)} series"))

  cli_inform(c("i" = "Fetching {length(yahoo_tickers)} Yahoo commodity tickers..."))

  # Use quantmod for direct Yahoo Finance download (supports futures tickers)
  if (!requireNamespace("quantmod", quietly = TRUE)) {
    cli_abort("Install quantmod: install.packages('quantmod')", class = "fc_no_quantmod")
  }

  yahoo_data <- lapply(yahoo_tickers, function(tkr) {
    Sys.sleep(1)  # rate limit
    tryCatch({
      # quantmod handles =F futures tickers correctly
      env <- new.env()
      quantmod::getSymbols(tkr, src = "yahoo", from = "2000-01-01",
                            auto.assign = TRUE, env = env)
      sym <- ls(env)[1]
      if (is.null(sym)) return(NULL)
      xts_obj <- env[[sym]]
      # Use adjusted close (column 6) or close (column 4)
      adj_col <- if (ncol(xts_obj) >= 6) 6 else 4
      tibble(
        date = as.Date(zoo::index(xts_obj)),
        value = as.numeric(zoo::coredata(xts_obj)[, adj_col]),
        series_id = tkr,
        source = "yahoo"
      ) |> filter(!is.na(value))
    }, error = function(e) {
      cli_warn("Failed: {tkr}: {e$message}")
      NULL
    })
  })
  yahoo_data <- bind_rows(Filter(Negate(is.null), yahoo_data))
  cli_inform(c("v" = "Yahoo: {nrow(yahoo_data)} rows, {n_distinct(yahoo_data$series_id)} tickers"))

  bind_rows(fred_data, yahoo_data)
}

# The series ids named in ACCEPT_REVISION (comma or space separated).
fc_parse_accept <- function(x) {
  if (length(x) == 0L || is.na(x[1])) return(character())
  x <- trimws(unlist(strsplit(x, "[,[:space:]]+")))
  unique(x[nzchar(x)])
}

# The stored pending revisions: NULL (none) when the file is absent, else the
# validated table. A malformed file aborts (class fm_pending_malformed).
fc_read_pending <- function(path) {
  if (!file.exists(path)) return(NULL)
  fm_check_pending(as.data.frame(arrow::read_parquet(path)))
}

# Aborts (class fc_ledger_malformed) unless an existing ledger's header is
# FM_LEDGER_COLS; an absent ledger passes.
fc_check_ledger <- function(path) {
  if (!file.exists(path)) return(invisible(TRUE))
  hdr <- names(utils::read.csv(path, nrows = 0L, colClasses = "character", check.names = FALSE))
  if (!identical(hdr, FM_LEDGER_COLS)) {
    cli_abort(c("x" = "The revision ledger's columns are not the expected ones: {.file {path}}",
                "i" = "found: {paste(hdr, collapse = ', ')}"), class = "fc_ledger_malformed")
  }
  invisible(TRUE)
}

# Merge `fresh` into the stored file and write the file, the pending revisions,
# the ledger and the report. Each is written to a temporary file in the same folder
# first and renamed only when every write succeeded, the report last, so an error
# leaves the old files in place. The pending file is written when it exists or a
# revision is pending (a zero-row file once the last one clears); the ledger only
# when a row is appended, by copying the old ledger and appending (never
# rewriting a past row). Returns list(status, report, merged, pending, ledger):
# status 0 written, 3 nothing written (nothing fetched). `write_parquet` is
# injectable so a test can make the write fail.
fc_refresh <- function(fresh, paths = fc_paths(), accept = character(),
                       run_id = "local",
                       run_started_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
                       write_parquet = arrow::write_parquet) {
  rel_tol <- fm_read_tolerance(paths$tolerance, FC_DATASET)
  fresh <- as.data.frame(fresh)
  if (nrow(fresh) == 0L) {
    cli_alert_danger("INDETERMINATE: nothing was fetched; nothing written")
    return(list(status = 3L, report = NULL, merged = NULL))
  }
  stored <- if (file.exists(paths$stored)) {
    as.data.frame(arrow::read_parquet(paths$stored))
  } else {
    fresh[0, intersect(FM_COLS, names(fresh)), drop = FALSE]
  }
  pending <- fc_read_pending(paths$pending)
  fc_check_ledger(paths$ledger)
  run_date <- as.Date(substr(run_started_at, 1L, 10L))

  m <- fm_confirm(stored, fresh, pending, rel_tol, run_date = run_date,
                  accept = accept, run_id = run_id)
  if (length(m$accept_unknown) > 0L) {
    cli_warn("ACCEPT_REVISION names no stored or fetched series: {.val {m$accept_unknown}}")
  }
  .fc_print_report(m$report)

  report <- fm_report_table(m$report, FC_DATASET, rel_tol, run_id, run_started_at)
  out_dir <- dirname(paths$stored)
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  tmp_data <- tempfile(".commodities-", tmpdir = out_dir, fileext = ".parquet.tmp")
  tmp_pending <- tempfile(".commodities_pending-", tmpdir = dirname(paths$pending),
                          fileext = ".parquet.tmp")
  tmp_ledger <- tempfile(".commodities_revisions-", tmpdir = dirname(paths$ledger),
                         fileext = ".csv.tmp")
  tmp_report <- tempfile(".commodities_refresh-", tmpdir = dirname(paths$report),
                         fileext = ".csv.tmp")
  on.exit(unlink(c(tmp_data, tmp_pending, tmp_ledger, tmp_report)), add = TRUE)

  write_pending <- nrow(m$pending) > 0L || file.exists(paths$pending)
  write_ledger <- nrow(m$ledger) > 0L
  write_parquet(m$data, tmp_data, compression = "zstd")
  if (write_pending) write_parquet(m$pending, tmp_pending, compression = "zstd")
  if (write_ledger) {
    if (file.exists(paths$ledger)) {
      if (!file.copy(paths$ledger, tmp_ledger, overwrite = TRUE)) {
        cli_abort("Could not copy the revision ledger: {.file {paths$ledger}}",
                  class = "fc_rename_failed")
      }
      utils::write.table(m$ledger, tmp_ledger, append = TRUE, sep = ",", qmethod = "double",
                         row.names = FALSE, col.names = FALSE, na = "")
    } else {
      utils::write.csv(m$ledger, tmp_ledger, row.names = FALSE, na = "")
    }
  }
  utils::write.csv(report, tmp_report, row.names = FALSE, na = "")

  moves <- list(c(tmp_data, paths$stored, "the merged file"))
  if (write_pending) moves <- c(moves, list(c(tmp_pending, paths$pending, "the pending revisions")))
  if (write_ledger) moves <- c(moves, list(c(tmp_ledger, paths$ledger, "the revision ledger")))
  moves <- c(moves, list(c(tmp_report, paths$report, "the refresh report")))   # last
  for (mv in moves) {
    if (!file.rename(mv[1], mv[2])) {
      cli_abort("Could not move {mv[3]} into place: {.file {mv[2]}}", class = "fc_rename_failed")
    }
  }
  cli_inform(c(
    "v" = "{nrow(m$data)} rows, {length(unique(m$data$series_id))} series written to {.file {paths$stored}}",
    "i" = "Report: {.file {paths$report}}",
    "i" = "{length(unique(m$pending$series_id))} revision(s) pending; {nrow(m$ledger)} accepted this run"
  ))
  list(status = 0L, report = report, merged = m$data, pending = m$pending, ledger = m$ledger)
}

.fc_print_report <- function(report) {
  if (is.null(report)) return(invisible())
  cli_h2("Refresh report")
  show <- report[c("series_id", "source", "rule", "verdict", "label", "rows_stored",
                   "rows_reply", "rows_added", "rows_revised", "rows_not_returned")]
  print(show, row.names = FALSE)
  for (i in which(report$verdict != "PASS")) {
    cli_alert_warning(sprintf("%s %s: rule %s (%s), %s", report$series_id[i], report$source[i],
                              report$rule[i], report$label[i], report$verdict[i]))
  }
  invisible()
}

# Every error is caught here and mapped to exit 3 (nothing written); the message
# is printed, never swallowed.
fc_main <- function(fetch_fn = fc_fetch_all, paths = fc_paths(),
                    accept = fc_parse_accept(Sys.getenv("ACCEPT_REVISION")),
                    run_id = Sys.getenv("GITHUB_RUN_ID", unset = "local"),
                    write_parquet = arrow::write_parquet, now = Sys.time()) {
  run_started_at <- format(now, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  r <- tryCatch({
    cli_h1("Commodity Data Fetch")
    fm_read_tolerance(paths$tolerance, FC_DATASET)   # fail before any network call
    fresh <- fetch_fn()
    fc_refresh(fresh, paths = paths, accept = accept,
               run_id = if (nzchar(run_id)) run_id else "local",
               run_started_at = run_started_at, write_parquet = write_parquet)
  }, error = function(e) {
    message("INDETERMINATE: ", conditionMessage(e))
    list(status = 3L)
  })
  r$status
}

if (sys.nframe() == 0L) {
  quit(save = "no", status = fc_main())
}
