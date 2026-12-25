#!/usr/bin/env Rscript
# Weekly refresh of the published kalshi_events.parquet on Hugging Face (#1215, Step 1)
#
# WHAT THIS IS
#   Kalshi lists a ladder of "above X" markets for each scheduled US release: the Fed rate
#   decision (KXFED), CPI (KXCPI), the unemployment rate in the jobs report (KXU3) and GDP
#   (KXGDP). This script turns every SETTLED event of those four series into ONE derived row
#   (distribution mean and standard deviation s, quality columns, usable flag, settled value,
#   calibration sums) using the tested parser and builder in packages/historicaldata/R/kalshi.R.
#   Raw prices are read, used and dropped: only the derived row is written or published
#   (owner decision, #1215). This replaces the old weekly snapshot scripts/fetch_kalshi.R, which
#   overwrote data/raw/kalshi_fomc.parquet and kept no history.
#
#   download   kalshi_events.parquet from the public dataset into --out. HTTP 404 is "no file
#              yet": exit 3 unless --allow-missing is given (the first run only), so a
#              transient miss can never restart the table from nothing.
#   fetch      list the settled events of the four series, keep those not in the published
#              file (events settle once and are final, so a published row is never fetched
#              again or changed: the table is append-only), build one row for each new event
#              (about 10 strikes x 2 calls) and write --out. An event that fails three times is
#              SKIPPED and named; the others are still written. An event or market ticker outside
#              the allowed prefixes stops the run before anything is written.
#   guard      --old=published --new=merged: no event lost, no fewer rows (also per series),
#              no old row changed in a field the analysis uses, no duplicate event, and the
#              same columns and types. Any violation = exit 1 and nothing is published.
#   report     the gate, calibration and power report for a file (what Step 1 ends with).
#   run        download-free local run: fetch, guard, report. With --upload it then publishes
#              through scripts/hf_upload_commit.sh; without it nothing leaves this machine.
#
# Usage (every path is given, none is guessed):
#   Rscript scripts/kalshi_events.R download --out=FILE [--allow-missing]
#   Rscript scripts/kalshi_events.R fetch    --published=FILE|none --out=FILE [--max-events=N]
#   Rscript scripts/kalshi_events.R guard    --old=FILE --new=FILE
#   Rscript scripts/kalshi_events.R report   --events=FILE
#   Rscript scripts/kalshi_events.R run      --published=FILE|none --out=FILE [--max-events=N] [--upload]
#
# Exit status: 0 PASS | 1 FAIL (guard violation, or the upload failed) | 2 usage |
#   3 INDETERMINATE (cannot download or read a file, an event was skipped, an unknown ticker, or
#   nothing could be fetched). 1 outranks 3. 3 is never 0.
#   `fetch` writes --out only when it holds a new event.

suppressPackageStartupMessages({
  library(dplyr)
  library(arrow)
  library(cli)
})

`%||%` <- function(x, y) if (is.null(x)) y else x

KE_HF_FILE <- "kalshi_events.parquet"
KE_HF_REPO <- "JohnGavin/finance-data"
KE_MAX_ATTEMPTS <- 3L          # tries per event before it is skipped for this run
# Fields of a published row that must never change once written (the analysis reads them).
KE_FROZEN <- c("series", "type", "release_time", "release_date", "snapshot_time", "mean", "s",
               "s_5_95", "usable", "settled_value")
KE_REQUIRED <- c("series", "type", "event_ticker", "release_time", "release_date", "usable", "s")

.ke_root <- function() {
  from_file <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  if (length(from_file) > 0L) {
    return(normalizePath(file.path(dirname(sub("^--file=", "", from_file[1])), ".."), mustWork = FALSE))
  }
  if (requireNamespace("here", quietly = TRUE)) return(here::here())
  getwd()
}

# The package that holds the parsers; loaded on first use so that sourcing this file stays cheap.
.ke_pkg <- function() {
  if (!"historicaldata" %in% loadedNamespaces()) {
    pkgload::load_all(file.path(.ke_root(), "packages", "historicaldata"), quiet = TRUE)
  }
  invisible(TRUE)
}

# ── Read / write ────────────────────────────────────────────────────
# list(df, schema). Aborts (class ke_bad_table) when the file is unreadable or lacks a column.
ke_read <- function(path) {
  tbl <- tryCatch(arrow::read_parquet(path, as_data_frame = FALSE), error = function(e) {
    cli::cli_abort(c("x" = "{.file {path}} cannot be read", "i" = conditionMessage(e)), class = "ke_bad_table")
  })
  df <- as.data.frame(tbl)
  miss <- setdiff(KE_REQUIRED, names(df))
  if (length(miss) > 0L) {
    cli::cli_abort(c("x" = "{.file {path}} lacks column{?s} {.field {miss}}"), class = "ke_bad_table")
  }
  list(df = df, schema = tbl$schema)
}

.ke_schema_sig <- function(schema) {
  paste(vapply(schema$fields, function(f) paste0(f$name, ":", f$type$ToString()), ""), collapse = ", ")
}

# Cast the columns of `new` to the types of `like` (same names required). A lossy cast aborts.
ke_cast_like <- function(new, like) {
  if (!setequal(names(new), names(like))) {
    cli::cli_abort(c("x" = "The new rows and the published table have different columns",
                     "i" = "only in new: {.field {setdiff(names(new), names(like))}}",
                     "i" = "only in published: {.field {setdiff(names(like), names(new))}}"),
                   class = "ke_bad_table")
  }
  out <- new[names(like)]
  for (nm in names(like)) out[[nm]] <- vctrs::vec_cast(out[[nm]], like[[nm]])
  out
}

# ── Merge (append-only) ─────────────────────────────────────────────
# `pub` published rows, `new` freshly built rows. A published event is never replaced.
ke_merge <- function(pub, new) {
  dup <- intersect(pub$event_ticker, new$event_ticker)
  new <- new[!new$event_ticker %in% dup, , drop = FALSE]
  if (nrow(new) == 0L) return(list(table = pub, n_new = 0L))
  out <- dplyr::bind_rows(pub, ke_cast_like(new, pub))
  out <- out[order(out$release_time, out$event_ticker), , drop = FALSE]
  rownames(out) <- NULL
  list(table = out, n_new = nrow(new))
}

# ── Guard ───────────────────────────────────────────────────────────
# list(status 0|1|3, why). 3 when the old table is empty (nothing was compared).
ke_guard <- function(old, new) {
  if (nrow(old) == 0L) return(list(status = 3L, why = "the published table has no rows: nothing to compare"))
  why <- character()
  if (anyDuplicated(new$event_ticker) > 0L) {
    why <- c(why, sprintf("%d duplicate event(s) in the new table", sum(duplicated(new$event_ticker))))
  }
  lost <- setdiff(old$event_ticker, new$event_ticker)
  if (length(lost) > 0L) why <- c(why, sprintf("%d event(s) lost: %s", length(lost), paste(utils::head(lost, 5), collapse = ", ")))
  if (nrow(new) < nrow(old)) why <- c(why, sprintf("rows fell from %d to %d", nrow(old), nrow(new)))
  for (sr in sort(unique(old$series))) {
    a <- sum(old$series == sr)
    b <- sum(new$series == sr)
    if (b < a) why <- c(why, sprintf("series %s fell from %d to %d rows", sr, a, b))
  }
  both <- intersect(old$event_ticker, new$event_ticker)
  o <- old[match(both, old$event_ticker), , drop = FALSE]
  n <- new[match(both, new$event_ticker), , drop = FALSE]
  for (col in intersect(KE_FROZEN, names(old))) {
    if (!col %in% names(new)) next
    same <- (is.na(o[[col]]) & is.na(n[[col]])) | (!is.na(o[[col]]) & !is.na(n[[col]]) & o[[col]] == n[[col]])
    if (!all(same)) why <- c(why, sprintf("%d published row(s) changed in %s", sum(!same), col))
  }
  list(status = if (length(why) > 0L) 1L else 0L, why = paste(why, collapse = "; "))
}

ke_guard_files <- function(old_path, new_path) {
  old <- tryCatch(ke_read(old_path), error = function(e) e)
  if (inherits(old, "error")) return(list(status = 3L, why = conditionMessage(old)))
  new <- tryCatch(ke_read(new_path), error = function(e) e)
  if (inherits(new, "error")) return(list(status = 3L, why = conditionMessage(new)))
  res <- ke_guard(old$df, new$df)
  if (res$status == 3L) return(res)
  a <- .ke_schema_sig(old$schema)
  b <- .ke_schema_sig(new$schema)
  if (!identical(a, b)) {
    res$status <- 1L
    res$why <- paste(c(res$why[nzchar(res$why)], sprintf("the columns or types changed: published (%s) vs new (%s)", a, b)),
                     collapse = "; ")
  }
  res
}

# ── Fetch ───────────────────────────────────────────────────────────
ke_build_retry <- function(build_fn, series, event_ticker, attempts = KE_MAX_ATTEMPTS, sleep_fn = Sys.sleep) {
  err <- NULL
  for (i in seq_len(attempts)) {
    got <- tryCatch(build_fn(series, event_ticker), error = function(e) e)
    if (!inherits(got, "error")) return(list(ok = TRUE, row = got, error = NULL))
    err <- conditionMessage(got)
    if (i < attempts) sleep_fn(10 * i)
  }
  list(ok = FALSE, row = NULL, error = err)
}

# published_path: a parquet file or "none". events_fn(series) -> tibble(series, event_ticker);
# build_fn(series, event_ticker) -> one row. Both are test seams (the real ones are the package's).
# Returns list(status, failed, n_new, n_listed, wrote, why, table).
ke_run <- function(published_path, out_path, events_fn = NULL, build_fn = NULL, sleep_fn = Sys.sleep,
                   max_events = Inf, progress = TRUE) {
  res <- function(status, why = "", failed = character(), n_new = 0L, n_listed = integer(), wrote = FALSE,
                  table = NULL) {
    list(status = status, failed = failed, n_new = n_new, n_listed = n_listed, wrote = wrote, why = why,
         table = table)
  }
  if (is.null(events_fn) || is.null(build_fn)) {
    .ke_pkg()
    events_fn <- events_fn %||% function(series) hd_kalshi_fetch_events(series)
    build_fn <- build_fn %||% function(series, event_ticker) hd_kalshi_build_event(series, event_ticker)
  }
  pub <- NULL
  if (!identical(published_path, "none")) {
    got <- tryCatch(ke_read(published_path), error = function(e) e)
    if (inherits(got, "error")) return(res(3L, conditionMessage(got)))
    pub <- got
  }
  series <- c("KXFED", "KXCPI", "KXU3", "KXGDP")
  listed <- tryCatch(lapply(series, events_fn), error = function(e) e)
  if (inherits(listed, "error")) {
    return(res(3L, paste0("the event list could not be built, nothing written: ", conditionMessage(listed))))
  }
  listed <- dplyr::bind_rows(listed)
  n_listed <- table(factor(listed$series, levels = series))
  todo <- listed[!listed$event_ticker %in% (if (is.null(pub)) character() else pub$df$event_ticker), , drop = FALSE]
  if (nrow(todo) > max_events) todo <- todo[seq_len(max_events), , drop = FALSE]
  if (progress) cli::cli_alert_info("{nrow(listed)} settled event{?s} listed; {nrow(todo)} to fetch")

  rows <- list()
  failed <- character()
  for (i in seq_len(nrow(todo))) {
    got <- ke_build_retry(build_fn, todo$series[i], todo$event_ticker[i], sleep_fn = sleep_fn)
    if (got$ok) {
      rows[[length(rows) + 1L]] <- got$row
    } else {
      failed <- c(failed, todo$event_ticker[i])
      cli::cli_alert_danger("{todo$event_ticker[i]}: SKIPPED after {KE_MAX_ATTEMPTS} tries ({got$error})")
    }
    if (progress && i %% 10L == 0L) cli::cli_alert_info("{i}/{nrow(todo)} events built")
  }
  if (nrow(todo) > 0L && length(rows) == 0L) {
    return(res(3L, "no event could be built: nothing to publish", failed = failed, n_listed = n_listed))
  }
  new <- if (length(rows) > 0L) dplyr::bind_rows(rows) else NULL
  if (is.null(pub)) {
    if (is.null(new)) return(res(3L, "no events listed and no published table: nothing to write", n_listed = n_listed))
    merged <- list(table = new[order(new$release_time, new$event_ticker), , drop = FALSE], n_new = nrow(new))
  } else {
    merged <- if (is.null(new)) list(table = pub$df, n_new = 0L) else ke_merge(pub$df, new)
  }
  wrote <- FALSE
  if (merged$n_new > 0L) {
    dir.create(dirname(out_path), recursive = TRUE, showWarnings = FALSE)
    done <- tryCatch({ arrow::write_parquet(merged$table, out_path, compression = "zstd"); NULL },
                     error = function(e) e)
    if (inherits(done, "error")) {
      if (file.exists(out_path)) unlink(out_path)
      return(res(3L, paste0("cannot write ", out_path, ": ", conditionMessage(done)), failed = failed,
                 n_new = merged$n_new, n_listed = n_listed))
    }
    wrote <- TRUE
  }
  why <- character()
  if (length(failed) > 0L) why <- c(why, sprintf("SKIPPED %d event(s): %s", length(failed), paste(failed, collapse = ", ")))
  if (merged$n_new == 0L && length(why) == 0L) why <- "nothing new: every settled event is already published"
  res(if (length(failed) > 0L) 3L else 0L, paste(why, collapse = "; "), failed = failed, n_new = merged$n_new,
      n_listed = n_listed, wrote = wrote, table = merged$table)
}

# ── Report ──────────────────────────────────────────────────────────
ke_report <- function(df) {
  .ke_pkg()
  ev <- tibble::as_tibble(df)
  cat("\nEvents per series (all, then usable):\n")
  print(as.data.frame(ev |> dplyr::group_by(series, type) |>
                        dplyr::summarise(events = dplyr::n(), usable = sum(usable), .groups = "drop")), row.names = FALSE)
  unus <- ev[!ev$usable, , drop = FALSE]
  if (nrow(unus) > 0L) {
    reasons <- unlist(strsplit(unus$unusable_reason, "; ", fixed = TRUE))
    cat("\nWhy events are not usable (an event can have several reasons):\n")
    print(as.data.frame(sort(table(reasons), decreasing = TRUE), responseName = "events"), row.names = FALSE)
  }
  gate <- hd_kalshi_gate(ev)
  cat("\nGate on s (orig_pass: >= 20 distinct values at 0.01 and no value above 25%;",
      "pass = revised: no value above 25% and <= 25% of events with 8 priors tie the prior median):\n")
  print(as.data.frame(gate), row.names = FALSE)
  cat("\nCalibration at the snapshot (usable events; slope 1 = calibrated):\n")
  print(as.data.frame(hd_kalshi_calibration(ev)), row.names = FALSE)
  cat("\nPower restatement (minimum usable event days = 80):\n")
  print(as.data.frame(hd_kalshi_power(ev, gate)), row.names = FALSE)
  invisible(NULL)
}

# ── Download ────────────────────────────────────────────────────────
# list(status 0|3, why). 404 is "missing"; any other failure is INDETERMINATE.
ke_download <- function(out_path, allow_missing = FALSE, repo = KE_HF_REPO, base = "https://huggingface.co") {
  dir.create(dirname(out_path), recursive = TRUE, showWarnings = FALSE)
  url <- sprintf("%s/datasets/%s/resolve/main/%s", base, repo, KE_HF_FILE)
  part <- paste0(out_path, ".part")
  resp <- tryCatch(
    httr2::request(url) |> httr2::req_timeout(300) |>
      httr2::req_retry(max_tries = 4L, is_transient = function(r) httr2::resp_status(r) %in% c(429L, 500L, 502L, 503L, 504L)) |>
      httr2::req_error(is_error = function(r) FALSE) |>
      httr2::req_perform(path = part),
    error = function(e) e)
  if (inherits(resp, "error")) return(list(status = 3L, why = paste("download failed:", conditionMessage(resp))))
  st <- httr2::resp_status(resp)
  if (st == 404L) {
    unlink(part)
    if (allow_missing) return(list(status = 0L, why = "no published file yet (404), --allow-missing given"))
    return(list(status = 3L, why = paste0(KE_HF_FILE, " is not on the dataset (404); pass --allow-missing for the very first run only")))
  }
  if (st != 200L) {
    unlink(part)
    return(list(status = 3L, why = sprintf("download answered HTTP %d", st)))
  }
  file.rename(part, out_path)
  chk <- tryCatch(ke_read(out_path), error = function(e) e)
  if (inherits(chk, "error")) return(list(status = 3L, why = conditionMessage(chk)))
  list(status = 0L, why = sprintf("downloaded %s: %d rows, newest release %s", KE_HF_FILE, nrow(chk$df),
                                  format(max(chk$df$release_date, na.rm = TRUE))))
}

# ── Command line ────────────────────────────────────────────────────
.ke_usage <- paste0(
  "usage: kalshi_events.R download --out=FILE [--allow-missing] | fetch --published=FILE|none --out=FILE [--max-events=N] | ",
  "guard --old=FILE --new=FILE | report --events=FILE | run --published=FILE|none --out=FILE [--max-events=N] [--upload]")
.ke_spec <- list(
  download = list(value = "out", flag = "allow-missing"),
  fetch = list(value = c("published", "out"), opt = "max-events"),
  guard = list(value = c("old", "new")),
  report = list(value = "events"),
  run = list(value = c("published", "out"), opt = "max-events", flag = "upload")
)

.ke_parse <- function(cmd, opts) {
  spec <- .ke_spec[[cmd]]
  vals <- c(spec$value, spec$opt)
  is_val <- grepl(paste0("^--(", paste(vals, collapse = "|"), ")=.+$"), opts)
  is_flag <- if (length(spec$flag) > 0L) opts %in% paste0("--", spec$flag) else rep(FALSE, length(opts))
  bad <- opts[!is_val & !is_flag]
  get <- function(n) {
    hit <- grep(paste0("^--", n, "="), opts, value = TRUE)
    if (length(hit) == 0L) NA_character_ else sub(paste0("^--", n, "="), "", hit[1])
  }
  out <- stats::setNames(lapply(vals, get), vals)
  for (f in spec$flag) out[[f]] <- paste0("--", f) %in% opts
  list(args = out, bad = bad, missing = spec$value[vapply(spec$value, function(n) is.na(out[[n]]), logical(1))])
}

.ke_upload <- function(path) {
  stage <- file.path(dirname(path), "kalshi_stage")
  unlink(stage, recursive = TRUE)
  dir.create(stage, recursive = TRUE)
  file.copy(path, file.path(stage, KE_HF_FILE))
  Sys.setenv(HD_HF_REPO = KE_HF_REPO, HD_HF_REPO_VISIBILITY = "public", HD_HF_ALLOW_EXACT = KE_HF_FILE)
  system2("bash", c(file.path(.ke_root(), "scripts", "hf_upload_commit.sh"), stage,
                    shQuote(sprintf("data: kalshi release distributions %s (Refs #1215)", format(Sys.Date())))))
}

ke_main <- function(args = commandArgs(trailingOnly = TRUE), events_fn = NULL, build_fn = NULL,
                    sleep_fn = Sys.sleep, report_fn = ke_report, upload_fn = .ke_upload) {
  cmd <- if (length(args) > 0L) args[1] else ""
  if (!cmd %in% names(.ke_spec)) { message(.ke_usage); return(2L) }
  p <- .ke_parse(cmd, args[-1])
  if (length(p$bad) > 0L || length(p$missing) > 0L) {
    message(.ke_usage, "\nmissing or unknown argument(s)", if (length(p$bad) > 0L) paste(":", paste(p$bad, collapse = " ")))
    return(2L)
  }
  a <- p$args
  max_events <- if (!is.null(a[["max-events"]]) && !is.na(a[["max-events"]])) as.numeric(a[["max-events"]]) else Inf
  if (is.na(max_events) || max_events < 1) { message(.ke_usage, "\n--max-events must be a positive number"); return(2L) }

  if (cmd == "download") {
    r <- ke_download(a$out, allow_missing = a[["allow-missing"]])
    message(if (r$status == 3L) "INDETERMINATE: " else "", r$why)
    return(r$status)
  }
  if (cmd == "guard") {
    g <- ke_guard_files(a$old, a$new)
    if (g$status == 1L) message("FAIL: the new table loses history or changes its shape; nothing may be published (", g$why, ")")
    if (g$status == 3L) message("INDETERMINATE: ", g$why)
    return(g$status)
  }
  if (cmd == "report") {
    got <- tryCatch(ke_read(a$events), error = function(e) e)
    if (inherits(got, "error")) { message("INDETERMINATE: ", conditionMessage(got)); return(3L) }
    report_fn(got$df)
    return(0L)
  }
  # fetch, run
  r <- ke_run(a$published, a$out, events_fn = events_fn, build_fn = build_fn, sleep_fn = sleep_fn, max_events = max_events)
  cat(sprintf("settled events listed per series: %s\n", paste(names(r$n_listed), r$n_listed, sep = "=", collapse = ", ")))
  cat(sprintf("new events built: %d, file written: %s\n", r$n_new, r$wrote))
  if (nzchar(r$why)) message(if (r$status == 3L) "INDETERMINATE: " else "", r$why)
  if (cmd == "fetch") return(r$status)

  status <- r$status
  if (r$wrote) {
    if (!identical(a$published, "none")) {
      g <- ke_guard_files(a$published, a$out)
      if (g$status != 0L) {
        message(if (g$status == 1L) "FAIL: " else "INDETERMINATE: ", g$why)
        return(if (g$status == 1L) 1L else 3L)   # 1 outranks 3
      }
    }
    report_fn(r$table)
    if (a$upload) {
      if (status != 0L) {
        message("not uploading: the fetch did not finish cleanly (exit ", status, ")")
      } else {
        up <- upload_fn(a$out)
        if (up != 0L) status <- 1L
      }
    } else {
      cat("\nupload skipped (no --upload): nothing left this machine\n")
    }
  }
  status
}

if (sys.nframe() == 0L) {
  quit(save = "no", status = ke_main())
}
