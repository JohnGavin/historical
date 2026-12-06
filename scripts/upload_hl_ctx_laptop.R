#!/usr/bin/env Rscript
# One-off: upload the laptop poller's 5-minute rows and raw replies to Hugging Face,
# beside the Cloudflare Worker's files (#1088, #1113)
#
# WHY
#   The laptop poller (scripts/poll_hyperliquid_ctx.R) has been a second collector since
#   2026-11-22. Its rows exist only on the laptop. The Worker (`cf-1`) misses 1-9% of
#   slots a day (#1113), and a slot that was missed cannot be fetched later, so the
#   laptop's rows are the only copy of those slots. This script publishes them.
#
# WHAT IT WRITES (a second collector's files, never the Worker's)
#   hyperliquid/perp_ctx_5m/date=<d>/laptop-1.parquet      the laptop's rows for that UTC
#                                                          day, schema identical to the
#                                                          cf-1 files, `collector` =
#                                                          laptop-1, `fetched_at` kept
#   hyperliquid/raw/ctx_poll/date=<d>/laptop-1.jsonl.gz    one raw document per poll, one
#                                                          per line, in the layout of the
#                                                          cf-1 raw files: {"collector",
#                                                          "slot","replies":[...]}. The
#                                                          laptop recorded no HTTP status,
#                                                          so replies carry none.
#   Nothing under a `cf-1` name is ever staged or uploaded: the script refuses (exit 1).
#   The Worker's files are only READ, for the per-day report.
#
# MODES
#   default (dry-run)  stage the files and print the per-day report. No upload; no token.
#   --apply            upload, ONE commit per UTC day through scripts/hf_upload_commit.sh
#                      (which reads every file back and compares it with the local copy).
#
# SAFETY
#   * Existence is decided from the day-folder listing (hf_list), never from a download
#     attempt: only HTTP 404 means "absent"; any other listing or download error is
#     exit 3 and nothing is published.
#   * A day whose laptop-1 file already exists with identical content is skipped. One
#     whose content DIFFERS stops the whole run (exit 1) before any upload: an existing
#     file is never overwritten.
#   * A closed day whose raw run files are missing is NOT uploaded (an empty raw file would
#     block the corrected re-run through the never-overwrite rule): it is skipped and named,
#     the other days still upload, and the run exits 3 (#1121).
#   * Only closed UTC days are published; today's file is still being written.
#   * Checkpoint and resume: every day is its own commit, and what is already on the hub
#     is the checkpoint, so a re-run skips finished days. The run takes a few minutes
#     (about 110 MB over 9 days); it is safe to interrupt and run again.
#   * Readers: the HF reader in R/plan_hl_cost_of_beta.R stays cf-1-only. The local
#     hl_ctx_read() already prefers cf-1, then laptop-1. A reader that merges both must
#     dedupe by (dex, coin, slot).
#
# REPORT per day: laptop slots, cf-1 slots, and slots only the laptop has (the #1113 input).
#
# Usage:
#   Rscript scripts/upload_hl_ctx_laptop.R [--dist-dir=data/dist] [--raw-dir=data/raw/hyperliquid]
#            [--stage-dir=<folder>] [--apply]
#   --apply needs HF_TOKEN (never printed) and HD_HF_REPO_VISIBILITY=public in the environment.
#
# Exit status: 0 PASS | 1 FAIL (refused cf-1 path, existing laptop-1 file differs, invalid
#   local data, upload or read-back failed) | 2 usage | 3 INDETERMINATE (Hugging Face
#   could not be listed or read, no token, upload tool absent). 1 outranks 3. 3 is never 0.

suppressPackageStartupMessages({
  library(dplyr)
  library(arrow)
  library(cli)
})

.lap_find <- function(name) {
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
    cli::cli_abort(c("x" = "Cannot locate {.file scripts/{name}}"))
  }
  hit[1]
}
source(.lap_find("drain_hl_ctx_kv.R"))

HL_LAP_COLLECTOR <- "laptop-1"
HL_LAP_PROTECTED <- "cf-1"       # the Worker's files: never staged, never uploaded
# The cf-1 files' column types (checked 2026-11-30): a laptop file must match exactly.
HL_LAP_SCHEMA <- c(dex = "string", coin = "string", fetched_at = "timestamp[us, tz=UTC]",
                   slot = "timestamp[us, tz=UTC]", collector = "string",
                   server_time = "timestamp[us, tz=UTC]", mid_px = "double",
                   oracle_px = "double", mark_px = "double", impact_bid_px = "double",
                   impact_ask_px = "double", premium = "double", funding = "double",
                   open_interest = "double", day_ntl_vlm = "double", is_delisted = "bool")

.lap_abort <- function(msg, class) cli::cli_abort(c("x" = msg), class = class)

# ── Path policy ─────────────────────────────────────────────────────
# The two repo paths a day may stage. The only file names allowed are laptop-1's.
hl_lap_rel <- function(kind, day, collector = HL_LAP_COLLECTOR) {
  hl_drain_hf_path(kind, day, collector)
}

# Aborts (class hl_lap_refused) if any path names cf-1, or is not one of the two shapes.
hl_lap_assert_paths <- function(paths) {
  hit <- paths[grepl(HL_LAP_PROTECTED, paths, fixed = TRUE)]
  if (length(hit) > 0L) {
    .lap_abort(sprintf("REFUSED: %d path(s) name the Worker's files (%s); this script never writes them",
                       length(hit), HL_LAP_PROTECTED), "hl_lap_refused")
  }
  ok <- grepl(paste0("^hyperliquid/(perp_ctx_5m/date=[0-9]{4}-[0-9]{2}-[0-9]{2}/", HL_LAP_COLLECTOR,
                     "\\.parquet|raw/ctx_poll/date=[0-9]{4}-[0-9]{2}-[0-9]{2}/", HL_LAP_COLLECTOR,
                     "\\.jsonl\\.gz)$"), paths)
  if (any(!ok)) {
    .lap_abort(sprintf("REFUSED: %d path(s) are not a %s file of the two layouts", sum(!ok), HL_LAP_COLLECTOR),
               "hl_lap_refused")
  }
  invisible(paths)
}

# ── Hugging Face, read only ─────────────────────────────────────────
# Wraps a client call so ANY failure is INDETERMINATE (class hl_lap_indeterminate).
.lap_remote <- function(expr_fn, what) {
  tryCatch(expr_fn(), error = function(e) {
    cli::cli_abort(c("x" = "{what}: {conditionMessage(e)}"), class = "hl_lap_indeterminate")
  })
}

# Is `rel` in the listing of its own day folder? Only a 404 means an empty folder (the
# client returns character() for it); any other status aborts inside the client.
hl_lap_exists <- function(client, rel) {
  listing <- .lap_remote(function() client$hf_list(dirname(rel)), paste("listing", dirname(rel)))
  rel %in% listing
}

hl_lap_download <- function(client, rel, dest) {
  .lap_remote(function() client$hf_download(rel, dest), paste("download", rel))
  dest
}

# Distinct 5-minute slots (numeric seconds) of a parquet file.
.lap_slots <- function(path) {
  s <- arrow::read_parquet(path, col_select = "slot")$slot
  sort(unique(as.numeric(s)))
}

# ── Local files -> staged files ─────────────────────────────────────
hl_lap_local_days <- function(dist_dir) {
  dirs <- list.files(file.path(dist_dir, HL_CTX_DIR), pattern = "^date=[0-9]{4}-[0-9]{2}-[0-9]{2}$")
  days <- sub("^date=", "", dirs)
  days[file.exists(file.path(dist_dir, HL_CTX_DIR, paste0("date=", days), paste0(HL_LAP_COLLECTOR, ".parquet")))]
}

# Validates one local daily file. Aborts (class hl_lap_invalid) if it is not what is
# promised: the cf-1 schema, one collector, only rows fetched on that UTC day.
hl_lap_check_parquet <- function(path, day, collector = HL_LAP_COLLECTOR) {
  tab <- arrow::read_parquet(path, as_data_frame = FALSE)
  types <- vapply(tab$schema$fields, function(f) f$type$ToString(), character(1))
  names(types) <- vapply(tab$schema$fields, function(f) f$name, character(1))
  if (!identical(types, HL_LAP_SCHEMA)) {
    .lap_abort(sprintf("%s: columns or types differ from the cf-1 files", day), "hl_lap_invalid")
  }
  df <- as.data.frame(tab)
  if (nrow(df) == 0L) .lap_abort(sprintf("%s: the file has no rows", day), "hl_lap_invalid")
  if (!all(df$collector == collector)) {
    .lap_abort(sprintf("%s: rows carry a collector other than %s", day, collector), "hl_lap_invalid")
  }
  if (!all(format(df$fetched_at, "%Y-%m-%d", tz = "UTC") == day)) {
    .lap_abort(sprintf("%s: rows fetched on another UTC day", day), "hl_lap_invalid")
  }
  invisible(nrow(df))
}

# One local run file -> one JSON line in the cf-1 raw layout, plus its slot id.
# The laptop's file is {"collector":"laptop-1","replies":[...]}; the slot is the first
# reply's fetched_at floored to 5 minutes. Newlines (only ever between JSON tokens) become spaces.
hl_lap_raw_line <- function(path, collector = HL_LAP_COLLECTOR) {
  txt <- hl_ctx_raw_text(path)
  flat <- trimws(gsub("[\r\n]+", " ", txt))
  head <- sprintf('{"collector":%s,', .ctx_json_str(collector))
  if (!startsWith(flat, head) || !isTRUE(jsonlite::validate(flat))) {
    .lap_abort(sprintf("%s: not a run file of collector %s", basename(path), collector), "hl_lap_invalid")
  }
  doc <- jsonlite::fromJSON(flat, simplifyVector = FALSE)
  us <- if (length(doc$replies) > 0L) doc$replies[[1]]$fetched_at_us else NULL
  if (!is.character(us) || !grepl("^[0-9]{12,}$", us)) {
    .lap_abort(sprintf("%s: no reply with a fetched_at", basename(path)), "hl_lap_invalid")
  }
  slot <- hl_ctx_slot(as.POSIXct(as.numeric(us) / 1e6, origin = "1970-01-01", tz = "UTC"))
  iso <- format(slot, "%Y-%m-%dT%H:%M:00.000Z", tz = "UTC")
  line <- paste0(head, '"slot":"', iso, '",', substring(flat, nchar(head) + 1L))
  list(line = line, slot_id = hl_drain_iso_slot_id(iso))
}

# All of a day's run files -> lines in slot order. Aborts on one unreadable file.
hl_lap_raw_day <- function(day, raw_dir, collector = HL_LAP_COLLECTOR) {
  files <- sort(list.files(file.path(raw_dir, HL_CTX_RAW_SUBDIR, day),
                           pattern = paste0("^", hl_ctx_collector_tag(collector), "_[0-9]{6}(_[0-9]+)?\\.json\\.gz$"),
                           full.names = TRUE))
  docs <- lapply(files, function(f) {
    tryCatch(hl_lap_raw_line(f, collector), error = function(e) {
      if (inherits(e, "hl_lap_invalid")) stop(e)
      .lap_abort(sprintf("%s: %s", basename(f), conditionMessage(e)), "hl_lap_invalid")
    })
  })
  lines <- vapply(docs, function(d) d$line, character(1))
  ids <- vapply(docs, function(d) d$slot_id, character(1))
  wrong <- substr(ids, 1L, 10L) != day
  if (any(wrong)) .lap_abort(sprintf("%s: %d run file(s) start on another UTC day", day, sum(wrong)), "hl_lap_invalid")
  ord <- order(ids, seq_along(ids), method = "radix")
  list(lines = lines[ord], n = length(lines))
}

# A day with no raw run file must never be uploaded: the never-overwrite rule would then
# block the corrected re-run for ever (#1121). Aborts (class hl_lap_missing_raw).
hl_lap_assert_raw_present <- function(raw, day) {
  if (raw$n == 0L) {
    .lap_abort(sprintf("%s: no raw run files; the day was skipped (not uploaded)", day), "hl_lap_missing_raw")
  }
  invisible(raw)
}

# ── Same content? ───────────────────────────────────────────────────
.lap_same_parquet <- function(a, b) {
  x <- as.data.frame(arrow::read_parquet(a))
  y <- as.data.frame(arrow::read_parquet(b))
  key <- function(d) d[do.call(order, unname(as.list(d[HL_CTX_KEYS]))), , drop = FALSE] |> `rownames<-`(NULL)
  isTRUE(all.equal(key(x), key(y), check.attributes = FALSE, tolerance = 0))
}
.lap_same_lines <- function(a, b) identical(hl_drain_read_lines(a), hl_drain_read_lines(b))

# ── Upload (one commit per day; hf_upload_commit.sh reads every file back) ─
hl_lap_upload <- function(dir, msg) {
  script <- .lap_find("hf_upload_commit.sh")
  st <- suppressWarnings(system2("bash", c(shQuote(script), shQuote(dir), shQuote(msg))))
  as.integer(st)
}

# ── The run ─────────────────────────────────────────────────────────
# Returns list(status, days (data.frame), uploaded (days), messages).
#   today: function returning the current UTC date (a day is closed when it is before it).
hl_lap_run <- function(client, dist_dir, raw_dir, stage_dir, apply = FALSE,
                       uploader = hl_lap_upload, today = function() as.Date(format(Sys.time(), tz = "UTC")),
                       work_dir = tempfile("hl_lap_"), collector = HL_LAP_COLLECTOR) {
  days_all <- hl_lap_local_days(dist_dir)
  if (length(days_all) == 0L) {
    .lap_abort("no local laptop-1 daily files found", "hl_lap_usage")
  }
  dir.create(stage_dir, recursive = TRUE, showWarnings = FALSE)
  open <- days_all[as.Date(days_all) >= today()]
  days <- setdiff(days_all, open)

  rows <- list()
  invalid <- character()
  undecided <- character()
  differs <- character()
  missing_raw <- character()
  for (d in days) {
    stage_day <- file.path(stage_dir, d)
    unlink(stage_day, recursive = TRUE)
    rel_p <- hl_lap_rel("parquet", d, collector)
    rel_r <- hl_lap_rel("raw", d, collector)
    hl_lap_assert_paths(c(rel_p, rel_r))                 # before anything is read or written
    row <- data.frame(day = d, laptop_slots = NA_integer_, cf1_slots = NA_integer_,
                      laptop_only = NA_integer_, raw_docs = NA_integer_,
                      parquet = "", raw = "", stringsAsFactors = FALSE)
    res <- tryCatch({
      src_p <- file.path(dist_dir, HL_CTX_DIR, paste0("date=", d), paste0(hl_ctx_collector_tag(collector), ".parquet"))
      hl_lap_check_parquet(src_p, d, collector)
      lap_slots <- .lap_slots(src_p)
      raw <- hl_lap_raw_day(d, raw_dir, collector)
      hl_lap_assert_raw_present(raw, d)
      row$laptop_slots <- length(lap_slots)
      row$raw_docs <- raw$n

      # What the hub holds. Existence from the listing of the day folder (404 = absent).
      p_exists <- hl_lap_exists(client, rel_p)
      r_exists <- hl_lap_exists(client, rel_r)
      cf_rel <- hl_drain_hf_path("parquet", d, HL_LAP_PROTECTED)
      cf_slots <- if (hl_lap_exists(client, cf_rel)) {
        .lap_slots(hl_lap_download(client, cf_rel, file.path(work_dir, "cf", cf_rel)))
      } else numeric()
      row$cf1_slots <- length(cf_slots)
      row$laptop_only <- length(setdiff(lap_slots, cf_slots))

      stage_p <- file.path(stage_day, rel_p)
      stage_r <- file.path(stage_day, rel_r)
      dir.create(dirname(stage_p), recursive = TRUE, showWarnings = FALSE)
      stopifnot(file.copy(src_p, stage_p))
      hl_drain_write_lines(raw$lines, stage_r)

      decide <- function(exists, rel, staged, same) {
        if (!exists) return("upload")
        remote <- hl_lap_download(client, rel, file.path(work_dir, "laptop", rel))
        if (same(remote, staged)) "identical" else "DIFFERS"
      }
      row$parquet <- decide(p_exists, rel_p, stage_p, .lap_same_parquet)
      row$raw <- decide(r_exists, rel_r, stage_r, .lap_same_lines)
      # Stage only what is to be uploaded.
      if (row$parquet != "upload") unlink(stage_p)
      if (row$raw != "upload") unlink(stage_r)
      NULL
    }, hl_lap_invalid = function(e) e, hl_lap_indeterminate = function(e) e,
       hl_lap_missing_raw = function(e) e)
    if (inherits(res, "hl_lap_missing_raw")) {
      missing_raw <- c(missing_raw, conditionMessage(res))
      row$parquet <- row$raw <- "SKIPPED (no raw)"
    } else if (inherits(res, "hl_lap_invalid")) {
      invalid <- c(invalid, conditionMessage(res))
      row$parquet <- row$raw <- "INVALID"
    } else if (inherits(res, "hl_lap_indeterminate")) {
      undecided <- c(undecided, conditionMessage(res))
      row$parquet <- row$raw <- "UNDECIDED"
    }
    if (any(c(row$parquet, row$raw) == "DIFFERS")) differs <- c(differs, d)
    rows[[d]] <- row
  }
  tbl <- bind_rows(rows)
  for (d in open) {
    tbl <- bind_rows(tbl, data.frame(day = d, parquet = "open day", raw = "open day", stringsAsFactors = FALSE))
  }
  tbl <- tbl[order(tbl$day), , drop = FALSE]

  status <- if (length(invalid) > 0L || length(differs) > 0L) 1L else if (length(undecided) > 0L) 3L else 0L
  # Days skipped for missing raw input do not block the other days, but the run is never a PASS.
  can_upload <- status == 0L
  if (status == 0L && length(missing_raw) > 0L) status <- 3L
  msgs <- c(invalid, undecided, missing_raw,
            if (length(differs) > 0L) sprintf("an existing %s file differs from the local one (%s): nothing was published",
                                              collector, paste(differs, collapse = ", ")))
  uploaded <- character()
  if (isTRUE(apply) && can_upload) {
    for (d in days) {
      stage_day <- file.path(stage_dir, d)
      staged <- list.files(stage_day, recursive = TRUE)
      if (length(staged) == 0L) next                   # finished on an earlier run
      hl_lap_assert_paths(staged)                       # once more, on what will really be sent
      code <- uploader(stage_day, sprintf("data: hyperliquid 5-minute snapshots of the laptop collector, %s (#1088)", d))
      if (!identical(code, 0L)) {
        status <- if (identical(code, 3L)) 3L else 1L
        msgs <- c(msgs, sprintf("%s: upload exit status %s; later days not attempted", d, code))
        break
      }
      uploaded <- c(uploaded, d)
    }
  }
  list(status = status, days = tbl, uploaded = uploaded, messages = msgs)
}

# ── Command line ────────────────────────────────────────────────────
.lap_main <- function(args = commandArgs(trailingOnly = TRUE), client = NULL, uploader = hl_lap_upload,
                      env = Sys.getenv) {
  known <- c("dist-dir", "raw-dir", "stage-dir")
  bad <- args[!(grepl(paste0("^--(", paste(known, collapse = "|"), ")=.+$"), args) | args == "--apply")]
  if (length(bad) > 0L) {
    message("usage: upload_hl_ctx_laptop.R [--dist-dir=D] [--raw-dir=D] [--stage-dir=D] [--apply]\n",
            "unknown or malformed argument(s): ", paste(bad, collapse = " "))
    return(2L)
  }
  opt <- function(name, default) {
    hit <- grep(paste0("^--", name, "="), args, value = TRUE)
    if (length(hit) == 0L) default else sub(paste0("^--", name, "="), "", hit[1])
  }
  apply <- "--apply" %in% args
  if (apply && !nzchar(env("HF_TOKEN", unset = ""))) {
    message("INDETERMINATE: --apply needs HF_TOKEN in the environment; nothing was done")
    return(3L)
  }
  if (is.null(client)) client <- hl_drain_hf_client()
  res <- tryCatch(
    hl_lap_run(client, opt("dist-dir", "data/dist"), opt("raw-dir", "data/raw/hyperliquid"),
               opt("stage-dir", tempfile("hl_lap_stage_")), apply = apply, uploader = uploader),
    hl_lap_usage = function(e) { message("usage: ", conditionMessage(e)); 2L },
    hl_lap_refused = function(e) { message(conditionMessage(e)); 1L },
    error = function(e) { message("INDETERMINATE: ", conditionMessage(e)); 3L })
  if (is.integer(res)) return(res)
  print(res$days, row.names = FALSE)
  closed <- res$days[!is.na(res$days$laptop_slots), , drop = FALSE]
  cli::cli_alert_info("slots only the laptop has, over {nrow(closed)} closed day{?s}: {sum(closed$laptop_only, na.rm = TRUE)}")
  if (length(res$messages) > 0L) message(paste(res$messages, collapse = "\n"))
  if (apply) {
    cli::cli_alert_info("uploaded {length(res$uploaded)} day{?s}")
  } else if (res$status == 0L) {
    cli::cli_alert_info("dry-run: nothing uploaded; re-run with --apply to publish")
  }
  res$status
}

if (sys.nframe() == 0L) {
  quit(save = "no", status = .lap_main())
}
