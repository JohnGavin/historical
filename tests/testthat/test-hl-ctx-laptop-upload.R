testthat::local_edition(3)
source(here::here("scripts", "upload_hl_ctx_laptop.R"))

# The one-off upload of the laptop's 5-minute rows and raw replies (#1088, #1113).
# NO network: the Hugging Face client is a folder (helper-hl-ctx-drain.R's fake client)
# and the uploader is a stub that copies a staging folder into that folder.

.lt_text <- paste(readLines(here::here("tests", "testthat", "fixtures", "hyperliquid",
                                       "metaandassetctxs_xyz.json"), warn = FALSE), collapse = "\n")
.lt_mac <- jsonlite::fromJSON(.lt_text, simplifyVector = FALSE)
.lt_utc <- function(x) as.POSIXct(x, tz = "UTC")

# Laptop data for the given fetch times: a raw run file and the rows of each.
.lt_laptop <- function(times, dist, raw, collector = "laptop-1") {
  for (t in times) {
    at <- hl_ctx_us(.lt_utc(t))
    hl_ctx_write(hl_parse_ctx(.lt_mac, "xyz", at, collector), dist)
    hl_ctx_write_raw(list(list(dex = "xyz", fetched_at = at, ok = TRUE, text = .lt_text)), collector, raw)
  }
}
# The Worker's rows already on the (fake) hub.
.lt_cf1 <- function(times, remote) {
  for (t in times) {
    hl_ctx_write(hl_parse_ctx(.lt_mac, "xyz", hl_ctx_us(.lt_utc(t)), "cf-1"), file.path(remote, "hyperliquid"))
  }
}

# A uploader stub: records the folders and files it was handed, copies them to the hub.
.lt_uploader <- function(remote, code = 0L) {
  st <- new.env()
  st$dirs <- character()
  st$files <- character()
  f <- function(dir, msg) {
    st$dirs <- c(st$dirs, basename(dir))
    st$files <- c(st$files, list.files(dir, recursive = TRUE))
    if (identical(code, 0L)) file.copy(list.files(dir, full.names = TRUE), remote, recursive = TRUE)
    code
  }
  attr(f, "state") <- st
  f
}

.lt_world <- function(env = parent.frame()) {
  w <- list(dist = withr::local_tempdir(.local_envir = env), raw = withr::local_tempdir(.local_envir = env),
            remote = withr::local_tempdir(.local_envir = env), stage = withr::local_tempdir(.local_envir = env),
            work = withr::local_tempdir(.local_envir = env))
  # 11-22: three laptop slots, two of them also held by the Worker; 11-23: two, none held;
  # 11-24 is "today": still open.
  .lt_laptop(c("2026-11-22 12:00:03", "2026-11-22 12:05:04", "2026-11-22 12:10:02",
               "2026-11-23 12:00:03", "2026-11-23 12:05:04", "2026-11-24 12:00:03"), w$dist, w$raw)
  .lt_cf1(c("2026-11-22 12:00:01", "2026-11-22 12:05:01"), w$remote)
  w
}
.lt_run <- function(w, client = .hl_fake_client(list(), w$remote), uploader = .lt_uploader(w$remote),
                    apply = TRUE, ...) {
  suppressMessages(hl_lap_run(client, w$dist, w$raw, w$stage, apply = apply, uploader = uploader,
                              today = function() as.Date("2026-11-24"), work_dir = w$work, ...))
}

test_that("a dry run stages and reports per day, and uploads nothing", {
  w <- .lt_world()
  up <- .lt_uploader(w$remote)
  r <- .lt_run(w, uploader = up, apply = FALSE)
  expect_equal(r$status, 0L)
  expect_equal(r$days$day, c("2026-11-22", "2026-11-23", "2026-11-24"))
  expect_equal(r$days$laptop_slots, c(3L, 2L, NA))
  expect_equal(r$days$cf1_slots, c(2L, 0L, NA))
  expect_equal(r$days$laptop_only, c(1L, 2L, NA))
  expect_equal(r$days$raw_docs, c(3L, 2L, NA))
  expect_equal(r$days$parquet, c("upload", "upload", "open day"))
  expect_length(attr(up, "state")$dirs, 0L)
  expect_false(file.exists(file.path(w$remote, "hyperliquid", "raw")))
  expect_setequal(list.files(w$stage, recursive = TRUE), c(
    "2026-11-22/hyperliquid/perp_ctx_5m/date=2026-11-22/laptop-1.parquet",
    "2026-11-22/hyperliquid/raw/ctx_poll/date=2026-11-22/laptop-1.jsonl.gz",
    "2026-11-23/hyperliquid/perp_ctx_5m/date=2026-11-23/laptop-1.parquet",
    "2026-11-23/hyperliquid/raw/ctx_poll/date=2026-11-23/laptop-1.jsonl.gz"))
})

test_that("the staged parquet keeps the cf-1 schema, the collector label and fetched_at", {
  w <- .lt_world()
  .lt_run(w, apply = FALSE)
  p <- file.path(w$stage, "2026-11-22", "hyperliquid", "perp_ctx_5m", "date=2026-11-22", "laptop-1.parquet")
  expect_no_error(hl_lap_check_parquet(p, "2026-11-22"))
  x <- as.data.frame(arrow::read_parquet(p))
  expect_true(all(x$collector == "laptop-1"))
  local <- as.data.frame(arrow::read_parquet(file.path(w$dist, "perp_ctx_5m", "date=2026-11-22", "laptop-1.parquet")))
  expect_equal(x, local)
  expect_true(all(x$fetched_at != x$slot))                       # the true time, never snapped
})

test_that("the staged raw file is the cf-1 raw layout and replays to the same rows", {
  w <- .lt_world()
  .lt_run(w, apply = FALSE)
  rawf <- file.path(w$stage, "2026-11-22", "hyperliquid", "raw", "ctx_poll", "date=2026-11-22", "laptop-1.jsonl.gz")
  lines <- hl_drain_read_lines(rawf)
  expect_length(lines, 3L)
  expect_match(lines, '^\\{"collector":"laptop-1","slot":"2026-11-22T12:[0-9]{2}:00.000Z","replies":\\[')
  expect_equal(hl_drain_line_slot_ids(lines), c("2026-11-22/1200", "2026-11-22/1205", "2026-11-22/1210"))
  expect_true(all(vapply(lines, jsonlite::validate, logical(1))))
  out <- withr::local_tempdir()
  rp <- hl_ctx_replay_day_jsonl("2026-11-22", file.path(w$stage, "2026-11-22", "hyperliquid", "raw"), out)
  expect_equal(rp$n_rows, 9L)                                   # 3 slots x 3 markets
  back <- hl_ctx_read(out, one_collector_per_slot = FALSE)
  local <- hl_ctx_read(w$dist, one_collector_per_slot = FALSE)
  local <- local[format(local$fetched_at, "%Y-%m-%d", tz = "UTC") == "2026-11-22", ]
  expect_equal(back[HL_CTX_KEYS], local[HL_CTX_KEYS], ignore_attr = TRUE)
})

test_that("--apply sends one commit per closed day and never touches a cf-1 file", {
  w <- .lt_world()
  cf <- file.path(w$remote, "hyperliquid", "perp_ctx_5m", "date=2026-11-22", "cf-1.parquet")
  before <- unname(tools::md5sum(cf))
  up <- .lt_uploader(w$remote)
  r <- .lt_run(w, uploader = up)
  expect_equal(r$status, 0L)
  expect_equal(r$uploaded, c("2026-11-22", "2026-11-23"))
  st <- attr(up, "state")
  expect_equal(st$dirs, c("2026-11-22", "2026-11-23"))
  expect_false(any(grepl("cf-1", st$files, fixed = TRUE)))
  expect_true(all(grepl("laptop-1", st$files, fixed = TRUE)))
  expect_equal(unname(tools::md5sum(cf)), before)
  expect_true(file.exists(file.path(w$remote, "hyperliquid", "perp_ctx_5m", "date=2026-11-23", "laptop-1.parquet")))
})

test_that("a re-run skips days already on the hub with identical content", {
  w <- .lt_world()
  .lt_run(w)
  up <- .lt_uploader(w$remote)
  r <- .lt_run(w, uploader = up)
  expect_equal(r$status, 0L)
  expect_equal(r$days$parquet[1:2], c("identical", "identical"))
  expect_equal(r$days$raw[1:2], c("identical", "identical"))
  expect_length(attr(up, "state")$dirs, 0L)
})

test_that("a day with only one of its two files on the hub uploads just the missing one", {
  w <- .lt_world()
  src <- file.path(w$dist, "perp_ctx_5m", "date=2026-11-22", "laptop-1.parquet")
  dst <- file.path(w$remote, "hyperliquid", "perp_ctx_5m", "date=2026-11-22", "laptop-1.parquet")
  file.copy(src, dst)
  up <- .lt_uploader(w$remote)
  r <- .lt_run(w, uploader = up)
  expect_equal(r$status, 0L)
  expect_equal(r$days$parquet[1], "identical")
  expect_equal(r$days$raw[1], "upload")
  expect_equal(attr(up, "state")$files[1], "hyperliquid/raw/ctx_poll/date=2026-11-22/laptop-1.jsonl.gz")
})

test_that("an existing laptop-1 file that differs stops the run and publishes nothing, for every day", {
  w <- .lt_world()
  other <- withr::local_tempdir()
  hl_ctx_write(hl_parse_ctx(.lt_mac, "xyz", hl_ctx_us(.lt_utc("2026-11-22 03:00:00")), "laptop-1"), other)
  dst <- file.path(w$remote, "hyperliquid", "perp_ctx_5m", "date=2026-11-22")
  dir.create(dst, recursive = TRUE, showWarnings = FALSE)
  file.copy(file.path(other, "perp_ctx_5m", "date=2026-11-22", "laptop-1.parquet"), dst)
  kept <- unname(tools::md5sum(file.path(dst, "laptop-1.parquet")))
  up <- .lt_uploader(w$remote)
  r <- .lt_run(w, uploader = up)
  expect_equal(r$status, 1L)
  expect_equal(r$days$parquet[1], "DIFFERS")
  expect_length(attr(up, "state")$dirs, 0L)                      # not even the clean day 11-23
  expect_equal(unname(tools::md5sum(file.path(dst, "laptop-1.parquet"))), kept)
  expect_match(paste(r$messages, collapse = " "), "nothing was published")
})

test_that("a different existing raw file also stops the run", {
  w <- .lt_world()
  dst <- file.path(w$remote, "hyperliquid", "raw", "ctx_poll", "date=2026-11-23")
  dir.create(dst, recursive = TRUE)
  hl_drain_write_lines('{"collector":"laptop-1","slot":"2026-11-23T01:00:00.000Z","replies":[]}',
                       file.path(dst, "laptop-1.jsonl.gz"))
  up <- .lt_uploader(w$remote)
  r <- .lt_run(w, uploader = up)
  expect_equal(r$status, 1L)
  expect_equal(r$days$raw[2], "DIFFERS")
  expect_length(attr(up, "state")$dirs, 0L)
})

test_that("a path naming cf-1 is refused", {
  expect_error(hl_lap_assert_paths("hyperliquid/perp_ctx_5m/date=2026-11-22/cf-1.parquet"), class = "hl_lap_refused")
  expect_error(hl_lap_assert_paths("hyperliquid/raw/ctx_poll/date=2026-11-22/cf-1.jsonl.gz"), class = "hl_lap_refused")
  expect_error(hl_lap_assert_paths("hyperliquid/perp_ctx_5m/date=2026-11-22/other.parquet"), class = "hl_lap_refused")
  expect_error(hl_lap_assert_paths("data/perp_ctx_5m/date=2026-11-22/laptop-1.parquet"), class = "hl_lap_refused")
  expect_silent(hl_lap_assert_paths(c("hyperliquid/perp_ctx_5m/date=2026-11-22/laptop-1.parquet",
                                      "hyperliquid/raw/ctx_poll/date=2026-11-22/laptop-1.jsonl.gz")))
})

test_that("a run whose collector label is cf-1 aborts before staging or uploading anything", {
  w <- .lt_world()
  up <- .lt_uploader(w$remote)
  expect_error(.lt_run(w, uploader = up, collector = "cf-1"), class = "hl_lap_refused")
  expect_length(attr(up, "state")$dirs, 0L)
  expect_length(list.files(w$stage, recursive = TRUE), 0L)
})

test_that("local rows labelled as the Worker's are invalid, not uploaded", {
  w <- .lt_world()
  other <- withr::local_tempdir()
  hl_ctx_write(hl_parse_ctx(.lt_mac, "xyz", hl_ctx_us(.lt_utc("2026-11-23 12:00:03")), "cf-1"), other)
  file.copy(file.path(other, "perp_ctx_5m", "date=2026-11-23", "cf-1.parquet"),
            file.path(w$dist, "perp_ctx_5m", "date=2026-11-23", "laptop-1.parquet"), overwrite = TRUE)
  up <- .lt_uploader(w$remote)
  r <- .lt_run(w, uploader = up)
  expect_equal(r$status, 1L)
  expect_equal(r$days$parquet[2], "INVALID")
  expect_length(attr(up, "state")$dirs, 0L)
})

test_that("rows fetched on another UTC day, or a changed schema, are invalid", {
  w <- .lt_world()
  p <- file.path(w$dist, "perp_ctx_5m", "date=2026-11-22", "laptop-1.parquet")
  expect_error(hl_lap_check_parquet(p, "2026-11-23"), class = "hl_lap_invalid")
  x <- as.data.frame(arrow::read_parquet(p))
  x$extra <- 1
  q <- withr::local_tempfile(fileext = ".parquet")
  arrow::write_parquet(x, q)
  expect_error(hl_lap_check_parquet(q, "2026-11-22"), class = "hl_lap_invalid")
})

test_that("an unreadable local run file fails the run rather than being dropped", {
  w <- .lt_world()
  bad <- file.path(w$raw, "ctx_poll", "2026-11-23", "laptop-1_120000.json.gz")
  writeBin(as.raw(1:20), bad)
  up <- .lt_uploader(w$remote)
  r <- .lt_run(w, uploader = up)
  expect_equal(r$status, 1L)
  expect_equal(r$days$raw[2], "INVALID")
  expect_length(attr(up, "state")$dirs, 0L)
})

test_that("a Hugging Face listing that errors (a 500) is exit 3 and publishes nothing", {
  w <- .lt_world()
  client <- .hl_fake_client(list(), w$remote)
  client$hf_list <- function(path) .drain_http_abort("HF tree listing", 500L)
  up <- .lt_uploader(w$remote)
  r <- .lt_run(w, client = client, uploader = up)
  expect_equal(r$status, 3L)
  expect_equal(r$days$parquet[1:2], c("UNDECIDED", "UNDECIDED"))
  expect_length(attr(up, "state")$dirs, 0L)
})

test_that("a failed download of an existing file is exit 3, not 'absent'", {
  w <- .lt_world()
  src <- file.path(w$dist, "perp_ctx_5m", "date=2026-11-22", "laptop-1.parquet")
  dst <- file.path(w$remote, "hyperliquid", "perp_ctx_5m", "date=2026-11-22", "laptop-1.parquet")
  file.copy(src, dst)
  client <- .hl_fake_client(list(), w$remote)
  inner <- client$hf_download
  client$hf_download <- function(path, dest) {
    if (grepl("laptop-1", path, fixed = TRUE)) .drain_http_abort("HF download", 503L)
    inner(path, dest)
  }
  up <- .lt_uploader(w$remote)
  r <- .lt_run(w, client = client, uploader = up)
  expect_equal(r$status, 3L)
  expect_length(attr(up, "state")$dirs, 0L)
})

test_that("the real client: a 404 listing is an empty folder, a 500 is an error", {
  testthat::local_mocked_bindings(req_retry = function(req, ...) req, .package = "httr2")
  httr2::local_mocked_responses(function(req) httr2::response(status_code = 404L))
  expect_equal(hl_drain_hf_client()$hf_list("hyperliquid/perp_ctx_5m/date=2026-11-22"), character())
  httr2::local_mocked_responses(function(req) httr2::response(status_code = 500L))
  expect_error(hl_drain_hf_client()$hf_list("hyperliquid/perp_ctx_5m/date=2026-11-22"), class = "hl_drain_http_error")
  w <- .lt_world()
  up <- .lt_uploader(w$remote)
  r <- .lt_run(w, client = hl_drain_hf_client(), uploader = up)
  expect_equal(r$status, 3L)
  expect_length(attr(up, "state")$dirs, 0L)
})

test_that("a failed upload stops at that day with its status; 3 stays 3", {
  w <- .lt_world()
  up1 <- .lt_uploader(w$remote, code = 1L)
  r1 <- .lt_run(w, uploader = up1)
  expect_equal(r1$status, 1L)
  expect_equal(attr(up1, "state")$dirs, "2026-11-22")           # the later day was not attempted
  expect_length(r1$uploaded, 0L)
  up3 <- .lt_uploader(w$remote, code = 3L)
  expect_equal(.lt_run(w, uploader = up3)$status, 3L)
})

test_that("--apply without a token is exit 3 before anything is read", {
  w <- .lt_world()
  up <- .lt_uploader(w$remote)
  args <- c("--apply", paste0("--dist-dir=", w$dist), paste0("--raw-dir=", w$raw), paste0("--stage-dir=", w$stage))
  code <- suppressMessages(.lap_main(args, client = .hl_fake_client(list(), w$remote), uploader = up,
                                     env = function(x, unset = "") unset))
  expect_equal(code, 3L)
  expect_length(list.files(w$stage, recursive = TRUE), 0L)
})

test_that("the command line: bad arguments are 2, a dry run is 0 and prints the table", {
  w <- .lt_world()
  expect_equal(suppressMessages(.lap_main("--bogus")), 2L)
  expect_equal(suppressMessages(.lap_main(c("--dist-dir=", "--apply"))), 2L)
  empty <- withr::local_tempdir()
  expect_equal(suppressMessages(.lap_main(c(paste0("--dist-dir=", empty)), client = .hl_fake_client(list(), w$remote))), 2L)
  args <- c(paste0("--dist-dir=", w$dist), paste0("--raw-dir=", w$raw), paste0("--stage-dir=", w$stage))
  out <- capture.output(code <- suppressMessages(.lap_main(args, client = .hl_fake_client(list(), w$remote))))
  expect_equal(code, 0L)
  expect_match(paste(out, collapse = "\n"), "laptop_only")
})

test_that("the upload output never carries the staging or data folders", {
  w <- .lt_world()
  up_msgs <- character()
  uploader <- function(dir, msg) { up_msgs <<- c(up_msgs, msg); 0L }
  .lt_run(w, uploader = uploader)
  expect_false(any(grepl("/", up_msgs, fixed = TRUE) & grepl(w$stage, up_msgs, fixed = TRUE)))
  expect_match(up_msgs, "^data: hyperliquid 5-minute snapshots of the laptop collector, 2026-11-2[23] \\(#1088\\)$")
})

test_that("a closed day with no raw files is not uploaded: skipped, exit 3, named; good day still goes (#1121)", {
  w <- .lt_world()
  # 11-23 keeps its parquet rows but loses every raw run file (a day with missing raw input).
  unlink(file.path(w$raw, HL_CTX_RAW_SUBDIR, "2026-11-23"), recursive = TRUE)
  up <- .lt_uploader(w$remote)
  r <- .lt_run(w, uploader = up)
  expect_equal(r$status, 3L)
  expect_equal(attr(up, "state")$dirs, "2026-11-22")             # only the good day was sent
  expect_equal(r$uploaded, "2026-11-22")
  expect_true(any(grepl("2026-11-23", r$messages, fixed = TRUE)))
  expect_false(any(grepl("2026-11-22", r$messages, fixed = TRUE)))
  expect_false(any(grepl("2026-11-23", attr(up, "state")$files, fixed = TRUE)))
  expect_false(file.exists(file.path(w$remote, "hyperliquid", "raw", "ctx_poll", "date=2026-11-23")))
})

test_that("after the raw files are restored, the skipped day uploads on the re-run (#1121)", {
  w <- .lt_world()
  keep <- withr::local_tempdir()
  file.copy(file.path(w$raw, HL_CTX_RAW_SUBDIR, "2026-11-23"), keep, recursive = TRUE)
  unlink(file.path(w$raw, HL_CTX_RAW_SUBDIR, "2026-11-23"), recursive = TRUE)
  expect_equal(.lt_run(w)$status, 3L)
  file.copy(file.path(keep, "2026-11-23"), file.path(w$raw, HL_CTX_RAW_SUBDIR), recursive = TRUE)
  r2 <- .lt_run(w)
  expect_equal(r2$status, 0L)
  expect_equal(r2$uploaded, "2026-11-23")
})
