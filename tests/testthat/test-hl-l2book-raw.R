testthat::local_edition(3)
source(here::here("scripts", "drain_hl_l2book_d1.R"))

# The order-book drain must never lose a run (#1121): a run with a failed or refused reply, or a
# row that cannot be read, is preserved on Hugging Face (hyperliquid/books_raw/) before ack
# deletes it from D1. NO network: the client is the fake of helper-hl-l2book.R (D1 rows and a
# folder standing in for Hugging Face); the real HTTP layer is used with stubbed responses
# where a status code matters.

DAY <- "2026-11-22"
T1 <- as.POSIXct("2026-11-22 06:00:00", tz = "UTC")      # the start of drain 1
T2 <- as.POSIXct("2026-11-22 09:00:00", tz = "UTC")      # the start of drain 2
options(hl_drain_retry_backoff = function(i) 0)

# A 200 reply the parser refuses (with multi-byte text, to test the round trip).
refused <- function(cn, p, sf) {
  if (cn == "BTC" && p == 1L) return(list(status = 200L, text = "<html>200 but not JSON é中 \"q\"\n</html>"))
  list(status = 200L, text = .bk_reply(cn, sf))
}

# minute 0 is clean, minute 1 has one refused reply
d1_mixed <- function() c(.bk_rows_d1(DAY, 0), .bk_rows_d1(DAY, 1, reply = refused))

# Drain 1 of the mixed day: stage only (nothing published yet).
setup_unclean <- function(env = parent.frame()) {
  remote <- withr::local_tempdir(.local_envir = env)
  stage <- withr::local_tempdir(.local_envir = env)
  cl <- .bk_client(d1_mixed(), remote)
  r <- .bk_run(cl, stage, now = T1, run_id = "111")
  list(cl = cl, remote = remote, stage = stage, r = r)
}

raw_files <- function(root) {
  list.files(file.path(root, "hyperliquid", "books_raw"), recursive = TRUE, full.names = TRUE)
}
raw_records <- function(root) {
  do.call(c, lapply(raw_files(root), function(f) {
    lapply(readLines(f, warn = FALSE, encoding = "UTF-8"), jsonlite::fromJSON, simplifyVector = FALSE)
  }))
}
write_records <- function(recs, file) {
  writeLines(vapply(recs, function(x) as.character(jsonlite::toJSON(x, auto_unbox = TRUE)), character(1)),
             file, useBytes = TRUE)
}
# Standing in for an upload that carried the parquet files but not the raw file.
publish_parquet_only <- function(stage, remote) {
  dir.create(file.path(remote, "hyperliquid"), showWarnings = FALSE)
  file.copy(file.path(stage, "hyperliquid", c("perp_l2_book", "perp_l2_book_runs")),
            file.path(remote, "hyperliquid"), recursive = TRUE)
  invisible(remote)
}
ack <- function(cl, now = T2) {
  suppressMessages(hl_book_ack_run(cl, withr::local_tempdir(.local_envir = parent.frame()), now = now))
}
d1_keys <- function(cl) names(attr(cl, "state")$d1)

test_that(".book_raw_extract keeps only what the parquet cannot hold, and is deterministic", {
  k <- .bk_time(DAY, 1)
  expect_null(.book_raw_extract(.bk_value(k), k))                                  # a clean run: nothing to keep
  v <- .bk_value(k, reply = refused)
  p <- .book_raw_extract(v, k)
  expect_identical(p, .book_raw_extract(v, k))
  expect_true(startsWith(p, strsplit(v, "\n", fixed = TRUE)[[1]][1]))              # the header line verbatim
  expect_match(p, "200 but not JSON", fixed = TRUE)
  expect_false(grepl('"levels"', p, fixed = TRUE))                                  # no clean reply's body
  expect_lt(nchar(p, "bytes"), nchar(v, "bytes") / 3)                              # bounded: the unclean bodies only
  # an HTTP failure keeps its (error) body
  h <- .bk_value(k, reply = function(cn, p, sf) {
    if (cn == "BTC" && p == 0L) list(status = 429L, text = "<html>Too Many Requests</html>") else list(status = 200L, text = .bk_reply(cn, sf))
  })
  expect_match(.book_raw_extract(h, k), "Too Many Requests", fixed = TRUE)
  # a corrupt row, a row under the wrong slot and a foreign collector are kept whole
  cut <- substr(.bk_value(k), 5, 99999L)
  expect_identical(.book_raw_extract(cut, k), cut)
  other <- .bk_value(.bk_time(DAY, 9))
  expect_identical(.book_raw_extract(other, k), other)
  expect_identical(.book_raw_extract("", k), "")
})

test_that("the raw path is new every drain, under hyperliquid/, and one search rule serves stage and ack", {
  expect_identical(.book_raw_path(as.POSIXct("2026-12-05 19:20:53", tz = "UTC"), "47525942019"),
                   "hyperliquid/books_raw/date=2026-12-05/20261205T192053Z_47525942019.jsonl")
  both <- function(vars) function(n, unset) if (n %in% names(vars)) vars[[n]] else unset
  expect_identical(.book_run_id(both(c(GITHUB_RUN_ID = "47525942019"))), "47525942019")
  # a re-run keeps the run id, so the attempt number is part of the file name
  expect_identical(.book_run_id(both(c(GITHUB_RUN_ID = "47525942019", GITHUB_RUN_ATTEMPT = "2"))), "47525942019-2")
  expect_identical(.book_run_id(both(c(GITHUB_RUN_ID = "47525942019", GITHUB_RUN_ATTEMPT = "x/y"))), "47525942019")
  expect_match(.book_run_id(function(n, unset) ""), "^local[0-9]+$")
  expect_match(.book_run_id(function(n, unset) "a b/../c"), "^local[0-9]+$")
  expect_equal(.book_raw_days(c("2026-11-22", "2026-11-22"), as.POSIXct("2026-11-24 01:00:00", tz = "UTC")),
               c("2026-11-21", "2026-11-22", "2026-11-23", "2026-11-24"))
  expect_equal(.book_raw_days("2026-11-22", as.POSIXct("2026-11-22 01:00:00", tz = "UTC")), c("2026-11-21", "2026-11-22"))
  expect_length(.book_raw_days(character(), T1), 0L)
})

test_that("the staged tree passes the upload script's path policy (hyperliquid/ only), and a stray path would not", {
  script <- here::here("scripts", "hf_upload_commit.sh")
  prefix <- sub('^REQUIRED_PREFIX="(.*)"$', "\\1", grep('^REQUIRED_PREFIX=', readLines(script), value = TRUE)[1])
  expect_identical(prefix, "hyperliquid/")
  s <- setup_unclean()
  staged <- list.files(s$stage, recursive = TRUE)
  expect_true(any(grepl("books_raw", staged, fixed = TRUE)))
  expect_true(all(startsWith(staged, prefix)))
  # the script's own policy check: with no token it stops (3) AFTER the policy, so a refusal (1) is the failure
  run_policy <- function(dir) {
    out <- suppressWarnings(system2("bash", c(shQuote(script), shQuote(dir)), stdout = TRUE, stderr = TRUE,
                                    env = c("HD_HF_REPO_VISIBILITY=public", "HF_TOKEN=")))
    list(status = attr(out, "status") %||% 0L, text = paste(out, collapse = "\n"))
  }
  ok <- run_policy(s$stage)
  expect_equal(ok$status, 3L, info = ok$text)
  expect_false(grepl("REFUSED", ok$text, fixed = TRUE))
  # control: the same check does go red for a path outside the prefix
  bad <- withr::local_tempdir()
  dir.create(file.path(bad, "elsewhere"))
  writeLines("x", file.path(bad, "elsewhere", "f.jsonl"))
  red <- run_policy(bad)
  expect_equal(red$status, 1L, info = red$text)
  expect_match(red$text, "REFUSED", fixed = TRUE)
})

# ── Planted fault 1 ─────────────────────────────────────────────────
test_that("1. a refused 200 reply: stage preserves the run, ack deletes it only after the raw line is read back identical", {
  s <- setup_unclean()
  # a refused 200 reply is seen (exit 1; measured 0 per day, so any is news) and nothing is lost:
  # the raw text is staged, publication goes on and ack waits for the read-back (roborev 16383/16407)
  expect_equal(s$r$status, 1L)
  expect_equal(s$r$days$unparsed, 1L)
  expect_true("hyperliquid/books_raw/date=2026-11-22/20261122T060000Z_111.jsonl" %in% s$r$staged)
  recs <- raw_records(s$stage)
  expect_length(recs, 1L)
  expect_equal(recs[[1]]$run_time, .bk_time(DAY, 1))
  expect_equal(recs[[1]]$reason, "unclean")
  expect_identical(recs[[1]]$preserved, .book_raw_extract(attr(s$cl, "state")$d1[[.bk_time(DAY, 1)]], .bk_time(DAY, 1)))
  expect_match(recs[[1]]$preserved, "é中", fixed = TRUE)                  # survives the JSON round trip
  expect_equal(.bk_read(s$stage, "perp_l2_book_runs", DAY)$reason, c("", ""))      # ordinary runs: reason ""
  .bk_publish(s$stage, s$remote)
  a <- ack(s$cl)
  expect_equal(c(a$status, a$deleted, a$kept), c(0L, 2L, 0L))
  expect_length(d1_keys(s$cl), 0L)
})

# ── Planted fault 2 ─────────────────────────────────────────────────
test_that("2. the ledger is on Hugging Face but the raw file is absent: ack keeps the run and exits 3, naming it", {
  s <- setup_unclean()
  publish_parquet_only(s$stage, s$remote)
  a <- ack(s$cl)
  expect_equal(a$status, 3L)
  expect_match(paste(a$undecided, collapse = ";"), .bk_time(DAY, 1), fixed = TRUE)
  expect_equal(d1_keys(s$cl), .bk_time(DAY, 1))                                    # the lossy run stays
  expect_equal(attr(s$cl, "state")$deleted, .bk_time(DAY, 0))                      # the clean one needs no raw line
  .bk_publish(s$stage, s$remote)                                                   # control: with the raw file it goes
  a2 <- ack(s$cl)
  expect_equal(c(a2$status, a2$deleted), c(0L, 1L))
  expect_length(d1_keys(s$cl), 0L)
})

# ── Planted fault 3 ─────────────────────────────────────────────────
test_that("3. a short raw record, or an unreadable raw file: ack keeps the run and exits 3", {
  s <- setup_unclean()
  .bk_publish(s$stage, s$remote)
  f <- raw_files(s$remote)
  good <- raw_records(s$remote)
  short <- good
  short[[1]]$preserved <- substr(short[[1]]$preserved, 1, 50)
  write_records(short, f)
  a <- ack(s$cl)
  expect_equal(a$status, 3L)
  expect_match(paste(a$undecided, collapse = ";"), .bk_time(DAY, 1), fixed = TRUE)
  expect_true(.bk_time(DAY, 1) %in% d1_keys(s$cl))
  # not JSON at all: nothing of that day is deleted, even the clean run
  attr(s$cl, "state")$d1 <- d1_mixed()
  attr(s$cl, "state")$deleted <- character()
  writeLines(c("not json {", "{}"), f)
  a2 <- ack(s$cl)
  expect_equal(a2$status, 3L)
  expect_length(attr(s$cl, "state")$deleted, 0L)
  expect_length(d1_keys(s$cl), 2L)
  # a record for another run only: the lossy run has no line
  other <- good
  other[[1]]$run_time <- .bk_time(DAY, 7)
  write_records(other, f)
  expect_equal(ack(s$cl)$status, 3L)
  expect_true(.bk_time(DAY, 1) %in% d1_keys(s$cl))
  # control: the intact record deletes it
  write_records(good, f)
  a3 <- ack(s$cl)
  expect_equal(c(a3$status, length(d1_keys(s$cl))), c(0L, 0L))
})

# ── Planted fault 4 ─────────────────────────────────────────────────
test_that("4. the raw listing returns HTTP 500 (or a raw download fails): exit 3 and nothing is deleted", {
  s <- setup_unclean()
  .bk_publish(s$stage, s$remote)
  attr(s$cl, "state")$hf_fail <- "books_raw"
  a <- ack(s$cl)
  expect_equal(a$status, 3L)
  expect_length(attr(s$cl, "state")$deleted, 0L)
  expect_length(d1_keys(s$cl), 2L)
  attr(s$cl, "state")$hf_fail <- character()
  # the same through the real HTTP functions
  state <- new.env()
  fake <- s$cl
  client <- c(fake[c("d1_list", "d1_get", "d1_bytes", "d1_delete")], hl_book_hf_client())
  state$list_status <- list("hyperliquid/books_raw/date=2026-11-22" = 500L)
  a2 <- httr2::with_mocked_responses(.bk_mock(s$remote, state),
                                     suppressMessages(hl_book_ack_run(client, withr::local_tempdir(), now = T2)))
  expect_equal(a2$status, 3L)
  expect_match(paste(a2$undecided, collapse = ";"), "HTTP 500")
  expect_length(d1_keys(s$cl), 2L)
  state$list_status <- list()
  mock <- .bk_mock(s$remote, state)
  flaky <- function(req) if (grepl("books_raw", req$url, fixed = TRUE) && grepl("/resolve/", req$url, fixed = TRUE)) {
    httr2::response(status_code = 500L, body = raw(0))
  } else mock(req)
  a3 <- httr2::with_mocked_responses(flaky, suppressMessages(hl_book_ack_run(client, withr::local_tempdir(), now = T2)))
  expect_equal(a3$status, 3L)
  expect_length(d1_keys(s$cl), 2L)
  # control: with neither fault the same call deletes both
  a4 <- httr2::with_mocked_responses(mock, suppressMessages(hl_book_ack_run(client, withr::local_tempdir(), now = T2)))
  expect_equal(c(a4$status, length(d1_keys(s$cl))), c(0L, 0L))
})

# ── Planted fault 5 ─────────────────────────────────────────────────
test_that("5. two drains on one day: both raw files exist afterwards and the first is unchanged", {
  s <- setup_unclean()
  .bk_publish(s$stage, s$remote)
  expect_equal(ack(s$cl)$deleted, 2L)
  first <- raw_files(s$remote)
  before <- unname(tools::md5sum(first))
  attr(s$cl, "state")$d1 <- .bk_rows_d1(DAY, 5, reply = refused)
  stage2 <- withr::local_tempdir()
  r2 <- .bk_run(s$cl, stage2, now = T2, run_id = "222")
  expect_equal(r2$status, 1L)                                                      # a refused reply is seen (roborev 16383)
  .bk_publish(stage2, s$remote)
  expect_length(raw_files(s$remote), 2L)
  expect_identical(unname(tools::md5sum(first)), before)
  expect_equal(sort(basename(raw_files(s$remote))), c("20261122T060000Z_111.jsonl", "20261122T090000Z_222.jsonl"))
  expect_equal(ack(s$cl)$deleted, 1L)
})

# ── Planted fault 6 ─────────────────────────────────────────────────
test_that("6. the raw path already exists on Hugging Face at stage: exit 3 and nothing is staged", {
  remote <- withr::local_tempdir()
  cl <- .bk_client(d1_mixed(), remote)
  taken <- file.path(remote, .book_raw_path(T1, "111"))
  dir.create(dirname(taken), recursive = TRUE)
  writeLines("{}", taken)
  stage <- withr::local_tempdir()
  r <- .bk_run(cl, stage, now = T1, run_id = "111")
  # the day holds a refused reply (a failure, 1) and the raw path is taken (undecided, 3): the
  # failure outranks it, as everywhere else; the undecided reason is still reported
  expect_equal(r$status, 1L)
  expect_match(paste(r$undecided, collapse = ";"), "already exists")
  expect_length(r$staged, 0L)
  expect_length(list.files(stage, recursive = TRUE), 0L)                           # nothing for the upload to take
  expect_equal(readLines(taken), "{}")                                             # and the old file is untouched
  # control: another run id is a new path
  r2 <- .bk_run(cl, withr::local_tempdir(), now = T1, run_id = "112")
  expect_equal(r2$status, 1L)                                                      # staged, with the refused reply seen
  expect_true(any(grepl("books_raw/date=2026-11-22/20261122T060000Z_112.jsonl", r2$staged, fixed = TRUE)))
  # a listing error is not "absent" either
  attr(cl, "state")$hf_fail <- "books_raw"
  r3 <- .bk_run(cl, withr::local_tempdir(), now = T1, run_id = "113")
  expect_equal(r3$status, 1L)
  expect_match(paste(r3$undecided, collapse = ";"), "cannot list")
  expect_length(r3$staged, 0L)
})

# ── Planted fault 7 ─────────────────────────────────────────────────
test_that("7. a ledger-published run that lost evidence and has no raw line (the state before this fix): stage writes it, ack then deletes it", {
  s <- setup_unclean()
  publish_parquet_only(s$stage, s$remote)                                          # as if drain 1 had never written raw
  stage2 <- withr::local_tempdir()
  r2 <- .bk_run(s$cl, stage2, now = T2, run_id = "222")
  expect_equal(r2$status, 0L)
  expect_equal(r2$staged, "hyperliquid/books_raw/date=2026-11-22/20261122T090000Z_222.jsonl")   # the ledger is not rewritten
  recs <- raw_records(stage2)
  expect_length(recs, 1L)
  expect_equal(recs[[1]]$run_time, .bk_time(DAY, 1))
  .bk_publish(stage2, s$remote)
  a <- ack(s$cl)
  expect_equal(c(a$status, a$deleted), c(0L, 2L))                                  # the clean run and the lossy one
  expect_length(d1_keys(s$cl), 0L)
  # once the line exists a further stage writes nothing
  attr(s$cl, "state")$d1 <- d1_mixed()
  r3 <- .bk_run(s$cl, withr::local_tempdir(), now = as.POSIXct("2026-11-22 12:00:00", tz = "UTC"), run_id = "333")
  expect_length(r3$staged, 0L)
})

# ── Planted fault 8 ─────────────────────────────────────────────────
test_that("8. a corrupt row: exit 1 in its first drain, preserved whole, then acked; a later drain does not exit 1 for it", {
  d1 <- .bk_rows_d1(DAY, 0:1)
  row <- substr(.bk_value(.bk_time(DAY, 2)), 5, 99999L)
  d1[[.bk_time(DAY, 2)]] <- row
  remote <- withr::local_tempdir()
  cl <- .bk_client(d1, remote)
  stage <- withr::local_tempdir()
  r <- .bk_run(cl, stage, now = T1, run_id = "111")
  expect_equal(r$status, 1L)
  expect_equal(r$days$corrupt, 1L)
  recs <- raw_records(stage)
  expect_length(recs, 1L)
  expect_equal(c(recs[[1]]$run_time, recs[[1]]$reason), c(.bk_time(DAY, 2), "corrupt"))
  expect_identical(recs[[1]]$preserved, row)                                       # the whole row text
  led <- .bk_read(stage, "perp_l2_book_runs", DAY)
  expect_equal(led$reason, c("", "", "corrupt"))
  expect_equal(led$n_ok, c(6L, 6L, 0L))
  counts <- c("n_coins", "n_skipped", "n_replies", "n_ok", "n_http_failed", "n_unparsed", "n_requests_planned", "overhead")
  expect_false(anyNA(led[counts]))                                                 # zero counts, never NA
  expect_equal(nrow(.bk_read(stage, "perp_l2_book", DAY)), 12L)
  # the day's consistency check handles the corrupt row without NA comparisons
  expect_no_warning(why <- .book_day_consistent(led, .bk_read(stage, "perp_l2_book", DAY)))
  expect_null(why)
  .bk_publish(stage, remote)
  # a drain before the ack does not see the corrupt row as new: no exit 1, nothing more to write
  r_mid <- .bk_run(cl, withr::local_tempdir(), now = T2, run_id = "222")
  expect_equal(r_mid$status, 0L)
  expect_length(r_mid$staged, 0L)
  a <- ack(cl)
  expect_equal(c(a$status, a$deleted), c(0L, 3L))
  r2 <- .bk_run(cl, withr::local_tempdir(), now = T2, run_id = "333")
  expect_equal(r2$status, 0L)
})

test_that("a ledger published before the reason column existed merges to reason \"\", never NA", {
  remote <- withr::local_tempdir()
  stage1 <- withr::local_tempdir()
  .bk_run(.bk_client(.bk_rows_d1(DAY, 0:1), remote), stage1, now = T1, run_id = "111")
  .bk_publish(stage1, remote)
  p <- file.path(remote, "hyperliquid/perp_l2_book_runs/date=2026-11-22/cf-2.parquet")
  legacy <- arrow::read_parquet(p)
  arrow::write_parquet(legacy[setdiff(names(legacy), "reason")], p)
  expect_false("reason" %in% names(arrow::read_parquet(p)))
  stage2 <- withr::local_tempdir()
  r <- .bk_run(.bk_client(.bk_rows_d1(DAY, 0:2), remote), stage2, now = T2, run_id = "222")
  expect_equal(r$status, 0L)
  led <- .bk_read(stage2, "perp_l2_book_runs", DAY)
  expect_equal(nrow(led), 3L)
  expect_equal(led$reason, c("", "", ""))
  expect_false(anyNA(led$reason))
  # an old row with failed replies and no raw line is picked up by the re-stage rule even though
  # its ledger has no `reason` column
  expect_length(r$staged[grepl("books_raw", r$staged, fixed = TRUE)], 0L)          # all three runs are clean
})

test_that("the ack of clean runs needs no raw file and no raw listing", {
  remote <- withr::local_tempdir()
  stage <- withr::local_tempdir()
  cl <- .bk_client(.bk_rows_d1(DAY, 0:2), remote)
  .bk_run(cl, stage, now = T1, run_id = "111")
  .bk_publish(stage, remote)
  attr(cl, "state")$hf_fail <- "books_raw"                                         # a raw listing would error
  a <- ack(cl)
  expect_equal(c(a$status, a$deleted), c(0L, 3L))
})

test_that("the raw search window starts the day before the oldest run", {
  s <- setup_unclean()
  publish_parquet_only(s$stage, s$remote)
  moved <- file.path(s$remote, "hyperliquid/books_raw/date=2026-11-21")            # a raw file filed a day early
  dir.create(moved, recursive = TRUE)
  file.copy(raw_files(s$stage), file.path(moved, "20261121T230000Z_1.jsonl"))
  expect_equal(c(ack(s$cl)$status, length(d1_keys(s$cl))), c(0L, 0L))
  # two days earlier is outside the rule: the run is kept
  attr(s$cl, "state")$d1 <- d1_mixed()
  unlink(moved, recursive = TRUE)
  early <- file.path(s$remote, "hyperliquid/books_raw/date=2026-11-20")
  dir.create(early, recursive = TRUE)
  file.copy(raw_files(s$stage), file.path(early, "20261120T230000Z_1.jsonl"))
  expect_equal(ack(s$cl)$status, 3L)
  expect_true(.bk_time(DAY, 1) %in% d1_keys(s$cl))
})

# ── Review round 1 (#1140) ──────────────────────────────────────────
# A parser stub that accepts every reply: the parser "drifted" after the ledger was published.
accepts_all <- function(txt, coin, n_sig_figs, run_time, fetched_at, pass) dplyr::tibble(x = 1L)
# One that refuses every reply.
refuses_all <- function(txt, coin, n_sig_figs, run_time, fetched_at, pass) {
  rlang::abort("refused", class = "hl_book_parse_error")
}

# Swap the parser the drain calls (the script is sourced into the global environment) until the
# calling test ends.
local_parser <- function(fn, env = parent.frame()) {
  orig <- get("hl_book_parse", envir = globalenv())
  assign("hl_book_parse", fn, envir = globalenv())
  withr::defer(assign("hl_book_parse", orig, envir = globalenv()), envir = env)
}

test_that("9. parser drift: the ledger says lossy but the parser now accepts the reply; the whole row is kept and the run is acked, never stuck", {
  s <- setup_unclean()                                   # drain 1: the refused reply is in the ledger as unparsed
  .bk_publish(s$stage, s$remote)
  k <- .bk_time(DAY, 1)
  body <- attr(s$cl, "state")$d1[[k]]
  local_parser(accepts_all)
  expect_null(.book_raw_extract(body, k))                # the current parser sees nothing wrong
  ex <- .book_expect_of(.book_ledger_expect(.bk_read(s$stage, "perp_l2_book_runs", DAY)), k)
  expect_true(ex$lossy)
  expect_identical(.book_raw_extract(body, k, ex), body) # but the ledger says lossy: the whole row
  a <- ack(s$cl)                                         # the record on file is the old extraction: kept, exit 3
  expect_equal(a$status, 3L)
  expect_true(k %in% d1_keys(s$cl))
  stage2 <- withr::local_tempdir()
  r2 <- .bk_run(s$cl, stage2, now = T2, run_id = "222")  # drain 2 writes the whole row
  expect_equal(r2$status, 0L)
  recs <- raw_records(stage2)
  expect_length(recs, 1L)
  expect_identical(recs[[1]]$preserved, body)
  .bk_publish(stage2, s$remote)
  a2 <- ack(s$cl)
  expect_equal(a2$status, 0L)
  expect_length(d1_keys(s$cl), 0L)
})

test_that("9b. parser drift the other way (it now refuses more than the ledger counts): the run is acked after one more drain", {
  s <- setup_unclean()
  .bk_publish(s$stage, s$remote)
  local_parser(refuses_all)
  expect_equal(ack(s$cl)$status, 3L)
  stage2 <- withr::local_tempdir()
  expect_equal(.bk_run(s$cl, stage2, now = T2, run_id = "222")$status, 0L)
  expect_length(raw_records(stage2), 1L)
  .bk_publish(stage2, s$remote)
  expect_equal(ack(s$cl)$status, 0L)
  expect_length(d1_keys(s$cl), 0L)
})

test_that("a ledger whose count columns are missing counts every run as unclean, never clean", {
  led <- data.frame(run_time = .book_iso_time(.bk_time(DAY, 1)))
  expect_equal(.book_unclean_times(led), .bk_time(DAY, 1))
  expect_length(.book_unclean_times(NULL), 0L)
  full <- data.frame(run_time = .book_iso_time(.bk_time(DAY, 1:2)), n_http_failed = c(0L, 0L), n_unparsed = c(0L, 1L))
  expect_equal(.book_unclean_times(full), .bk_time(DAY, 2))
})

test_that("the raw window uses only valid dates, and one impossible date key does not block the other days", {
  expect_equal(.book_raw_days(c("2026-13-45", "2026-11-22"), T2), c("2026-11-21", "2026-11-22"))
  expect_length(.book_raw_days("2026-13-45", T1), 0L)
  s <- setup_unclean()
  .bk_publish(s$stage, s$remote)
  attr(s$cl, "state")$d1[["2026-13-45T00:00:00.000Z"]] <- "garbage"
  a <- ack(s$cl)
  expect_equal(a$status, 0L)
  expect_equal(d1_keys(s$cl), "2026-13-45T00:00:00.000Z")          # only the unmatched key is left
})

test_that("the raw window is bounded to 14 days: an old lossy run waits for a record and never holds the clean run of its day", {
  s <- setup_unclean()
  .bk_publish(s$stage, s$remote)
  late <- as.POSIXct("2026-12-20 09:00:00", tz = "UTC")
  expect_equal(.book_raw_days(DAY, late), format(seq(as.Date("2026-12-07"), as.Date("2026-12-20"), by = "day")))
  a <- ack(s$cl, now = late)
  expect_equal(a$status, 3L)                                           # the lossy run's record is outside the window
  expect_match(paste(a$undecided, collapse = ";"), "no raw line", fixed = TRUE)
  expect_equal(d1_keys(s$cl), .bk_time(DAY, 1))                        # only the lossy run is kept
  # control: inside the window the same run goes
  inside <- as.POSIXct("2026-12-03 09:00:00", tz = "UTC")
  expect_equal(ack(s$cl, now = inside)$status, 0L)
  expect_length(d1_keys(s$cl), 0L)
  # an old CLEAN day needs no raw record, so it is not part of the window of a recent lossy day
  remote <- withr::local_tempdir()
  d1 <- c(.bk_rows_d1("2026-10-01", 0), d1_mixed())
  cl <- .bk_client(d1, remote)
  stage <- withr::local_tempdir()
  expect_equal(.bk_run(cl, stage, now = T1, run_id = "111")$status, 1L)             # the lossy run's refused reply is seen
  .bk_publish(stage, remote)
  a2 <- ack(cl)
  expect_equal(c(a2$status, length(d1_keys(cl))), c(0L, 0L))
})

test_that("a raw read failure keeps its condition class when the reader re-signals it", {
  s <- setup_unclean()
  .bk_publish(s$stage, s$remote)
  attr(s$cl, "state")$hf_fail <- "books_raw"
  reader <- .book_raw_reader(s$cl, withr::local_tempdir(), T2)
  expect_error(reader(DAY), class = "hl_book_raw_unreadable")
  expect_error(reader(DAY), class = "hl_book_raw_unreadable")       # and again, from the cache
})

test_that("the raw file is moved into place, and a failed move aborts loudly", {
  d <- withr::local_tempdir()
  rec <- list(list(run_time = "k", reason = "unclean", preserved = "p"))
  ok <- file.path(d, "a", "x.jsonl")
  expect_identical(.book_write_raw(rec, ok), ok)
  expect_true(file.exists(ok))
  blocked <- file.path(d, "b", "y.jsonl")
  dir.create(blocked, recursive = TRUE)                              # a directory where the file must go
  expect_error(.book_write_raw(rec, blocked), class = "hl_book_raw_write")
})

test_that("stage clears what an earlier run left in its staging folder", {
  remote <- withr::local_tempdir()
  stage <- withr::local_tempdir()
  stale <- file.path(stage, "hyperliquid", "books_raw", "date=2026-11-01", "old_999.jsonl")
  dir.create(dirname(stale), recursive = TRUE)
  writeLines("{}", stale)
  r <- .bk_run(.bk_client(.bk_rows_d1(DAY, 0:1), remote), stage, now = T1, run_id = "111")
  expect_equal(r$status, 0L)
  expect_false(file.exists(stale))
  expect_false(any(grepl("books_raw", r$staged, fixed = TRUE)))
})

# ── Review round 2 (#1140) ──────────────────────────────────────────
T20 <- as.POSIXct("2026-12-12 09:00:00", tz = "UTC")      # 20 days after DAY: past the 14-day raw window

test_that("N2a. a lossy run 20 days old with no record: stage writes one into today's folder, the next ack deletes it", {
  s <- setup_unclean()
  publish_parquet_only(s$stage, s$remote)                                          # the ledger only, no raw file
  stage2 <- withr::local_tempdir()
  expect_message(r2 <- hl_book_drain_run(s$cl, stage2, work_dir = withr::local_tempdir(), now = T20, run_id = "222"),
                 "1 run older than the 14-day raw search window")                  # one line per day, with the count
  expect_equal(r2$status, 0L)                                                      # no abort for the old window
  expect_equal(r2$staged, "hyperliquid/books_raw/date=2026-12-12/20261212T090000Z_222.jsonl")
  recs <- raw_records(stage2)
  expect_length(recs, 1L)
  expect_equal(recs[[1]]$run_time, .bk_time(DAY, 1))
  .bk_publish(stage2, s$remote)
  a <- ack(s$cl, now = T20)
  expect_equal(c(a$status, a$deleted, a$kept), c(0L, 2L, 0L))                      # the read-back record was found
  expect_length(d1_keys(s$cl), 0L)
})

test_that("N2b. the only record is 19 days old, outside the window: ack keeps the run, a re-stage writes a new one, the next ack deletes it", {
  s <- setup_unclean()
  publish_parquet_only(s$stage, s$remote)
  old <- file.path(s$remote, "hyperliquid/books_raw/date=2026-11-23")
  dir.create(old, recursive = TRUE)
  file.copy(raw_files(s$stage), file.path(old, "20261123T000000Z_1.jsonl"))
  a <- ack(s$cl, now = T20)
  expect_equal(a$status, 3L)
  expect_equal(d1_keys(s$cl), .bk_time(DAY, 1))                                    # the lossy run waits
  expect_equal(attr(s$cl, "state")$deleted, .bk_time(DAY, 0))                      # N2c: the clean run is acked in the same call
  stage2 <- withr::local_tempdir()
  r2 <- .bk_run(s$cl, stage2, now = T20, run_id = "222")
  expect_equal(r2$status, 0L)
  expect_length(raw_records(stage2), 1L)
  .bk_publish(stage2, s$remote)
  a2 <- ack(s$cl, now = T20)
  expect_equal(c(a2$status, a2$deleted), c(0L, 1L))
  expect_length(d1_keys(s$cl), 0L)
})

test_that("N2d. nothing old is deleted without a matching record read back", {
  s <- setup_unclean()
  publish_parquet_only(s$stage, s$remote)
  a <- ack(s$cl, now = T20)                                                        # no record anywhere
  expect_equal(a$status, 3L)
  expect_false(.bk_time(DAY, 1) %in% attr(s$cl, "state")$deleted)
  expect_equal(d1_keys(s$cl), .bk_time(DAY, 1))
  # a record that differs from the row is not a match either, even inside today's window
  stage2 <- withr::local_tempdir()
  .bk_run(s$cl, stage2, now = T20, run_id = "222")
  .bk_publish(stage2, s$remote)
  f <- raw_files(s$remote)
  bad <- raw_records(s$remote)
  bad[[1]]$preserved <- substr(bad[[1]]$preserved, 1, 40)
  write_records(bad, f)
  expect_equal(ack(s$cl, now = T20)$status, 3L)
  expect_equal(d1_keys(s$cl), .bk_time(DAY, 1))
})

test_that("N4. --out-dir=. exits 2 and deletes nothing; a temp folder, hf_stage* and a marked folder are accepted", {
  outside <- tempfile("n4_", tmpdir = dirname(tempdir()))                          # not under tempdir()
  dir.create(file.path(outside, "hyperliquid"), recursive = TRUE)
  keep <- file.path(outside, "hyperliquid", "keep.txt")
  writeLines("precious", keep)
  withr::defer(unlink(outside, recursive = TRUE))
  withr::local_dir(outside)
  cl <- .bk_client(.bk_rows_d1(DAY, 0:1), withr::local_tempdir())
  expect_equal(suppressMessages(.book_main("--out-dir=.", client = cl)), 2L)
  expect_equal(suppressMessages(.book_main(paste0("--out-dir=", outside), client = cl)), 2L)
  expect_true(file.exists(keep))
  expect_equal(length(attr(cl, "state")$gets), 0L)                                 # it never got as far as D1
  expect_false(.book_stage_dir_ok("."))
  expect_true(.book_stage_dir_ok(file.path(tempdir(), "x")))
  expect_true(.book_stage_dir_ok("hf_stage_books"))
  expect_true(.book_stage_dir_ok(file.path(outside, "hf_stage_other")))
  file.create(file.path(outside, ".hl_book_stage"))
  expect_true(.book_stage_dir_ok("."))
  # a temp folder still runs
  expect_equal(suppressMessages(.book_main(paste0("--out-dir=", withr::local_tempdir()), client = cl)), 0L)
})

test_that("N3. whole-row fallback records stop at the size ceiling: the runs stay in D1 and the drain exits 3 naming the count", {
  s <- setup_unclean()
  .bk_publish(s$stage, s$remote)
  local_parser(accepts_all)                              # drift: the whole row is the record
  k <- .bk_time(DAY, 1)
  stage2 <- withr::local_tempdir()
  r2 <- .bk_run(s$cl, stage2, now = T2, run_id = "222", whole_row_max_bytes = 10)
  expect_equal(r2$status, 3L)
  expect_match(paste(r2$undecided, collapse = ";"), "1 run(s) need a whole-row raw record", fixed = TRUE)
  expect_length(raw_records(stage2), 0L)
  .bk_publish(stage2, s$remote)
  a <- ack(s$cl)                                         # no record: kept
  expect_equal(a$status, 3L)
  expect_true(k %in% d1_keys(s$cl))
  # control: under the default ceiling the same drain writes it
  stage3 <- withr::local_tempdir()
  r3 <- .bk_run(s$cl, stage3, now = T2, run_id = "333")
  expect_equal(r3$status, 0L)
  expect_length(raw_records(stage3), 1L)
})
