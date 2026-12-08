testthat::local_edition(3)
source(here::here("scripts", "drain_hl_l2book_d1.R"))

# The drain of the order-book Worker's D1 buffer (#1103). NO network: the client is a fake
# (D1 rows and a folder standing in for Hugging Face), the rows are framed as the Worker
# frames them from recorded l2Book replies (tests/testthat/fixtures/hl_l2book/). The HTTP
# layer itself is tested with stubbed responses at the end.

DAY <- "2026-11-22"
options(hl_drain_retry_backoff = function(i) 0)    # a stubbed 500 must not sleep

test_that("a row unframes to its header and bodies, byte for byte", {
  v <- .bk_value(.bk_time(DAY, 5))
  u <- hl_book_unframe(v)
  expect_equal(u$header$slot, "2026-11-22T00:05:00.000Z")
  expect_length(u$bodies, 6L)
  expect_identical(u$bodies[1], .bk_reply("BTC", 0L))
  expect_identical(u$bodies[6], .bk_reply("xyz:SP500", 4L))
  expect_equal(vapply(u$header$replies, function(r) r$pass, 1L), c(0L, 0L, 1L, 1L, 2L, 2L))
  # a multi-byte character survives, and the byte length (not the character count) is what counts
  odd <- sub('"coin":"BTC"', '"coin":"BTC","note":"é中"', .bk_reply("BTC", 0L), fixed = TRUE)
  u2 <- hl_book_unframe(.bk_value(.bk_time(DAY, 6), coins = "BTC", sf = 0L,
                                  reply = function(cn, p, sf) list(status = 200L, text = odd)))
  expect_identical(u2$bodies[1], odd)
})

test_that("a corrupt row is refused with a class, never half-read", {
  v <- .bk_value(.bk_time(DAY, 5))
  slot <- '"slot":"2026-11-22T00:05:00.000Z"'
  bad <- list(
    "empty" = "",
    "no newline" = "{}",
    "header is not JSON" = paste0("not json\n", substr(v, 1, 5)),
    "short body" = substr(v, 1, nchar(v) - 1L),
    "stray bytes" = paste0(v, "x"),
    "unknown format" = paste0('{"format":"x","collector":"cf-2",', slot, ',"replies":[]}\n'),
    "no slot" = '{"format":"hl-l2book-v1","collector":"cf-2","replies":[]}\n',
    "malformed reply entry" = paste0('{"format":"hl-l2book-v1","collector":"cf-2",', slot, ',"replies":[{"coin":"a"}]}\n'))
  for (nm in names(bad)) expect_error(hl_book_unframe(bad[[nm]]), class = "hl_book_corrupt", info = nm)
})

test_that("a reply parses to the levels it carries, as numbers (positive control against the raw JSON)", {
  at <- as.POSIXct("2026-11-22 00:05:01", tz = "UTC")
  rt <- as.POSIXct("2026-11-22 00:05:00", tz = "UTC")
  p <- hl_book_parse(.bkfx("l2book_xyz_sp500_full.json"), "xyz:SP500", 0L, rt, at, 0L)
  raw <- jsonlite::fromJSON(.bkfx("l2book_xyz_sp500_full.json"), simplifyVector = FALSE)
  expect_equal(p$coin, "xyz:SP500")
  expect_equal(p$dex, "xyz")
  expect_equal(p$n_bid, length(raw$levels[[1]]))
  expect_equal(p$n_ask, length(raw$levels[[2]]))
  expect_equal(p$bid_px[[1]], as.numeric(vapply(raw$levels[[1]], function(l) l$px, "")))
  expect_equal(p$ask_sz[[1]], as.numeric(vapply(raw$levels[[2]], function(l) l$sz, "")))
  expect_equal(p$bid_n[[1]], as.integer(vapply(raw$levels[[1]], function(l) l$n, 1)))
  expect_equal(p$best_bid, p$bid_px[[1]][1])
  expect_lt(p$best_bid, p$best_ask)
  expect_equal(p$book_time, as.POSIXct(raw$time / 1000, origin = "1970-01-01", tz = "UTC"))
  expect_equal(hl_book_parse(.bkfx("l2book_btc_full.json"), "BTC", 0L, rt, at, 0L)$dex, "")
  # the coarse snapshot parses too, and its levels are fewer or wider
  c4 <- hl_book_parse(.bkfx("l2book_btc_sf4.json"), "BTC", 4L, rt, at, 2L)
  expect_equal(c(c4$n_sig_figs, c4$pass), c(4L, 2L))
})

test_that("planted faults in a reply are each refused (and the good reply is not)", {
  rt <- as.POSIXct("2026-11-22 00:05:00", tz = "UTC")
  at <- rt + 1
  good <- .bkfx("l2book_btc_full.json")
  doc <- jsonlite::fromJSON(good, simplifyVector = FALSE)
  ser <- function(d) as.character(jsonlite::toJSON(d, auto_unbox = TRUE))
  mutate <- function(f) { d <- doc; f(d) }
  faults <- list(
    "not JSON" = "<html>429</html>",
    "another coin" = sub('"coin":"BTC"', '"coin":"ETH"', good, fixed = TRUE),
    "no time" = ser(mutate(function(d) { d$time <- NULL; d })),
    "one side" = ser(mutate(function(d) { d$levels <- d$levels[1]; d })),
    "empty bid side" = ser(mutate(function(d) { d$levels[[1]] <- list(); d })),
    "scientific px" = ser(mutate(function(d) { d$levels[[1]][[1]]$px <- "1e5"; d })),
    "negative px" = ser(mutate(function(d) { d$levels[[1]][[1]]$px <- "-5"; d })),
    "zero size" = ser(mutate(function(d) { d$levels[[2]][[1]]$sz <- "0"; d })),
    "numeric px" = ser(mutate(function(d) { d$levels[[1]][[1]]$px <- 5; d })),
    "zero order count" = ser(mutate(function(d) { d$levels[[1]][[1]]$n <- 0; d })),
    "bids not falling" = ser(mutate(function(d) { d$levels[[1]] <- rev(d$levels[[1]]); d })),
    "asks not rising" = ser(mutate(function(d) { d$levels[[2]] <- rev(d$levels[[2]]); d })),
    "crossed book" = ser(mutate(function(d) { d$levels[[1]][[1]]$px <- d$levels[[2]][[1]]$px; d })))
  expect_s3_class(hl_book_parse(good, "BTC", 0L, rt, at, 0L), "tbl_df")           # control: green is reachable
  for (nm in names(faults)) {
    expect_error(hl_book_parse(faults[[nm]], "BTC", 0L, rt, at, 0L), class = "hl_book_parse_error", info = nm)
  }
})

test_that("a document counts HTTP failures and refused replies apart, and keeps the good ones", {
  reply <- function(cn, p, sf) {
    if (cn == "BTC" && p == 0L) return(list(status = 429L, text = ""))
    if (cn == "BTC" && p == 1L) return(list(status = 200L, text = "<html>200 but not JSON</html>"))
    list(status = 200L, text = .bk_reply(cn, sf))
  }
  u <- hl_book_unframe(.bk_value(.bk_time(DAY, 5), reply = reply))
  d <- hl_book_doc(u$header, u$bodies)
  expect_equal(c(d$run$n_replies, d$run$n_ok, d$run$n_http_failed, d$run$n_unparsed), c(6L, 4L, 1L, 1L))
  expect_equal(nrow(d$rows), 4L)
  expect_equal(d$run$n_requests_planned, 6L)
  expect_equal(d$run$run_time, as.POSIXct("2026-11-22 00:05:00", tz = "UTC"))
})

test_that("a drain stages the snapshot file and the run ledger per day, one row per snapshot", {
  stage <- withr::local_tempdir()
  remote <- withr::local_tempdir()
  d1 <- c(.bk_rows_d1("2026-11-21", c(1, 2, 3)), .bk_rows_d1(DAY, c(0, 1)))
  r <- .bk_run(.bk_client(d1, remote), stage)
  expect_equal(r$status, 0L)
  expect_equal(r$days$built, c(3L, 2L))
  expect_equal(r$staged, c(
    "hyperliquid/perp_l2_book/date=2026-11-21/cf-2.parquet", "hyperliquid/perp_l2_book/date=2026-11-22/cf-2.parquet",
    "hyperliquid/perp_l2_book_runs/date=2026-11-21/cf-2.parquet", "hyperliquid/perp_l2_book_runs/date=2026-11-22/cf-2.parquet"))
  b <- .bk_read(stage, "perp_l2_book", "2026-11-21")
  expect_equal(nrow(b), 3L * 6L)                                    # 3 runs x 2 coins x 3 snapshots
  expect_equal(sort(unique(b$coin)), c("BTC", "xyz:SP500"))
  expect_equal(sort(unique(b$n_sig_figs)), c(0L, 4L))
  expect_false(anyDuplicated(b[c("run_time", "coin", "pass")]) > 0L)
  l <- .bk_read(stage, "perp_l2_book_runs", "2026-11-21")
  expect_equal(l$n_ok, rep(6L, 3L))
  expect_equal(l$run_time, as.POSIXct(c("2026-11-21 00:01:00", "2026-11-21 00:02:00", "2026-11-21 00:03:00"), tz = "UTC"))
  # the staged levels equal what the reply said (read back through parquet)
  one <- b[b$coin == "BTC" & b$pass == 0L, ][1, ]
  raw <- jsonlite::fromJSON(.bkfx("l2book_btc_full.json"), simplifyVector = FALSE)
  expect_equal(one$bid_px[[1]], as.numeric(vapply(raw$levels[[1]], function(l) l$px, "")))
})

test_that("a second drain over a filled Hugging Face reads no row and stages nothing", {
  stage <- withr::local_tempdir()
  remote <- withr::local_tempdir()
  cl <- .bk_client(.bk_rows_d1(DAY, c(0, 1, 2)), remote)
  expect_equal(.bk_run(cl, stage)$status, 0L)
  .bk_publish(stage, remote)
  attr(cl, "state")$gets <- character()
  r2 <- .bk_run(cl, withr::local_tempdir())
  expect_equal(r2$status, 0L)
  expect_length(attr(cl, "state")$gets, 0L)
  expect_length(r2$staged, 0L)
  expect_equal(r2$days$on_hf, 3L)
})

test_that("a day published in part gets only its missing runs, merged without duplicates, old rows untouched", {
  remote <- withr::local_tempdir()
  stage1 <- withr::local_tempdir()
  .bk_run(.bk_client(.bk_rows_d1(DAY, c(0, 2)), remote), stage1)
  .bk_publish(stage1, remote)
  before <- .bk_read(stage1, "perp_l2_book", DAY)
  cl <- .bk_client(.bk_rows_d1(DAY, c(0, 1, 2, 3)), remote)
  stage2 <- withr::local_tempdir()
  r <- .bk_run(cl, stage2)
  expect_equal(r$status, 0L)
  expect_equal(sort(attr(cl, "state")$gets), sort(.bk_time(DAY, c(1, 3))))
  after <- .bk_read(stage2, "perp_l2_book", DAY)
  expect_equal(nrow(after), 4L * 6L)
  expect_false(anyDuplicated(after[c("run_time", "coin", "pass")]) > 0L)
  keep <- after$run_time %in% before$run_time
  expect_equal(after[keep, ], before, ignore_attr = TRUE)         # the published rows are unchanged
  # equal to a fresh build of all four runs
  stage3 <- withr::local_tempdir()
  .bk_run(.bk_client(.bk_rows_d1(DAY, c(0, 1, 2, 3)), withr::local_tempdir()), stage3)
  expect_equal(after, .bk_read(stage3, "perp_l2_book", DAY), ignore_attr = TRUE)
})

test_that("a run whose replies all failed is a ledger row and is not read again", {
  failing <- function(cn, p, sf) list(status = 429L, text = "")
  d1 <- c(.bk_rows_d1(DAY, 0), stats::setNames(list(.bk_value(.bk_time(DAY, 1), reply = failing)), .bk_time(DAY, 1)))
  remote <- withr::local_tempdir()
  stage <- withr::local_tempdir()
  cl <- .bk_client(d1, remote)
  # a fixed clock: the raw search window (at most 14 days) must not depend on today's date
  now0 <- as.POSIXct("2026-11-23 06:00:00", tz = "UTC")
  r <- .bk_run(cl, stage, now = now0)
  expect_equal(r$status, 0L)
  expect_equal(r$days$http_failed, 6L)
  expect_equal(nrow(.bk_read(stage, "perp_l2_book", DAY)), 6L)
  expect_equal(.bk_read(stage, "perp_l2_book_runs", DAY)$n_ok, c(6L, 0L))
  .bk_publish(stage, remote)
  attr(cl, "state")$gets <- character()
  r2 <- .bk_run(cl, withr::local_tempdir(), now = now0)
  expect_equal(r2$status, 0L)
  # only the run that lost evidence is read again (to compare with its raw line; the clean run
  # is not), and as its raw line is on Hugging Face nothing new is staged
  expect_equal(attr(cl, "state")$gets, .bk_time(DAY, 1))
  expect_length(r2$staged, 0L)
  # a day where EVERY run failed has a ledger and no snapshot file, and is consistent
  remote2 <- withr::local_tempdir()
  stage2 <- withr::local_tempdir()
  cl2 <- .bk_client(stats::setNames(list(.bk_value(.bk_time(DAY, 1), reply = failing)), .bk_time(DAY, 1)), remote2)
  expect_equal(.bk_run(cl2, stage2, now = now0)$status, 0L)
  expect_equal(sub("books_raw/date=[0-9-]+/.*$", "books_raw/", list.files(stage2, recursive = TRUE)),
               c("hyperliquid/books_raw/", "hyperliquid/perp_l2_book_runs/date=2026-11-22/cf-2.parquet"))
  .bk_publish(stage2, remote2)
  expect_equal(.bk_run(cl2, withr::local_tempdir(), now = now0)$status, 0L)
})

test_that("an unreadable existing day file is exit 3 and nothing is staged for that day", {
  remote <- withr::local_tempdir()
  stage1 <- withr::local_tempdir()
  .bk_run(.bk_client(.bk_rows_d1(DAY, 0:1), remote), stage1)
  .bk_publish(stage1, remote)
  writeLines("this is not parquet", file.path(remote, "hyperliquid/perp_l2_book/date=2026-11-22/cf-2.parquet"))
  d1 <- c(.bk_rows_d1(DAY, 0:2), .bk_rows_d1("2026-11-23", 0))
  stage <- withr::local_tempdir()
  r <- .bk_run(.bk_client(d1, remote), stage)
  expect_equal(r$status, 3L)
  expect_match(r$undecided, DAY)
  expect_false(any(grepl("date=2026-11-22", r$staged)))
  expect_true(any(grepl("date=2026-11-23", r$staged)))          # the other day was still done
  expect_equal(r$days$built, c(0L, 1L))
})

test_that("a listing error is exit 3 (never 'absent'), and a failed run still outranks it with 1", {
  d1 <- c(.bk_rows_d1("2026-11-21", 0), .bk_rows_d1(DAY, 0))
  cl <- .bk_client(d1, withr::local_tempdir())
  attr(cl, "state")$hf_fail <- "date=2026-11-21"
  r <- .bk_run(cl, withr::local_tempdir())
  expect_equal(r$status, 3L)
  expect_equal(r$days$built, c(0L, 1L))
  d1b <- d1
  d1b[[.bk_time(DAY, 0)]] <- substr(d1b[[.bk_time(DAY, 0)]], 3, 99999L)       # a corrupt row
  cl2 <- .bk_client(d1b, withr::local_tempdir())
  attr(cl2, "state")$hf_fail <- "date=2026-11-21"
  expect_equal(.bk_run(cl2, withr::local_tempdir())$status, 1L)
})

test_that("an unreadable, corrupt, mis-keyed or vanished row makes the run 1; the rest is still staged", {
  d1 <- .bk_rows_d1(DAY, 0:4)
  d1[[.bk_time(DAY, 1)]] <- list(error = TRUE)                                       # connection reset
  d1[[.bk_time(DAY, 2)]] <- substr(d1[[.bk_time(DAY, 2)]], 5, 99999L)                # header cut
  d1[[.bk_time(DAY, 3)]] <- .bk_value(.bk_time(DAY, 9))                              # filed under the wrong slot
  stage <- withr::local_tempdir()
  r <- .bk_run(.bk_client(d1, withr::local_tempdir()), stage)
  expect_equal(r$status, 1L)
  expect_equal(c(r$days$built, r$days$unreadable, r$days$corrupt), c(2L, 1L, 2L))
  expect_equal(nrow(.bk_read(stage, "perp_l2_book", DAY)), 12L)
})

test_that("a merge that drops rows stops the publish of that day; the guard itself is checked on planted merges", {
  remote <- withr::local_tempdir()
  stage1 <- withr::local_tempdir()
  .bk_run(.bk_client(.bk_rows_d1(DAY, 0:2), remote), stage1)
  .bk_publish(stage1, remote)
  d1 <- c(.bk_rows_d1(DAY, 0:3), .bk_rows_d1("2026-11-23", 0))
  dropping <- function(old, new, key_cols) {
    m <- hl_book_merge(old, new, key_cols)
    # loses a whole published run from BOTH tables, so the two stay consistent with each
    # other and only the merge guard can notice
    if (!is.null(old) && nrow(m) > 1L) m[m$run_time != min(m$run_time), ] else m
  }
  stage <- withr::local_tempdir()
  r <- .bk_run(.bk_client(d1, remote), stage, merge_fn = dropping)
  expect_equal(r$status, 1L)
  expect_false(any(grepl("date=2026-11-22", r$staged)))
  expect_equal(r$days$guard, c(1L, 0L))
  expect_true(any(grepl("date=2026-11-23", r$staged)))
  # the guard: fewer rows, a lost key, and a safe superset
  old <- dplyr::tibble(run_time = as.POSIXct(1:3, tz = "UTC"), coin = "BTC", pass = 0L)
  expect_match(hl_book_guard(old, old[1:2, ], c("run_time", "coin", "pass")), "2 rows, the published one has 3")
  swapped <- old; swapped$run_time[3] <- as.POSIXct(99, tz = "UTC")
  expect_match(hl_book_guard(old, swapped, c("run_time", "coin", "pass")), "missing")
  expect_null(hl_book_guard(old, dplyr::bind_rows(old, old[1, ] |> dplyr::mutate(pass = 1L)), c("run_time", "coin", "pass")))
  expect_null(hl_book_guard(NULL, old, c("run_time", "coin", "pass")))
})

test_that("published files that disagree with each other stop that day (1), not silently merged", {
  remote <- withr::local_tempdir()
  stage1 <- withr::local_tempdir()
  .bk_run(.bk_client(.bk_rows_d1(DAY, 0:2), remote), stage1)
  .bk_publish(stage1, remote)
  p <- file.path(remote, "hyperliquid/perp_l2_book/date=2026-11-22/cf-2.parquet")
  b <- .book_norm(arrow::read_parquet(p))
  arrow::write_parquet(b[b$run_time != min(b$run_time), ], p)                # one run's snapshots vanished
  r <- .bk_run(.bk_client(.bk_rows_d1(DAY, 0:3), remote), withr::local_tempdir())
  expect_equal(r$status, 1L)
  expect_equal(r$days$guard, 1L)
  expect_length(r$staged, 0L)
})

test_that("the D1 buffer alert fires over its size, and only then", {
  cl <- .bk_client(.bk_rows_d1(DAY, 0), withr::local_tempdir())
  attr(cl, "state")$bytes <- 400e6
  expect_equal(.bk_run(cl, withr::local_tempdir())$status, 1L)
  attr(cl, "state")$bytes <- 50e6
  expect_equal(.bk_run(cl, withr::local_tempdir())$status, 0L)
})

test_that("a D1 size query that fails is exit 3 (could not check), not 'under the limit'; a failure still outranks it", {
  cl <- .bk_client(.bk_rows_d1(DAY, 0), withr::local_tempdir())
  cl$d1_bytes <- function() stop("D1 size query failed")
  stage <- withr::local_tempdir()
  r <- .bk_run(cl, stage)
  expect_equal(r$status, 3L)
  expect_match(r$undecided, "buffer size could not be read")
  expect_gt(length(r$staged), 0L)                                     # staging of readable days goes on
  cl2 <- .bk_client(.bk_rows_d1(DAY, 0), withr::local_tempdir())
  cl2$d1_bytes <- function() stop("D1 size query failed")
  attr(cl2, "state")$d1[[.bk_time(DAY, 0)]] <- "not a framed row"   # an unreadable row: a failure (1)
  expect_equal(.bk_run(cl2, withr::local_tempdir())$status, 1L)
})

test_that("a refused 200 reply makes the drain exit 1, and a drain without one stays 0", {
  refused_reply <- function(cn, p, sf) list(status = 200L, text = "<html>200 but not JSON</html>")
  cl <- .bk_client(.bk_rows_d1(DAY, 0, reply = refused_reply), withr::local_tempdir())
  r <- .bk_run(cl, withr::local_tempdir())
  expect_equal(r$status, 1L)
  expect_equal(r$days$unparsed, 6L)
  cl0 <- .bk_client(.bk_rows_d1(DAY, 0), withr::local_tempdir())
  expect_equal(.bk_run(cl0, withr::local_tempdir())$status, 0L)
})

test_that("ack deletes only what Hugging Face provably holds, run by run", {
  remote <- withr::local_tempdir()
  stage <- withr::local_tempdir()
  cl <- .bk_client(.bk_rows_d1(DAY, 0:2), remote)
  .bk_run(cl, stage)
  # before the upload nothing is on HF: nothing may be deleted
  a0 <- suppressMessages(hl_book_ack_run(cl, withr::local_tempdir()))
  expect_equal(c(a0$status, a0$deleted, a0$kept), c(0L, 0L, 3L))
  .bk_publish(stage, remote)
  # two newer runs arrived after the drain: they stay
  attr(cl, "state")$d1 <- c(attr(cl, "state")$d1, .bk_rows_d1(DAY, 3:4))
  a1 <- suppressMessages(hl_book_ack_run(cl, withr::local_tempdir()))
  expect_equal(c(a1$status, a1$deleted, a1$kept), c(0L, 3L, 2L))
  expect_equal(sort(attr(cl, "state")$deleted), .bk_time(DAY, 0:2))
  expect_equal(names(attr(cl, "state")$d1), .bk_time(DAY, 3:4))
})

test_that("ack deletes nothing when a published day is inconsistent or cannot be read", {
  remote <- withr::local_tempdir()
  stage <- withr::local_tempdir()
  cl <- .bk_client(.bk_rows_d1(DAY, 0:2), remote)
  .bk_run(cl, stage)
  .bk_publish(stage, remote)
  # HF cannot be listed: INDETERMINATE, nothing deleted
  attr(cl, "state")$hf_fail <- "date=2026-11-22"
  a <- suppressMessages(hl_book_ack_run(cl, withr::local_tempdir()))
  expect_equal(a$status, 3L)
  expect_length(attr(cl, "state")$deleted, 0L)
  # the control: without the fault the same call deletes
  attr(cl, "state")$hf_fail <- character()
  # one run's snapshots missing from the book file: nothing of that day is deleted
  p <- file.path(remote, "hyperliquid/perp_l2_book/date=2026-11-22/cf-2.parquet")
  b <- .book_norm(arrow::read_parquet(p))
  arrow::write_parquet(b[b$run_time != max(b$run_time), ], p)
  a2 <- suppressMessages(hl_book_ack_run(cl, withr::local_tempdir()))
  expect_equal(a2$status, 1L)
  expect_length(attr(cl, "state")$deleted, 0L)
  arrow::write_parquet(b, p)
  a3 <- suppressMessages(hl_book_ack_run(cl, withr::local_tempdir()))
  expect_equal(c(a3$status, a3$deleted), c(0L, 3L))
})

test_that("keys that are not ISO times are ignored, not read", {
  d1 <- c(.bk_rows_d1(DAY, 0), list("junk" = "x", "2026-11-22T00:05" = "y"))
  cl <- .bk_client(d1, withr::local_tempdir())
  r <- .bk_run(cl, withr::local_tempdir())
  expect_equal(r$status, 0L)
  expect_equal(attr(cl, "state")$gets, .bk_time(DAY, 0))
})

# ── The real HTTP functions, with stubbed responses (.bk_mock is in helper-hl-l2book.R) ──
test_that("through the real listing and download: 200 = present, 404 = absent, 500 = exit 3; a bigger old file survives", {
  remote <- withr::local_tempdir()
  stage1 <- withr::local_tempdir()
  .bk_run(.bk_client(.bk_rows_d1(DAY, 0:2), remote), stage1)             # 3 runs published on DAY
  .bk_publish(stage1, remote)
  published <- .book_norm(arrow::read_parquet(file.path(remote, "hyperliquid/perp_l2_book/date=2026-11-22/cf-2.parquet")))
  state <- new.env()
  state$list_status <- list()
  # D1 holds ONE new run for DAY (fewer than the published file) and one for a new day
  d1 <- c(.bk_rows_d1(DAY, 3), .bk_rows_d1("2026-11-23", 0))
  fake <- .bk_client(d1, remote)
  client <- c(fake[c("d1_list", "d1_get", "d1_bytes", "d1_delete")], hl_book_hf_client())
  stage <- withr::local_tempdir()
  r <- httr2::with_mocked_responses(.bk_mock(remote, state), .bk_run(client, stage))
  expect_equal(r$status, 0L)
  now <- .book_norm(arrow::read_parquet(file.path(stage, "hyperliquid/perp_l2_book/date=2026-11-22/cf-2.parquet")))
  expect_equal(nrow(now), 4L * 6L)
  expect_equal(now[now$run_time %in% published$run_time, ], published, ignore_attr = TRUE)   # unchanged
  expect_true(file.exists(file.path(stage, "hyperliquid/perp_l2_book/date=2026-11-23/cf-2.parquet")))  # 404 = absent: new day written
  # a 500 on the listing of one day: that day is exit 3 and nothing is staged for it, never "absent"
  state$list_status <- list("hyperliquid/perp_l2_book/date=2026-11-22" = 500L)
  stage2 <- withr::local_tempdir()
  fake2 <- .bk_client(d1, remote)
  client2 <- c(fake2[c("d1_list", "d1_get", "d1_bytes", "d1_delete")], hl_book_hf_client())
  r2 <- httr2::with_mocked_responses(.bk_mock(remote, state), .bk_run(client2, stage2))
  expect_equal(r2$status, 3L)
  expect_match(r2$undecided, "HTTP 500")
  expect_false(any(grepl("date=2026-11-22", r2$staged)))
})

test_that("the back-off option reaches the Hugging Face listing; an explicit back-off still wins", {
  # A mocked response is not retried by httr2, so this runs against the local fake server, where
  # a persistent 500 is really retried and the back-off function is really called between tries.
  path <- "hyperliquid/perp_l2_book"
  srv <- .fake_hf_server(stats::setNames(list(list(list(status = 500L, body = "boom"))), .srv_list_path(path)))
  calls <- 0L
  explicit <- 0L
  withr::local_options(hl_drain_retry_backoff = function(i) { calls <<- calls + 1L; 0 })
  hf <- hl_drain_hf_client(hf_base = srv$base)           # no backoff argument: the option is the default
  expect_error(hf$hf_list(path), "HTTP 500")
  expect_gt(calls, 0L)                                   # the option's function was used between tries
  expect_equal(explicit, 0L)
  hf2 <- hl_drain_hf_client(hf_base = srv$base, backoff = function(i) { explicit <<- explicit + 1L; 0 })
  before <- calls
  expect_error(hf2$hf_list(path), "HTTP 500")
  expect_gt(explicit, 0L)                                # an explicit back-off still wins
  expect_equal(calls, before)
})

test_that("a download that fails after a successful listing aborts the day (exit 3), it is not read as absent", {
  remote <- withr::local_tempdir()
  stage1 <- withr::local_tempdir()
  .bk_run(.bk_client(.bk_rows_d1(DAY, 0:1), remote), stage1)
  .bk_publish(stage1, remote)
  state <- new.env()
  state$list_status <- list()
  mock <- .bk_mock(remote, state)
  flaky <- function(req) if (grepl("/resolve/main/", req$url)) httr2::response(status_code = 500L, body = raw(0)) else mock(req)
  fake <- .bk_client(.bk_rows_d1(DAY, 2), remote)
  client <- c(fake[c("d1_list", "d1_get", "d1_bytes", "d1_delete")], hl_book_hf_client())
  r <- httr2::with_mocked_responses(flaky, .bk_run(client, withr::local_tempdir()))
  expect_equal(r$status, 3L)
  expect_length(r$staged, 0L)
})

test_that("the D1 client sends string params, never the token in the body, and aborts on any failure", {
  seen <- new.env()
  seen$reqs <- list()
  ok <- function(results) httr2::response(status_code = 200L, headers = list(`content-type` = "application/json"),
    body = charToRaw(as.character(jsonlite::toJSON(list(success = TRUE, result = list(list(success = TRUE, results = results))),
                                                   auto_unbox = TRUE))))
  mock <- function(req) {
    seen$reqs[[length(seen$reqs) + 1L]] <- list(url = req$url, body = req$body$data, auth = req$headers$Authorization)
    sql <- req$body$data$sql
    if (grepl("^SELECT run_time FROM", sql)) return(ok(list(list(run_time = "a"), list(run_time = "b"))))
    if (grepl("^SELECT run_time, body", sql)) return(ok(list(list(run_time = "a", body = "line1\nbody"))))
    if (grepl("SUM\\(LENGTH", sql)) return(ok(list(list(bytes = 1234))))
    ok(list())
  }
  cl <- hl_book_d1_client("ACCT", "DB", "SECRET-TOKEN", pace = function() invisible(NULL))
  httr2::with_mocked_responses(mock, {
    expect_equal(cl$d1_list(), c("a", "b"))
    g <- cl$d1_get(c("a", "b"))
    expect_equal(g$body, "line1\nbody")
    expect_equal(cl$d1_bytes(), 1234)
    cl$d1_delete(sprintf("2026-11-22T00:%02d:00.000Z", 0:119 %% 60))
  })
  expect_match(seen$reqs[[1]]$url, "accounts/ACCT/d1/database/DB/query$")
  get_req <- seen$reqs[[2]]$body
  expect_equal(unlist(get_req$params), c("a", "b"))
  expect_match(get_req$sql, "IN \\(\\?,\\?\\)")
  expect_false(grepl("SECRET-TOKEN", jsonlite::toJSON(get_req, auto_unbox = TRUE), fixed = TRUE))
  dels <- Filter(function(x) grepl("^DELETE", x$body$sql), seen$reqs)
  expect_length(dels, 3L)                                                  # 120 keys = 50 + 50 + 20
  expect_equal(vapply(dels, function(x) length(x$body$params), 1L), c(50L, 50L, 20L))
  # failures abort with the project's class, and the token is not in the message
  for (resp in list(httr2::response(status_code = 500L, body = raw(0)),
                    httr2::response(status_code = 403L, body = raw(0)),
                    httr2::response(status_code = 200L, headers = list(`content-type` = "application/json"),
                                    body = charToRaw('{"success":false,"result":[]}')))) {
    e <- tryCatch(httr2::with_mocked_responses(function(req) resp, cl$d1_list()), error = function(e) e)
    expect_s3_class(e, "hl_drain_http_error")
    expect_false(grepl("SECRET-TOKEN", conditionMessage(e), fixed = TRUE))
  }
})

test_that("the command line: usage 2, not configured 3 (secrets never printed), stage and ack with a fake client", {
  expect_equal(suppressMessages(.book_main("--bogus")), 2L)
  expect_equal(suppressMessages(.book_main("--mode=nuke")), 2L)
  expect_equal(suppressMessages(.book_main(character(), env = function(v, unset) "")), 3L)
  msg <- testthat::capture_messages(.book_main(character(), env = function(v, unset) if (v == "CF_D1_API_TOKEN") "" else "SECRET-ACCOUNT"))
  expect_match(paste(msg, collapse = ""), "CF_D1_API_TOKEN")
  expect_false(grepl("SECRET-ACCOUNT", paste(msg, collapse = ""), fixed = TRUE))
  out <- withr::local_tempdir()
  remote <- withr::local_tempdir()
  cl <- .bk_client(.bk_rows_d1(DAY, 0), remote)
  printed <- capture.output(st <- suppressMessages(.book_main(paste0("--out-dir=", out), client = cl)))
  expect_gt(length(printed), 0L)
  expect_equal(st, 0L)
  expect_true(file.exists(file.path(out, "hyperliquid/perp_l2_book_runs/date=2026-11-22/cf-2.parquet")))
  .bk_publish(out, remote)
  expect_equal(suppressMessages(.book_main("--mode=ack", client = cl)), 0L)
  expect_equal(attr(cl, "state")$deleted, .bk_time(DAY, 0))
  broken <- list(d1_list = function() stop("D1 query failed (HTTP 403)"))
  expect_equal(suppressMessages(.book_main(paste0("--out-dir=", out), client = broken)), 3L)
  expect_equal(suppressMessages(.book_main("--mode=ack", client = broken)), 3L)
})
