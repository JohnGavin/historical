testthat::local_edition(3)
source(here::here("scripts", "hl_day_partitions.R"))

# scripts/hl_day_partitions.R (#1103): per-day files for perp_1m / perp_5m and the publish
# protection. The listing and download functions are the REAL ones (hl_drain_hf_client), run
# against a local HTTP server that answers 200, 404 and 500 on demand (helper-hl-fake-hf-server.R).
# The retry back-off is injected as zero, so a persistent 500 does not sleep.

# `n` one-minute bars of one market from `start` (UTC), values set by `close0`.
.bars <- function(coin, start, n, step_min = 1, close0 = 100, dex = "") {
  t0 <- as.POSIXct(start, tz = "UTC")
  tm <- t0 + (seq_len(n) - 1L) * step_min * 60
  data.frame(time = tm, dex = dex, coin = coin, open = close0, high = close0 + 1, low = close0 - 1,
             close = close0, volume_base = 1, n_trades = 3, stringsAsFactors = FALSE)
}
.stage <- function() withr::local_tempdir(.local_envir = parent.frame())
.no_sleep_client <- function(srv) hl_drain_hf_client(hf_base = srv$base, backoff = function(i) 0)

REL_1M_D1 <- "hyperliquid/perp_1m/date=2026-11-30"
.exists_routes <- function(day, df, status = 200L, rel_dir = sprintf("hyperliquid/perp_1m/date=%s", day)) {
  stats::setNames(
    list(list(list(status = 200L, body = .srv_list_json(file.path(rel_dir, "part.parquet")))),
         list(list(status = status, body = .parquet_raw(df)))),
    c(.srv_list_path(rel_dir), .srv_file_path(file.path(rel_dir, "part.parquet"))))
}

test_that("day file paths, retention and the fetcher's start come from one place", {
  expect_identical(hl_part_path("perp_1m", "2026-11-30"), "hyperliquid/perp_1m/date=2026-11-30/part.parquet")
  expect_identical(hl_part_path("perp_5m", "2026-11-30"), "hyperliquid/perp_5m/date=2026-11-30/part.parquet")
  expect_equal(hl_part_retention_days("perp_5m"), HL_CANDLE_PAGE_MAX * 5 / 1440)       # 17.36 days
  expect_equal(hl_part_retention_days("perp_1m"), HL_CANDLE_PAGE_MAX / 1440)           # 3.47 days
  expect_equal(hl_part_start_date("perp_5m", as.Date("2026-11-30")), as.Date("2026-11-12"))  # 18 days back
  expect_equal(hl_part_start_date("perp_1m", as.Date("2026-11-30")), as.Date("2026-11-26"))  # 4 days back
  expect_error(hl_part_path("perp_15m", "2026-11-30"), class = "hl_part_bad_table")
})

test_that("the fetcher allows 1m and 5m bars with their own file names", {
  expect_equal(HL_INTERVALS[["1m"]], 60000)
  expect_equal(HL_INTERVALS[["5m"]], 300000)
  expect_no_error(hl_check_interval("1m"))
  expect_no_error(hl_check_interval("5m"))
  expect_equal(basename(hl_bars_path("o", "perp", "1m")), "perp_1m.parquet")
  expect_equal(basename(hl_bars_path("o", "perp", "5m")), "perp_5m.parquet")
  expect_equal(HL_DEFAULT_INTERVALS, c("1d", "1h"))        # opt-in
  expect_setequal(names(HL_PART_TABLES), c("perp_1m", "perp_5m"))
})

test_that("merge: new bars win, old bars survive, the result is the union in key order", {
  old <- .bars("BTC", "2026-11-30 00:00:00", 5, close0 = 100)
  new <- .bars("BTC", "2026-11-30 00:03:00", 5, close0 = 200)
  m <- hl_part_merge(new, old)
  expect_equal(nrow(m), 8L)
  expect_equal(m$close[1:3], rep(100, 3))                 # old-only bars unchanged
  expect_equal(m$close[4:8], rep(200, 5))                 # overlap and new: new wins
  expect_false(is.unsorted(m$time))
})

test_that("the guard is red for a merge that loses an old key, an old row count, or a fetched key", {
  old <- .bars("BTC", "2026-11-30 00:00:00", 5)
  new <- .bars("BTC", "2026-11-30 00:03:00", 5)
  expect_length(hl_part_guard(old, hl_part_merge(new, old), new), 0L)
  expect_match(hl_part_guard(old, new, new), "old key", all = FALSE)
  expect_match(hl_part_guard(old, old[1:2, ], new[0, ]), "rows fell from 5 to 2", all = FALSE)
  expect_match(hl_part_guard(old[0, ], new[1:3, ], new), "fetched key")
})

# ── publish, through the real listing/download functions ────────────────────

test_that("a new day (listing 404) is staged as a new day file, nothing else", {
  srv <- .fake_hf_server(list())
  st <- .stage()
  new <- .bars("BTC", "2026-11-30 00:00:00", 10)
  r <- hl_part_publish(.no_sleep_client(srv), new, "perp_1m", st, work_dir = .stage())
  expect_identical(r$status, 0L)
  expect_identical(list.files(st, recursive = TRUE), "hyperliquid/perp_1m/date=2026-11-30/part.parquet")
  expect_equal(nrow(arrow::read_parquet(file.path(st, "hyperliquid/perp_1m/date=2026-11-30/part.parquet"))), 10L)
  expect_false(r$days$existed)
  expect_equal(srv$hits(.srv_list_path(REL_1M_D1)), 1L)         # the day folder was listed
})

test_that("an existing day with MORE bars than the new fetch survives a re-run, bars unchanged", {
  old <- .bars("BTC", "2026-11-30 00:00:00", 60, close0 = 100)                 # 60 bars on the hub
  new <- .bars("BTC", "2026-11-30 00:50:00", 10, close0 = 100)                 # the fetch holds only the last 10
  srv <- .fake_hf_server(.exists_routes("2026-11-30", old))
  st <- .stage()
  r <- hl_part_publish(.no_sleep_client(srv), new, "perp_1m", st, work_dir = .stage())
  expect_identical(r$status, 0L)
  expect_true(r$days$existed)
  expect_equal(r$days$old_rows, 60L)
  # the identical re-run changes nothing, so nothing is staged (and nothing is lost)
  expect_length(list.files(st, recursive = TRUE), 0L)
  # a re-run with one changed bar stages the day: 60 rows, the 50 older bars byte-for-byte as before
  new2 <- new; new2$close[1] <- 999
  r2 <- hl_part_publish(.no_sleep_client(srv), new2, "perp_1m", st, work_dir = .stage())
  expect_identical(r2$status, 0L)
  got <- arrow::read_parquet(file.path(st, "hyperliquid/perp_1m/date=2026-11-30/part.parquet"))
  expect_equal(nrow(got), 60L)
  expect_equal(as.data.frame(got[1:50, names(old)]), old[1:50, ], ignore_attr = TRUE)
  expect_equal(got$close[51], 999)
  expect_true(srv$hits(.srv_file_path(file.path(REL_1M_D1, "part.parquet"))) >= 1L)   # it was downloaded
})

test_that("a listing that shows the folder without the day file is a new day, not an error", {
  srv <- .fake_hf_server(stats::setNames(list(list(list(status = 200L, body = .srv_list_json("hyperliquid/perp_1m/date=2026-11-30/other.txt")))),
                                         .srv_list_path(REL_1M_D1)))
  st <- .stage()
  r <- hl_part_publish(.no_sleep_client(srv), .bars("BTC", "2026-11-30 00:00:00", 3), "perp_1m", st, work_dir = .stage())
  expect_identical(r$status, 0L)
  expect_false(r$days$existed)
})

test_that("a listing that keeps failing with 500 is exit 3, publishes nothing, and does not sleep", {
  srv <- .fake_hf_server(stats::setNames(list(list(list(status = 500L, body = "boom"))), .srv_list_path(REL_1M_D1)))
  st <- .stage()
  t0 <- Sys.time()
  r <- hl_part_publish(.no_sleep_client(srv), .bars("BTC", "2026-11-30 00:00:00", 3), "perp_1m", st, work_dir = .stage())
  expect_identical(r$status, 3L)
  expect_match(r$why, "listing failed")
  expect_match(r$why, "HTTP 500")
  expect_length(list.files(st, recursive = TRUE), 0L)
  expect_equal(srv$hits(.srv_list_path(REL_1M_D1)), 3L)                      # retried 3 times ...
  expect_lt(as.numeric(Sys.time() - t0, units = "secs"), 5)                  # ... without waiting
})

test_that("a transient 500 followed by 200 is retried and succeeds", {
  old <- .bars("BTC", "2026-11-30 00:00:00", 10)
  rt <- .exists_routes("2026-11-30", old)
  rt[[1]] <- list(list(status = 500L, body = "x"), rt[[1]][[1]])
  srv <- .fake_hf_server(rt)
  st <- .stage()
  r <- hl_part_publish(.no_sleep_client(srv), .bars("BTC", "2026-11-30 00:05:00", 10), "perp_1m", st, work_dir = .stage())
  expect_identical(r$status, 0L)
  expect_equal(srv$hits(.srv_list_path(REL_1M_D1)), 2L)
})

test_that("the HTTP status is a field of the abort, so no caller matches message text", {
  srv <- .fake_hf_server(stats::setNames(list(list(list(status = 503L, body = "x"))), .srv_list_path("hyperliquid/some")))
  cl <- .no_sleep_client(srv)
  e <- tryCatch(cl$hf_list("hyperliquid/some"), error = function(e) e)
  expect_s3_class(e, "hl_drain_http_error")
  expect_identical(e$status, 503L)
  expect_identical(cl$hf_list("hyperliquid/none"), character())               # 404 = no such folder
})

test_that("an existing day whose download fails is exit 3 and publishes nothing", {
  old <- .bars("BTC", "2026-11-30 00:00:00", 10)
  srv <- .fake_hf_server(.exists_routes("2026-11-30", old, status = 500L))
  st <- .stage()
  r <- hl_part_publish(.no_sleep_client(srv), .bars("BTC", "2026-11-30 00:05:00", 10), "perp_1m", st, work_dir = .stage())
  expect_identical(r$status, 3L)
  expect_match(r$why, "existing day file cannot be read")
  expect_length(list.files(st, recursive = TRUE), 0L)
})

test_that("an UNREADABLE existing day file is exit 3 and publishes nothing (planted fault)", {
  rt <- .exists_routes("2026-11-30", .bars("BTC", "2026-11-30 00:00:00", 3))
  rt[[2]] <- list(list(status = 200L, body = charToRaw("this is not a parquet file")))
  srv <- .fake_hf_server(rt)
  st <- .stage()
  r <- hl_part_publish(.no_sleep_client(srv), .bars("BTC", "2026-11-30 00:05:00", 10), "perp_1m", st, work_dir = .stage())
  expect_identical(r$status, 3L)
  expect_match(r$why, "cannot be read")
  expect_length(list.files(st, recursive = TRUE), 0L)
})

test_that("a merge that drops rows is exit 1 and publishes nothing (planted fault)", {
  old <- .bars("BTC", "2026-11-30 00:00:00", 60)
  srv <- .fake_hf_server(.exists_routes("2026-11-30", old))
  st <- .stage()
  drops_old <- function(new, old) new                                    # forgets every old-only bar
  r <- hl_part_publish(.no_sleep_client(srv), .bars("BTC", "2026-11-30 00:50:00", 10), "perp_1m", st,
                       work_dir = .stage(), merge_fn = drops_old)
  expect_identical(r$status, 1L)
  expect_match(r$why, "old key")
  expect_identical(r$days$verdict, "FAIL")
  expect_length(list.files(st, recursive = TRUE), 0L)
  # and a merge that drops fetched bars of a NEW day
  srv2 <- .fake_hf_server(list())
  drops_new <- function(new, old) new[seq_len(nrow(new) %/% 2L), , drop = FALSE]
  r2 <- hl_part_publish(.no_sleep_client(srv2), .bars("BTC", "2026-11-30 00:00:00", 10), "perp_1m", st,
                        work_dir = .stage(), merge_fn = drops_new)
  expect_identical(r2$status, 1L)
  expect_match(r2$why, "fetched key")
  expect_length(list.files(st, recursive = TRUE), 0L)
})

test_that("all or nothing: one undecided day stops the days that were fine", {
  d1 <- .bars("BTC", "2026-11-29 23:58:00", 4)                           # spans 29th and 30th
  rt <- list(list(list(status = 500L, body = "x")))
  names(rt) <- .srv_list_path("hyperliquid/perp_1m/date=2026-11-30")
  srv <- .fake_hf_server(rt)                                             # the 29th lists 404 (new), the 30th 500s
  st <- .stage()
  r <- hl_part_publish(.no_sleep_client(srv), d1, "perp_1m", st, work_dir = .stage())
  expect_identical(r$status, 3L)
  expect_length(list.files(st, recursive = TRUE), 0L)
})

test_that("bars of two UTC days become two day files", {
  srv <- .fake_hf_server(list())
  st <- .stage()
  r <- hl_part_publish(.no_sleep_client(srv), .bars("BTC", "2026-11-29 23:58:00", 4), "perp_1m", st, work_dir = .stage())
  expect_identical(r$status, 0L)
  expect_setequal(list.files(st, recursive = TRUE),
                  c("hyperliquid/perp_1m/date=2026-11-29/part.parquet", "hyperliquid/perp_1m/date=2026-11-30/part.parquet"))
  expect_equal(nrow(arrow::read_parquet(file.path(st, "hyperliquid/perp_1m/date=2026-11-29/part.parquet"))), 2L)
})

test_that("an empty or missing fetch, or missing keys, is not published", {
  srv <- .fake_hf_server(list())
  st <- .stage()
  cl <- .no_sleep_client(srv)
  expect_identical(hl_part_publish(cl, .bars("BTC", "2026-11-30 00:00:00", 3)[0, ], "perp_1m", st)$status, 3L)
  expect_identical(hl_part_publish(cl, NULL, "perp_1m", st)$status, 3L)
  bad <- .bars("BTC", "2026-11-30 00:00:00", 3); bad$coin[2] <- NA
  expect_identical(hl_part_publish(cl, bad, "perp_1m", st)$status, 1L)
  expect_error(hl_part_publish(cl, .bars("BTC", "2026-11-30 00:00:00", 3), "perp_15m", st), class = "hl_part_bad_table")
  expect_length(list.files(st, recursive = TRUE), 0L)
})

# ── the weekly stage set ────────────────────────────────────────────────────

test_that("the weekly stage set never takes perp_1m or perp_5m as whole-table files (F2)", {
  from <- withr::local_tempdir(); to <- withr::local_tempdir()
  for (t in c("perp_daily", "perp_15m", "perp_1m", "perp_5m")) arrow::write_parquet(data.frame(a = 1), file.path(from, paste0(t, ".parquet")))
  copied <- hl_part_stage_tables(from, to)
  expect_setequal(copied, c("perp_daily.parquet", "perp_15m.parquet"))
  expect_setequal(list.files(to), c("perp_daily.parquet", "perp_15m.parquet"))
})

# ── the command line ────────────────────────────────────────────────────────

test_that("publish reads the fetcher's table; a missing table is exit 3; usage errors are 2", {
  srv <- .fake_hf_server(list())
  cl <- .no_sleep_client(srv)
  from <- withr::local_tempdir(); st <- withr::local_tempdir()
  expect_identical(suppressMessages(.part_main(c("publish", "--table=perp_1m", paste0("--from=", from), paste0("--stage=", st)), client = cl)), 3L)
  arrow::write_parquet(.bars("BTC", "2026-11-30 00:00:00", 5), file.path(from, "perp_1m.parquet"))
  out <- utils::capture.output(code <- .part_main(c("publish", "--table=perp_1m", paste0("--from=", from), paste0("--stage=", st)), client = cl))
  expect_identical(code, 0L)
  expect_true(file.exists(file.path(st, "hyperliquid/perp_1m/date=2026-11-30/part.parquet")))
  expect_identical(suppressMessages(.part_main(character())), 2L)
  expect_identical(suppressMessages(.part_main(c("publish", "--table=perp_1m"))), 2L)
  expect_identical(suppressMessages(.part_main(c("publish", "--table=nope", "--from=a", "--stage=b"))), 2L)
  out <- utils::capture.output(code <- .part_main(c("start-date", "--table=perp_5m"), today = as.Date("2026-11-30")))
  expect_identical(out, "2026-11-12")
})
