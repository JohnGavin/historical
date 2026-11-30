testthat::local_edition(3)
source(here::here("scripts", "hl_bar_gap_check.R"))

# scripts/hl_bar_gap_check.R (#1103): the per-market, per-day gap check on perp_1m. The day files
# are read through the real listing/download functions against a local HTTP server.

.NOW <- as.POSIXct("2026-12-01 12:00:00", tz = "UTC")       # window of 3 days: 11-28, 11-29, 11-30

# Minute bars of one coin on one day, from `from_min` to the end of the day, minus `drop` minutes.
.day_bars <- function(coin, day, from_min = 0L, drop = integer()) {
  m <- setdiff(seq.int(from_min, 1439L), drop)
  data.frame(coin = coin, time = as.POSIXct(paste(day, "00:00:00"), tz = "UTC") + m * 60,
             dex = "", stringsAsFactors = FALSE)
}
.judge <- function(bars, coins = "BTC") hl_bargap_judge(bars, coins, c("2026-11-28", "2026-11-29", "2026-11-30"), .NOW)

test_that("complete days PASS; the first day, starting mid-day, is INDETERMINATE (expected), not a pass or a fail", {
  b <- rbind(.day_bars("BTC", "2026-11-28", from_min = 13L * 60L), .day_bars("BTC", "2026-11-29"), .day_bars("BTC", "2026-11-30"))
  t <- .judge(b)
  expect_identical(t$verdict, c("INDETERMINATE", "PASS", "PASS"))
  expect_true(t$expected[1])
  expect_match(t$why[1], "first day in the data, partial: starts at 13:00")
  expect_identical(hl_bargap_status(t), 0L)
})

test_that("dropping bars FAILs (planted fault), and the verdict is red for the right reason", {
  b <- rbind(.day_bars("BTC", "2026-11-28"), .day_bars("BTC", "2026-11-29", drop = 100:250), .day_bars("BTC", "2026-11-30"))
  t <- .judge(b)
  expect_identical(t$verdict, c("PASS", "FAIL", "PASS"))
  expect_match(t$why[2], "151 of 1440 due minutes missing")
  expect_identical(hl_bargap_status(t), 1L)
  # restored: green
  b$time <- b$time
  ok <- rbind(.day_bars("BTC", "2026-11-28"), .day_bars("BTC", "2026-11-29"), .day_bars("BTC", "2026-11-30"))
  expect_identical(hl_bargap_status(.judge(ok)), 0L)
})

test_that("a hole after the first bar of the first day still FAILs; a few missing minutes under the limit pass", {
  b <- .day_bars("BTC", "2026-11-28", from_min = 600L, drop = 700:900)
  t <- hl_bargap_judge(b, "BTC", "2026-11-28", .NOW)
  expect_identical(t$verdict, "FAIL")
  few <- .day_bars("BTC", "2026-11-28", drop = c(5L, 77L, 300L))        # 3 of 1440 = 0.2%
  expect_identical(hl_bargap_judge(few, "BTC", "2026-11-28", .NOW)$verdict, "PASS")
})

test_that("a whole missing day after the first day FAILs; days before the first bar and today are not judged", {
  b <- rbind(.day_bars("BTC", "2026-11-29"), .day_bars("BTC", "2026-11-30")[0, ])
  t <- hl_bargap_judge(b, "BTC", c("2026-11-28", "2026-11-29", "2026-11-30", "2026-12-01"), .NOW)
  expect_identical(t$day, c("2026-11-29", "2026-11-30"))                   # 28th: before the first bar; 12-01: today
  expect_identical(t$verdict, c("PASS", "FAIL"))
  expect_equal(t$missing[2], 1440L)
})

test_that("a market with no bars at all, or nothing judged, is never a pass", {
  t <- .judge(.day_bars("BTC", "2026-11-29")[0, ], coins = "BTC")
  expect_identical(t$verdict, "INDETERMINATE")
  expect_false(t$expected)
  expect_identical(hl_bargap_status(t), 3L)
  only_partial <- hl_bargap_judge(.day_bars("BTC", "2026-11-30", from_min = 300L), "BTC", "2026-11-30", .NOW)
  expect_identical(hl_bargap_status(only_partial), 3L)                       # nothing PASSed: cannot say
})

test_that("a FAIL outranks an indeterminate cell", {
  t <- data.frame(verdict = c("FAIL", "INDETERMINATE", "PASS"), expected = c(FALSE, FALSE, FALSE))
  expect_identical(hl_bargap_status(t), 1L)
})

# ── through the real listing and download functions ─────────────────────────

.day_routes <- function(day, df) {
  rel_dir <- sprintf("hyperliquid/perp_1m/date=%s", day)
  stats::setNames(
    list(list(list(status = 200L, body = .srv_list_json(file.path(rel_dir, "part.parquet")))),
         list(list(status = 200L, body = .parquet_raw(df)))),
    c(.srv_list_path(rel_dir), .srv_file_path(file.path(rel_dir, "part.parquet"))))
}
.client <- function(srv) hl_drain_hf_client(hf_base = srv$base, backoff = function(i) 0)

test_that("the run reads the window's day files and passes a healthy history", {
  routes <- c(.day_routes("2026-11-28", .day_bars("BTC", "2026-11-28", from_min = 800L)),
              .day_routes("2026-11-29", .day_bars("BTC", "2026-11-29")),
              .day_routes("2026-11-30", .day_bars("BTC", "2026-11-30")))
  srv <- .fake_hf_server(routes)
  r <- hl_bargap_run(.client(srv), "BTC", .NOW, days = 3L)
  expect_identical(r$status, 0L)
  expect_identical(r$table$verdict, c("INDETERMINATE", "PASS", "PASS"))
})

test_that("the run FAILs on dropped bars read from the hub", {
  routes <- c(.day_routes("2026-11-29", .day_bars("BTC", "2026-11-29")),
              .day_routes("2026-11-30", .day_bars("BTC", "2026-11-30", drop = 0:400)))
  srv <- .fake_hf_server(routes)
  r <- hl_bargap_run(.client(srv), "BTC", .NOW, days = 3L)
  expect_identical(r$status, 1L)
})

test_that("a listing that keeps failing with 500 is exit 3 without sleeping; an unreadable day is exit 3", {
  srv <- .fake_hf_server(stats::setNames(list(list(list(status = 500L, body = "x"))),
                                         .srv_list_path("hyperliquid/perp_1m/date=2026-11-29")))
  t0 <- Sys.time()
  r <- hl_bargap_run(.client(srv), "BTC", .NOW, days = 3L)
  expect_identical(r$status, 3L)
  expect_match(r$why, "listing failed")
  expect_lt(as.numeric(Sys.time() - t0, units = "secs"), 5)
  rt <- .day_routes("2026-11-29", .day_bars("BTC", "2026-11-29"))
  rt[[2]] <- list(list(status = 200L, body = charToRaw("not parquet")))
  srv2 <- .fake_hf_server(rt)
  r2 <- hl_bargap_run(.client(srv2), "BTC", .NOW, days = 3L)
  expect_identical(r2$status, 3L)
  expect_match(r2$why, "cannot be read")
})

.trade_set_routes <- function(coins) {
  doc <- list(version = 1L, iso_week = "2026-W49",
              markets = lapply(coins, function(cn) list(dex = "", coin = cn, leg = FALSE, rank = 1L, selection = "member",
                                                        weeks_outside = 0L, last_counted_week = "2026-W49")))
  stats::setNames(
    list(list(list(status = 200L, body = .srv_list_json("hyperliquid/trade_set.json"))),
         list(list(status = 200L, body = as.character(jsonlite::toJSON(doc, auto_unbox = TRUE))))),
    c(.srv_list_path("hyperliquid"), .srv_file_path("hyperliquid/trade_set.json")))
}

test_that("the command reads the trade set from the hub; days before a market's first bar are not judged", {
  routes <- c(.trade_set_routes("BTC"),
              .day_routes("2026-11-29", .day_bars("BTC", "2026-11-29")),
              .day_routes("2026-11-30", .day_bars("BTC", "2026-11-30")))
  srv <- .fake_hf_server(routes)
  out <- utils::capture.output(code <- suppressMessages(.bargap_main("--days=3", client = .client(srv), now = .NOW)))
  expect_identical(code, 0L)       # the 28th has no file: BTC's first day is the 29th, full, then PASS, PASS
})

test_that("a healthy run is exit 0; no trade set is exit 3; usage errors are 2", {
  routes <- c(.trade_set_routes("BTC"),
              .day_routes("2026-11-28", .day_bars("BTC", "2026-11-28", from_min = 700L)),
              .day_routes("2026-11-29", .day_bars("BTC", "2026-11-29")),
              .day_routes("2026-11-30", .day_bars("BTC", "2026-11-30")))
  srv <- .fake_hf_server(routes)
  out <- utils::capture.output(code <- .bargap_main("--days=3", client = .client(srv), now = .NOW))
  expect_identical(code, 0L)
  srv2 <- .fake_hf_server(list())
  expect_identical(suppressMessages(.bargap_main("--days=3", client = .client(srv2), now = .NOW)), 3L)   # no trade set yet
  expect_identical(suppressMessages(.bargap_main("--bogus")), 2L)
  expect_identical(suppressMessages(.bargap_main("--days=0")), 2L)
})
