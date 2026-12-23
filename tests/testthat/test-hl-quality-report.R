testthat::local_edition(3)
source(here::here("R", "hl_quality.R"))
source(here::here("R", "hl_quality_report.R"))

# hl_quality_report(): the pure report logic (Refs #1099). No file, no network: the frames are
# built here and Q7 and Q8 are stubs.

.now <- as.POSIXct("2026-01-10 12:34:00", tz = "UTC")

# Four bars per market, ending at the last closed bar before .now.
.rbars <- function(table, coins = c("BTC", "ETH"), n = 4L) {
  grain <- HL_GATE_BARS$grain[HL_GATE_BARS$table == table]
  step <- HLQ_STEP_SECS[[grain]]
  end <- as.POSIXct(floor(as.numeric(.now) / step) * step - step, origin = "1970-01-01", tz = "UTC")
  g <- expand.grid(i = (n - 1L):0, coin = coins, stringsAsFactors = FALSE)
  d <- data.frame(coin = g$coin, open = 10, high = 12, low = 9, close = 11, volume_base = 5,
                  stringsAsFactors = FALSE)
  tt <- end - g$i * step
  if (grain == "1d") d$date <- as.Date(tt) else d$time <- tt
  d
}

.frames <- function(edit = list()) {
  f <- lapply(HL_GATE_BARS$table, function(t) {
    d <- .rbars(t)
    if (!is.null(edit[[t]])) d <- edit[[t]](d)
    if (is.null(d)) list(data = NULL, why = paste0(t, ": the file is missing")) else list(data = d, why = NULL)
  })
  stats::setNames(f, HL_GATE_BARS$table)
}

.q7_stub <- function(keep) {
  hl_q_result("Q7 peg outliers", "15m/1h/1d",
              hl_q_row("PAIR1", "PASS", kind = "judged", n_real_depeg_days = 0L))
}
.q8_stub <- function() {
  hl_q_result("Q8 trades vs bars", "15m",
              hl_q_row("PAIR1", "PASS", judged = 8L, failed = 0L, shortfall = 0L, excess = 0L,
                       no_trades = 0L, not_collected = 0L))
}
.report <- function(frames = .frames(), ...) {
  hl_quality_report(frames, .now, q7 = .q7_stub, q8 = .q8_stub, ...)
}

test_that("a clean set of frames reports status 0 and the nine checks of the job log", {
  r <- .report()
  expect_equal(r$status, 0L)
  expect_setequal(unique(r$counts$check),
                  c("Q1 gaps", "Q4 grains agree", "Q5 stale prices", "Q6 zero-volume bars",
                    "Q7 peg outliers", "Q8 trades vs bars", "Q9 freshness", "Q10 pre-listing bars",
                    "exempted untraded bars"))
  expect_true(all(unique(r$counts$check) %in% HLQ_CHECKS$label))
})

test_that("a table that could not be read gives NOT RUN rows and status 3, never 0", {
  r <- .report(.frames(list(perp_4h = function(d) NULL)))
  expect_equal(r$status, 3L)
  nr <- r$counts[r$counts$table == "perp_4h", ]
  expect_true(all(nr$result == "NOT RUN"))
  expect_setequal(nr$check, c("Q1 gaps", "Q10 pre-listing bars", "Q5 stale prices",
                              "Q6 zero-volume bars", "Q9 freshness", "exempted untraded bars"))
  expect_match(nr$note[1], "the file is missing")
})

test_that("a Q7 or Q8 that is not supplied gives a NOT RUN row, not a pass", {
  r <- hl_quality_report(.frames(), .now, q7 = NULL, q8 = .q8_stub)
  q7 <- r$counts[r$counts$check == "Q7 peg outliers", ]
  expect_equal(q7$result, "NOT RUN")
  expect_match(q7$note, "no Q7 function was supplied")
  expect_equal(r$status, 3L)
  r8 <- hl_quality_report(.frames(), .now, q7 = .q7_stub, q8 = NULL)
  expect_equal(r8$counts$result[r8$counts$check == "Q8 trades vs bars"], "NOT RUN")
})

test_that("keep_results = TRUE returns a Q1 FAIL for the market with a missing hourly bar, and no details", {
  gap <- function(d) d[!(d$coin == "BTC" & seq_len(nrow(d)) == 2L), ]
  r <- .report(.frames(list(perp_hourly = gap)), keep_results = TRUE)
  q1 <- Filter(function(e) e$check_id == "Q1" && e$scope == "perp_hourly", r$results)
  expect_length(q1, 1L)
  pm <- q1[[1]]$per_market
  expect_equal(pm$status[pm$market == "BTC"], "FAIL")
  expect_equal(pm$status[pm$market == "ETH"], "PASS")
  expect_null(q1[[1]]$details)
  expect_setequal(q1[[1]]$expected, c("BTC", "ETH"))
  q7 <- Filter(function(e) e$check_id == "Q7", r$results)
  expect_length(q7, 1L)                       # details are kept for Q7 only
  expect_equal(r$status, 0L)                  # Q1 does not block the report's own status
})

test_that("keep_results = FALSE returns no results", {
  expect_null(.report(keep_results = FALSE)$results)
  expect_type(.report(keep_results = TRUE)$results, "list")
})

test_that("collecting results changes neither the counts table nor the status", {
  gap <- function(d) d[!(d$coin == "BTC" & seq_len(nrow(d)) == 2L), ]
  fr <- .frames(list(perp_hourly = gap, perp_4h = function(d) NULL))
  off <- .report(fr, keep_results = FALSE)
  on <- .report(fr, keep_results = TRUE)
  expect_identical(on$status, off$status)
  expect_identical(on$counts, off$counts)
  expect_equal(on$status, 3L)
  # a week with nothing wrong stays 0 when results are collected
  expect_identical(.report(keep_results = TRUE)$status, 0L)
  expect_identical(.report(keep_results = TRUE)$counts, .report(keep_results = FALSE)$counts)
})

test_that("Q4 results carry the expected markets per comparison, from the one comparison table", {
  r <- .report(keep_results = TRUE)
  q4 <- Filter(function(e) e$check_id == "Q4" && e$scope == "perp 15m/1h/1d", r$results)[[1]]
  expect_setequal(unique(q4$expected$comparison), HLQ_Q4_COMPARISONS$id)
  expect_equal(nrow(q4$expected), 2L * nrow(HLQ_Q4_COMPARISONS))
})

test_that("a label outside HLQ_CHECKS aborts, and every label of the report is listed", {
  expect_snapshot(error = TRUE, hlq_check_id("Q99 unknown check"))
  expect_equal(hlq_check_id("Q1 gaps"), "Q1")
  expect_false(anyDuplicated(HLQ_CHECKS$check_id) > 0L)
  expect_false(anyDuplicated(HLQ_CHECKS$label) > 0L)
  expect_true(all(HLQ_CHECKS$role %in% c("gate", "report", "shown")))
})

# ── Q9 pair age and the delisted flag (Refs #1099) ─────────────────────────────

.pnow <- as.POSIXct("2026-01-10 00:00:00", tz = "UTC")
.pbars <- function(grain, last, coin = "M") {
  step <- HLQ_STEP_SECS[[grain]]
  tt <- last - (2:0) * step
  d <- data.frame(coin = coin, stringsAsFactors = FALSE)[rep(1L, 3L), , drop = FALSE]
  if (grain == "1d") d$date <- as.Date(tt) else d$time <- tt
  d
}

test_that("pair age: exactly 9 days old is PASS, one bar step older is FAIL, at every grain", {
  for (g in c("1d", "4h", "1h", "15m")) {
    step <- HLQ_STEP_SECS[[g]]
    edge <- hl_q9_pair_age(.pbars(g, .pnow - 9 * 86400), g, .pnow)
    expect_equal(edge$per_market$status, "PASS", info = g)
    expect_equal(edge$per_market$age_days, 9, info = g)
    older <- hl_q9_pair_age(.pbars(g, .pnow - 9 * 86400 - step), g, .pnow)
    expect_equal(older$per_market$status, "FAIL", info = g)
    expect_true(older$per_market$stale, info = g)
    expect_match(older$per_market$reason, "^stale: last bar [0-9.]+ days old", info = g)
  }
  expect_equal(HLQ_PAIR_STALE_MAX_DAYS, 9)
})

test_that("pair age: a newest bar that opens after now is FAIL, and is not 'stale'", {
  for (g in c("1d", "1h")) {
    r <- hl_q9_pair_age(.pbars(g, .pnow + 86400), g, .pnow)
    expect_equal(r$per_market$status, "FAIL", info = g)
    expect_false(r$per_market$stale, info = g)
    expect_match(r$per_market$reason, "after now", info = g)
  }
})

test_that("pair age: a bad `now` is a usage error, not a result", {
  expect_error(hl_q9_pair_age(.pbars("1h", .pnow), "1h", "2026-01-10"), class = "hl_quality_bad_input")
  expect_error(hl_q9_pair_age(.pbars("1h", .pnow), "1h", as.POSIXct(NA)), class = "hl_quality_bad_input")
})

.stale_rows <- function() {
  hl_q9_pair_age(rbind(.pbars("1h", .pnow - 10 * 86400, "OLD"), .pbars("1h", .pnow, "NEW")),
                 "1h", .pnow)$per_market
}
.flags <- function(old_delisted) {
  list(data = data.frame(market = c("OLD", "NEW"), is_delisted = c(old_delisted, FALSE),
                         pair_name = c("OLD/USDC", "NEW/USDC"), stringsAsFactors = FALSE), why = NULL)
}

test_that("a stale delisted market is shown; a stale live one stays FAIL; no flag is INDETERMINATE, never PASS", {
  rows <- .stale_rows()
  expect_equal(rows$status[rows$market == "OLD"], "FAIL")
  delisted <- hl_qr_apply_delisted(rows, .flags(TRUE))
  expect_equal(delisted$status[delisted$market == "OLD"], "shown")
  expect_match(delisted$reason[delisted$market == "OLD"], "^delisted; last bar 2025-12-31$")
  expect_equal(delisted$status[delisted$market == "NEW"], "PASS")
  live <- hl_qr_apply_delisted(rows, .flags(FALSE))
  expect_equal(live$status[live$market == "OLD"], "FAIL")
  expect_equal(live$pair_name[live$market == "OLD"], "OLD/USDC")
  spot <- hl_qr_apply_delisted(rows, .flags(FALSE), is_spot = TRUE)
  expect_match(spot$reason[spot$market == "OLD"], "spot pairs carry no delisted flag")
  none <- hl_qr_apply_delisted(rows, list(data = NULL, why = "perp_hourly: has no is_delisted column"))
  expect_equal(none$status[none$market == "OLD"], "INDETERMINATE")
  expect_match(none$reason[none$market == "OLD"], "has no is_delisted column")
  expect_equal(none$status[none$market == "NEW"], "PASS")
  absent <- hl_qr_apply_delisted(rows, list(data = .flags(TRUE)$data[2, ], why = NULL))
  expect_equal(absent$status[absent$market == "OLD"], "INDETERMINATE")
  noflag <- hl_qr_apply_delisted(rows, NULL)
  expect_equal(noflag$status[noflag$market == "OLD"], "INDETERMINATE")
  expect_equal(noflag$status[noflag$market == "NEW"], "PASS")
})

test_that("the report adds Q9 pair age to the results only: no counts row, status unchanged", {
  stale <- function(d) { i <- d$coin == "BTC"; d$time[i] <- d$time[i] - 10 * 86400; d }
  fr <- .frames(list(perp_hourly = stale))
  fl <- list(perp_hourly = list(data = data.frame(market = c("BTC", "ETH"), is_delisted = c(TRUE, FALSE),
                                                  pair_name = NA_character_, stringsAsFactors = FALSE),
                                why = NULL))
  on <- .report(fr, keep_results = TRUE, flags = fl)
  off <- .report(fr, keep_results = FALSE)
  expect_false("Q9 pair age" %in% on$counts$check)
  expect_identical(on$counts, off$counts)
  expect_identical(on$status, off$status)
  e <- Filter(function(e) e$check_id == "Q9P" && e$scope == "perp_hourly", on$results)[[1]]
  expect_equal(e$per_market$status[e$per_market$market == "BTC"], "shown")
  expect_equal(e$per_market$status[e$per_market$market == "ETH"], "PASS")
  # the other tables have no flag read here: still PASS (fresh), never an error
  d <- Filter(function(e) e$check_id == "Q9P" && e$scope == "perp_daily", on$results)[[1]]
  expect_true(all(d$per_market$status == "PASS"))
  # a table that could not be read has a NOT RUN Q9P entry
  gone <- .report(.frames(list(perp_4h = function(d) NULL)), keep_results = TRUE)
  g <- Filter(function(e) e$check_id == "Q9P" && e$scope == "perp_4h", gone$results)[[1]]
  expect_equal(g$status, "NOT RUN")
})

test_that("the Q9 pair age entry follows the rows AFTER the delisted flag, not the check before it", {
  stale <- function(d) { i <- d$coin == "BTC"; d$time[i] <- d$time[i] - 10 * 86400; d }
  fr <- .frames(list(perp_hourly = stale))
  entry <- function(fl) {
    r <- .report(fr, keep_results = TRUE, flags = list(perp_hourly = fl))
    Filter(function(e) e$check_id == "Q9P" && e$scope == "perp_hourly", r$results)[[1]]
  }
  fl <- function(btc, eth = FALSE) {
    list(data = data.frame(market = c("BTC", "ETH"), is_delisted = c(btc, eth),
                           pair_name = NA_character_, stringsAsFactors = FALSE), why = NULL)
  }
  # the only stale market is delisted: not FAIL
  delisted <- entry(fl(TRUE))
  expect_equal(delisted$status, "PASS")
  expect_equal(delisted$reason, "")
  expect_equal(delisted$per_market$status[delisted$per_market$market == "BTC"], "shown")
  # the stale market has no flag: INDETERMINATE, counts match
  noflag <- entry(NULL)
  expect_equal(noflag$status, "INDETERMINATE")
  expect_equal(noflag$reason, "1 of 2 market(s) undecided")
  # one live stale market: FAIL
  live <- entry(fl(FALSE))
  expect_equal(live$status, "FAIL")
  expect_equal(live$reason, "1 of 2 market(s) failed")
  # a FAIL outranks an undecided market
  both <- hl_qr_rows_verdict(data.frame(status = c("FAIL", "INDETERMINATE", "shown", "PASS")))
  expect_equal(both$status, "FAIL")
  expect_equal(both$reason, "1 of 4 market(s) failed")
  # the job-log counts and the exit status do not move with the flag
  expect_identical(.report(fr, keep_results = TRUE, flags = list(perp_hourly = fl(TRUE)))$counts,
                   .report(fr, keep_results = FALSE)$counts)
  expect_equal(.report(fr, keep_results = TRUE, flags = list(perp_hourly = fl(FALSE)))$status, 0L)
  # a table with no bars keeps its INDETERMINATE "no bars" entry
  empty <- .report(.frames(list(perp_hourly = function(d) d[0, ])), keep_results = TRUE)
  e <- Filter(function(e) e$check_id == "Q9P" && e$scope == "perp_hourly", empty$results)[[1]]
  expect_equal(e$status, "INDETERMINATE")
  expect_equal(e$reason, "no bars")
  expect_snapshot(print(data.frame(flag = c("delisted", "none", "live"),
                                   status = c(delisted$status, noflag$status, live$status),
                                   reason = c(delisted$reason, noflag$reason, live$reason)),
                        row.names = FALSE))
})

test_that("the results of a clean report: one entry per check and scope, with its status", {
  r <- .report(keep_results = TRUE)
  tab <- data.frame(check_id = vapply(r$results, function(e) e$check_id, character(1)),
                    scope = vapply(r$results, function(e) e$scope, character(1)),
                    status = vapply(r$results, function(e) e$status, character(1)))
  expect_snapshot(print(tab, row.names = FALSE))
})
