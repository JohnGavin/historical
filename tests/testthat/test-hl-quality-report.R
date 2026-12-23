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
