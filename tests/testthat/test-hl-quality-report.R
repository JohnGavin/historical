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
.utc <- function(x) as.POSIXct(x, tz = "UTC")
# One row of the exchange's record (the fetch's exchange_last_bar.parquet). `last`: the exchange's
# newest kept bar (NULL = none). SYNTHETIC: no exchange was asked.
.erow <- function(coin, itv, outcome = "answered", last = NULL, type = "perp", delisted = FALSE,
                  asked = .pnow - 3600, reason = NA_character_) {
  data.frame(instrument_type = type, dex = "", coin = coin, interval = itv, is_delisted = delisted,
             outcome = outcome,
             exchange_last = if (is.null(last)) .utc(NA_real_) else last,
             window_start = .utc(NA_real_), asked_at = asked, reason = reason,
             stringsAsFactors = FALSE)
}
# A record that agrees with the frames: the exchange's last bar of every pair is the frame's own.
.exchange_from <- function(frames, asked = .now - 3600) {
  parts <- list()
  for (t in names(frames)) {
    d <- frames[[t]]$data
    if (is.null(d)) next
    grain <- HL_GATE_BARS$grain[HL_GATE_BARS$table == t]
    sec <- if (grain == "1d") as.numeric(d$date) * 86400 else as.numeric(d$time)
    last <- tapply(sec, d$coin, max)
    for (m in names(last)) {
      parts[[length(parts) + 1L]] <- .erow(m, grain, last = .utc(unname(last[[m]])),
                                           type = if (startsWith(t, "spot")) "spot" else "perp",
                                           asked = asked)
    }
  }
  list(data = do.call(rbind, parts), why = NULL)
}
.report <- function(frames = .frames(), ..., exchange = .exchange_from(frames)) {
  hl_quality_report(frames, .now, q7 = .q7_stub, q8 = .q8_stub, ..., exchange = exchange)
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

# ── Q9 pair age against the exchange's own last bar (Refs #1099, #1239) ─────────────────────

.pnow <- as.POSIXct("2026-01-10 00:00:00", tz = "UTC")
.pbars <- function(grain, last, coin = "M") {
  step <- HLQ_STEP_SECS[[grain]]
  tt <- last - (2:0) * step
  d <- data.frame(coin = coin, stringsAsFactors = FALSE)[rep(1L, 3L), , drop = FALSE]
  if (grain == "1d") d$date <- as.Date(tt) else d$time <- tt
  d
}
# The per_market rows of Q9 pair age for one grain; `lasts` is a named vector of last bars.
.age <- function(grain, lasts) {
  bars <- do.call(rbind, lapply(names(lasts), function(m) .pbars(grain, lasts[[m]], m)))
  hl_q9_pair_age(bars, grain, .pnow)$per_market
}
.ex <- function(...) list(data = do.call(rbind, list(...)), why = NULL)
.apply <- function(rows, ex, grain = "1d", flags = NULL, is_spot = FALSE) {
  hl_qr_apply_exchange(rows, flags, ex, grain, .pnow, is_spot = is_spot)
}
.one <- function(res, m = "M") res[res$market == m, ]

test_that("pair age: the age is measured; an old pair is no longer a fault by itself, a future bar is", {
  for (g in c("1d", "4h", "1h", "15m")) {
    step <- HLQ_STEP_SECS[[g]]
    edge <- hl_q9_pair_age(.pbars(g, .pnow - 9 * 86400), g, .pnow)
    expect_equal(edge$per_market$status, "PASS", info = g)
    expect_equal(edge$per_market$age_days, 9, info = g)
    expect_false(edge$per_market$stale, info = g)
    older <- hl_q9_pair_age(.pbars(g, .pnow - 9 * 86400 - step), g, .pnow)
    expect_equal(older$per_market$status, "PASS", info = g)      # the exchange decides, not the age
    expect_true(older$per_market$stale, info = g)
    expect_equal(older$per_market$reason, "", info = g)
    future <- hl_q9_pair_age(.pbars(g, .pnow + 86400), g, .pnow)
    expect_equal(future$per_market$status, "FAIL", info = g)
    expect_false(future$per_market$stale, info = g)
    expect_match(future$per_market$reason, "after now", info = g)
  }
  expect_equal(HLQ_PAIR_STALE_MAX_DAYS, 9)
})

test_that("pair age: a bad `now` is a usage error, not a result", {
  expect_error(hl_q9_pair_age(.pbars("1h", .pnow), "1h", "2026-01-10"), class = "hl_quality_bad_input")
  expect_error(hl_q9_pair_age(.pbars("1h", .pnow), "1h", as.POSIXct(NA)), class = "hl_quality_bad_input")
})

test_that("issue fault A: a pair one bar behind the exchange is FAIL, at 1d and at 1h", {
  for (g in c("1d", "1h")) {
    step <- HLQ_STEP_SECS[[g]]
    last <- .pnow - 5 * step
    r <- .apply(.age(g, c(M = last)), .ex(.erow("M", g, last = last + step)), g)
    expect_equal(r$status, "FAIL", info = g)
    expect_equal(r$detail_class, "behind", info = g)
    expect_equal(r$n_problem, 1L, info = g)
    expect_match(r$reason, "^1 bar\\(s\\) behind the exchange \\(exchange .*, ours .*\\)$", info = g)
    r3 <- .apply(.age(g, c(M = last)), .ex(.erow("M", g, last = last + 3 * step)), g)
    expect_match(r3$reason, "^3 bar\\(s\\) behind", info = g)
  }
})

test_that("issue fault B: equal to the exchange but 30 days old is PASS 'quiet since <date>'; 9 days is current", {
  for (g in c("1d", "1h")) {
    last <- .pnow - 30 * 86400
    r <- .apply(.age(g, c(M = last)), .ex(.erow("M", g, last = last)), g)
    expect_equal(r$status, "PASS", info = g)
    expect_equal(r$detail_class, "quiet", info = g)
    expect_equal(r$reason, "quiet since 2025-12-11", info = g)
    fresh <- .pnow - 9 * 86400                       # the limit itself is not quiet
    f <- .apply(.age(g, c(M = fresh)), .ex(.erow("M", g, last = fresh)), g)
    expect_equal(c(f$status, f$detail_class, f$reason), c("PASS", "current", ""), info = g)
  }
})

test_that("a record that cannot be used makes every pair INDETERMINATE not_asked, never PASS", {
  rows <- .age("1h", c(A = .pnow - 3600, B = .pnow - 30 * 86400))
  for (ex in list(NULL, list(data = NULL, why = "exchange_last_bar.parquet: the file is missing"),
                  list(data = NULL, why = NULL))) {
    r <- .apply(rows, ex, "1h")
    expect_true(all(r$status == "INDETERMINATE"))
    expect_true(all(r$detail_class == "not_asked"))
    expect_true(all(r$n_problem == 0L))
  }
  expect_match(.apply(rows, list(data = NULL, why = "exchange_last_bar.parquet: the file is missing"), "1h")$reason[1],
               "the file is missing")
  expect_match(.apply(rows, NULL, "1h")$reason[1], "no exchange record was read")
})

test_that("a pair the exchange was not asked about, or that failed, is INDETERMINATE; one behind pair still FAILs the table", {
  g <- "1h"; l <- .pnow - 3600
  ex <- .ex(.erow("A", g, last = l), .erow("B", g, "failed", reason = "HTTP 404"),
            .erow("C", g, "not_asked", reason = "market outside this run's selection"),
            .erow("D", g, last = l + 3600))
  r <- .apply(.age(g, c(A = l, B = l, C = l, D = l)), ex, g)
  st <- stats::setNames(r$status, r$market)
  expect_equal(st[["A"]], "PASS")
  expect_equal(st[["B"]], "INDETERMINATE")
  expect_equal(st[["C"]], "INDETERMINATE")
  expect_equal(st[["D"]], "FAIL")
  expect_match(r$reason[r$market == "B"], "HTTP 404")
  expect_match(r$reason[r$market == "C"], "outside this run's selection")
  expect_equal(hl_qr_rows_verdict(r)$status, "FAIL")                       # behind outranks undecided
  expect_equal(hl_qr_rows_verdict(r[r$market %in% c("A", "B"), ])$status, "INDETERMINATE")
  expect_equal(hl_qr_rows_verdict(r[r$market %in% c("A", "B"), ])$reason, "1 of 2 market(s) undecided")
})

test_that("unknown knowledge is never PASS: an unknown outcome word, a missing (pair, interval) row, an old row, no bar", {
  g <- "1h"; l <- .pnow - 3600
  rows <- .age(g, c(A = l, B = l, C = l, D = l))
  ex <- .ex(.erow("A", g, "answered?", last = l),                           # unknown word
            .erow("B", "1d", last = l),                                      # no row for (B, 1h)
            .erow("C", g, last = l, asked = .pnow - 25 * 3600),              # a row older than the limit
            .erow("D", g))                                                   # answered with no last bar
  r <- .apply(rows, ex, g)
  expect_true(all(r$status == "INDETERMINATE"))
  expect_true(all(r$detail_class == "not_asked"))
  expect_match(r$reason[r$market == "A"], "unknown outcome word: answered\\?")
  expect_match(r$reason[r$market == "B"], "no row for this pair and interval")
  expect_match(r$reason[r$market == "C"], "older than 24 hours")
  expect_match(r$reason[r$market == "D"], "only bars still in progress")
  # the limit is applied per row: a fresh row of the same record still decides
  mixed <- .apply(.age(g, c(A = l, C = l)), .ex(.erow("A", g, last = l), .erow("C", g, last = l, asked = .pnow - 25 * 3600)), g)
  expect_equal(mixed$status, c("PASS", "INDETERMINATE"))
})

test_that("a pair that is delisted or not listed is shown as retired, whatever its age", {
  g <- "1d"; l <- .pnow - 40 * 86400
  rows <- .age(g, c(DEL = l, GONE = l, LIVE = l))
  ex <- .ex(.erow("DEL", g, last = l, delisted = TRUE), .erow("LIVE", g, last = l))
  r <- .apply(rows, ex, g)
  expect_equal(r$status, c("shown", "shown", "PASS"))
  expect_equal(r$detail_class, c("retired", "retired", "quiet"))
  expect_equal(r$reason[r$market == "DEL"], "retired: delisted; last bar 2025-12-01")
  expect_equal(r$reason[r$market == "GONE"], "retired: not in the exchange's list; last bar 2025-12-01")
  expect_true(all(r$n_problem == 0L))
  # the table's own delisted flag counts too (the record may be silent on it)
  fl <- list(data = data.frame(market = "LIVE", is_delisted = TRUE, pair_name = "LIVE/USDC",
                               stringsAsFactors = FALSE), why = NULL)
  r2 <- .apply(.age(g, c(LIVE = l)), .ex(.erow("LIVE", g, last = l)), g, flags = fl)
  expect_equal(c(r2$status, r2$detail_class), c("shown", "retired"))
  expect_equal(r2$pair_name, "LIVE/USDC")
  # the verdict ignores `shown`
  expect_equal(hl_qr_rows_verdict(r)$status, "PASS")
})

test_that("an old record cannot retire a pair on its own; a fresh one still does (#1239)", {
  g <- "1d"; l <- .pnow - 3 * 86400; old <- .pnow - 25 * 3600
  # (a) every row of the record is older than the limit: the absent pair is not retired
  ra <- .apply(.age(g, c(M = l, NEWER = l)), .ex(.erow("M", g, last = l, asked = old)), g)
  expect_equal(ra$status, c("INDETERMINATE", "INDETERMINATE"))
  expect_equal(ra$detail_class, c("not_asked", "not_asked"))
  expect_match(ra$reason[ra$market == "NEWER"], "older than 24 hours")
  expect_equal(hl_qr_rows_verdict(ra)$status, "INDETERMINATE")
  # (b) a stale record row that says delisted does not retire; the table's own flag still does
  rb <- .apply(.age(g, c(M = l)), .ex(.erow("M", g, last = l, delisted = TRUE, asked = old)), g)
  expect_equal(c(rb$status, rb$detail_class), c("INDETERMINATE", "not_asked"))
  fl <- list(data = data.frame(market = "M", is_delisted = TRUE, pair_name = "M",
                               stringsAsFactors = FALSE), why = NULL)
  rb2 <- .apply(.age(g, c(M = l)), .ex(.erow("M", g, last = l, delisted = TRUE, asked = old)), g, flags = fl)
  expect_equal(c(rb2$status, rb2$detail_class), c("shown", "retired"))
  # a record row with no time cannot retire either
  rn <- .apply(.age(g, c(M = l)), .ex(.erow("M", g, last = l, delisted = TRUE, asked = .utc(NA_real_))), g)
  expect_equal(rn$status, "INDETERMINATE")
  # (c) a fresh record still retires an absent pair, and a fresh delisted row
  rc <- .apply(.age(g, c(M = l, GONE = l, DEL = l)),
               .ex(.erow("M", g, last = l), .erow("DEL", g, last = l, delisted = TRUE)), g)
  expect_equal(stats::setNames(rc$status, rc$market), c(DEL = "shown", GONE = "shown", M = "PASS"))
  expect_equal(stats::setNames(rc$detail_class, rc$market), c(DEL = "retired", GONE = "retired", M = "current"))
  # the age of the record as a whole is its newest row: one fresh row keeps the others' absence decisive
  rm <- .apply(.age(g, c(M = l, GONE = l)),
               .ex(.erow("M", g, last = l), .erow("OTHER", g, last = l, asked = old)), g)
  expect_equal(stats::setNames(rm$status, rm$market), c(GONE = "shown", M = "PASS"))
})

test_that("a pair whose last bar is newer than the exchange's reply is INDETERMINATE undecided, not PASS", {
  g <- "1h"; l <- .pnow - 3600
  r <- .apply(.age(g, c(M = l)), .ex(.erow("M", g, last = l - 3600)), g)
  expect_equal(c(r$status, r$detail_class), c("INDETERMINATE", "undecided"))
  expect_match(r$reason, "newer than the exchange's reply")
})

test_that("an empty 15m reply is settled by the pair's 1d record, and by nothing else", {
  g <- "15m"; l <- .pnow - 60 * 86400                       # beyond what the exchange keeps at 15m
  rows <- .age(g, c(M = l))
  d1 <- function(...) .ex(.erow("M", "15m", "empty"), ...)
  # 1d answered, its last day is not after ours: quiet, judged at day resolution
  quiet <- .apply(rows, d1(.erow("M", "1d", last = .utc("2025-11-11 00:00:00"))), g)
  expect_equal(c(quiet$status, quiet$detail_class), c("PASS", "quiet"))
  expect_match(quiet$reason, "^quiet since 2025-11-11 \\(judged at day resolution: the exchange no longer serves this interval that far back\\)$")
  # 1d shows a later day: bars were lost on the exchange's side; shown, never a fault
  lost <- .apply(rows, d1(.erow("M", "1d", last = .pnow - 86400)), g)
  expect_equal(c(lost$status, lost$detail_class, lost$n_problem), c("shown", "lost", "0"))
  expect_match(lost$reason, "no longer served by the exchange .*; see Q1$")
  expect_equal(hl_qr_rows_verdict(lost)$status, "PASS")
  # 1d not answered, missing, with no last day, or too old: INDETERMINATE
  for (e1 in list(.erow("M", "1d", "failed"), .erow("M", "1d", "empty"), .erow("M", "1d"),
                  .erow("M", "1d", last = .pnow - 86400, asked = .pnow - 30 * 3600), NULL)) {
    r <- .apply(rows, if (is.null(e1)) d1() else d1(e1), g)
    expect_equal(c(r$status, r$detail_class), c("INDETERMINATE", "undecided"))
  }
  # a 1d pair that is itself empty has no other record to ask
  r1 <- .apply(.age("1d", c(M = l)), .ex(.erow("M", "1d", "empty")), "1d")
  expect_equal(c(r1$status, r1$detail_class), c("INDETERMINATE", "undecided"))
})

test_that("each grain is judged on its own row: 1h and 1d of one pair can differ", {
  l <- .pnow - 3600
  ex <- .ex(.erow("M", "1h", last = l + 3600), .erow("M", "1d", last = .pnow - 86400))
  expect_equal(.apply(.age("1h", c(M = l)), ex, "1h")$status, "FAIL")
  expect_equal(.apply(.age("1d", c(M = .pnow - 86400)), ex, "1d")$status, "PASS")
})

test_that("a pair the exchange answered for, that the table lacks, is a FAIL row; no bars on either side is no row", {
  g <- "1d"; l <- .pnow - 86400
  ex <- .ex(.erow("M", g, last = l), .erow("NEW", g, last = l), .erow("NONE", g, "empty"),
            .erow("OLDDEL", g, last = l, delisted = TRUE), .erow("SPOT", g, last = l, type = "spot"))
  r <- .apply(.age(g, c(M = l)), ex, g)
  expect_equal(r$market, c("M", "NEW"))
  nw <- r[r$market == "NEW", ]
  expect_equal(c(nw$status, nw$detail_class, nw$n_problem), c("FAIL", "behind", "1"))
  expect_true(is.na(nw$last_bar))
  expect_match(nw$reason, "this table has none for the pair")
  expect_equal(names(r), c("market", "status", "n_problem", "reason", "last_bar", "age_days", "stale",
                           "pair_name", "detail_class"))
  # the venue is part of the key: the spot record does not judge a perp table
  expect_false("SPOT" %in% r$market)
})

test_that("a last bar after now stays FAIL under every record, with the class `future`", {
  rows <- hl_q9_pair_age(.pbars("1h", .pnow + 86400), "1h", .pnow)$per_market
  for (ex in list(NULL, .ex(.erow("M", "1h", last = .pnow + 86400)))) {
    r <- .apply(rows, ex, "1h")
    expect_equal(r$status, "FAIL")
    expect_equal(r$detail_class, "future")
    expect_match(r$reason, "after now")
  }
})

.stale <- function(d) { i <- d$coin == "BTC"; d$time[i] <- d$time[i] - 10 * 86400; d }

test_that("the report adds Q9 pair age to the results only: no counts row, status unchanged", {
  fr <- .frames(list(perp_hourly = .stale))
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
  expect_equal(e$per_market$detail_class[e$per_market$market == "BTC"], "retired")
  expect_equal(e$per_market$status[e$per_market$market == "ETH"], "PASS")
  d <- Filter(function(e) e$check_id == "Q9P" && e$scope == "perp_daily", on$results)[[1]]
  expect_true(all(d$per_market$status == "PASS"))
  # a table that could not be read has a NOT RUN Q9P entry
  gone <- .report(.frames(list(perp_4h = function(d) NULL)), keep_results = TRUE)
  g <- Filter(function(e) e$check_id == "Q9P" && e$scope == "perp_4h", gone$results)[[1]]
  expect_equal(g$status, "NOT RUN")
  # no record at all: every Q9P entry is INDETERMINATE, and the job-log counts and the exit do not move
  none <- hl_quality_report(.frames(), .now, q7 = .q7_stub, q8 = .q8_stub, keep_results = TRUE)
  q9p <- Filter(function(e) e$check_id == "Q9P", none$results)
  expect_length(q9p, 8L)
  expect_true(all(vapply(q9p, function(e) e$status, "") == "INDETERMINATE"))
  expect_identical(none$counts, .report(keep_results = FALSE)$counts)
  expect_equal(none$status, 0L)
})

test_that("the Q9 pair age entry follows the rows AFTER the exchange's last bar was applied", {
  fr <- .frames(list(perp_hourly = .stale))
  hourly_rec <- function(btc_outcome = "answered", btc_last = NULL) {
    # the record of the stale frame: BTC's last bar is 10 days old, ETH's is current
    f <- fr$perp_hourly$data
    l_btc <- max(f$time[f$coin == "BTC"]); l_eth <- max(f$time[f$coin == "ETH"])
    ex <- .exchange_from(fr)
    keep <- !(ex$data$instrument_type == "perp" & ex$data$interval == "1h" & ex$data$coin == "BTC")
    ex$data <- rbind(ex$data[keep, ],
                     .erow("BTC", "1h", btc_outcome, last = if (is.null(btc_last)) l_btc else btc_last,
                           asked = .now - 3600))
    ex
  }
  entry <- function(ex, flags = NULL) {
    r <- .report(fr, keep_results = TRUE, flags = flags, exchange = ex)
    Filter(function(e) e$check_id == "Q9P" && e$scope == "perp_hourly", r$results)[[1]]
  }
  fl <- function(btc) {
    list(perp_hourly = list(data = data.frame(market = c("BTC", "ETH"), is_delisted = c(btc, FALSE),
                                              pair_name = NA_character_, stringsAsFactors = FALSE), why = NULL))
  }
  # the only old market is delisted: not FAIL
  delisted <- entry(hourly_rec(), fl(TRUE))
  expect_equal(c(delisted$status, delisted$reason), c("PASS", ""))
  expect_equal(delisted$per_market$status[delisted$per_market$market == "BTC"], "shown")
  # equal to the exchange, 10 days old: quiet, the table PASSes
  quiet <- entry(hourly_rec())
  expect_equal(c(quiet$status, quiet$reason), c("PASS", ""))
  expect_equal(quiet$per_market$detail_class[quiet$per_market$market == "BTC"], "quiet")
  # the exchange has a later bar: FAIL, counts match
  l_btc <- max(fr$perp_hourly$data$time[fr$perp_hourly$data$coin == "BTC"])
  behind <- entry(hourly_rec(btc_last = l_btc + 3600))
  expect_equal(c(behind$status, behind$reason), c("FAIL", "1 of 2 market(s) failed"))
  # the exchange could not be asked: INDETERMINATE, counts match
  unasked <- entry(hourly_rec("failed", btc_last = .utc(NA_real_)))
  expect_equal(c(unasked$status, unasked$reason), c("INDETERMINATE", "1 of 2 market(s) undecided"))
  # a table with no bars keeps its INDETERMINATE "no bars" entry
  empty <- .report(.frames(list(perp_hourly = function(d) d[0, ])), keep_results = TRUE)
  e <- Filter(function(e) e$check_id == "Q9P" && e$scope == "perp_hourly", empty$results)[[1]]
  expect_equal(c(e$status, e$reason), c("INDETERMINATE", "no bars"))
  # the job-log counts and the exit status do not move with the record
  expect_identical(.report(fr, keep_results = TRUE, exchange = hourly_rec(btc_last = l_btc + 3600))$counts,
                   .report(fr, keep_results = FALSE)$counts)
  expect_equal(.report(fr, keep_results = TRUE, exchange = hourly_rec(btc_last = l_btc + 3600))$status, 0L)
  # a FAIL outranks an undecided market
  both <- hl_qr_rows_verdict(data.frame(status = c("FAIL", "INDETERMINATE", "shown", "PASS")))
  expect_equal(c(both$status, both$reason), c("FAIL", "1 of 4 market(s) failed"))
  expect_snapshot(print(data.frame(case = c("delisted", "quiet", "behind", "not asked"),
                                   status = c(delisted$status, quiet$status, behind$status, unasked$status),
                                   reason = c(delisted$reason, quiet$reason, behind$reason, unasked$reason)),
                        row.names = FALSE))
})

test_that("the results of a clean report: one entry per check and scope, with its status", {
  r <- .report(keep_results = TRUE)
  tab <- data.frame(check_id = vapply(r$results, function(e) e$check_id, character(1)),
                    scope = vapply(r$results, function(e) e$scope, character(1)),
                    status = vapply(r$results, function(e) e$status, character(1)))
  expect_snapshot(print(tab, row.names = FALSE))
})
