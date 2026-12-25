testthat::local_edition(3)
source(here::here("scripts", "hl_quality_gate.R"))

# The weekly quality gate (Refs #870, #1099): each planted fault must go red. No network:
# the stage folder is built here.

.t0 <- as.POSIXct("2026-01-01 00:00:00", tz = "UTC")
.now <- as.POSIXct("2026-01-10 12:34:00", tz = "UTC")
.today <- as.Date("2026-01-10")   # the UTC day of .now

# Four bars per market, two markets, shaped like the published table. `end` = last bar open.
.gbars <- function(table, end = NULL) {
  grain <- HL_GATE_BARS$grain[HL_GATE_BARS$table == table]
  step <- HLQ_STEP_SECS[[grain]]
  if (is.null(end)) end <- .t0 + 3 * step
  g <- expand.grid(i = 3:0, coin = c("BTC", "ETH"), stringsAsFactors = FALSE)
  d <- data.frame(dex = "", coin = g$coin, instrument_type = "perp", open = 10, high = 12,
                  low = 9, close = 11, volume_base = 5, n_trades = 0, stringsAsFactors = FALSE)
  tt <- end - g$i * step
  if (grain == "1d") d$date <- as.Date(tt) else d$time <- tt
  d
}

.put_stage <- function(d, dir, table) arrow::write_parquet(d, file.path(dir, paste0(table, ".parquet")))

# A clean stage folder with all eight bar tables; `edit` is a named list of functions.
.stage <- function(edit = list(), env = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = env)
  for (t in HL_GATE_BARS$table) {
    d <- .gbars(t)
    if (!is.null(edit[[t]])) d <- edit[[t]](d)
    if (!is.null(d)) .put_stage(d, dir, t)
  }
  dir
}

.tsv <- function(..., env = parent.frame()) {
  p <- withr::local_tempfile(fileext = ".tsv", .local_envir = env)
  writeLines(c("table\tcoin\tbar_time\trule\treason", ...), p)
  p
}

.run <- function(dir, exceptions = .tsv(env = parent.frame())) {
  hl_gate_run(dir, exceptions, now = .now)
}

# The Q8 reader that every report-mode call in this file passes, so no test reaches the network
# (the default reader is the live one). It serves a good ledger for every slot of each day in
# `ledger_days` (NULL: every day) and the rows of `trades` that fall on the asked day. `log` is an
# environment that collects the "kind day" of each request.
.q8_stub <- function(ledger_days = NULL, trades = NULL, coins = "PAIR1", log = NULL) {
  function(kind, day) {
    if (!is.null(log)) log$calls <- c(log$calls, paste(kind, day))
    if (kind == "ledger") {
      if (!is.null(ledger_days) && !day %in% ledger_days) return(NULL)
      rt <- as.POSIXct(day, tz = "UTC") + (seq_len(288L) - 1L) * 300 + 48
      return(data.frame(run_time = rt, final = TRUE, dropped = 0, connected_s = 329, coins = coins,
                        reason = "", stringsAsFactors = FALSE))
    }
    if (is.null(trades)) return(NULL)
    on_day <- format(as.POSIXct(trades$time / 1000, origin = "1970-01-01", tz = "UTC"), "%Y-%m-%d") == day
    if (any(on_day)) trades[on_day, , drop = FALSE] else NULL
  }
}
# The two wrappers are the ONLY report-mode calls in this file (a test below enforces it).
.report <- function(dir, now, ..., q8_reader = .q8_stub()) {
  hl_gate_report(dir, now = now, ..., q8_reader = q8_reader)
}
.main_report <- function(args, now, q8_reader = .q8_stub()) {
  .gate_main(args, now = now, q8_reader = q8_reader)
}

# Row 2 of a table gets a low above its open and close.
.bad_price <- function(vol) function(d) {
  d$low[2] <- 11.5
  d$volume_base[2] <- vol
  d
}

test_that("eight bar tables are gated, and a clean stage passes", {
  expect_setequal(HL_GATE_BARS$table,
                  c("perp_daily", "perp_hourly", "perp_15m", "perp_4h",
                    "spot_daily", "spot_hourly", "spot_15m", "spot_4h"))
  r <- .run(.stage())
  expect_equal(r$status, 0L)
  expect_equal(nrow(r$violations), 0L)
})

test_that("a traded impossible bar is 1, and table, market, time and rule are printed", {
  for (t in c("perp_daily", "perp_hourly", "spot_4h")) {
    dir <- .stage(stats::setNames(list(.bad_price(5)), t))
    r <- .run(dir)
    expect_equal(r$status, 1L, info = t)
    expect_equal(r$violations$table, t)
    expect_equal(r$violations$rule, "low_above_open_or_close")
  }
  dir <- .stage(list(perp_hourly = .bad_price(5)))
  out <- capture.output(rc <- suppressMessages(.gate_main(
    c("gate", paste0("--dir=", dir), paste0("--exceptions=", .tsv())), now = .now)))
  expect_equal(rc, 1L)
  expect_true(any(grepl("perp_hourly.*BTC.*2026-01-01T01:00:00Z.*low_above_open_or_close", out)))
})

test_that("the same bar with volume 0 passes and is counted as exempted", {
  for (t in c("perp_daily", "perp_hourly")) {
    r <- .run(.stage(stats::setNames(list(.bad_price(0)), t)))
    expect_equal(r$status, 0L, info = t)
    expect_equal(r$counts$exempted_untraded[r$counts$table == t], 1L, info = t)
  }
})

test_that("negative volume is 1, with or without a price fault; NA volume is not exempt", {
  expect_equal(.run(.stage(list(perp_hourly = .bad_price(-1))))$status, 1L)
  r <- .run(.stage(list(perp_hourly = function(d) { d$volume_base[1] <- -1; d })))
  expect_equal(r$status, 1L)
  expect_equal(r$violations$rule, "volume_negative")
  r <- .run(.stage(list(spot_15m = .bad_price(NA_real_))))
  expect_equal(r$status, 1L)
})

test_that("low <= 0 applies to an untraded bar too; a future date in perp_daily is 1", {
  r <- .run(.stage(list(perp_hourly = function(d) { d$low[1] <- 0; d$volume_base[1] <- 0; d })))
  expect_equal(r$status, 1L)
  expect_equal(r$violations$rule, "low_not_positive")
  r <- .run(.stage(list(perp_daily = function(d) { d$date[1] <- .today + 1L; d })))
  expect_equal(r$status, 1L)
  expect_equal(r$violations$rule, "future_date")
})

test_that("a duplicate bar is 1", {
  for (t in c("perp_daily", "perp_15m")) {
    r <- .run(.stage(stats::setNames(list(function(d) rbind(d, d[1, ])), t)))
    expect_equal(r$status, 1L, info = t)
    expect_true("duplicate_key" %in% r$violations$rule, info = t)
  }
})

test_that("a missing, empty, unreadable or column-less table is 3, never 0", {
  expect_equal(.run(.stage(list(perp_4h = function(d) NULL)))$status, 3L)
  expect_equal(.run(.stage(list(spot_daily = function(d) d[0, ])))$status, 3L)
  r <- .run(.stage(list(perp_15m = function(d) { d$low <- NULL; d })))
  expect_equal(r$status, 3L)
  expect_match(r$undecided, "perp_15m.*low")
  expect_equal(.run(.stage(list(perp_daily = function(d) { d$instrument_type <- NULL; d })))$status, 3L)
  dir <- .stage()
  writeLines("not parquet", file.path(dir, "spot_hourly.parquet"))
  expect_equal(.run(dir)$status, 3L)
})

test_that("a row with no bar time is 3; a NA price is counted and blocks", {
  r <- .run(.stage(list(perp_hourly = function(d) { d$time[2] <- NA; d })))
  expect_equal(r$status, 3L)
  r <- .run(.stage(list(perp_hourly = function(d) { d$close[2] <- NA; d })))
  expect_equal(r$status, 1L)
  expect_equal(r$violations$rule, "na_value")
  expect_equal(r$counts$na_rows[r$counts$table == "perp_hourly"], 1L)
})

test_that("a wiped table or one NA volume is 1 in every bar table; a listed row passes", {
  wipe <- function(d) { d[HL_GATE_VALUE_COLS] <- NA_real_; d }
  one <- function(d) { d$volume_base[2] <- NA_real_; d }
  for (t in HL_GATE_BARS$table) {
    for (f in list(wipe, one)) {
      r <- .run(.stage(stats::setNames(list(f), t)))
      expect_equal(r$status, 1L, info = t)
      expect_equal(unique(r$violations$table), t)
      expect_equal(unique(r$violations$rule), "na_value")
    }
  }
  expect_equal(nrow(.run(.stage(list(perp_hourly = wipe)))$violations), 8L)
  d <- "perp_daily\tBTC\t2026-01-02\tna_value\tplanted"
  h <- "perp_hourly\tBTC\t2026-01-01T01:00:00Z\tna_value\tplanted"
  for (x in list(list("perp_daily", d), list("perp_hourly", h))) {
    r <- .run(.stage(stats::setNames(list(one), x[[1]])), .tsv(x[[2]]))
    expect_equal(r$status, 0L, info = x[[1]])
    expect_equal(r$counts$excepted[r$counts$table == x[[1]]], 1L, info = x[[1]])
  }
})

test_that("low above high is 1 on an untraded bar too, and can be listed", {
  flip <- function(d) { d$low[2] <- 11; d$high[2] <- 10.5; d$volume_base[2] <- 0; d }
  for (t in c("perp_daily", "perp_hourly", "spot_4h")) {
    r <- .run(.stage(stats::setNames(list(flip), t)))
    expect_equal(r$status, 1L, info = t)
    expect_equal(r$violations$rule, "low_above_high", info = t)
  }
  line <- "perp_daily\tBTC\t2026-01-02\tlow_above_high\tplanted"
  expect_equal(.run(.stage(list(perp_daily = flip)), .tsv(line))$status, 0L)
})

test_that("an intraday bar later than now is 1; the bar that opened just before now is not", {
  for (t in c("perp_hourly", "perp_15m", "spot_4h")) {
    r <- .run(.stage(stats::setNames(list(function(d) { d$time[4] <- .now + 60; d }), t)))
    expect_equal(r$status, 1L, info = t)
    expect_equal(r$violations$rule, "future_date", info = t)
    r <- .run(.stage(stats::setNames(list(function(d) { d$time[4] <- .now - 60; d }), t)))
    expect_equal(r$status, 0L, info = t)
  }
})

test_that("1 outranks 3", {
  r <- .run(.stage(list(perp_hourly = .bad_price(5), perp_4h = function(d) NULL)))
  expect_equal(r$status, 1L)
})

test_that("a listed exception is skipped and counted; another rule or market is not", {
  line <- "perp_daily\tBTC\t2026-01-02\tlow_above_open_or_close\tplanted"
  dir <- .stage(list(perp_daily = .bad_price(5)))
  r <- .run(dir, .tsv(line))
  expect_equal(r$status, 0L)
  expect_equal(r$counts$excepted[r$counts$table == "perp_daily"], 1L)
  h <- "perp_hourly\tBTC\t2026-01-01T01:00:00Z\tlow_above_open_or_close\tplanted"
  expect_equal(.run(.stage(list(perp_hourly = .bad_price(5))), .tsv(h))$status, 0L)
  expect_equal(.run(dir, .tsv(sub("low_above_open_or_close", "volume_negative", line)))$status, 1L)
  expect_equal(.run(dir, .tsv(sub("BTC", "ETH", line)))$status, 1L)
})

test_that("an unusable exceptions file is 3; the committed one reads and is empty", {
  dir <- .stage()
  expect_equal(.run(dir, file.path(dir, "no-such.tsv"))$status, 3L)
  bad <- withr::local_tempfile(fileext = ".tsv")
  writeLines("table\tcoin", bad)
  expect_equal(.run(dir, bad)$status, 3L)
  expect_equal(.run(dir, .tsv("perp_daly\tBTC\t2026-01-02\tvolume_negative\tx"))$status, 3L)
  expect_equal(.run(dir, .tsv("perp_daily\tBTC\t2026-01-02\tvolume_negative\t"))$status, 3L)
  committed <- hl_gate_exceptions(here::here("data", "hl_quality_exceptions.tsv"))
  expect_equal(nrow(committed), 0L)
})

# ── withhold ───────────────────────────────────────────────────────

.marker <- function(path, tables) {
  jsonlite::write_json(list(format = "hl-seed-v1",
                            tables = stats::setNames(lapply(tables, function(t) list(rows = 1L)), tables),
                            raw_days = list(count = 1L, last = NULL)),
                       path, auto_unbox = TRUE, null = "null")
  path
}

test_that("withhold removes exactly the eight bar tables", {
  dir <- .stage()
  others <- c("perp_funding.parquet", "perp_markets.parquet", "perp_oi_snapshot.parquet")
  for (f in others) writeLines("x", file.path(dir, f))
  dir.create(file.path(dir, "raw", "weekly"), recursive = TRUE)
  writeLines("x", file.path(dir, "raw", "weekly", "a.tar"))
  r <- hl_gate_withhold(dir, old_marker = file.path(dir, "absent.json"))   # no staged marker: not read
  expect_equal(r$status, 0L)
  expect_setequal(list.files(dir, recursive = TRUE), c(others, "raw/weekly/a.tar"))
})

test_that("withhold --keep copies the eight bar tables only, before removing them", {
  dir <- .stage()
  writeLines("x", file.path(dir, "perp_funding.parquet"))
  keep <- file.path(withr::local_tempdir(), "full", "hyperliquid")
  rc <- .gate_main(c("withhold", paste0("--dir=", dir), "--old-marker=absent.json",
                     paste0("--keep=", keep)))
  expect_equal(rc, 0L)
  expect_setequal(list.files(keep), paste0(HL_GATE_BARS$table, ".parquet"))
  expect_equal(list.files(dir), "perp_funding.parquet")
})

test_that("withhold removes nothing when the copy cannot be made", {
  dir <- .stage()
  blocked <- withr::local_tempfile()
  writeLines("a file, not a folder", blocked)
  r <- hl_gate_withhold(dir, "absent.json", keep = file.path(blocked, "hyperliquid"))
  expect_equal(r$status, 3L)
  expect_length(list.files(dir), 8L)
})

test_that("withhold rewrites the marker without rounding its numbers", {
  dir <- .stage()
  old <- .marker(withr::local_tempfile(fileext = ".json"), "perp_daily")
  writeLines(paste0('{"format":"hl-seed-v1","tables":{"perp_daily":{"rows":1,"x":1.123456789},',
                    '"perp_4h":{"rows":1}}}'), file.path(dir, "_seeded.json"))
  expect_equal(hl_gate_withhold(dir, old)$status, 0L)
  m <- jsonlite::fromJSON(file.path(dir, "_seeded.json"), simplifyVector = FALSE)
  expect_equal(m$tables$perp_daily$x, 1.123456789, tolerance = 1e-12)
})

test_that("withhold drops from the staged marker only the bar tables this run added", {
  dir <- .stage()
  old <- .marker(withr::local_tempfile(fileext = ".json"), c("perp_daily", "perp_hourly"))
  .marker(file.path(dir, "_seeded.json"), c("perp_daily", "perp_hourly", "perp_4h", "perp_dex_params"))
  r <- hl_gate_withhold(dir, old)
  expect_equal(r$status, 0L)
  m <- jsonlite::fromJSON(file.path(dir, "_seeded.json"), simplifyVector = FALSE)
  expect_setequal(names(m$tables), c("perp_daily", "perp_hourly", "perp_dex_params"))
  expect_false("perp_4h" %in% names(m$tables))
  expect_equal(m$format, "hl-seed-v1")
  expect_true("last" %in% names(m$raw_days))
})

test_that("an unreadable old marker is 3 when a marker is staged, and nothing is removed", {
  dir <- .stage()
  .marker(file.path(dir, "_seeded.json"), c("perp_daily", "perp_4h"))
  before <- list.files(dir)
  expect_equal(hl_gate_withhold(dir, file.path(dir, "absent.json"))$status, 3L)
  broken <- withr::local_tempfile(fileext = ".json")
  writeLines("{not json", broken)
  expect_equal(hl_gate_withhold(dir, broken)$status, 3L)
  expect_setequal(list.files(dir), before)
  expect_equal(suppressMessages(.gate_main(c("withhold", paste0("--dir=", dir),
                                             paste0("--old-marker=", broken)))), 3L)
})

# ── report ─────────────────────────────────────────────────────────

# Bars ending at the last closed bar before .now (stale = `back` days earlier).
.fresh_stage <- function(stale = character(), back = 10, env = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = env)
  for (t in HL_GATE_BARS$table) {
    grain <- HL_GATE_BARS$grain[HL_GATE_BARS$table == t]
    step <- HLQ_STEP_SECS[[grain]]
    end <- as.POSIXct(floor(as.numeric(.now) / step) * step - step, origin = "1970-01-01", tz = "UTC")
    if (t %in% stale) end <- end - back * 86400
    .put_stage(.gbars(t, end), dir, t)
  }
  dir
}

test_that("report: a fresh table passes Q9, a stale one fails, and the exit is 0 either way", {
  r <- .report(.fresh_stage(stale = c("perp_hourly", "spot_daily")), now = .now)
  expect_equal(r$status, 0L)
  q9 <- r$counts[r$counts$check == "Q9 freshness", ]
  expect_setequal(q9$table[q9$result == "FAIL"], c("perp_hourly", "spot_daily"))
  expect_equal(sum(q9$result == "PASS"), 6L)
  expect_setequal(unique(r$counts$check),
                  c("Q1 gaps", "Q4 grains agree", "Q5 stale prices", "Q6 zero-volume bars",
                    "Q7 peg outliers", "Q8 trades vs bars", "Q9 freshness", "Q10 pre-listing bars",
                    "exempted untraded bars"))
})

# A collector worker file that lists the stablecoin pairs PAIR1 and PAIR2 (one home in production).
.worker <- function(env = parent.frame()) {
  p <- withr::local_tempfile(fileext = ".js", .local_envir = env)
  writeLines(c("// test worker", 'const COINS = ["PAIR1", "PAIR2"];'), p)
  p
}

.sbars <- function(grain, from, to, coin = "PAIR1") {
  step <- HLQ_STEP_SECS[[grain]]
  tt <- seq(as.POSIXct(from, tz = "UTC"), as.POSIXct(to, tz = "UTC"), by = step)
  d <- data.frame(dex = "", coin = coin, instrument_type = "spot", open = 1, high = 1, low = 1,
                  close = 1, volume_base = 5, n_trades = 0, stringsAsFactors = FALSE)[rep(1L, length(tt)), ]
  if (grain == "1d") d$date <- as.Date(tt) else d$time <- tt
  d
}

# A stage whose spot 15m/hourly/daily tables are replaced by `tables` (named list of frames).
.spot_stage <- function(tables, env = parent.frame()) {
  dir <- .fresh_stage(env = env)
  for (nm in names(tables)) .put_stage(tables[[nm]], dir, nm)
  dir
}

.q7_row <- function(r) r$counts[r$counts$check == "Q7 peg outliers", ]

test_that("report: Q10 and Q5 run on all eight bar tables; Q7 is one row", {
  r <- .report(.fresh_stage(), now = .now)
  expect_equal(sum(r$counts$check == "Q10 pre-listing bars"), 8L)
  expect_equal(sum(r$counts$check == "Q5 stale prices"), 8L)
  expect_equal(nrow(.q7_row(r)), 1L)
  expect_equal(.q7_row(r)$table, "spot 15m/1h/1d")
  expect_equal(r$status, 0L)
})

test_that("report Q7: a traded 15m outlier of a listed pair, absent at 1h and 1d, is FAIL and the exit is 0", {
  tabs <- list(spot_15m = .sbars("15m", "2026-01-03 00:00", "2026-01-05 23:45"),
               spot_hourly = .sbars("1h", "2026-01-03 00:00", "2026-01-05 23:00"),
               spot_daily = .sbars("1d", "2026-01-01", "2026-01-05"))
  tabs$spot_15m$high[tabs$spot_15m$time == as.POSIXct("2026-01-04 10:00", tz = "UTC")] <- 1.02
  r <- .report(.spot_stage(tabs), now = .now, worker_js = .worker())
  q7 <- .q7_row(r)
  expect_equal(q7$result, "FAIL")
  expect_match(q7$note, "1 data-error day")
  expect_equal(r$status, 0L)
})

test_that("report Q7: an untraded bar's outlier is ignored", {
  tabs <- list(spot_15m = .sbars("15m", "2026-01-03 00:00", "2026-01-05 23:45"),
               spot_hourly = .sbars("1h", "2026-01-03 00:00", "2026-01-05 23:00"),
               spot_daily = .sbars("1d", "2026-01-01", "2026-01-05"))
  i <- which(tabs$spot_15m$time == as.POSIXct("2026-01-04 10:00", tz = "UTC"))
  tabs$spot_15m$high[i] <- 1.02; tabs$spot_15m$volume_base[i] <- 0
  r <- .report(.spot_stage(tabs), now = .now, worker_js = .worker())
  expect_equal(.q7_row(r)$result, "INDETERMINATE")   # PAIR2 is absent: not judged, but PAIR1 has no failure
  expect_match(.q7_row(r)$note, "0 data-error day")
})

test_that("report Q7: the first, partial day of the common window is excluded", {
  tabs <- list(spot_15m = .sbars("15m", "2026-01-03 06:00", "2026-01-05 23:45"),
               spot_hourly = .sbars("1h", "2026-01-02 00:00", "2026-01-05 23:00"),
               spot_daily = .sbars("1d", "2026-01-01", "2026-01-05"))
  tabs$spot_15m$high[tabs$spot_15m$time == as.POSIXct("2026-01-03 07:00", tz = "UTC")] <- 1.02
  r <- .report(.spot_stage(tabs), now = .now, worker_js = .worker())
  expect_match(.q7_row(r)$note, "0 data-error day")
})

test_that("report Q7: a missing worker file is NOT RUN and the exit is 3", {
  r <- .report(.fresh_stage(), now = .now, worker_js = file.path(tempdir(), "no-such-worker.js"))
  expect_equal(.q7_row(r)$result, "NOT RUN")
  expect_equal(r$status, 3L)
})

test_that("report: a missing daily table leaves Q10 NOT RUN for that venue and Q1 says it did not exclude", {
  dir <- .fresh_stage()
  unlink(file.path(dir, "perp_daily.parquet"))
  r <- .report(dir, now = .now)
  q10 <- r$counts[r$counts$check == "Q10 pre-listing bars" & grepl("^perp", r$counts$table), ]
  expect_true(all(q10$result == "NOT RUN"))
  q1 <- r$counts[r$counts$check == "Q1 gaps" & r$counts$table == "perp_hourly", ]
  expect_match(q1$note, "pre-listing bars not excluded")
  expect_equal(r$status, 3L)
  q10s <- r$counts[r$counts$check == "Q10 pre-listing bars" & grepl("^spot", r$counts$table), ]
  expect_true(all(q10s$result != "NOT RUN"))
})

test_that("report: Q5 is judged without the pre-listing bars that would eat its burn-in window", {
  dir <- .fresh_stage()
  dd <- .sbars("1d", "2025-06-23", "2026-01-09", coin = "BTC")   # 200 daily bars
  dd$instrument_type <- "perp"
  dd$close <- 1 + (seq_len(nrow(dd)) %% 2) * 0.01
  dd$volume_base[1:100] <- 0
  .put_stage(dd, dir, "perp_daily")
  r <- .report(dir, now = .now)
  q5 <- r$counts[r$counts$check == "Q5 stale prices" & r$counts$table == "perp_daily", ]
  expect_equal(q5$result, "PASS")
  q10 <- r$counts[r$counts$check == "Q10 pre-listing bars" & r$counts$table == "perp_daily", ]
  expect_match(q10$note, "100 bar\\(s\\) in 1 market")
})

test_that("report: pre-listing bars are excluded from Q1 and counted by Q10", {
  dir <- .fresh_stage()
  h <- arrow::read_parquet(file.path(dir, "perp_hourly.parquet"))
  pre <- h[h$coin == "BTC", ][1:2, ]
  pre$time <- pre$time - 100 * 86400            # an isolated, idle bar far before the listing
  pre$volume_base <- 0
  .put_stage(rbind(pre[1, ], h), dir, "perp_hourly")
  r <- .report(dir, now = .now)
  q10 <- r$counts[r$counts$check == "Q10 pre-listing bars" & r$counts$table == "perp_hourly", ]
  expect_match(q10$note, "1 bar\\(s\\) in 1 market")
  q1 <- r$counts[r$counts$check == "Q1 gaps" & r$counts$table == "perp_hourly", ]
  expect_equal(q1$result, "PASS")
  expect_match(q1$note, "pre-listing bars excluded")
})

test_that("report writes the counts table to the step summary; a missing table is 3", {
  dir <- .fresh_stage()
  sumf <- withr::local_tempfile()
  withr::local_envvar(GITHUB_STEP_SUMMARY = sumf)
  invisible(capture.output(rc <- .main_report(c("report", paste0("--dir=", dir)), now = .now)))
  expect_equal(rc, 0L)
  expect_true(any(grepl("| Q9 freshness | perp_daily | PASS |", readLines(sumf), fixed = TRUE)))
  unlink(file.path(dir, "perp_15m.parquet"))
  invisible(capture.output(rc <- suppressMessages(.main_report(c("report", paste0("--dir=", dir)), now = .now))))
  expect_equal(rc, 3L)
})

test_that("usage errors are exit 2", {
  expect_equal(suppressMessages(.gate_main(character())), 2L)
  expect_equal(suppressMessages(.gate_main("frobnicate")), 2L)
  expect_equal(suppressMessages(.gate_main("gate")), 2L)
  expect_equal(suppressMessages(.gate_main(c("gate", "--dir=/x", "--zzz=1"))), 2L)
  expect_equal(suppressMessages(.gate_main(c("withhold", "--dir=/x"))), 2L)
})

test_that("run by Rscript, the script finds the files it sources and the committed exceptions", {
  dir <- .stage()
  script <- here::here("scripts", "hl_quality_gate.R")
  elsewhere <- withr::local_tempdir()
  out <- withr::with_dir(elsewhere, system2(file.path(R.home("bin"), "Rscript"),
                                            c(shQuote(script), "gate", shQuote(paste0("--dir=", dir))),
                                            stdout = TRUE, stderr = TRUE))
  expect_null(attr(out, "status"), info = paste(out, collapse = "\n"))
})

# ── Review fixes: NA bar time in Q7, kept error reasons, wholly pre-listing note ─

# Replace a function sourced into the global environment for the rest of the test.
.replace_global <- function(name, fn, env = parent.frame()) {
  old <- get(name, envir = globalenv())
  assign(name, fn, envir = globalenv())
  withr::defer(assign(name, old, envir = globalenv()), envir = env)
}

.q7_tabs <- function() {
  tabs <- list(spot_15m = .sbars("15m", "2026-01-03 00:00", "2026-01-05 23:45"),
               spot_hourly = .sbars("1h", "2026-01-03 00:00", "2026-01-05 23:00"),
               spot_daily = .sbars("1d", "2026-01-01", "2026-01-05"))
  tabs$spot_15m$high[tabs$spot_15m$time == as.POSIXct("2026-01-04 10:00", tz = "UTC")] <- 1.02
  tabs
}

test_that("report Q7: one NA bar time does not turn every pair into 'no bars'", {
  tabs <- .q7_tabs()
  expect_equal(.q7_row(.report(.spot_stage(tabs), now = .now, worker_js = .worker()))$result, "FAIL")
  tabs$spot_15m$time[5] <- as.POSIXct(NA)
  tabs$spot_hourly$time[3] <- as.POSIXct(NA)
  tabs$spot_daily$date[2] <- as.Date(NA)
  r <- .report(.spot_stage(tabs), now = .now, worker_js = .worker())
  q7 <- .q7_row(r)
  expect_equal(q7$result, "FAIL")
  expect_match(q7$note, "1 data-error day")
  expect_match(q7$note, "1 absent")                          # PAIR2 only
})

test_that("Q7 window: a spot table with no usable bar time is NOT RUN with a reason, not 'absent'", {
  tabs <- .q7_tabs()
  keep <- lapply(tabs, function(d) d[intersect(c("coin", "time", "date", "high", "volume_base", "low", "close"), names(d))])
  keep$spot_hourly$time <- as.POSIXct(rep(NA_real_, nrow(keep$spot_hourly)), tz = "UTC")
  expect_error(hl_gate_q7(keep, .worker()), "no usable bar time")
})

test_that("report: the reason a check could not run is kept (first traded day, worker file)", {
  .replace_global("hl_q_first_traded_day", function(...) stop("boom-first-day"))
  r <- .report(.fresh_stage(), now = .now, worker_js = .worker())
  q10 <- r$counts[r$counts$check == "Q10 pre-listing bars" & r$counts$table == "perp_daily", ]
  expect_equal(q10$result, "NOT RUN")
  expect_match(q10$note, "boom-first-day")
})

test_that("a worker file that cannot be found keeps the paths tried, and the Q7 row shows them", {
  .replace_global(".gate_find", function(...) stop("Cannot locate worker.js; tried: /x/y/worker.js"))
  w <- .gate_worker_js()
  expect_true(is.na(w))
  expect_match(attr(w, "why"), "tried: /x/y/worker.js", fixed = TRUE)
  r <- .report(.fresh_stage(), now = .now, worker_js = w)
  expect_match(.q7_row(r)$note, "tried: /x/y/worker.js", fixed = TRUE)
})

test_that("report: Q10 says how many markets were wholly pre-listing (they vanish from Q1 and Q5)", {
  dir <- .fresh_stage()
  dd <- arrow::read_parquet(file.path(dir, "perp_daily.parquet"))
  z <- dd[dd$coin == "BTC", ][1, ]; z$coin <- "ZZZ"; z$date <- as.Date("2026-01-08"); z$volume_base <- 5
  .put_stage(rbind(dd, z), dir, "perp_daily")
  h <- arrow::read_parquet(file.path(dir, "perp_hourly.parquet"))
  zh <- h[h$coin == "BTC", ]; zh$coin <- "ZZZ"
  zh$time <- as.POSIXct("2026-01-02 00:00", tz = "UTC") + (seq_len(nrow(zh)) - 1) * 3600
  zh$volume_base <- 0
  .put_stage(rbind(h, zh), dir, "perp_hourly")
  r <- .report(dir, now = .now)
  q10 <- r$counts[r$counts$check == "Q10 pre-listing bars" & r$counts$table == "perp_hourly", ]
  expect_match(q10$note, "4 bar(s) in 1 market(s), 1 market(s) wholly pre-listing", fixed = TRUE)
  q10b <- r$counts[r$counts$check == "Q10 pre-listing bars" & r$counts$table == "perp_daily", ]
  expect_no_match(q10b$note, "wholly")
})

# ── Q8 trades against bars in the report (#1099) ─────────────────────
.q8_row <- function(r) r$counts[r$counts$check == "Q8 trades vs bars", ]

# Eight 15-minute bars of PAIR1 on 2026-01-08 (a whole UTC day inside the window of `.now`:
# the days 01-03 .. 01-09), each with 2 trades of size 5 at price 1, and those trades.
.q8_day <- as.POSIXct("2026-01-08 00:00:00", tz = "UTC")
.q8_gate_bars <- function() {
  d <- .sbars("15m", "2026-01-08 00:00", "2026-01-08 01:45")
  d$n_trades <- 2; d$volume_base <- 10; d$high <- 1.001; d$low <- 0.999
  d
}
.q8_gate_trades <- function() {
  g <- expand.grid(k = 1:2, b = 1:8)
  data.frame(coin = "PAIR1", time = (as.numeric(.q8_day) + (g$b - 1L) * 900 + 100 + (g$k - 1L) * 10) * 1000,
             tid = as.numeric(g$b * 1000L + g$k), px = 1, sz = 5, side = "B", stringsAsFactors = FALSE)
}
.q8_gate_stage <- function(bars = .q8_gate_bars(), env = parent.frame()) .spot_stage(list(spot_15m = bars), env = env)

test_that("report Q8: consistent trades pass, and the row says what was compared", {
  r <- .report(.q8_gate_stage(), now = .now, q8_reader = .q8_stub(trades = .q8_gate_trades()))
  q8 <- .q8_row(r)
  expect_equal(nrow(q8), 1L)
  expect_equal(q8$table, "spot 15m")
  expect_equal(q8$result, "PASS")
  expect_match(q8$note, "8 bar(s) compared", fixed = TRUE)
  expect_equal(r$status, 0L)
})

test_that("report Q8 falsified: one changed size is FAIL in the row, and the exit stays 0 (report never blocks)", {
  tr <- .q8_gate_trades(); tr$sz[5] <- 6
  r <- .report(.q8_gate_stage(), now = .now, q8_reader = .q8_stub(trades = tr))
  expect_equal(.q8_row(r)$result, "FAIL")
  expect_match(.q8_row(r)$note, "8 bar(s) compared, 1 differ", fixed = TRUE)
  expect_equal(r$status, 0L)
})

test_that("report Q8: the pair list comes from the ledger, so a bar-less listed pair is not a PASS", {
  r <- .report(.q8_gate_stage(), now = .now,
               q8_reader = .q8_stub(trades = .q8_gate_trades(), coins = "PAIR1;PAIR9"))
  expect_equal(.q8_row(r)$result, "INDETERMINATE")
  expect_equal(.q8_row(r)$n_pass, 1L)
})

test_that("report Q8: a reader that fails is NOT RUN, the exit is 3, and the other rows are still printed", {
  boom <- function(kind, day) stop("Hugging Face said 503")
  r <- .report(.q8_gate_stage(), now = .now, q8_reader = boom)
  expect_equal(.q8_row(r)$result, "NOT RUN")
  expect_match(.q8_row(r)$note, "Hugging Face said 503")
  expect_equal(r$status, 3L)
  expect_gt(nrow(r$counts[r$counts$check == "Q9 freshness", ]), 0L)
  expect_gt(nrow(r$counts[r$counts$check == "Q7 peg outliers", ]), 0L)
})

test_that("report Q8: a trade file that cannot be read on a ledgered day is NOT RUN, not a pass", {
  stub <- .q8_stub(trades = .q8_gate_trades())
  flaky <- function(kind, day) if (kind == "trades" && day == "2026-01-05") stop("the file is corrupt") else stub(kind, day)
  r <- .report(.q8_gate_stage(), now = .now, q8_reader = flaky)
  expect_equal(.q8_row(r)$result, "NOT RUN")
  expect_match(.q8_row(r)$note, "the file is corrupt")
})

test_that("report Q8: a bar table without n_trades is NOT RUN", {
  r <- .report(.q8_gate_stage(.q8_gate_bars()[setdiff(names(.q8_gate_bars()), "n_trades")]), now = .now,
               q8_reader = .q8_stub(trades = .q8_gate_trades()))
  expect_equal(.q8_row(r)$result, "NOT RUN")
  expect_match(.q8_row(r)$note, "n_trades")
  expect_equal(r$status, 3L)
})

test_that("report Q8: no ledger published is NOT RUN, with that reason", {
  r <- .report(.q8_gate_stage(), now = .now, q8_reader = function(kind, day) NULL)
  expect_equal(.q8_row(r)$result, "NOT RUN")
  expect_match(.q8_row(r)$note, "no ledger published")
  expect_equal(r$status, 3L)
})

test_that("report Q8: a newest ledger with nothing before it in the window is NOT RUN, not a pass", {
  r <- .report(.q8_gate_stage(), now = .now, q8_reader = .q8_stub(ledger_days = "2026-01-10"))
  expect_equal(.q8_row(r)$result, "NOT RUN")
  expect_match(.q8_row(r)$note, "no ledger published")
})

test_that("Q8 reader budget: a read that runs over the total time is NOT RUN", {
  tick <- 0
  clock <- function() { tick <<- tick + 100; tick }
  expect_error(hl_gate_q8(.q8_gate_stage(), .q8_stub(trades = .q8_gate_trades()), .now,
                          total_s = 250, clock = clock), "time budget")
  expect_snapshot(error = TRUE, {
    tick <- 0
    hl_gate_q8(.q8_gate_stage(), .q8_stub(trades = .q8_gate_trades()), .now, total_s = 250, clock = clock)
  })
  r <- .report(.q8_gate_stage(), now = .now, q8_reader = .q8_stub(), q8_total_s = -1)
  expect_equal(.q8_row(r)$result, "NOT RUN")
  expect_match(.q8_row(r)$note, "time budget")
})

test_that("report Q8: the window is the 7 whole UTC days before the newest ledgered day, and no more is read", {
  log <- new.env()
  .report(.q8_gate_stage(), now = .now, q8_reader = .q8_stub(trades = .q8_gate_trades(), log = log))
  expect_equal(log$calls[1], "ledger 2026-01-10")          # newest first, found at once
  led <- sub("^ledger ", "", grep("^ledger ", log$calls, value = TRUE))
  trd <- sub("^trades ", "", grep("^trades ", log$calls, value = TRUE))
  expect_lte(length(led), 8L)
  expect_setequal(trd, format(as.Date("2026-01-03") + 0:6))  # the partial 01-10 is not judged
  expect_false("2026-01-10" %in% trd)
  # No ledger for the last two days: the search steps back to the newest one, and the window moves.
  log2 <- new.env()
  .report(.q8_gate_stage(), now = .now,
          q8_reader = .q8_stub(ledger_days = format(as.Date("2025-12-20") + 0:19), log = log2))
  expect_equal(log2$calls[1:3], c("ledger 2026-01-10", "ledger 2026-01-09", "ledger 2026-01-08"))
  expect_false("trades 2026-01-08" %in% log2$calls)           # the newest day itself is not judged
  expect_true("trades 2026-01-07" %in% log2$calls)
})

test_that("report Q8: trades of a day with no ledger are not read (their bars are not collected)", {
  log <- new.env()
  days <- setdiff(format(as.Date("2026-01-03") + 0:7), "2026-01-08")
  r <- .report(.q8_gate_stage(), now = .now,
               q8_reader = .q8_stub(ledger_days = days, trades = .q8_gate_trades(), log = log))
  expect_false("trades 2026-01-08" %in% log$calls)
  expect_equal(.q8_row(r)$result, "INDETERMINATE")             # PAIR1's bars that day were not collected
})

test_that("the Q8 file name comes from the collector label in worker.js, and a day's path follows the drain's", {
  expect_equal(hl_gate_q8_hf_path("trades", "2026-12-18"),
               "hyperliquid/spot_trades/date=2026-12-18/cf-1t.parquet")
  expect_equal(hl_gate_q8_hf_path("ledger", "2026-12-18"),
               "hyperliquid/spot_trades_runs/date=2026-12-18/cf-1t.parquet")
  expect_error(hl_gate_q8_hf_path("other", "2026-12-18"))
})

test_that("this file makes no report-mode call except through the two stubbed wrappers", {
  src <- readLines(testthat::test_path("test-hl-quality-gate.R"))
  expect_equal(sum(grepl("hl_gate_report[(]", src)), 1L)     # the wrapper
  expect_equal(sum(grepl("gate_main[(]", src) & grepl("\"report\"", src)), 0L)
  expect_equal(sum(grepl("[.]gate_main[(]args, now = now, q8_reader", src)), 1L)
})

# ── Pin: today's publish decision, recorded before the results-file refactor (Refs #1099) ──
# These two snapshots must stay green, unedited, through every later commit of the PR that
# adds the quality results file: what the weekly job publishes or withholds must not move.

test_that("pin: hl_gate_run's five fields on a pass, a fail and an undecided stage", {
  five <- function(r) r[c("status", "violations", "counts", "undecided", "other")]
  pass <- .run(.stage())
  fail <- .run(.stage(list(perp_hourly = .bad_price(5))))
  undecided <- .run(.stage(list(perp_4h = function(d) NULL)))
  expect_equal(c(pass$status, fail$status, undecided$status), c(0L, 1L, 3L))
  expect_snapshot({
    print(five(pass))
    print(five(fail))
    print(five(undecided))
  })
})

test_that("pin: the step-summary table of the report on the fresh fixture stage", {
  r <- .report(.fresh_stage(), now = .now, worker_js = .worker())
  expect_snapshot(cat(hl_gate_markdown(r$counts), sep = "\n"))
})

# ── hl_gate_read_flags: the delisted flag and the pair name, one row per market (Refs #1099) ──

test_that("the newest row of a market decides its delisted flag; no is_delisted column gives a reason", {
  old_true <- function(d) {
    d$is_delisted <- d$coin == "BTC" & d$time < max(d$time)
    d$pair_name <- paste0(d$coin, "/USDC")
    d
  }
  r <- hl_gate_read_flags(.stage(list(perp_hourly = old_true)), "perp_hourly")
  expect_null(r$why)
  expect_equal(nrow(r$data), 2L)
  expect_false(r$data$is_delisted[r$data$market == "BTC"])
  expect_equal(r$data$pair_name[r$data$market == "BTC"], "BTC/USDC")
  new_true <- function(d) { d$is_delisted <- d$coin == "BTC" & d$time == max(d$time); d }
  r2 <- hl_gate_read_flags(.stage(list(perp_hourly = new_true)), "perp_hourly")
  expect_true(r2$data$is_delisted[r2$data$market == "BTC"])
  expect_true(is.na(r2$data$pair_name[1]))                 # no pair_name column: NA, not an error
  none <- hl_gate_read_flags(.stage(), "perp_hourly")
  expect_null(none$data)
  expect_match(none$why, "perp_hourly: has no is_delisted column")
  expect_match(hl_gate_read_flags(.stage(list(perp_4h = function(d) NULL)), "perp_4h")$why, "the file is missing")
  dir <- .stage()
  writeLines("not parquet", file.path(dir, "spot_hourly.parquet"))
  expect_match(hl_gate_read_flags(dir, "spot_hourly")$why, "unreadable")
})

# ── Gate rows: every reason the gate can block, for the quality results file (Refs #1099) ──

# `gate --rows-out`, in process (the gate reads no network). Returns the exit status, the rows
# the gate saved (NULL when no file) and the messages it printed.
.gate_rows_run <- function(dir, exceptions = .tsv(env = parent.frame()), now = .now, rows_out = NULL,
                           env = parent.frame()) {
  out <- withr::local_tempdir(.local_envir = env)
  f <- rows_out %||% file.path(out, "rows.rds")
  msgs <- character()
  rc <- NULL
  capture.output(rc <- withCallingHandlers(
    .gate_main(c("gate", paste0("--dir=", dir), paste0("--exceptions=", exceptions),
                 paste0("--rows-out=", f)), now = now),
    message = function(m) { msgs <<- c(msgs, conditionMessage(m)); invokeRestart("muffleMessage") }))
  list(rc = rc, rows = if (file.exists(f)) readRDS(f), msgs = msgs, file = f)
}
.mrow <- function(rows, scope, check, market) {
  m <- rows$markets
  m[m$scope == scope & m$check_id == check & m$market == market, ]
}
.vrow <- function(rows, scope) rows$tables[rows$tables$scope == scope, ]

test_that("every gate rule maps to exactly one gate check", {
  expect_setequal(names(HLQ_GATE_RULE_CHECK), HL_GATE_RULES)
  expect_true(all(HLQ_GATE_RULE_CHECK %in% HLQ_CHECKS$check_id[HLQ_CHECKS$role == "gate"]))
})

test_that("a clean stage saves rows: exit 0, the run id, every verdict PASS", {
  withr::local_envvar(GITHUB_RUN_ID = "424242")
  g <- .gate_rows_run(.stage())
  expect_equal(g$rc, 0L)
  expect_equal(g$rows$run_id, "424242")
  expect_setequal(g$rows$tables$scope, HL_GATE_BARS$table)
  expect_true(all(g$rows$tables$status == "PASS"))
  expect_true(all(is.na(g$rows$tables$detail_class)))
  expect_setequal(unique(g$rows$markets$check_id), c("Q2", "Q3", "G_NA", "G_FUTURE"))
  expect_equal(nrow(g$rows$markets), 8L * 4L * 2L)   # eight tables, four checks, two markets
  expect_true(all(g$rows$markets$status == "PASS"))
})

test_that("a staged duplicate bar: exit 1, rows saved, the Q2 market row FAIL, the verdict FAIL kind rule", {
  g <- .gate_rows_run(.stage(list(perp_15m = function(d) rbind(d, d[1, ]))))
  expect_equal(g$rc, 1L)
  expect_false(is.null(g$rows))
  expect_equal(.mrow(g$rows, "perp_15m", "Q2", "BTC")$status, "FAIL")
  expect_equal(.mrow(g$rows, "perp_15m", "Q2", "BTC")$n_open, 1L)
  expect_equal(.mrow(g$rows, "perp_15m", "Q2", "ETH")$status, "PASS")
  v <- .vrow(g$rows, "perp_15m")
  expect_equal(c(v$status, v$detail_class), c("FAIL", "rule"))
  expect_match(v$reason, "open violations: Q2 x 1")
  expect_true(all(g$rows$tables$status[g$rows$tables$scope != "perp_15m"] == "PASS"))
})

test_that("a NA close is a G_NA FAIL; a bar dated tomorrow is a G_FUTURE FAIL", {
  g <- .gate_rows_run(.stage(list(perp_hourly = function(d) { d$close[2] <- NA; d })))
  expect_equal(g$rc, 1L)
  expect_equal(.mrow(g$rows, "perp_hourly", "G_NA", "BTC")$status, "FAIL")
  expect_equal(.mrow(g$rows, "perp_hourly", "Q3", "BTC")$status, "INDETERMINATE")   # Q3 could not decide it
  expect_equal(.mrow(g$rows, "perp_hourly", "G_NA", "ETH")$status, "PASS")
  g2 <- .gate_rows_run(.stage(list(perp_daily = function(d) { d$date[1] <- .today + 1L; d })))
  expect_equal(g2$rc, 1L)
  expect_equal(.mrow(g2$rows, "perp_daily", "G_FUTURE", "BTC")$status, "FAIL")
  expect_equal(.vrow(g2$rows, "perp_daily")$detail_class, "rule")
})

test_that("a perp_daily only validate_perp_daily rejects is a verdict FAIL of kind other, with no market row FAIL", {
  g <- .gate_rows_run(.stage(list(perp_daily = function(d) { d$dex[1] <- NA_character_; d })))
  expect_equal(g$rc, 1L)
  v <- .vrow(g$rows, "perp_daily")
  expect_equal(c(v$status, v$detail_class), c("FAIL", "other"))
  expect_false(any(g$rows$markets$status == "FAIL"))
})

test_that("a missing table: exit 3, rows saved, the verdict INDETERMINATE kind undecided, no market rows", {
  g <- .gate_rows_run(.stage(list(perp_4h = function(d) NULL)))
  expect_equal(g$rc, 3L)
  v <- .vrow(g$rows, "perp_4h")
  expect_equal(c(v$status, v$detail_class), c("INDETERMINATE", "undecided"))
  expect_match(v$reason, "perp_4h: the file is missing")
  expect_false("perp_4h" %in% g$rows$markets$scope)
})

test_that("a failing rule outranks an undecided table: kind rule, and the reason keeps both", {
  g <- .gate_rows_run(.stage(list(perp_hourly = function(d) { d$time[2] <- NA; d$close[3] <- NA; d })))
  expect_equal(g$rc, 1L)
  v <- .vrow(g$rows, "perp_hourly")
  expect_equal(c(v$status, v$detail_class), c("FAIL", "rule"))
  expect_match(v$reason, "open violations")
  expect_match(v$reason, "without a market or a bar time")
})

test_that("an unusable exceptions file: exit 3 and eight INDETERMINATE verdicts", {
  dir <- .stage()
  g <- .gate_rows_run(dir, exceptions = file.path(dir, "no-such.tsv"))
  expect_equal(g$rc, 3L)
  expect_equal(nrow(g$rows$tables), 8L)
  expect_true(all(g$rows$tables$status == "INDETERMINATE"))
  expect_true(all(g$rows$tables$detail_class == "undecided"))
  expect_match(g$rows$tables$reason[1], "exceptions file")
  expect_equal(nrow(g$rows$markets), 0L)
})

test_that("a listed exception is PASS with n_excepted 1", {
  line <- "perp_daily\tBTC\t2026-01-02\tlow_above_open_or_close\tplanted"
  g <- .gate_rows_run(.stage(list(perp_daily = .bad_price(5))), .tsv(line))
  expect_equal(g$rc, 0L)
  m <- .mrow(g$rows, "perp_daily", "Q3", "BTC")
  expect_equal(c(m$status, m$n_excepted, m$n_open), c("PASS", 1, 0))
  expect_match(m$reason, "1 listed exception")
  expect_equal(.vrow(g$rows, "perp_daily")$status, "PASS")
})

test_that("--rows-out inside --dir is a usage error and writes nothing", {
  dir <- .stage()
  inside <- file.path(dir, "rows.rds")
  g <- .gate_rows_run(dir, rows_out = inside)
  expect_equal(g$rc, 2L)
  expect_false(file.exists(inside))
  expect_match(paste(g$msgs, collapse = "\n"), "must not be inside --dir")
})

test_that("a rows file that cannot be written leaves the gate's exit status alone", {
  nowhere <- file.path(withr::local_tempdir(), "no", "such", "folder", "rows.rds")
  ok <- .gate_rows_run(.stage(), rows_out = nowhere)
  expect_equal(ok$rc, 0L)
  expect_false(file.exists(nowhere))
  expect_match(paste(ok$msgs, collapse = "\n"), "the gate rows were not written")
  bad <- .gate_rows_run(.stage(list(perp_hourly = .bad_price(5))), rows_out = nowhere)
  expect_equal(bad$rc, 1L)
})

test_that("isolation: when the row building aborts, the five fields and the exit status do not move", {
  five <- function(r) r[c("status", "violations", "counts", "undecided", "other")]
  fixtures <- list(pass = .stage(), fail = .stage(list(perp_hourly = .bad_price(5))),
                   undecided = .stage(list(perp_4h = function(d) NULL)))
  real <- lapply(fixtures, .run)
  .replace_global("hl_gate_rows", function(per) stop("boom: row building"))
  stubbed <- lapply(fixtures, .run)
  expect_identical(lapply(stubbed, five), lapply(real, five))
  expect_equal(vapply(stubbed, function(r) r$status, integer(1)), c(pass = 0L, fail = 1L, undecided = 3L))
  expect_equal(stubbed$fail$rows$why, "boom: row building")
  expect_null(stubbed$fail$rows$tables)
  expect_false(is.null(real$fail$rows$tables))
  g <- .gate_rows_run(fixtures$fail)
  expect_equal(g$rc, 1L)
  expect_equal(g$rows$why, "boom: row building")        # written as it is: the report shows NOT RUN
})

# ── The report step writes the quality results file (Refs #1099) ─────────────────────────────
# The gate step runs by Rscript (it reads no network); the report step runs in process through the
# stubbed Q8 reader, so no test reaches the network.

# A stage root with a `hyperliquid` folder holding the fresh bar tables, and an outside work folder.
.results_stage <- function(env = parent.frame()) {
  root <- withr::local_tempdir(.local_envir = env)
  hl <- file.path(root, "hyperliquid")
  dir.create(hl)
  src <- .fresh_stage(env = env)
  file.copy(file.path(src, list.files(src)), hl)
  list(root = root, hl = hl, out = file.path(hl, HLQ_RESULTS_FILE), tmp = withr::local_tempdir(.local_envir = env))
}
.listing <- function(root) list.files(root, recursive = TRUE, all.files = TRUE, include.dirs = TRUE)
.gate_by_rscript <- function(dir, rows_out, env = parent.frame()) {
  script <- here::here("scripts", "hl_quality_gate.R")
  out <- system2(file.path(R.home("bin"), "Rscript"),
                 c(shQuote(script), "gate", shQuote(paste0("--dir=", dir)),
                   shQuote(paste0("--exceptions=", .tsv(env = env))), shQuote(paste0("--rows-out=", rows_out))),
                 stdout = TRUE, stderr = TRUE)
  attr(out, "status") %||% 0L
}
.report_args <- function(s, rows = NULL, bars = "published", tmp = s$tmp, out = s$out) {
  c("report", paste0("--dir=", s$hl), paste0("--out=", out), paste0("--tmp-dir=", tmp),
    paste0("--bars=", bars), if (!is.null(rows)) paste0("--gate-rows=", rows))
}
.quiet_main <- function(args) {
  rc <- NULL
  msgs <- character()
  capture.output(rc <- withCallingHandlers(
    .main_report(args, now = .now),
    message = function(m) { msgs <<- c(msgs, conditionMessage(m)); invokeRestart("muffleMessage") }))
  list(rc = rc, msgs = msgs)
}

test_that("gate --rows-out by Rscript, then report --out in process, gives a file the reader accepts", {
  withr::local_envvar(GITHUB_RUN_ID = "5150")
  s <- .results_stage()
  rows <- file.path(withr::local_tempdir(), "rows.rds")
  expect_equal(.gate_by_rscript(s$hl, rows), 0L)
  expect_true(file.exists(rows))
  g <- .quiet_main(.report_args(s, rows))
  expect_equal(g$rc, 0L)
  x <- hl_qr_read(s$out, reader = hl_qr_reader_arrow)
  expect_equal(x$state, "ok", info = x$reason)
  expect_equal(unique(x$data$run_id), "5150")
  expect_equal(unique(x$data$bars_state), "published")
  expect_setequal(unique(x$data$row_kind), c("check", "table_column"))
  gate <- x$data[x$data$check_id %in% "GATE", ]
  expect_equal(nrow(gate), 8L)
  expect_true(all(gate$status == "PASS"))
  expect_equal(list.files(s$tmp), character())
  expect_equal(list.files(s$hl, pattern = "tmp|part"), character())
})

test_that("a withheld week says so in the file", {
  s <- .results_stage()
  g <- .quiet_main(.report_args(s, bars = "withheld"))
  expect_equal(g$rc, 0L)
  expect_equal(unique(hl_qr_read(s$out, reader = hl_qr_reader_arrow)$data$bars_state), "withheld")
})

test_that("without --gate-rows the gate checks are NOT RUN in the file, never PASS", {
  s <- .results_stage()
  .quiet_main(.report_args(s))
  d <- hl_qr_read(s$out, reader = hl_qr_reader_arrow)$data
  gate <- d[d$check_id %in% c("Q2", "Q3", "G_NA", "G_FUTURE", "GATE"), ]
  expect_true(all(gate$status == "NOT RUN"))
  expect_match(gate$reason[1], "the gate did not finish")
})

test_that("a rows file from another run, or an unreadable one, is NOT RUN", {
  s <- .results_stage()
  withr::local_envvar(GITHUB_RUN_ID = "1")
  rows <- file.path(withr::local_tempdir(), "rows.rds")
  .gate_by_rscript(s$hl, rows)
  withr::local_envvar(GITHUB_RUN_ID = "2")
  .quiet_main(.report_args(s, rows))
  d <- hl_qr_read(s$out, reader = hl_qr_reader_arrow)$data
  expect_true(all(d$status[d$check_id %in% "GATE"] == "NOT RUN"))
  expect_match(d$reason[d$check_id %in% "GATE"][1], "belong to run 1, not 2")
  junk <- withr::local_tempfile(); writeLines("not rds", junk)
  s2 <- .results_stage()
  .quiet_main(.report_args(s2, junk))
  d2 <- hl_qr_read(s2$out, reader = hl_qr_reader_arrow)$data
  expect_match(d2$reason[d2$check_id %in% "GATE"][1], "could not be built: unreadable")
})

test_that("a write that fails is exit 3 and leaves the stage exactly as it was", {
  s <- .results_stage()
  before <- .listing(s$root)
  # a temporary folder that does not exist
  g <- .quiet_main(.report_args(s, tmp = file.path(s$tmp, "nope")))
  expect_equal(g$rc, 3L)
  expect_match(paste(g$msgs, collapse = "\n"), "the results file was not written")
  expect_equal(.listing(s$root), before)
  # a temporary folder inside the stage
  inside <- file.path(s$root, "work"); dir.create(inside)
  g2 <- .quiet_main(.report_args(s, tmp = inside))
  expect_equal(g2$rc, 3L)
  expect_equal(.listing(s$root), c(before, "work"))
  # a validator fault planted through a stubbed builder
  orig <- get("hl_qr_build", envir = globalenv())
  .replace_global("hl_qr_build", function(...) { x <- orig(...); x$status[1] <- "PASSED"; x })
  g3 <- .quiet_main(.report_args(s))
  expect_equal(g3$rc, 3L)
  expect_match(paste(g3$msgs, collapse = "\n"), "outside its vocabulary")
  expect_equal(.listing(s$root), c(before, "work"))
  expect_equal(list.files(s$tmp), character())
})

test_that("usage: a bad --bars is 2 with or without --out; --out needs --bars and --tmp-dir", {
  s <- .results_stage()
  expect_equal(.quiet_main(c("report", paste0("--dir=", s$hl), "--bars=maybe"))$rc, 2L)
  expect_equal(.quiet_main(.report_args(s, bars = "maybe"))$rc, 2L)
  expect_equal(.quiet_main(c("report", paste0("--dir=", s$hl), paste0("--out=", s$out)))$rc, 2L)
  expect_equal(.quiet_main(c("report", paste0("--dir=", s$hl), paste0("--out=", s$out), "--bars=published"))$rc, 2L)
  expect_false(file.exists(s$out))
})

test_that("without --out the report is as before: no file, same table and status", {
  s <- .results_stage()
  plain <- .quiet_main(c("report", paste0("--dir=", s$hl)))
  expect_equal(plain$rc, 0L)
  expect_equal(list.files(s$hl, pattern = "quality"), character())
  # the printed counts table and the exit code, with and without --out, on the same stage
  printed <- function(args) {
    rc <- NULL
    lines <- capture.output(suppressMessages(rc <- .main_report(args, now = .now)))
    list(rc = rc, lines = lines)
  }
  without <- printed(c("report", paste0("--dir=", s$hl)))
  with <- printed(.report_args(s))
  expect_true(file.exists(s$out))
  expect_gt(length(without$lines), 5L)
  expect_true(any(grepl("Q1 gaps", without$lines, fixed = TRUE)))
  expect_identical(with$lines, without$lines)
  expect_identical(with$rc, without$rc)
  expect_identical(without$rc, 0L)
})

# What counts as a report-mode shell call: a call to system2/system/processx/callr whose arguments,
# joined, carry the word "report" as a string. Walks parsed calls, so a call split over several
# lines is found as one call.
.shell_report_calls <- function(exprs) {
  n <- 0L
  walk <- function(e) {
    if (is.call(e)) {
      fn <- paste(deparse(e[[1]]), collapse = "")
      if (grepl("(^|::)(system2|system|run|processx|r|r_bg)$", fn) && any(grepl("\"report\"", deparse(e)))) n <<- n + 1L
      for (a in as.list(e)) if (!missing(a)) walk(a)
    }
  }
  for (e in exprs) walk(e)
  n
}

test_that("no test file of the quality code runs `report` through a shell, one line or several", {
  one <- parse(text = "system2('Rscript', c(script, \"report\", dir))", keep.source = FALSE)
  many <- parse(text = "system2(\n  file.path(R.home('bin'), 'Rscript'),\n  c(script,\n    \"report\",\n    dir))", keep.source = FALSE)
  expect_equal(.shell_report_calls(one), 1L)
  expect_equal(.shell_report_calls(many), 1L)
  files <- list.files(testthat::test_path(), pattern = "^test-hl-.*[.]R$", full.names = TRUE)
  expect_true(length(files) >= 4L)
  for (f in files) expect_equal(.shell_report_calls(parse(f, keep.source = FALSE)), 0L, info = basename(f))
})

# ── The exchange's own last bar, read by the report step (Refs #1239) ────────────────────────
# The record is SYNTHETIC (no exchange was asked): one row per venue, coin and interval of the
# fresh stage, the exchange's last bar being the stage's own.

.exchange_record <- function(asked = .now - 3600, outcome = "answered") {
  rows <- lapply(HL_GATE_BARS$table, function(t) {
    grain <- HL_GATE_BARS$grain[HL_GATE_BARS$table == t]
    step <- HLQ_STEP_SECS[[grain]]
    end <- as.POSIXct(floor(as.numeric(.now) / step) * step - step, origin = "1970-01-01", tz = "UTC")
    data.frame(instrument_type = if (startsWith(t, "spot")) "spot" else "perp", dex = "",
               coin = c("BTC", "ETH"), interval = grain, is_delisted = FALSE, outcome = outcome,
               exchange_last = end, window_start = as.POSIXct(NA_real_, tz = "UTC"), asked_at = asked,
               reason = NA_character_, stringsAsFactors = FALSE)
  })
  do.call(rbind, rows)
}
.put_exchange <- function(d, dir) arrow::write_parquet(d, file.path(dir, HL_GATE_EXCHANGE_FILE))
.q9p_rows <- function(s) {
  x <- hl_qr_read(s$out, reader = hl_qr_reader_arrow)$data
  x[x$check_id %in% "Q9P" & x$level %in% "market", ]
}

test_that("end to end: a staged pair that lost its last bar is FAIL 'behind' in the written file, and the exit is unchanged", {
  s <- .results_stage()
  .put_exchange(.exchange_record(), s$hl)
  g <- .quiet_main(.report_args(s))
  expect_equal(g$rc, 0L)
  ok <- .q9p_rows(s)
  expect_equal(nrow(ok), 16L)
  expect_true(all(ok$status == "PASS"))
  expect_true(all(ok$detail_class == "current"))
  # planted fault: delete BTC's newest hourly bar from the staged table
  p <- file.path(s$hl, "perp_hourly.parquet")
  d <- as.data.frame(arrow::read_parquet(p))
  d <- d[!(d$coin == "BTC" & d$time == max(d$time[d$coin == "BTC"])), ]
  arrow::write_parquet(d, p)
  g2 <- .quiet_main(.report_args(s))
  expect_equal(g2$rc, 0L)                                  # the report never blocks
  bad <- .q9p_rows(s)
  hit <- bad$scope == "perp_hourly" & bad$market == "BTC"
  expect_equal(c(bad$status[hit], bad$detail_class[hit]), c("FAIL", "behind"))
  expect_match(bad$reason[hit], "^1 bar\\(s\\) behind the exchange")
  expect_true(all(bad$status[!hit] == "PASS"))
  expect_equal(list.files(s$tmp), character())
})

test_that("no record, a record older than 24 hours, or one with an unknown word: every pair INDETERMINATE not_asked, exit unchanged", {
  none <- .results_stage()
  g <- .quiet_main(.report_args(none))
  expect_equal(g$rc, 0L)
  rows <- .q9p_rows(none)
  expect_true(all(rows$status == "INDETERMINATE" & rows$detail_class == "not_asked"))
  expect_match(rows$reason[1], "exchange_last_bar.parquet: the file is missing")
  old <- .results_stage()
  .put_exchange(.exchange_record(asked = .now - 25 * 3600), old$hl)
  expect_equal(.quiet_main(.report_args(old))$rc, 0L)
  rows <- .q9p_rows(old)
  expect_true(all(rows$status == "INDETERMINATE" & rows$detail_class == "not_asked"))
  expect_match(rows$reason[1], "older than 24 hours")
  odd <- .results_stage()
  .put_exchange(.exchange_record(outcome = "probably"), odd$hl)
  expect_equal(.quiet_main(.report_args(odd))$rc, 0L)
  rows <- .q9p_rows(odd)
  expect_true(all(rows$status == "INDETERMINATE" & rows$detail_class == "not_asked"))
  expect_match(rows$reason[1], "outside the vocabulary: probably")
})

test_that("the exchange record reader says why a record is unusable, and passes a good one", {
  good <- withr::local_tempdir()
  .put_exchange(.exchange_record(), good)
  r <- hl_gate_read_exchange(good)
  expect_null(r$why)
  expect_equal(nrow(r$data), 16L)
  why <- function(edit) {
    d <- withr::local_tempdir()
    .put_exchange(edit(.exchange_record()), d)
    hl_gate_read_exchange(d)$why
  }
  expect_match(hl_gate_read_exchange(withr::local_tempdir())$why, "the file is missing")
  expect_match(hl_gate_read_exchange(NULL)$why, "no folder was given")
  bad <- withr::local_tempdir()
  writeLines("not parquet", file.path(bad, HL_GATE_EXCHANGE_FILE))
  expect_match(hl_gate_read_exchange(bad)$why, "unreadable")
  expect_match(why(function(d) d[setdiff(names(d), "asked_at")]), "lacks column\\(s\\) asked_at")
  expect_match(why(function(d) d[0, ]), "zero rows")
  expect_match(why(function(d) { d$asked_at <- as.numeric(d$asked_at); d }), "`asked_at` has the wrong type")
  expect_match(why(function(d) { d$outcome[1] <- NA; d }), "not text or has a NA")
  expect_match(why(function(d) rbind(d, d[1, ])), "more than once")
  expect_match(why(function(d) { d$outcome[1] <- "maybe"; d }), "outside the vocabulary: maybe")
})
