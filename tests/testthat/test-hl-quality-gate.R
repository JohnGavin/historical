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
                  low = 9, close = 11, volume_base = 5, stringsAsFactors = FALSE)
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
  r <- hl_gate_report(.fresh_stage(stale = c("perp_hourly", "spot_daily")), now = .now)
  expect_equal(r$status, 0L)
  q9 <- r$counts[r$counts$check == "Q9 freshness", ]
  expect_setequal(q9$table[q9$result == "FAIL"], c("perp_hourly", "spot_daily"))
  expect_equal(sum(q9$result == "PASS"), 6L)
  expect_setequal(unique(r$counts$check),
                  c("Q1 gaps", "Q4 grains agree", "Q6 zero-volume bars", "Q9 freshness",
                    "exempted untraded bars"))
})

test_that("report writes the counts table to the step summary; a missing table is 3", {
  dir <- .fresh_stage()
  sumf <- withr::local_tempfile()
  withr::local_envvar(GITHUB_STEP_SUMMARY = sumf)
  invisible(capture.output(rc <- .gate_main(c("report", paste0("--dir=", dir)), now = .now)))
  expect_equal(rc, 0L)
  expect_true(any(grepl("| Q9 freshness | perp_daily | PASS |", readLines(sumf), fixed = TRUE)))
  unlink(file.path(dir, "perp_15m.parquet"))
  invisible(capture.output(rc <- suppressMessages(.gate_main(c("report", paste0("--dir=", dir)), now = .now))))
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
