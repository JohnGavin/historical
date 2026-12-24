testthat::local_edition(3)
source(here::here("R", "hl_quality.R"))
source(here::here("R", "hl_quality_report.R"))
source(here::here("R", "hl_quality_results.R"))
source(here::here("scripts", "hl_quality_gate.R"))   # hl_qr_write lives with the job script

# The quality results file: schema, builder, validator, writer, reader (Refs #1099).
# No network: frames are built here, the file goes to a temporary folder.

.now <- as.POSIXct("2026-01-10 12:34:00", tz = "UTC")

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
    list(data = d, why = NULL)
  })
  stats::setNames(f, HL_GATE_BARS$table)
}
.q7 <- function(keep) {
  r <- hl_q_result("Q7 peg outliers", "15m/1h/1d",
                   hl_q_row("PAIR1", "PASS", kind = "judged", n_real_depeg_days = 1L),
                   details = data.frame(market = "PAIR1", day = as.Date("2026-01-05"), class = "real_depeg",
                                        grains_out = "15m,1h", max_dev_bps = 55.69999999999964,
                                        stringsAsFactors = FALSE))
  r
}
.q8 <- function() {
  hl_q_result("Q8 trades vs bars", "15m",
              hl_q_row("PAIR1", "PASS", judged = 8L, failed = 0L, shortfall = 0L, excess = 0L,
                       no_trades = 0L, not_collected = 0L))
}
.flags <- function() {
  f <- lapply(HL_GATE_BARS$table, function(t) {
    list(data = data.frame(market = c("BTC", "ETH"), is_delisted = FALSE,
                           pair_name = c("BTC/USDC", NA), stringsAsFactors = FALSE), why = NULL)
  })
  stats::setNames(f, HL_GATE_BARS$table)
}
.gate_rows <- function(run_id = "77") {
  mk <- expand.grid(scope = HL_GATE_BARS$table, check_id = c("Q2", "Q3", "G_NA", "G_FUTURE"),
                    market = c("BTC", "ETH"), stringsAsFactors = FALSE)
  mk$status <- "PASS"; mk$n_open <- 0L; mk$n_excepted <- 0L; mk$reason <- ""
  list(run_id = run_id,
       tables = data.frame(scope = HL_GATE_BARS$table, status = "PASS", detail_class = NA_character_,
                           reason = "", stringsAsFactors = FALSE),
       markets = mk)
}
.meta <- function(run_id = "77") {
  list(run_id = run_id, code_revision = "unknown", judged_at = .now, bars_state = "published")
}
.tcols <- function(dir = withr::local_tempdir(.local_envir = parent.frame())) {
  p <- file.path(dir, "perp_hourly.parquet")
  d <- data.frame(coin = c("BTC", "ETH", "BTC"), time = .now - c(3, 2, 1) * 3600,
                  extra = c(1, NA, NA), stringsAsFactors = FALSE)
  arrow::write_parquet(d, p)
  hl_qr_table_columns(c(perp_hourly = p, perp_4h = file.path(dir, "gone.parquet")),
                      c(perp_hourly = "time", perp_4h = "time"))
}
.build <- function(frames = .frames(), gate = .gate_rows(), meta = .meta(), tc = .tcols(),
                   q7 = .q7) {
  rep <- hl_quality_report(frames, .now, q7 = q7, q8 = .q8, keep_results = TRUE, flags = .flags())
  hl_qr_build(rep, gate, .flags(), tc, meta)
}

test_that("table columns come from the file itself: an extra column appears, nulls are counted, a missing file says why", {
  tc <- .tcols()
  ph <- tc[tc$scope == "perp_hourly", ]
  expect_setequal(ph$column_name, c("coin", "time", "extra"))
  expect_equal(ph$value[ph$column_name == "extra"], 2)
  expect_equal(ph$value[ph$column_name == "coin"], 0)
  expect_equal(unique(ph$n_rows), 3)
  expect_equal(ph$column_position[match(c("coin", "time", "extra"), ph$column_name)], 1:3)
  expect_equal(unique(ph$first_bar), min(.now - c(3, 2, 1) * 3600))
  gone <- tc[tc$scope == "perp_4h", ]
  expect_equal(nrow(gone), 1L)
  expect_equal(gone$column_position, 0L)
  expect_true(is.na(gone$column_name))
  expect_match(gone$reason, "perp_4h: the file is missing")
  # 3 NA of 10
  p <- file.path(withr::local_tempdir(), "t.parquet")
  arrow::write_parquet(data.frame(x = c(rep(NA_real_, 3), 1:7)), p)
  expect_equal(hl_qr_table_columns(c(t = p))$value, 3)
})

test_that("a built file is valid, complete and typed; every expected market has a row", {
  x <- .build()
  expect_silent(hl_qr_validate(x))
  expect_setequal(unique(x$row_kind), HLQ_ROW_KINDS)
  expect_equal(names(x), HLQ_RESULTS_COLS$column)
  expect_equal(unique(x$run_id), "77")
  # Q1 has a market row for every market of every readable table
  q1 <- x[x$check_id %in% "Q1" & x$level %in% "market", ]
  expect_equal(nrow(q1), 8L * 2L)
  # a market removed from one check's per_market is INDETERMINATE "no result for this market"
  rep <- hl_quality_report(.frames(), .now, q7 = .q7, q8 = .q8, keep_results = TRUE, flags = .flags())
  i <- which(vapply(rep$results, function(e) e$check_id == "Q6" && e$scope == "perp_hourly", logical(1)))
  rep$results[[i]]$per_market <- rep$results[[i]]$per_market[rep$results[[i]]$per_market$market != "ETH", ]
  y <- hl_qr_build(rep, .gate_rows(), .flags(), .tcols(), .meta())
  r <- y[y$check_id %in% "Q6" & y$scope == "perp_hourly" & y$market %in% "ETH", ]
  expect_equal(c(r$status, r$reason), c("INDETERMINATE", "no result for this market"))
  # Q4: two rows for one market with different comparisons are valid
  q4 <- x[x$check_id %in% "Q4" & x$market %in% "BTC" & x$scope == "perp 15m/1h/1d", ]
  expect_gt(length(unique(q4$comparison)), 1L)
  # depeg days and gate rows
  expect_equal(x$day[x$row_kind == "depeg_day"], as.Date("2026-01-05"))
  expect_equal(sum(x$check_id %in% "GATE"), 8L)
  # the pair name is the market id when none is known
  expect_equal(unique(x$pair_name[x$market %in% "ETH" & x$row_kind == "check"]), "ETH")
  expect_equal(unique(x$pair_name[x$market %in% "BTC" & x$row_kind == "check"]), "BTC/USDC")
})

test_that("gate rows that are unusable, or from another run, give NOT RUN, never PASS", {
  for (g in list(NULL, list(why = "boom"), .gate_rows("999"))) {
    x <- .build(gate = g)
    gate_rows <- x[x$check_id %in% c("Q2", "Q3", "G_NA", "G_FUTURE", "GATE"), ]
    expect_equal(nrow(gate_rows), 8L * 5L)
    expect_true(all(gate_rows$status == "NOT RUN"))
    expect_true(all(gate_rows$level == "table"))
    expect_match(gate_rows$reason[1], "gate")
  }
  expect_match(.build(gate = .gate_rows("999"))$reason[.build(gate = .gate_rows("999"))$check_id %in% "GATE"][1], "run 999")
})

test_that("a gate check with no row for a table gets a table-level row, never PASS", {
  ids <- c("Q2", "Q3", "G_NA", "G_FUTURE", "GATE")
  complete <- function(x) {
    for (t in HL_GATE_BARS$table) {
      for (id in ids) {
        r <- x[x$check_id %in% id & x$scope == t & x$row_kind == "check", ]
        expect_gt(nrow(r), 0L)
      }
    }
  }
  # the exceptions file was unusable: no market rows at all
  g1 <- .gate_rows()
  g1$markets <- g1$markets[0, ]
  x1 <- .build(gate = g1)
  complete(x1)
  b1 <- x1[x1$check_id %in% c("Q2", "Q3", "G_NA", "G_FUTURE"), ]
  expect_equal(nrow(b1), 8L * 4L)
  expect_false(any(b1$status == "PASS"))
  expect_true(all(b1$level == "table"))
  expect_silent(hl_qr_validate(x1))
  # one table could not be judged: its market rows are gone and its GATE row says why
  g2 <- .gate_rows()
  g2$markets <- g2$markets[g2$markets$scope != "perp_4h", ]
  i <- g2$tables$scope == "perp_4h"
  g2$tables$status[i] <- "NOT RUN"
  g2$tables$reason[i] <- "perp_4h: the file is missing"
  x2 <- .build(gate = g2)
  complete(x2)
  b2 <- x2[x2$check_id %in% c("Q2", "Q3", "G_NA", "G_FUTURE") & x2$scope == "perp_4h", ]
  expect_equal(nrow(b2), 4L)
  expect_true(all(b2$status == "NOT RUN"))
  expect_match(b2$reason, "perp_4h: the file is missing", fixed = TRUE)
  # rows the gate did produce are unchanged
  other <- x2[x2$check_id %in% c("Q2", "Q3", "G_NA", "G_FUTURE") & x2$scope != "perp_4h", ]
  expect_true(all(other$status == "PASS" & other$level == "market"))
  expect_snapshot(print(b2[order(b2$check_id), c("check_id", "scope", "level", "status", "reason")],
                        row.names = FALSE))
})

test_that("the builder, the arrow reader and the writer agree: ok, and equal frames", {
  x <- .build()
  stage <- withr::local_tempdir()
  dir.create(file.path(stage, "hyperliquid"))
  tmp <- withr::local_tempdir()
  path <- file.path(stage, "hyperliquid", HLQ_RESULTS_FILE)
  hl_qr_write(x, path, tmp)
  expect_true(file.exists(path))
  expect_equal(list.files(tmp), character())                      # the temporary file moved
  expect_equal(list.files(file.path(stage, "hyperliquid")), HLQ_RESULTS_FILE)
  back <- hl_qr_read(path, reader = hl_qr_reader_arrow)
  expect_equal(back$state, "ok")
  expect_equal(back$data, x)
  # the numbers are never rounded
  expect_identical(back$data$value[back$data$row_kind == "depeg_day"], 55.69999999999964)
  # the default reader, on the same local file: same state, same data
  dflt <- hl_qr_read(path)
  expect_equal(dflt$state, "ok")
  expect_equal(dflt$data, back$data)
  # the file's columns and their types, as a reader sees them
  expect_snapshot(print(data.frame(column = names(back$data),
                                   type = vapply(back$data, function(v) class(v)[1], character(1)),
                                   row.names = NULL), row.names = FALSE))
})

test_that("each fault gives 'invalid' with its own message", {
  x <- .build()
  bad <- function(f) hl_qr_read("x", reader = function(s) f(x))
  r1 <- bad(function(x) { x$schema_version <- 2L; x })
  r2 <- bad(function(x) x[setdiff(names(x), "reason")])
  r3 <- bad(function(x) { x$status[1] <- "PASSED"; x })
  r4 <- bad(function(x) { x$check_id[1] <- "Q99"; x })
  r5 <- bad(function(x) { x$run_id[1] <- "other"; x })
  r6 <- bad(function(x) { i <- which(x$check_id %in% "Q4" & x$level %in% "market")[1]; rbind(x, x[i, ]) })
  r7 <- bad(function(x) { x$extra <- 1; x })
  r8 <- bad(function(x) { x$n_problem <- as.numeric(x$n_problem); x })
  r9 <- bad(function(x) { x$status[x$row_kind == "check"][1] <- NA; x })
  for (r in list(r1, r2, r3, r4, r5, r6, r7, r8, r9)) {
    expect_equal(r$state, "invalid")
    expect_null(r$data)
  }
  expect_snapshot({
    cat(r1$reason, r2$reason, r3$reason, r4$reason, r5$reason, r6$reason, r7$reason, r8$reason, r9$reason,
        sep = "\n")
  })
  expect_error(hl_qr_validate(x[0, ]), NA)
})

test_that("any other read failure, a 404-shaped one included, is rethrown", {
  expect_error(hl_qr_read("x", reader = function(s) stop("HTTP 404 Not Found")), "404")
  expect_error(hl_qr_read("x", reader = function(s) stop("Could not resolve host")), "resolve host")
})

test_that("the writer refuses a temporary folder inside the stage, or absent, and leaves the stage as it was", {
  x <- .build()
  stage <- withr::local_tempdir()
  dir.create(file.path(stage, "hyperliquid"))
  path <- file.path(stage, "hyperliquid", HLQ_RESULTS_FILE)
  before <- list.files(stage, recursive = TRUE, all.files = TRUE, include.dirs = TRUE)
  inside <- file.path(stage, "work"); dir.create(inside)
  expect_error(hl_qr_write(x, path, inside), "inside the stage")
  expect_error(hl_qr_write(x, path, stage), "inside the stage")
  expect_error(hl_qr_write(x, path, file.path(withr::local_tempdir(), "nope")), "does not exist")
  bad <- x; bad$status[1] <- "PASSED"
  expect_error(hl_qr_write(bad, path, withr::local_tempdir()), class = "hl_quality_results_invalid")
  after <- list.files(stage, recursive = TRUE, all.files = TRUE, include.dirs = TRUE)
  expect_equal(after, c(before, "work"))
  expect_false(file.exists(path))
  # the abort messages, with the temporary folders scrubbed
  msg <- function(...) cat(conditionMessage(tryCatch(hl_qr_write(...), error = function(e) e)), "\n")
  scrub <- function(l) gsub("(/[^ \"]*)+", "<path>", l)
  expect_snapshot({
    msg(x, path, inside)
    msg(x, path, file.path(withr::local_tempdir(), "nope"))
  }, transform = scrub)
})

test_that("a rename that fails deletes the temporary file and aborts", {
  x <- .build()
  stage <- withr::local_tempdir()                       # no hyperliquid folder: the rename cannot work
  tmp <- withr::local_tempdir()
  expect_error(hl_qr_write(x, file.path(stage, "hyperliquid", HLQ_RESULTS_FILE), tmp), "could not move")
  expect_equal(list.files(tmp), character())
})

test_that("the job-side files never attach duckplyr and call it by name in one reader only", {
  for (f in c("hl_quality_results.R", "hl_quality_report.R", "hl_quality.R")) {
    src <- readLines(here::here("R", f))
    code <- src[!grepl("^\\s*#", src)]
    expect_false(any(grepl("library\\(duckplyr|require\\(duckplyr", code)), info = f)
    expect_false(any(grepl("(^|[^:])read_parquet_duckdb\\(", code)), info = f)
  }
  src <- readLines(here::here("R", "hl_quality_results.R"))
  expect_equal(sum(grepl("duckplyr::", src[!grepl("^\\s*#", src)])), 1L)
  # a fixture copy with library(duckplyr) fails the same test
  fixture <- c(src, "library(duckplyr)")
  expect_true(any(grepl("library\\(duckplyr", fixture[!grepl("^\\s*#", fixture)])))
})

# ── Q9P detail_class: the machine word of the exchange's verdict on a pair (Refs #1239) ──────

test_that("a Q9P detail_class outside the vocabulary is invalid; an old file with NA there is valid", {
  x <- .build()                       # no exchange record was read: every pair is not_asked
  q9p <- x$check_id %in% "Q9P" & x$level %in% "market"
  expect_equal(sum(q9p), 8L * 2L)
  expect_true(all(x$detail_class[q9p] == "not_asked"))
  expect_true(all(x$status[q9p] == "INDETERMINATE"))
  expect_true(all(x$detail_class[q9p] %in% HLQ_Q9P_CLASSES))
  bad <- x
  bad$detail_class[which(q9p)[1]] <- "quiet_ish"
  r <- hl_qr_read("x", reader = function(s) bad)
  expect_equal(r$state, "invalid")
  expect_match(r$reason, "detail_class.*quiet_ish.*outside its vocabulary")
  # the GATE vocabulary does not leak into Q9P, nor the Q9P one into GATE
  swap <- x
  swap$detail_class[which(q9p)[1]] <- "rule"
  expect_equal(hl_qr_read("x", reader = function(s) swap)$state, "invalid")
  gate_bad <- x
  gate_bad$detail_class[which(x$check_id %in% "GATE")[1]] <- "quiet"
  expect_equal(hl_qr_read("x", reader = function(s) gate_bad)$state, "invalid")
  # a file written before the column was filled: NA is valid
  old <- x
  old$detail_class[q9p] <- NA_character_
  expect_equal(hl_qr_read("x", reader = function(s) old)$state, "ok")
  for (cl in HLQ_Q9P_CLASSES) {
    ok <- x; ok$detail_class[which(q9p)[1]] <- cl
    expect_equal(hl_qr_read("x", reader = function(s) ok)$state, "ok", info = cl)
  }
})
