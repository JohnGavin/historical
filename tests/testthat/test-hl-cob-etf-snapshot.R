testthat::local_edition(3)
# Cost-of-beta ETF cells (#1105): the committed distribution-yield snapshot as the fallback
# when Yahoo fails, the short cause that reaches a cell, the futures-fund rule, and the
# snapshot writer. No network: the Yahoo fetch is injected.

source(here::here("R/hl_t0_inputs.R"))
source(here::here("R/hl_cob_inputs.R"))
source(here::here("R/hl_cob_table.R"))

today <- as.Date("2026-12-09")
snap_day <- "2026-11-25"

# A synthetic Yahoo v8 chart reply: one bar a day from `from` to `to` (close 100), one
# dividend of `div` on `div_date` (NULL for none).
.chart_json <- function(from = as.Date("2025-10-01"), to = as.Date("2026-12-07"),
                        div = 2, div_date = as.Date("2026-06-15")) {
  days <- seq(from, to, by = "day")
  ts <- as.integer(as.numeric(as.POSIXct(days, tz = "UTC"))) + 14L * 3600L
  res <- list(timestamp = ts,
              indicators = list(quote = list(list(close = rep(100, length(ts)))),
                                adjclose = list(list(adjclose = rep(100, length(ts))))))
  if (!is.null(div)) {
    dts <- as.integer(as.numeric(as.POSIXct(div_date, tz = "UTC"))) + 14L * 3600L
    res$events <- list(dividends = stats::setNames(list(list(amount = div, date = dts)), dts))
  }
  as.character(jsonlite::toJSON(list(chart = list(result = list(res), error = NULL)),
                                auto_unbox = TRUE, null = "null"))
}

.write_snapshot <- function(dir, spy = 0.012, gld = 0, asof = snap_day) {
  p <- file.path(dir, "etf_yield_snapshot.csv")
  writeLines(c("# Written by scripts/fetch_t0_inputs.R", "etf,distribution_yield,asof,source",
               paste("SPY", spy, asof, "test", sep = ","), paste("GLD", gld, asof, "test", sep = ",")), p)
  p
}

.refuse <- function(code = 429L) {
  function(sym) {
    cli::cli_abort(c("x" = "GET failed with HTTP {code}.", "i" = "Host: {.val query1.finance.yahoo.com}."))
  }
}

# ── The short cause ─────────────────────────────────────────────────────────

test_that("the cause helper strips cli text and keeps the cause", {
  raw <- "✖ GET failed with HTTP 429.\nℹ Host: \"query1.finance.yahoo.com\"."
  s <- .hl_cob_short_cause(raw)
  expect_equal(s, "Yahoo refused the request (HTTP 429)")
  expect_false(grepl("✖|ℹ|Host", s))
  expect_equal(.hl_cob_short_cause("GET failed with HTTP 503."), "Yahoo failed (HTTP 503)")
  expect_equal(.hl_cob_short_cause("Timeout was reached [query1.finance.yahoo.com]: x. More."),
               "Yahoo failed (Timeout was reached [query1.finance.yahoo.com]: x)")
  expect_lte(nchar(.hl_cob_short_cause(strrep("abc ", 100))), 100L)
  expect_equal(.hl_cob_short_cause(""), "Yahoo failed (unknown cause)")
})

# ── Yahoo fails: snapshot, no snapshot, too old ─────────────────────────────

test_that("a Yahoo failure uses the snapshot and records its source and date", {
  p <- .write_snapshot(withr::local_tempdir())
  y <- .hl_cob_etf_yields(c("SPY", "GLD", "USO"), today, fetch = .refuse(),
                          snapshot = .hl_cob_read_yield_snapshot(p))
  expect_equal(y$distribution_yield[y$etf == "SPY"], 0.012)
  expect_equal(y$distribution_yield[y$etf == "GLD"], 0)  # a zero yield is usable, not missing
  expect_equal(y$yield_source[y$etf %in% c("SPY", "GLD")], c("snapshot", "snapshot"))
  expect_equal(y$snapshot_asof[y$etf == "SPY"], as.Date(snap_day))
  expect_true(is.na(y$reason[y$etf == "SPY"]))
  # an ETF that is never fetched is untouched
  expect_true(is.na(y$distribution_yield[y$etf == "USO"]))
  expect_match(y$reason[y$etf == "USO"], "no Yahoo history fetched")
  used <- .hl_cob_snapshot_used(y)
  expect_equal(used$etf, c("SPY", "GLD"))
  expect_equal(used$snapshot_asof, rep(as.Date(snap_day), 2))
  expect_match(hl_cob_snapshot_sentence(used), sprintf("SPY \\(%s\\), GLD \\(%s\\)", snap_day, snap_day))
  expect_equal(hl_cob_snapshot_sentence(used[0, ]), "")
})

test_that("a Yahoo failure with no snapshot is NA with a short reason carrying the actual cause", {
  missing <- .hl_cob_read_yield_snapshot(file.path(withr::local_tempdir(), "absent.csv"))
  y <- .hl_cob_etf_yields(c("SPY", "GLD"), today, fetch = .refuse(), snapshot = missing)
  expect_true(all(is.na(y$distribution_yield)))
  expect_match(y$reason[1], "Yahoo refused the request (HTTP 429) at build; no usable snapshot", fixed = TRUE)
  expect_false(any(grepl("✖|ℹ|Host", y$reason)))
  expect_equal(nrow(.hl_cob_snapshot_used(y)), 0L)
  # the cause is the one seen, not a hard-coded 429
  y503 <- .hl_cob_etf_yields("SPY", today, fetch = .refuse(503L), snapshot = missing)
  expect_match(y503$reason, "HTTP 503", fixed = TRUE)
  expect_false(grepl("429", y503$reason))
})

test_that("a snapshot older than the maximum age is not used, and a boundary day still is", {
  d <- withr::local_tempdir()
  old <- format(today - .HL_COB_SNAPSHOT_MAX_AGE_DAYS - 1)
  y <- .hl_cob_etf_yields("SPY", today, fetch = .refuse(),
                          snapshot = .hl_cob_read_yield_snapshot(.write_snapshot(d, asof = old)))
  expect_true(is.na(y$distribution_yield))
  expect_match(y$reason, "no usable snapshot (snapshot of", fixed = TRUE)
  expect_match(y$reason, sprintf("older than %d days", .HL_COB_SNAPSHOT_MAX_AGE_DAYS))
  edge <- format(today - .HL_COB_SNAPSHOT_MAX_AGE_DAYS)
  y2 <- .hl_cob_etf_yields("SPY", today, fetch = .refuse(),
                           snapshot = .hl_cob_read_yield_snapshot(.write_snapshot(d, asof = edge)))
  expect_equal(y2$distribution_yield, 0.012)
})

test_that("an invalid snapshot row (yield above 0.2, or a bad date) is not used", {
  d <- withr::local_tempdir()
  y <- .hl_cob_etf_yields("SPY", today, fetch = .refuse(),
                          snapshot = .hl_cob_read_yield_snapshot(.write_snapshot(d, spy = 0.5)))
  expect_true(is.na(y$distribution_yield))
  expect_match(y$reason, "is invalid")
  y2 <- .hl_cob_etf_yields("SPY", today, fetch = .refuse(),
                           snapshot = .hl_cob_read_yield_snapshot(.write_snapshot(d, asof = "garbage")))
  expect_match(y2$reason, "is invalid")
})

test_that("when Yahoo answers, its yield is used and the snapshot is ignored", {
  p <- .write_snapshot(withr::local_tempdir(), spy = 0.1)
  y <- .hl_cob_etf_yields("SPY", today, fetch = function(sym) .chart_json(),
                          snapshot = .hl_cob_read_yield_snapshot(p))
  expect_equal(y$distribution_yield, 2 / 100)
  expect_equal(y$yield_source, "yahoo")
  expect_true(is.na(y$snapshot_asof))
})

# ── Futures funds never show a cost ─────────────────────────────────────────

test_that("a futures fund says so, even with an expense-ratio row and a yield (branch order)", {
  map <- tibble::tibble(coin = c("a", "b", "c"), etf = c("USO", "SPY", "BNO"),
                        etf_kind = c("futures_fund", "spot", "futures_fund"))
  exp <- tibble::tibble(etf = c("USO", "SPY"), expense_ratio_pct = c(0.7, 0.0945))
  yl <- tibble::tibble(etf = c("USO", "SPY", "BNO"), distribution_yield = c(0.01, 0.012, NA),
                       reason = NA_character_)
  r <- hl_cob_etf_inputs(map, exp, yl, rf = 0.04)
  expect_equal(r$etf_reason[r$etf == "USO"], "not compared: futures fund")
  expect_equal(r$etf_reason[r$etf == "BNO"], "not compared: futures fund")  # not "no expense ratio"
  expect_true(is.na(r$etf_reason[r$etf == "SPY"]))
  expect_true(all(is.na(r$expense_ratio[r$etf != "SPY"])))
  expect_true(all(is.na(r$distribution_yield[r$etf != "SPY"])))
})

test_that("on the real map every futures-fund row is NA with that reason", {
  cfg <- hl_cob_read_config(hl_cob_config_paths(here::here("data/hl_cob")))
  yl <- tibble::tibble(etf = unique(cfg$perp_etf_map$etf), distribution_yield = 0.01, reason = NA_character_)
  r <- hl_cob_etf_inputs(cfg$perp_etf_map, cfg$expense_ratios, yl, rf = 0.04)
  fut <- r$etf_kind == "futures_fund"
  expect_true(any(fut))
  expect_true(all(r$etf_reason[fut] == "not compared: futures fund"))
  expect_true(all(is.na(r$expense_ratio[fut])))
})

# ── The snapshot writer ─────────────────────────────────────────────────────

.parse_one <- function(sym, div) {
  hl_parse_yahoo_chart(.chart_json(div = div), sym, now = as.POSIXct("2026-12-09 12:00:00", tz = "UTC"))
}
.tables <- function(spy_div, gld_div) {
  a <- .parse_one("SPY", spy_div)
  b <- .parse_one("GLD", gld_div)
  list(prices = dplyr::bind_rows(a$prices, b$prices), divs = dplyr::bind_rows(a$dividends, b$dividends))
}

test_that("the writer writes a snapshot the reader accepts, with GLD at a legitimate zero", {
  t <- .tables(spy_div = 2, gld_div = NULL)
  path <- file.path(withr::local_tempdir(), "nested", "snap.csv")
  w <- hl_cob_write_yield_snapshot(t$prices, t$divs, path, asof = today)
  expect_equal(w$status, 0L)
  s <- .hl_cob_read_yield_snapshot(path)
  expect_equal(s$data$etf, c("SPY", "GLD"))
  expect_equal(s$data$distribution_yield, c(0.02, 0))
  expect_equal(s$data$asof, rep(as.Date("2026-12-07"), 2))
  expect_true(grepl("^# Written by scripts/fetch_t0_inputs.R", readLines(path, 1L)))
})

test_that("the writer refuses a yield above 0.2 or a non-finite one and writes nothing", {
  big <- .tables(spy_div = 30, gld_div = NULL)  # 30 / 100 = 0.3
  path <- file.path(withr::local_tempdir(), "snap.csv")
  w <- hl_cob_write_yield_snapshot(big$prices, big$divs, path, asof = today)
  expect_equal(w$status, 3L)
  expect_false(file.exists(path))
  # a history shorter than a year gives NA, not zero: refused too
  short <- .tables(spy_div = 2, gld_div = NULL)
  short$prices <- short$prices[short$prices$date >= as.Date("2026-06-01"), ]
  w2 <- hl_cob_write_yield_snapshot(short$prices, short$divs, path, asof = today)
  expect_equal(w2$status, 3L)
  expect_false(file.exists(path))
})

# ── The script option ───────────────────────────────────────────────────────

test_that("the script accepts --yield-snapshot=PATH and still refuses other options", {
  d <- withr::local_tempdir()
  r <- hl_t0_resolve_out_dir(c(file.path(d, "o"), paste0("--yield-snapshot=", file.path(d, "s.csv"))))
  expect_equal(r$status, 0L)
  expect_equal(r$yield_snapshot, file.path(d, "s.csv"))
  r2 <- hl_t0_resolve_out_dir(c(paste0("--yield-snapshot=", file.path(d, "s.csv")), file.path(d, "o2")))
  expect_equal(r2$status, 0L)
  expect_null(hl_t0_resolve_out_dir(file.path(d, "o3"))$yield_snapshot)
  expect_equal(hl_t0_resolve_out_dir(c(file.path(d, "o4"), "--yield-snapshot="))$status, 2L)
  expect_equal(hl_t0_resolve_out_dir(c(file.path(d, "o5"), "--other=1"))$status, 2L)
  expect_equal(hl_t0_resolve_out_dir("--yield-snapshot=x")$status, 2L)
})
