# Fixtures of the Hyperliquid stablecoin page's data (Refs #1099): a tiny copy of the published
# folder, written to a temporary folder. Two judged pairs (the real collector ids @150 and @153, so
# the pipeline's own worker.js lists them), one pair Q7 did not judge (@152), the rest without any
# row. Bars run 2026-03-01 to 2026-03-20 (daily), 2026-03-10 to 2026-03-20 (hourly) and 2026-03-19 to
# 2026-03-20 (15-minute); the collector's ledger starts 2026-03-19 20:00.

.hdf_root <- function() here::here()
.hdf_source <- function() {
  for (f in c("R/hl_quality.R", "R/hl_quality_report.R", "R/hl_quality_results.R", "R/hl_dashboard.R",
              "R/hl_dashboard_checks.R")) source(file.path(.hdf_root(), f), local = FALSE)
}
.hdf_source()

.hdf_utc <- function(x) as.POSIXct(x, tz = "UTC")
.hdf_ms <- function(x) as.numeric(.hdf_utc(x)) * 1000

.hdf_bars <- function(coin, t, grain, n_trades = 0) {
  d <- data.frame(coin = rep(coin, length(t)), open = 1, high = 1.0001, low = 0.9999, close = 1, volume_base = 10,
                  n_trades = n_trades, traded = TRUE, stringsAsFactors = FALSE)
  if (grain == "1d") d$date <- as.Date(t) else d$time <- t
  d
}

# `plant`: edits applied to the daily frame of @150 (for one planted fault per test)
.hdf_write_inputs <- function(dir, plant = identity) {
  days <- seq(as.Date("2026-03-01"), as.Date("2026-03-20"), by = 1)
  hours <- seq(.hdf_utc("2026-03-10 00:00:00"), .hdf_utc("2026-03-20 23:00:00"), by = 3600)
  q15 <- seq(.hdf_utc("2026-03-19 00:00:00"), .hdf_utc("2026-03-20 23:45:00"), by = 900)
  coins <- c("@150", "@153")
  daily <- do.call(rbind, lapply(coins, function(k) .hdf_bars(k, days, "1d")))
  daily$close[daily$coin == "@150" & daily$date == as.Date("2026-03-10")] <- 1.0062
  daily$high[daily$coin == "@150" & daily$date == as.Date("2026-03-10")] <- 1.0062
  daily$high[daily$coin == "@150" & daily$date == as.Date("2026-03-12")] <- 1.0080
  daily <- plant(daily)
  hourly <- do.call(rbind, lapply(coins, function(k) .hdf_bars(k, hours, "1h")))
  bars15 <- do.call(rbind, lapply(coins, function(k) .hdf_bars(k, q15, "15m")))
  bars15$n_trades[bars15$coin == "@150" & bars15$time == .hdf_utc("2026-03-20 00:00:00")] <- 5
  bars15$n_trades[bars15$coin == "@150" & bars15$time == .hdf_utc("2026-03-20 00:15:00")] <- 2
  arrow::write_parquet(daily, file.path(dir, "spot_daily.parquet"))
  arrow::write_parquet(hourly, file.path(dir, "spot_hourly.parquet"))
  arrow::write_parquet(bars15, file.path(dir, "spot_15m.parquet"))
  # trades: 3 of the 5 in the 00:00 bar, 2 of 2 in the 00:15 bar, and one on a day before the
  # collector started (a snapshot row, not part of the collector's record)
  tr <- function(t, tid) data.frame(coin = "@150", time = .hdf_ms(t), tid = tid, px = 1, sz = 2,
                                    side = "B", hash = "0x0", live = TRUE, stringsAsFactors = FALSE)
  d20 <- rbind(tr("2026-03-20 00:02:00", 101), tr("2026-03-20 00:04:00", 102), tr("2026-03-20 00:06:00", 103),
               tr("2026-03-20 00:16:00", 104), tr("2026-03-20 00:17:00", 105))
  d15 <- tr("2026-03-15 10:00:00", 90)
  for (p in list(list("2026-03-20", d20), list("2026-03-15", d15))) {
    f <- file.path(dir, "spot_trades", paste0("date=", p[[1]]), "cf-1t.parquet")
    dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
    arrow::write_parquet(p[[2]], f)
  }
  run <- seq(.hdf_utc("2026-03-19 20:00:00"), .hdf_utc("2026-03-20 23:55:00"), by = 300)
  led <- data.frame(run_time = run, chunk = 0L, final = TRUE, dropped = 0, coins = "@150;@153",
                    stringsAsFactors = FALSE)
  for (day in c("2026-03-19", "2026-03-20")) {
    f <- file.path(dir, "spot_trades_runs", paste0("date=", day), "cf-1t.parquet")
    dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
    arrow::write_parquet(led[format(led$run_time, "%Y-%m-%d") == day, ], f)
  }
  invisible(dir)
}

# The quality results: built from typed rows with the file's own assembler, validated by its own
# validator, so the fixture cannot drift from the schema.
.hdf_qr <- function(extra = NULL, q7_status = c(`@150` = "PASS", `@153` = "PASS")) {
  common <- list(schema_version = 1L, run_id = "52000", code_revision = strrep("a", 40),
                 judged_at = .hdf_utc("2026-03-21 03:00:00"), bars_state = "published")
  mk <- function(...) data.frame(common, ..., stringsAsFactors = FALSE)
  ck <- function(id, market, scope, grain, status, reason = NA_character_, role = "report", ...) {
    mk(row_kind = "check", check_id = id, role = role, scope = scope, grain = grain, market_type = "spot",
       level = "market", market = market, pair_name = paste0("PAIR", sub("@", "", market), "/USDC"),
       status = status, n_problem = 0L, reason = reason, ...)
  }
  parts <- list(
    ck("Q7", "@150", "spot", "15m/1h/1d", q7_status[["@150"]], value = 1, value_name = "n_real_depeg_days"),
    ck("Q7", "@153", "spot", "15m/1h/1d", q7_status[["@153"]], value = 0, value_name = "n_real_depeg_days"),
    ck("Q7", "@152", "spot", "15m/1h/1d", "INDETERMINATE", "not a 1:1 pair (median close 0.93)"),
    ck("Q1", "@150", "spot_daily", "1d", "PASS"),
    ck("Q8", "@150", "spot_15m", "15m", "INDETERMINATE", "shortfall (may include collector gaps): 1 bar(s)"),
    ck("Q3", "@150", "spot_15m", "15m", "FAIL", "1 bar(s) break a rule", role = "gate"),
    ck("G_NA", "@150", "spot_15m", "15m", "NOT RUN", "the gate did not finish", role = "gate"),
    ck("Q6", "@150", "spot_15m", "15m", "shown", role = "shown"),
    ck("Q1", "@153", "spot_daily", "1d", "PASS"),
    mk(row_kind = "depeg_day", check_id = "Q7", role = "shown", scope = "spot", grain = "15m/1h/1d",
       market_type = "spot", market = "@150", pair_name = "PAIR150/USDC", detail_class = "real_depeg",
       day = as.Date("2026-03-10"), grains_out = "15m,1h", value = 62, value_name = "max_dev_bps"),
    do.call(rbind, lapply(c("spot_daily", "spot_hourly", "spot_15m"), function(tb) {
      mk(row_kind = "table_column", scope = tb, column_position = 1:2, column_name = c("coin", "high"),
         column_type = c("string", "double"), n_rows = 100, first_bar = .hdf_utc("2026-03-01"),
         last_bar = .hdf_utc("2026-03-20"), value = c(0, 5), value_name = "null_count")
    })),
    extra)
  x <- .hlq_assemble(parts)
  hl_qr_validate(x)
}

.hdf_folder <- function(plant = identity, qr = .hdf_qr(), env = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = env)
  .hdf_write_inputs(dir, plant)
  arrow::write_parquet(qr, file.path(dir, HLQ_RESULTS_FILE))
  dir
}

# The pieces every unit test starts from.
.hdf_pieces <- function(dir) {
  ids <- c("@150", "@153")
  list(ids = ids,
       b1d = hl_dash_bars(file.path(dir, "spot_daily.parquet"), ids, "1d"),
       b1h = hl_dash_bars(file.path(dir, "spot_hourly.parquet"), ids, "1h"),
       b15 = hl_dash_bars(file.path(dir, "spot_15m.parquet"), ids, "15m"))
}
