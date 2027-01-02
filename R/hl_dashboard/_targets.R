# The targets of the Hyperliquid stablecoin page's data (Refs #1099). Its own pipeline, apart from
# docs/_targets.R: it is built into a throw-away store by scripts/hl_dashboard_build.R (by
# .github/workflows/hl-dashboard.yml after the weekly run), and docs/_targets.R never reads it.
#   HL_DASH_IN   the folder holding the downloaded files of the public dataset's hyperliquid/ folder
#                (spot_daily.parquet, spot_hourly.parquet, spot_15m.parquet, quality_results.parquet,
#                spot_trades/, spot_trades_runs/)
#   HL_DASH_OUT  the folder the JSON files and manifest.json are written into
# Both are read inside the targets, so tar_validate() needs neither. The domain code is
# R/hl_dashboard.R; this file only wires it. Pass script= and store= on every targets call.
library(targets)

.root <- here::here()
for (.f in c("R/hl_quality.R", "R/hl_quality_report.R", "R/hl_quality_results.R", "R/hl_dashboard.R")) {
  source(file.path(.root, .f))
}

tar_option_set(packages = c("arrow", "dplyr", "jsonlite", "cli"), error = "stop")

hl_dash_env <- function(name) {
  v <- Sys.getenv(name)
  if (!nzchar(v)) cli::cli_abort(c("x" = "environment variable {.envvar {name}} is not set"), class = "hl_dash_error")
  v
}
hl_dash_list <- function(dir, sub, pattern) {
  f <- sort(list.files(file.path(dir, sub), pattern = pattern, recursive = TRUE, full.names = TRUE))
  f
}

list(
  tar_target(in_dir, hl_dash_env("HL_DASH_IN")),
  tar_target(out_dir, hl_dash_env("HL_DASH_OUT")),
  tar_target(f_spot_daily, file.path(in_dir, "spot_daily.parquet"), format = "file"),
  tar_target(f_spot_hourly, file.path(in_dir, "spot_hourly.parquet"), format = "file"),
  tar_target(f_spot_15m, file.path(in_dir, "spot_15m.parquet"), format = "file"),
  tar_target(f_quality, file.path(in_dir, HLQ_RESULTS_FILE), format = "file"),
  tar_target(f_trades, hl_dash_list(in_dir, "spot_trades", "\\.parquet$"), format = "file"),
  tar_target(f_ledger, hl_dash_list(in_dir, "spot_trades_runs", "\\.parquet$"), format = "file"),
  tar_target(f_worker, file.path(.root, "cloudflare", "hl-trades-collector", "worker.js"), format = "file"),
  tar_target(f_pairs_script, file.path(.root, "scripts", "check_hl_trades_pairs.R"), format = "file"),

  tar_target(qr, {
    r <- hl_qr_read(f_quality, reader = hl_qr_reader_arrow)
    if (!identical(r$state, "ok")) cli::cli_abort(c("x" = "quality_results.parquet is not valid: {r$reason}"), class = "hl_dash_error")
    r$data
  }),
  tar_target(coins, hl_dash_coins(f_worker, f_pairs_script)),
  tar_target(members, hl_dash_members(coins, qr)),
  tar_target(ids, members$id[members$judged]),

  tar_target(bars_1d, hl_dash_bars(f_spot_daily, ids, "1d")),
  tar_target(bars_1h, hl_dash_bars(f_spot_hourly, ids, "1h")),
  tar_target(bars_15m, hl_dash_bars(f_spot_15m, ids, "15m")),
  tar_target(peg_1d, hl_dash_peg(bars_1d, "1d")),
  tar_target(peg_1h, hl_dash_peg(bars_1h, "1h")),
  tar_target(peg_15m, hl_dash_peg(bars_15m, "15m")),
  tar_target(peg, list(`1d` = peg_1d, `1h` = peg_1h, `15m` = peg_15m)),
  tar_target(windows, hl_dash_grain_windows(peg, ids)),
  tar_target(peg_summary, hl_dash_peg_summary(peg_1d, peg_15m, peg_1h, ids, max(peg_1d$t))),
  tar_target(liq, stats::setNames(lapply(ids, function(i) hl_dash_liquidity(peg_15m, i)), ids)),

  tar_target(trades_all, hl_dash_trades_read(f_trades)),
  tar_target(ledger, hl_dash_ledger_read(f_ledger)),
  tar_target(starts, hl_dash_collection_start(ledger)),
  tar_target(bar_states, hl_dash_bar_states(bars_15m, trades_all$data, ledger, ids)),
  tar_target(trades_pub, hl_dash_trades_published(trades_all$data, starts, ids)),

  tar_target(quality, hl_dash_quality(qr, ids)),
  tar_target(depeg, hl_dash_depeg_days(qr, ids)),
  tar_target(trades_schema, hl_dash_trades_schema(trades_all)),
  tar_target(schema_rows, hl_dash_schema(qr, trades_schema)),
  tar_target(hover, hl_dash_hover()),
  tar_target(facts, hl_dash_facts(
    members, qr, peg_1d, quality, depeg, trades_pub, bar_states, schema_rows, starts,
    meta = list(source_revision = Sys.getenv("HL_DASH_SOURCE_REVISION", "unknown"),
                built_at = format(Sys.time(), "%Y-%m-%d %H:%M", tz = "UTC")))),
  tar_target(outputs, hl_dash_outputs(members, peg_summary, windows, quality, depeg, schema_rows, hover,
                                      peg, liq, trades_pub, bar_states)),

  # Last: writes the files, then validates the folder it wrote. A folder that fails its own
  # validator is an errored target, not a published one.
  tar_target(dashboard_files, {
    paths <- hl_dash_write(outputs, facts, out_dir)
    hl_dash_validate(out_dir)
    paths
  }, format = "file")
)
