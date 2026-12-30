#!/usr/bin/env Rscript
# Fetch the T0/T2 inputs of the Hyperliquid plan (#1105, B0): SPY and GLD daily
# close, adjusted close and dividend events from Yahoo, and DTB3 (3-month T-bill
# discount rate) from FRED, from 2024-12-01.
#
# Owner-approved 2026-11-29 for this test only. NOT a revival of equity_daily /
# macro_daily (archived, docs/DATA_SOURCING_LESSONS.md); these prices are never
# spliced with any other source's price levels. Nothing is uploaded: the three
# files land in a local directory and the owner decides where they live.
#
# Output (under the directory given as the first argument, which is REQUIRED:
# a tempdir default would be deleted when R exits, #1121):
#   t0_etf_prices.parquet     symbol, date, close, adjusted_close
#   t0_etf_dividends.parquet  symbol, date, dividend
#   t0_dtb3.parquet           date, dtb3_discount_pct (as published; the
#                             bond-equivalent yield is derived by
#                             hl_discount_to_bey(), not stored)
#
# Each table is validated before it is written (non-empty, dates strictly
# increasing and unique per series, close and adjusted close > 0, DTB3 in
# [0, 20]); a failed check writes NOTHING for that table.
#
# Optional --yield-snapshot=PATH (#1105): also write the trailing 12-month distribution yield of
# SPY and GLD, computed from the prices and dividends validated above (no second fetch), to the
# small CSV the cost-of-beta build reads when Yahoo refuses it (data/hl_cob/etf_yield_snapshot.csv).
# Written only when both yields are finite and in [0, 0.2]; otherwise nothing is written (exit 3).
#
# Usage: Rscript scripts/fetch_t0_inputs.R OUT_DIR [--yield-snapshot=PATH]
#
# Exit status: 0 all three files written | 2 usage (no OUT_DIR: nothing is written) | 3 INDETERMINATE (a fetch or
#   a validation failed: the cause is printed, files already written are kept
#   and named, the rest are not written).

suppressPackageStartupMessages({
  library(cli)
  library(arrow)
})

.find_script_dir <- function() {
  from_file <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  if (length(from_file) > 0L) {
    return(dirname(normalizePath(sub("^--file=", "", from_file[1L]), mustWork = FALSE)))
  }
  file.path(getwd(), "scripts")
}
source(file.path(dirname(.find_script_dir()), "R", "fred_api.R"))
source(file.path(dirname(.find_script_dir()), "R", "hl_t0_inputs.R"))
source(file.path(dirname(.find_script_dir()), "R", "hl_cob_inputs.R"))

args <- commandArgs(trailingOnly = TRUE)
resolved <- hl_t0_resolve_out_dir(args)
if (resolved$status != 0L) {
  cat(resolved$usage, "\n", sep = "")
  quit(save = "no", status = 2L)
}
out_dir <- resolved$out_dir

FROM    <- "2024-12-01"
SYMBOLS <- c("SPY", "GLD")
failures <- character()

# Run one step; record its failure message instead of dying, so the remaining
# steps still report (an error is INDETERMINATE for that table, never silent).
.step <- function(label, expr) {
  res <- withCallingHandlers(
    tryCatch(expr, error = function(e) e),
    warning = function(w) {
      cli::cli_alert_warning("{label}: {conditionMessage(w)}")
      invokeRestart("muffleWarning")
    }
  )
  if (inherits(res, "error")) {
    failures <<- c(failures, label)
    cli::cli_alert_danger("{label}: {conditionMessage(res)}")
    return(NULL)
  }
  res
}

# ── Yahoo: SPY and GLD ──────────────────────────────────────────────────────
charts <- list()
for (sym in SYMBOLS) {
  charts[[sym]] <- .step(paste("yahoo", sym), {
    hl_parse_yahoo_chart(hl_fetch_yahoo_chart(sym, from = FROM), sym)
  })
  Sys.sleep(2)  # be polite to the endpoint
}
# A failed step leaves no element behind, so completeness is a length check.
if (length(charts) == length(SYMBOLS)) {
  prices <- dplyr::bind_rows(lapply(charts, `[[`, "prices"))
  divs   <- dplyr::bind_rows(lapply(charts, `[[`, "dividends"))
  ok_p <- .step("validate prices", hl_validate_t0_table(prices, "prices"))
  ok_d <- .step("validate dividends", hl_validate_t0_table(divs, "dividends"))
  if (!is.null(ok_p)) {
    arrow::write_parquet(prices, file.path(out_dir, "t0_etf_prices.parquet"))
    cli::cli_alert_success("wrote t0_etf_prices.parquet ({nrow(prices)} rows)")
  }
  if (!is.null(ok_d)) {
    arrow::write_parquet(divs, file.path(out_dir, "t0_etf_dividends.parquet"))
    cli::cli_alert_success("wrote t0_etf_dividends.parquet ({nrow(divs)} rows)")
  }
  if (!is.null(resolved$yield_snapshot) && !is.null(ok_p) && !is.null(ok_d)) {
    .step("yield snapshot", {
      w <- hl_cob_write_yield_snapshot(prices, divs, resolved$yield_snapshot, symbols = SYMBOLS)
      if (w$status != 0L) cli::cli_abort("{w$message}")
      cli::cli_alert_success("{w$message}")
    })
  } else if (!is.null(resolved$yield_snapshot)) {
    failures <- c(failures, "yield snapshot (prices or dividends not validated)")
  }
} else if (!is.null(resolved$yield_snapshot)) {
  failures <- c(failures, "yield snapshot (a Yahoo fetch failed)")
}

# ── FRED: DTB3 ──────────────────────────────────────────────────────────────
dtb3 <- .step("fred DTB3", hl_fetch_fred_dtb3(from = FROM))
if (!is.null(dtb3)) {
  ok <- .step("validate dtb3", hl_validate_t0_table(dtb3, "dtb3"))
  if (!is.null(ok)) {
    arrow::write_parquet(dtb3, file.path(out_dir, "t0_dtb3.parquet"))
    cli::cli_alert_success("wrote t0_dtb3.parquet ({nrow(dtb3)} rows, {sum(is.na(dtb3$dtb3_discount_pct))} NA)")
  }
}

cat("out_dir:", out_dir, "\n")
if (length(failures) > 0L) {
  cat("INDETERMINATE: failed step(s):", paste(failures, collapse = "; "), "\n")
  quit(save = "no", status = 3L)
}
cat("OK: three files written\n")
