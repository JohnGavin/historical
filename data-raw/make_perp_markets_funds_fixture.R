#!/usr/bin/env Rscript
# Fixture of the fund (page category "etf") rows of OUR OWN published Hyperliquid
# market table (#870, #1111).
#
# WHAT THIS WRITES
#   tests/testthat/fixtures/hyperliquid/perp_markets_funds.csv
#   One row per market whose page category is "etf", read from
#   hyperliquid/perp_markets.parquet of the public dataset JohnGavin/finance-data,
#   pinned to the named dataset commit below (so a rerun gives the same bytes).
#   Columns: coin, category, definition, asset_class, class_source, is_delisted.
#   Sorted by coin. An NA is written as an empty cell.
#
# WHY
#   The committed page fixture (trade_xyz_specification_index.md) holds one fund.
#   The holdings rules of data/market_taxonomy/map_hyperliquid.csv are written from
#   the `definition` text of these rows, and the pinned-class test reads them.
#
# TO REFRESH: change HL_FUNDS_FIXTURE_COMMIT to a newer commit of the dataset, rerun
#   Rscript data-raw/make_perp_markets_funds_fixture.R
# and review the diff. Network: ONE file of our own public dataset, no token.

HL_FUNDS_FIXTURE_COMMIT <- "f3489522622d6bd40839203745cfbe725d74c1ab"
HL_FUNDS_FIXTURE_URL <- paste0("https://huggingface.co/datasets/JohnGavin/finance-data/resolve/",
                               HL_FUNDS_FIXTURE_COMMIT, "/hyperliquid/perp_markets.parquet")
HL_FUNDS_FIXTURE_COLS <- c("coin", "category", "definition", "asset_class", "class_source",
                           "is_delisted")

hl_funds_fixture_rows <- function(markets) {
  need <- HL_FUNDS_FIXTURE_COLS
  if (!is.data.frame(markets) || !all(need %in% names(markets))) {
    cli::cli_abort(c("x" = "The published table lacks column(s) the fixture needs",
                     "i" = "missing: {.field {setdiff(need, names(markets))}}",
                     "i" = "it has: {.field {names(markets)}}"),
                   class = "hl_funds_fixture_columns")
  }
  out <- markets[!is.na(markets$category) & markets$category == "etf", need, drop = FALSE]
  out <- out[order(out$coin), , drop = FALSE]
  rownames(out) <- NULL
  out
}

make_perp_markets_funds_fixture <- function(
    out = file.path("tests", "testthat", "fixtures", "hyperliquid", "perp_markets_funds.csv")) {
  tmp <- tempfile(fileext = ".parquet")
  on.exit(unlink(tmp), add = TRUE)
  utils::download.file(HL_FUNDS_FIXTURE_URL, tmp, quiet = TRUE, mode = "wb")
  rows <- hl_funds_fixture_rows(as.data.frame(arrow::read_parquet(tmp)))
  utils::write.csv(rows, out, row.names = FALSE, na = "", fileEncoding = "UTF-8")
  cli::cli_alert_success("{nrow(rows)} fund row{?s} written to {.file {out}}")
  invisible(rows)
}

if (sys.nframe() == 0L) make_perp_markets_funds_fixture()
