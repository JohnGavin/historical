#!/usr/bin/env Rscript
# Fixture of the class-deciding input columns of OUR OWN published Hyperliquid market
# table, every row (#870, #1111, slice 2).
#
# WHAT THIS WRITES
#   tests/testthat/fixtures/hyperliquid/perp_markets_inputs.csv
#   One row per market of hyperliquid/perp_markets.parquet of the public dataset
#   JohnGavin/finance-data, pinned to the named dataset commit below (so a rerun gives the
#   same bytes). Columns: dex, coin, category, definition, source_url, long_name,
#   is_delisted, class_source, asset_class, underlying. `definition` is kept only for rows
#   whose page category is "etf" (the only rows whose class reads the description); it is
#   empty on every other row. Sorted by dex, then coin. An NA is written as an empty cell.
#
# WHY
#   Acceptance A1 of slice 2: the weekly job now takes each market's class from
#   data/market_taxonomy/map_hyperliquid.csv, and must publish the same asset_class word,
#   the same underlying and the same class_source as the table it replaces, on every row.
#   tests/testthat/test-hl-market-reference-a1.R runs the new classification on these
#   inputs and compares it with the published columns.
#
# TO REFRESH: change HL_INPUTS_FIXTURE_COMMIT to a newer commit of the dataset, rerun
#   Rscript data-raw/make_perp_markets_fixture.R
# from the repository root, record the commit in tests/testthat/fixtures/hyperliquid/README.md
# and review the diff. Network: ONE file of our own public dataset, no token.

HL_INPUTS_FIXTURE_COMMIT <- "f3489522622d6bd40839203745cfbe725d74c1ab"
HL_INPUTS_FIXTURE_URL <- paste0("https://huggingface.co/datasets/JohnGavin/finance-data/resolve/",
                                HL_INPUTS_FIXTURE_COMMIT, "/hyperliquid/perp_markets.parquet")
HL_INPUTS_FIXTURE_COLS <- c("dex", "coin", "category", "definition", "source_url", "long_name",
                            "is_delisted", "class_source", "asset_class", "underlying")
# The one page category whose class reads the description (the holdings and leverage rows
# of the mapping file all carry also_page_category etf).
HL_INPUTS_FIXTURE_DEF_CATEGORY <- "etf"

hl_inputs_fixture_rows <- function(markets) {
  need <- HL_INPUTS_FIXTURE_COLS
  if (!is.data.frame(markets) || !all(need %in% names(markets))) {
    cli::cli_abort(c("x" = "The published table lacks column(s) the fixture needs",
                     "i" = "missing: {.field {setdiff(need, names(markets))}}",
                     "i" = "it has: {.field {names(markets)}}"),
                   class = "hl_inputs_fixture_columns")
  }
  out <- markets[, need, drop = FALSE]
  keep_def <- !is.na(out$category) & out$category == HL_INPUTS_FIXTURE_DEF_CATEGORY
  out$definition[!keep_def] <- NA_character_
  out <- out[order(out$dex, out$coin), , drop = FALSE]
  rownames(out) <- NULL
  out
}

make_perp_markets_fixture <- function(
    out = file.path("tests", "testthat", "fixtures", "hyperliquid", "perp_markets_inputs.csv")) {
  tmp <- tempfile(fileext = ".parquet")
  on.exit(unlink(tmp), add = TRUE)
  utils::download.file(HL_INPUTS_FIXTURE_URL, tmp, quiet = TRUE, mode = "wb")
  rows <- hl_inputs_fixture_rows(as.data.frame(arrow::read_parquet(tmp)))
  utils::write.csv(rows, out, row.names = FALSE, na = "", fileEncoding = "UTF-8")
  cli::cli_alert_success("{nrow(rows)} market row{?s} written to {.file {out}}")
  invisible(rows)
}

if (sys.nframe() == 0L) make_perp_markets_fixture()
