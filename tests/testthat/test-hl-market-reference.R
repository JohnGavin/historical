testthat::local_edition(3)
source(here::here("scripts", "fetch_hl_market_reference.R"))

# scripts/fetch_hl_market_reference.R (#1084). NO network: the post function and
# the page fetch are injected, httr2 is mocked. The page fixture is a trimmed copy
# of the real trade.xyz specification index (Markdown; an HTML table): ten of its
# 113 rows, picked to cover an index with an HTML entity (xyz:SP500), commodities
# whose display name differs from the coin (xyz:CL shows as WTIOIL), an FX pair, a
# stock, an ETF, an ADS, a share priced in another currency and a name containing
# "&#38;" (Hims &#38; Hers).

.fxdir <- here::here("tests", "testthat", "fixtures", "hyperliquid")
.spec_path <- file.path(.fxdir, "trade_xyz_specification_index.md")
.spec_md <- paste(readLines(.spec_path, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
.apm <- jsonlite::read_json(file.path(.fxdir, "allperpmetas.json"), simplifyVector = FALSE)
.spec <- hl_parse_spec_index(.spec_md)
.row <- function(coin) .spec[.spec$coin == coin, ]
.t_spec <- as.POSIXct("2026-11-22 10:00:00", tz = "UTC")
# Every annotation request answers null (no annotation) unless a test says otherwise.
.apm_post <- function(body) {
  if (identical(body$type, "perpAnnotation")) return(NULL)
  stopifnot(identical(body$type, "allPerpMetas"))
  .apm
}
.spec_fn <- function() list(text = .spec_md, fetched_at = .t_spec)

test_that("the fixture page parses to one row per market with the documented columns", {
  expect_equal(names(.spec), c("dex", "coin", "long_name", "category", "definition",
                               "source_url"))
  expect_equal(.spec$coin, paste0("xyz:", c("SP500", "CL", "GOLD", "JPY", "TSLA", "SOXL",
                                            "TSM", "SKHX", "HIMS", "NIFTY")))
  expect_true(all(.spec$dex == "xyz"))
  expect_equal(unique(.spec$source_url), HL_SPEC_PAGE_URL)
  expect_false(anyNA(.spec$definition))
})

test_that("long names come from the description, exactly as the page words them", {
  expect_equal(.row("xyz:SOXL")$long_name,
               "Direxion Daily Semiconductor Bull 3X Shares (NYSE Arca: SOXL)")
  expect_equal(.row("xyz:TSLA")$long_name, "Tesla, Inc. common stock (Nasdaq: TSLA)")
  expect_equal(.row("xyz:TSM")$long_name,
               "Taiwan Semiconductor Manufacturing Company Limited ADS (NYSE: TSM)")
  expect_equal(.row("xyz:SKHX")$long_name, "SK hynix Inc. common share (KRX: 000660)")
  # HTML entity decoded inside a name
  expect_equal(.row("xyz:HIMS")$long_name,
               "Hims & Hers Health, Inc. Class A common stock (NYSE: HIMS)")
  # no security name in the text: NA, never invented (the definition is still kept)
  for (cn in c("xyz:SP500", "xyz:CL", "xyz:GOLD", "xyz:JPY", "xyz:NIFTY")) {
    expect_true(is.na(.row(cn)$long_name), info = cn)
    expect_false(is.na(.row(cn)$definition), info = cn)
  }
})

test_that("category is derived from the description wording; NA when no rule fits", {
  cat <- stats::setNames(.spec$category, .spec$coin)
  expect_equal(cat[["xyz:SOXL"]], "etf")
  expect_equal(cat[["xyz:TSLA"]], "stock")
  expect_equal(cat[["xyz:TSM"]], "stock")
  expect_equal(cat[["xyz:SKHX"]], "stock")
  expect_equal(cat[["xyz:HIMS"]], "stock")
  expect_equal(cat[["xyz:JPY"]], "fx")
  expect_equal(cat[["xyz:CL"]], "commodity")
  expect_equal(cat[["xyz:GOLD"]], "commodity")
  expect_equal(cat[["xyz:SP500"]], "index")
  expect_equal(cat[["xyz:NIFTY"]], "index")
  expect_true(is.na(hl_spec_category("ZZZ is something no rule describes")))
  expect_true(is.na(hl_spec_category(NA_character_)))
  expect_true(is.na(hl_spec_long_name(NA_character_)))
})

test_that("definitions are plain text: entities decoded, tags and extra space gone", {
  d <- .row("xyz:SP500")$definition
  expect_match(d, "S&P 500 Index", fixed = TRUE)
  expect_match(d, "trade[XYZ]", fixed = TRUE)          # &#91; XYZ &#93;
  expect_false(grepl("&#|<|>", d))
  expect_false(grepl("  ", d, fixed = TRUE))
  expect_equal(hl_html_decode("a &#38; b &#x20;c &amp;#38; &lt;"), "a & b  c &#38; <")
  expect_equal(hl_html_text("x<br />y  <b>z</b>\n w"), "x y z w")
  expect_error(hl_html_decode("bad &#0;"), class = "hl_spec_malformed")
})

test_that("a malformed page ERRORS; it never returns zero rows (falsifiable)", {
  expect_error(hl_parse_spec_index(""), class = "hl_spec_malformed")
  expect_error(hl_parse_spec_index(NA_character_), class = "hl_spec_malformed")
  expect_error(hl_parse_spec_index("<html><body>Not found</body></html>"),
               class = "hl_spec_malformed")
  # a header without a Description column
  no_desc <- sub("<th>Description</th>", "<th>Notes</th>", .spec_md, fixed = TRUE)
  expect_error(hl_parse_spec_index(no_desc), "Description", class = "hl_spec_malformed")
  # a valid header but no market rows (the page layout changed)
  no_rows <- gsub("(?s)<tr data-market-coin=.*?</tr>", "", .spec_md, perl = TRUE)
  expect_error(hl_parse_spec_index(no_rows), "no market rows", class = "hl_spec_malformed")
  # a row with a cell missing
  one_td <- sub("(?s)(data-market-coin=\"xyz:TSLA\".*?)<td>0\\.5</td>", "\\1", .spec_md,
                perl = TRUE)
  expect_error(hl_parse_spec_index(one_td), "cells", class = "hl_spec_malformed")
  # a coin of another exchange, and a coin listed twice
  expect_error(hl_parse_spec_index(.spec_md, dex = "flx"), "not a market of exchange",
               class = "hl_spec_malformed")
  dup <- sub("</tbody>", paste0(regmatches(.spec_md, regexpr(
    "(?s)    <tr data-market-coin=\"xyz:TSLA\">.*?</tr>", .spec_md, perl = TRUE)),
    "\n</tbody>"), .spec_md, fixed = TRUE)
  expect_error(hl_parse_spec_index(dup), "twice", class = "hl_spec_malformed")
  # Green: the untouched page is fine
  expect_equal(nrow(hl_parse_spec_index(.spec_md)), 10L)
})

test_that("allPerpMetas -> dex, coin, is_delisted, max_leverage; no wallet fields", {
  u <- hl_parse_perp_ref_universe(.apm)
  expect_equal(names(u), c("dex", "coin", "is_delisted", "max_leverage"))
  expect_equal(u$dex, c("", "", "", "xyz", "xyz", "flx"))
  expect_equal(u$is_delisted, c(FALSE, TRUE, FALSE, FALSE, FALSE, TRUE))
  expect_equal(u$max_leverage[u$coin == "BTC"], 40)
  expect_type(u$max_leverage, "double")
  expect_error(hl_parse_perp_ref_universe(list()), class = "hl_empty_markets")
  expect_error(hl_parse_perp_ref_universe(list(list(universe = list()))),
               class = "hl_empty_markets")
  bad <- .apm; bad[[1]]$universe[[1]]$maxLeverage <- "lots"
  expect_error(hl_parse_perp_ref_universe(bad), "Non-numeric")
})

test_that("the join keys on (dex, coin); unmatched markets are NA, page extras reported", {
  api <- hl_parse_perp_ref_universe(.apm)
  j <- hl_join_market_reference(api, .spec, .t_spec)
  t <- j$table
  expect_equal(names(t), c("dex", "coin", "long_name", "category", "definition",
                           "source_url", "source_fetched_at", "is_delisted",
                           "max_leverage"))
  expect_equal(nrow(t), nrow(api))
  tsla <- t[t$coin == "xyz:TSLA", ]
  expect_equal(tsla$long_name, "Tesla, Inc. common stock (Nasdaq: TSLA)")
  expect_equal(tsla$source_fetched_at, .t_spec)
  # the SAME symbol on another exchange does not inherit trade.xyz's name
  flx <- t[t$dex == "flx" & t$coin == "flx:TSLA", ]
  expect_true(all(is.na(flx[c("long_name", "category", "definition", "source_url",
                              "source_fetched_at")])))
  expect_true(flx$is_delisted)
  # on the API but not on the page: NA
  expect_true(is.na(t$definition[t$coin == "xyz:XYZ100"]))
  expect_true(is.na(t$definition[t$coin == "BTC"]))
  # on the page but not on the API: reported, not dropped silently
  expect_equal(sort(j$spec_not_on_api), sort(setdiff(.spec$coin, c("xyz:TSLA", "xyz:XYZ100"))))
  # no page read at all: every source column NA
  none <- hl_join_market_reference(api, NULL, NA)$table
  expect_true(all(is.na(none$definition)) && all(is.na(none$source_fetched_at)))
})

test_that("a market that leaves the page keeps its last known source columns", {
  api <- hl_parse_perp_ref_universe(.apm)
  old <- hl_join_market_reference(api, .spec, .t_spec)$table
  gone <- hl_join_market_reference(api, .spec[.spec$coin != "xyz:TSLA", ],
                                   .t_spec + 86400)$table
  expect_true(is.na(gone$long_name[gone$coin == "xyz:TSLA"]))      # before carry-forward
  kept <- hl_carry_forward_source(gone, old)
  expect_equal(kept$long_name[kept$coin == "xyz:TSLA"], "Tesla, Inc. common stock (Nasdaq: TSLA)")
  expect_equal(kept$source_fetched_at[kept$coin == "xyz:TSLA"], .t_spec)   # shows the age
  # a market with no earlier source stays NA
  expect_true(is.na(kept$long_name[kept$coin == "BTC"]))
  expect_equal(hl_carry_forward_source(gone, NULL), gone)
})

test_that("a run writes perp_markets.parquet, upserted on (dex, coin), status 0", {
  out <- withr::local_tempdir()
  r <- suppressMessages(hl_market_reference_run(.apm_post, .spec_fn, out))
  expect_equal(r$status, 0L)
  x <- arrow::read_parquet(file.path(out, "perp_markets.parquet"))
  expect_equal(nrow(x), 6L)
  expect_equal(r$n_named, 1L)                       # only xyz:TSLA is on both sides
  expect_equal(r$n_described, 1L)
  expect_equal(sum(x$is_delisted), 2L)
  expect_setequal(r$by_dex$dex, c("", "xyz", "flx"))
  suppressMessages(hl_market_reference_run(.apm_post, .spec_fn, out))
  expect_equal(nrow(arrow::read_parquet(file.path(out, "perp_markets.parquet"))), 6L)
  # the long name lives in ONE place: no other table of the run holds it
  expect_equal(list.files(out), "perp_markets.parquet")
})

test_that("a failed or malformed page is 3 (never 0) but the API columns are still written", {
  out <- withr::local_tempdir()
  down <- function() hl_unavailable("HTTP 503")
  r <- suppressMessages(hl_market_reference_run(.apm_post, down, out))
  expect_equal(r$status, 3L)
  expect_match(r$reason, "specification page", fixed = TRUE)
  x <- arrow::read_parquet(file.path(out, "perp_markets.parquet"))
  expect_equal(sum(x$is_delisted), 2L)
  expect_true(all(is.na(x$definition)))
  # malformed page: same
  junk <- function() list(text = "<html>moved</html>", fetched_at = .t_spec)
  expect_equal(suppressMessages(hl_market_reference_run(.apm_post, junk, withr::local_tempdir()))$status, 3L)
  # an earlier good run is not erased by a later bad page
  out2 <- withr::local_tempdir()
  suppressMessages(hl_market_reference_run(.apm_post, .spec_fn, out2))
  suppressMessages(hl_market_reference_run(.apm_post, down, out2))
  x2 <- arrow::read_parquet(file.path(out2, "perp_markets.parquet"))
  expect_equal(x2$long_name[x2$coin == "xyz:TSLA"], "Tesla, Inc. common stock (Nasdaq: TSLA)")
  # API down: 3 and nothing written
  out3 <- withr::local_tempdir()
  nope <- function(body) hl_unavailable("connection refused")
  expect_equal(suppressMessages(hl_market_reference_run(nope, .spec_fn, out3))$status, 3L)
  expect_false(file.exists(file.path(out3, "perp_markets.parquet")))
})

test_that("the real page fetch keeps the exact bytes append-only and fails loudly", {
  raw <- withr::local_tempdir()
  ok <- function(req) httr2::response(status_code = 200L, body = charToRaw(.spec_md),
                                      headers = list(`Content-Type` = "text/markdown"))
  got <- httr2::with_mocked_responses(ok, hl_fetch_spec_page(raw_dir = raw))
  expect_equal(got$text, .spec_md)
  expect_true(file.exists(got$path))
  expect_match(basename(got$path), "^spec_trade_xyz_specification-index\\.md$")
  expect_identical(readBin(got$path, "raw", file.size(got$path)), charToRaw(.spec_md))
  got2 <- httr2::with_mocked_responses(ok, hl_fetch_spec_page(raw_dir = raw))
  expect_false(identical(got$path, got2$path))       # never overwritten
  expect_length(list.files(raw, recursive = TRUE), 2L)
  # Red: HTTP errors and an empty body are errors, not a blank page
  notfound <- function(req) httr2::response(status_code = 404L)
  expect_error(httr2::with_mocked_responses(notfound, hl_fetch_spec_page(raw_dir = raw)),
               class = "hl_source_unavailable")
  empty <- function(req) httr2::response(status_code = 200L, body = charToRaw("  \n"))
  expect_error(httr2::with_mocked_responses(empty, hl_fetch_spec_page(raw_dir = raw)),
               class = "hl_source_unavailable")
})

test_that("a saved copy reproduces the parse; a missing file is an error", {
  s <- hl_read_spec_file(.spec_path)
  expect_equal(nrow(hl_parse_spec_index(s$text)), 10L)
  expect_s3_class(s$fetched_at, "POSIXct")
  expect_error(hl_read_spec_file(file.path(tempdir(), "no-such-spec.md")), class = "hl_bad_arg")
})

test_that("main: usage errors are 2; a saved page and an injected API give 0", {
  out <- withr::local_tempdir()
  expect_equal(suppressMessages(.fetch_hl_market_reference_main("--bogus=1")), 2L)
  expect_equal(suppressMessages(.fetch_hl_market_reference_main("--out-dir=")), 2L)
  args <- c(paste0("--out-dir=", out), paste0("--raw-dir=", file.path(out, "raw")),
            paste0("--spec-file=", .spec_path))
  expect_equal(suppressMessages(.fetch_hl_market_reference_main(args, post_fn = .apm_post)), 0L)
  expect_true(file.exists(file.path(out, "perp_markets.parquet")))
  bad <- c(args[1:2], paste0("--spec-file=", file.path(out, "missing.md")))
  expect_equal(suppressMessages(.fetch_hl_market_reference_main(bad, post_fn = .apm_post)), 3L)
})

# ── Asset class (#1111): from the mapping file (#870, slice 2) ──────

.tax_dir <- here::here("data", "market_taxonomy")
.tax <- hl_read_taxonomy(.tax_dir)
# A temporary copy of the taxonomy folder: the mapping's lines changed by `map_fn`, and the
# files named in `drop` removed.
.tax_copy <- function(map_fn = identity, drop = character()) {
  d <- withr::local_tempdir(.local_envir = parent.frame())
  for (f in HL_TAXONOMY_FILES) file.copy(file.path(.tax_dir, f), file.path(d, f))
  p <- file.path(d, HL_TAXONOMY_FILES[["map"]])
  writeLines(map_fn(readLines(p, encoding = "UTF-8")), p)
  unlink(file.path(d, drop))
  d
}
# An exact-market row of the mapping (match_field market_id, precedence 1).
.market_row <- function(coin, cls, sub) {
  sprintf("\"market_id\",\"%s\",\"\",\"1\",\"%s\",\"%s\",\"\",\"MANUAL: no source (a test row)\"",
          coin, cls, sub)
}
.add_rows <- function(...) {
  rows <- c(...)
  function(l) c(l, rows)
}
# A market table as the job holds it before classing: every source column NA.
.open_tbl <- function(coin, delisted = FALSE, category = NA_character_) {
  n <- length(coin)
  data.frame(dex = ifelse(grepl(":", coin, fixed = TRUE), sub(":.*$", "", coin), ""),
             coin = coin, long_name = NA_character_, category = rep_len(category, n),
             definition = NA_character_, source_url = NA_character_,
             source_fetched_at = as.POSIXct(NA, tz = "UTC"),
             is_delisted = rep_len(delisted, n), max_leverage = 10,
             stringsAsFactors = FALSE)
}
.by_coin <- function(x, col) stats::setNames(x$table[[col]], x$table$coin)

test_that("the committed taxonomy reads; a missing folder or file, or a malformed row, aborts", {
  expect_named(.tax, c("vocab", "map", "dir"))
  expect_s3_class(.tax$map, "data.frame")
  expect_error(hl_read_taxonomy(file.path(tempdir(), "no-such-taxonomy")),
               class = "hl_taxonomy_missing")
  expect_error(hl_read_taxonomy(.tax_copy(drop = HL_TAXONOMY_FILES[["map"]])),
               class = "mt_file_missing")
  expect_error(hl_read_taxonomy(.tax_copy(drop = HL_TAXONOMY_FILES[["vocab"]])),
               class = "mt_file_missing")
  expect_error(hl_read_taxonomy(.tax_copy(.add_rows(.market_row("xyz:A", "wizard", "")))),
               class = "mt_map_malformed")
  # Green: an untouched copy reads
  expect_no_error(hl_read_taxonomy(.tax_copy()))
})

test_that("classification from the mapping: page > exchange default > annotation; open markets asked", {
  api <- hl_parse_perp_ref_universe(.apm)
  t0 <- hl_join_market_reference(api, .spec, .t_spec)$table
  asked <- new.env()
  post <- function(body) {
    asked$coins <- c(asked$coins, body$coin)
    NULL
  }
  x <- suppressMessages(hl_classify_markets(t0, .tax, post))
  cl <- .by_coin(x, "asset_class")
  expect_equal(cl[["BTC"]], "crypto")                          # the core exchange's default row
  expect_equal(cl[["xyz:TSLA"]], "stock")                      # the page category
  expect_equal(cl[["xyz:XYZ100"]], MT_LEGACY_UNCLASSIFIED)     # live, no source: never guessed
  expect_equal(cl[["flx:TSLA"]], MT_LEGACY_UNCLASSIFIED)       # same ticker, other exchange
  # only the live market no row classed was asked; the delisted flx:TSLA was not
  expect_equal(asked$coins, "xyz:XYZ100")
  st <- .by_coin(x, "annotation_state")
  expect_equal(st[c("BTC", "xyz:TSLA", "xyz:XYZ100", "flx:TSLA")],
               c(BTC = "not_needed", `xyz:TSLA` = "not_needed", `xyz:XYZ100` = "asked",
                 `flx:TSLA` = "not_asked"))
  expect_true(all(is.na(x$table$annotation_category)))
  # underlying and source
  expect_equal(x$table$underlying[x$table$coin == "BTC"], "BTC")
  expect_equal(x$table$underlying[x$table$coin == "xyz:TSLA"], "Tesla, Inc. common stock (Nasdaq: TSLA)")
  expect_true(is.na(x$table$underlying[x$table$coin == "xyz:XYZ100"]))
  expect_match(x$table$class_source[x$table$coin == "xyz:TSLA"], "^page: https://")
  expect_match(x$table$class_source[x$table$coin == "BTC"], "^mapping: MANUAL: no source")
  expect_true(is.na(x$table$class_source[x$table$coin == "xyz:XYZ100"]))
  expect_equal(nrow(x$table), nrow(t0))
  expect_equal(names(x$table), HL_MARKETS_COLS)
  # an exact market row beats the page and is never asked about
  tax2 <- hl_read_taxonomy(.tax_copy(.add_rows(.market_row("xyz:TSLA", "equity", "index"),
                                               .market_row("xyz:XYZ100", "equity", "index"))))
  asked$coins <- NULL
  y <- suppressMessages(hl_classify_markets(t0, tax2, post))
  expect_equal(.by_coin(y, "asset_class")[c("xyz:TSLA", "xyz:XYZ100")],
               c(`xyz:TSLA` = "equity_index", `xyz:XYZ100` = "equity_index"))
  expect_equal(y$table$class_source[y$table$coin == "xyz:TSLA"],
               "mapping: MANUAL: no source (a test row)")
  expect_null(asked$coins)
})

test_that("main end to end on fixtures: table, coverage red (1) then green (0), never-guessed rows", {
  # What hl-weekly.yml runs: the main path with an injected API reply and a saved page,
  # writing into a temp dir. No network, nothing published.
  out <- withr::local_tempdir()
  args <- c(paste0("--out-dir=", out), paste0("--raw-dir=", file.path(out, "raw")),
            paste0("--spec-file=", .spec_path))
  expect_equal(suppressMessages(.fetch_hl_market_reference_main(args, post_fn = .apm_post)), 0L)
  x <- arrow::read_parquet(file.path(out, "perp_markets.parquet"))
  expect_equal(names(x), HL_MARKETS_COLS)
  expect_false(anyNA(x$asset_class))
  cl <- stats::setNames(x$asset_class, x$coin)
  expect_equal(cl[c("BTC", "SOL", "xyz:TSLA", "xyz:XYZ100")],
               c(BTC = "crypto", SOL = "crypto", `xyz:TSLA` = "stock",
                 `xyz:XYZ100` = MT_LEGACY_UNCLASSIFIED))
  # a rerun upserts, it does not duplicate
  suppressMessages(.fetch_hl_market_reference_main(args, post_fn = .apm_post))
  expect_equal(nrow(arrow::read_parquet(file.path(out, "perp_markets.parquet"))), 6L)
  # the live xyz:XYZ100 was asked, and the exchange has no word for it: FAIL (1) ...
  check <- c("--check-coverage", paste0("--out-dir=", out))
  expect_message(expect_equal(.fetch_hl_market_reference_main(check), 1L), "FAIL: .*xyz:XYZ100")
  # ... and a run with a mapping row for it turns the check GREEN (0)
  good <- .tax_copy(.add_rows(.market_row("xyz:XYZ100", "equity", "index")))
  expect_equal(suppressMessages(.fetch_hl_market_reference_main(
    c(args, paste0("--taxonomy-dir=", good)), post_fn = .apm_post)), 0L)
  expect_message(expect_equal(.fetch_hl_market_reference_main(
    c(check, paste0("--taxonomy-dir=", good))), 0L), "PASS: all 4 live")
  # no table at all: INDETERMINATE, never PASS
  expect_equal(suppressMessages(.fetch_hl_market_reference_main(
    c("--check-coverage", paste0("--out-dir=", withr::local_tempdir())))), 3L)
  # a missing mapping file: the check is 3 (never R's own exit 1)
  nomap <- .tax_copy(drop = HL_TAXONOMY_FILES[["map"]])
  expect_equal(suppressMessages(.fetch_hl_market_reference_main(
    c(check, paste0("--taxonomy-dir=", nomap)))), 3L)
})

test_that("a missing or malformed taxonomy file stops the run (3) and nothing is written", {
  for (bad in list(.tax_copy(drop = HL_TAXONOMY_FILES[["map"]]),
                   .tax_copy(drop = HL_TAXONOMY_FILES[["vocab"]]),
                   .tax_copy(.add_rows(.market_row("xyz:A", "wizard", ""))),
                   file.path(tempdir(), "no-such-taxonomy"))) {
    out <- withr::local_tempdir()
    asked <- new.env()
    post <- function(body) {
      asked$n <- c(asked$n, body$type)
      .apm_post(body)
    }
    expect_equal(suppressMessages(.fetch_hl_market_reference_main(
      c(paste0("--out-dir=", out), paste0("--raw-dir=", file.path(out, "raw")),
        paste0("--spec-file=", .spec_path), paste0("--taxonomy-dir=", bad)),
      post_fn = post)), 3L)
    expect_false(file.exists(file.path(out, "perp_markets.parquet")))
    expect_null(asked$n)                                   # read before the API is asked
  }
})

test_that("a value no mapping row covers: run 0, market unclassified and named, coverage 1", {
  out <- withr::local_tempdir()
  # planted: the mapping has no row for page category stock
  nostock <- .tax_copy(function(l) l[!grepl("^\"page_category\",\"stock\"", l)])
  args <- c(paste0("--out-dir=", out), paste0("--raw-dir=", file.path(out, "raw")),
            paste0("--spec-file=", .spec_path), paste0("--taxonomy-dir=", nostock))
  expect_equal(suppressMessages(.fetch_hl_market_reference_main(args, post_fn = .apm_post)), 0L)
  x <- arrow::read_parquet(file.path(out, "perp_markets.parquet"))
  expect_equal(x$asset_class[x$coin == "xyz:TSLA"], MT_LEGACY_UNCLASSIFIED)
  expect_true(is.na(x$class_source[x$coin == "xyz:TSLA"]))
  check <- c("--check-coverage", paste0("--out-dir=", out), paste0("--taxonomy-dir=", nostock))
  expect_message(expect_equal(.fetch_hl_market_reference_main(check), 1L),
                 "xyz:TSLA \\(page_category: stock\\)")
  # the unmapped market is named ONCE in the message (not again as unspecified)
  msgs0 <- testthat::capture_messages(.fetch_hl_market_reference_main(check))
  fail_line <- grep("^FAIL", msgs0, value = TRUE)
  expect_equal(lengths(regmatches(fail_line, gregexpr("xyz:TSLA", fail_line, fixed = TRUE))), 1L)
  # Green: the committed mapping classes it (the check stays 1 only for xyz:XYZ100, no word)
  msgs <- testthat::capture_messages(
    rc <- .fetch_hl_market_reference_main(c("--check-coverage", paste0("--out-dir=", out))))
  expect_equal(rc, 1L)
  expect_false(any(grepl("xyz:TSLA", msgs, fixed = TRUE)))
  expect_true(any(grepl("xyz:XYZ100", msgs, fixed = TRUE)))
})

# ── Exchange annotation (#1111) ─────────────────────────────────────

# Real `perpAnnotation` replies, one per category word seen, plus a `null`.
.ann <- jsonlite::read_json(file.path(.fxdir, "perp_annotations.json"), simplifyVector = FALSE)

# post_fn answering from `replies` (coin -> reply); records the coins asked about.
.ann_post <- function(replies, asked = new.env()) {
  function(body) {
    stopifnot(identical(body$type, "perpAnnotation"))
    asked$coins <- c(asked$coins, body$coin)
    r <- replies[[body$coin]]
    if (inherits(r, "condition")) stop(r)
    r
  }
}

test_that("annotation replies parse: each real word, null, and only category required", {
  words <- vapply(.ann, function(r) hl_parse_perp_annotation(r), character(1))
  expect_equal(words, c(`io:AAPL` = "stocks", `para:AAOI` = "stock", `para:BTCD` = "crypto",
                        `para:10Y` = "rates", `io:OAI` = "preipo", `io:AMD` = NA))
  expect_null(.ann[["io:AMD"]])
  expect_equal(hl_parse_perp_annotation(list(category = "rates")), "rates")
})

test_that("any other reply shape is malformed, never read as 'no annotation'", {
  bad <- list(list(), stats::setNames(list(), character()), list("stocks"), "stocks",
              list(displayName = "AAPL"), list(category = ""), list(category = 1),
              list(category = list("a", "b")), list(category = NULL),
              list(error = "unknown coin"))
  for (b in bad) expect_error(hl_parse_perp_annotation(b), class = "hl_annotation_malformed")
})

test_that("each category word maps through the mapping; stocks never become `stock`", {
  asked <- new.env()
  x <- suppressMessages(hl_classify_markets(.open_tbl(names(.ann)), .tax, .ann_post(.ann, asked)))
  expect_equal(.by_coin(x, "asset_class"),
               c(`io:AAPL` = "equity", `para:AAOI` = "equity", `para:BTCD` = "crypto",
                 `para:10Y` = "rates", `io:OAI` = "pre_ipo", `io:AMD` = MT_LEGACY_UNCLASSIFIED))
  expect_equal(x$table$class_source, c("annotation: stocks", "annotation: stock",
                                       "annotation: crypto", "annotation: rates",
                                       "annotation: preipo", NA))
  expect_equal(x$table$annotation_category, c("stocks", "stock", "crypto", "rates", "preipo", NA))
  expect_equal(unique(x$table$annotation_state), "asked")
  expect_equal(x$table$underlying, c(NA, NA, "BTCD", NA, NA, NA))
  expect_equal(asked$coins, names(.ann))
  expect_equal(x$n_queried, 6L)
  expect_length(x$failed, 0L)
  # no annotation row of the mapping reads back as the single-stock word
  ann_rows <- .tax$map[.tax$map$match_field == "annotation_category", ]
  sub <- ifelse(nzchar(ann_rows$asset_subclass), ann_rows$asset_subclass, "unspecified")
  expect_false("stock" %in% .mt_legacy_word(ann_rows$asset_class, sub, .tax$vocab))
})

test_that("only live markets no row classes are asked; a row-set class never changes", {
  tbl <- .open_tbl(c("xyz:KNOWN", "a:GONE", "a:OPEN"), delisted = c(FALSE, TRUE, FALSE),
                   category = c("stock", NA, NA))
  tbl$source_url[1] <- "https://example.org/page"
  asked <- new.env()
  reply <- list(category = "crypto")
  x <- hl_classify_markets(tbl, .tax, .ann_post(list(`xyz:KNOWN` = reply, `a:GONE` = reply,
                                                     `a:OPEN` = reply), asked))
  expect_equal(asked$coins, "a:OPEN")
  expect_equal(x$table$asset_class, c("stock", MT_LEGACY_UNCLASSIFIED, "crypto"))
  expect_equal(x$table$class_source[1], "page: https://example.org/page")
  expect_equal(x$table$annotation_state, c("not_needed", "not_asked", "asked"))
})

test_that("an unknown word is published, the market unclassified and named; coverage FAILs", {
  expect_message(
    x <- hl_classify_markets(.open_tbl("a:NEW"),
                             .tax, .ann_post(list(`a:NEW` = list(category = "weather")))),
    "no mapping row for a:NEW \\(annotation_category: weather\\)")
  expect_equal(x$table$asset_class, MT_LEGACY_UNCLASSIFIED)
  expect_true(is.na(x$table$class_source))
  expect_equal(x$table$annotation_category, "weather")
  expect_equal(x$table$annotation_state, "asked")
  expect_equal(x$unmapped, c(`a:NEW` = "annotation_category: weather"))
  cov <- mt_coverage(x$master, .tax$vocab)
  expect_equal(cov$status, "FAIL")
  expect_equal(cov$unmapped, "a:NEW (annotation_category: weather)")
})

# Coins, delisted flags, replies and the previous table of the state tests.
.state_case <- function() {
  coins <- c("a:FAIL", "a:JUNK", "a:FRESH", "a:MAPPED", "a:GONE", "a:NONE", "a:NEVER")
  boom <- simpleError("HTTP 500")
  list(tbl = .open_tbl(coins, delisted = coins %in% c("a:GONE", "a:NEVER")),
       replies = list(`a:FAIL` = boom, `a:JUNK` = list(oops = 1), `a:FRESH` = boom,
                      `a:MAPPED` = boom, `a:NONE` = NULL),
       # an old-shape table (published before slice 2): the word is in class_source only
       old = data.frame(dex = "a", coin = c("a:FAIL", "a:JUNK", "a:MAPPED", "a:GONE", "a:NONE"),
                        asset_class = c("equity", "equity", "crypto", "equity", "equity"),
                        class_source = c("annotation: stocks", "annotation: stocks",
                                         "mapping: MANUAL: no source", "annotation: stocks",
                                         "annotation: stocks"),
                        stringsAsFactors = FALSE))
}
.state_expect <- function(x) {
  expect_equal(.by_coin(x, "asset_class"),
               c(`a:FAIL` = "equity", `a:JUNK` = "equity", `a:FRESH` = MT_LEGACY_UNCLASSIFIED,
                 `a:MAPPED` = MT_LEGACY_UNCLASSIFIED, `a:GONE` = "equity",
                 `a:NONE` = MT_LEGACY_UNCLASSIFIED, `a:NEVER` = MT_LEGACY_UNCLASSIFIED))
  expect_equal(unname(.by_coin(x, "annotation_state")),
               c("asked", "asked", "failed", "failed", "asked", "asked", "not_asked"))
  expect_equal(unname(.by_coin(x, "annotation_category")),
               c("stocks", "stocks", NA, NA, "stocks", NA, NA))
  expect_equal(x$table$class_source[1], "annotation: stocks")
  expect_equal(x$failed, c("a:FAIL", "a:JUNK", "a:FRESH", "a:MAPPED"))
}

test_that("states: a failed reply keeps the previous word; a reply read this run wins (old-shape table)", {
  k <- .state_case()
  x <- suppressMessages(hl_classify_markets(k$tbl, .tax, .ann_post(k$replies), k$old))
  .state_expect(x)
  # a:NONE had an annotation class, and this run's reply is null: unclassified (as before)
  expect_true(is.na(x$table$class_source[x$table$coin == "a:NONE"]))
  # read as the targets read it: asked with no word is unspecified (a FAIL), failed is not_read
  m <- x$master
  expect_equal(m$asset_class[m$venue_market_id == "a:NONE"], "unspecified")
  expect_equal(m$asset_class[m$venue_market_id == "a:FRESH"], "not_read")
  expect_equal(m$asset_class[m$venue_market_id == "a:NEVER"], "not_read")
})

test_that("states from a table of the new shape, and from a mixed table, chosen per row", {
  k <- .state_case()
  new_old <- k$old
  new_old$annotation_category <- c("stocks", "stocks", NA, "stocks", "stocks")
  new_old$annotation_state <- c("asked", "asked", "not_needed", "asked", "asked")
  new_old$class_source <- c(rep("annotation: stocks", 2), "mapping: MANUAL: no source",
                            rep("annotation: stocks", 2))
  .state_expect(suppressMessages(hl_classify_markets(k$tbl, .tax, .ann_post(k$replies), new_old)))
  # mixed: a:FAIL keeps both new columns NA (derived from class_source), a:GONE has them
  mixed <- new_old
  mixed$annotation_category[1] <- NA
  mixed$annotation_state[1] <- NA
  .state_expect(suppressMessages(hl_classify_markets(k$tbl, .tax, .ann_post(k$replies), mixed)))
  # the table's own state wins over its class_source: a:GONE recorded as failed has no word
  failed_gone <- new_old
  failed_gone$annotation_state[4] <- "failed"
  failed_gone$annotation_category[4] <- NA
  y <- suppressMessages(hl_classify_markets(k$tbl, .tax, .ann_post(k$replies), failed_gone))
  expect_equal(y$table$annotation_state[y$table$coin == "a:GONE"], "not_asked")
  expect_equal(y$table$asset_class[y$table$coin == "a:GONE"], MT_LEGACY_UNCLASSIFIED)
})

test_that("class changes against the previous table are all printed; new markets are not", {
  mk <- function(coin, cls) data.frame(dex = "a", coin = coin, asset_class = cls,
                                       stringsAsFactors = FALSE)
  old <- mk(c("a:ONE", "a:TWO"), c("crypto", MT_LEGACY_UNCLASSIFIED))
  new <- mk(c("a:ONE", "a:TWO", "a:THREE"), c("crypto", "equity", "rates"))
  msg <- testthat::capture_messages(lines <- hl_report_class_changes(new, old))
  expect_match(paste(msg, collapse = ""), "table: 1\\n  a:TWO: unclassified -> equity")
  expect_equal(lines, "a:TWO: unclassified -> equity")
  expect_message(hl_report_class_changes(new, NULL), "not compared")
  expect_message(hl_report_class_changes(new, old[c("dex", "coin")]), "not compared")
})

test_that("the request goes through the real post_fn: paced, weighed, raw reply kept", {
  raw <- withr::local_tempdir()
  slept <- numeric()
  post <- hl_make_post(raw, sleep_fn = function(s) slept <<- c(slept, s))
  none <- function(req) httr2::response(status_code = 200L, body = charToRaw("null"),
                                        headers = list(`Content-Type` = "application/json"))
  got <- httr2::with_mocked_responses(none, post(list(type = "perpAnnotation", coin = "io:AMD")))
  expect_null(got)
  expect_true(is.na(hl_parse_perp_annotation(got)))
  expect_equal(hl_weight("perpAnnotation"), 20)
  expect_gt(sum(slept), 0)
  expect_equal(basename(list.files(raw, recursive = TRUE)), "perpAnnotation_io_AMD_na.json")
})

test_that("a run classifies the open market, then keeps it when the reply fails", {
  out <- withr::local_tempdir()
  asked <- new.env()
  post_with <- function(reply) function(body) {
    if (body$type != "perpAnnotation") return(.apm_post(body))
    asked$coins <- c(asked$coins, body$coin)
    if (inherits(reply, "condition")) stop(reply)
    reply
  }
  read <- function() arrow::read_parquet(file.path(out, "perp_markets.parquet"))
  suppressMessages(hl_market_reference_run(.apm_post, .spec_fn, out, .tax))
  r <- suppressMessages(hl_market_reference_run(post_with(.ann[["io:AAPL"]]), .spec_fn, out, .tax))
  # the page (xyz:TSLA) and the mapping's core default (BTC) still win: never asked about
  expect_equal(asked$coins, "xyz:XYZ100")
  cl <- stats::setNames(read()$asset_class, read()$coin)
  expect_equal(cl[c("BTC", "xyz:TSLA", "xyz:XYZ100")],
               c(BTC = "crypto", `xyz:TSLA` = "stock", `xyz:XYZ100` = "equity"))
  expect_equal(r$class_changes, "xyz:XYZ100: unclassified -> equity")
  r2 <- suppressMessages(hl_market_reference_run(post_with(simpleError("HTTP 500")), .spec_fn,
                                                 out, .tax))
  expect_equal(r2$status, 0L)                       # never fails the publish
  expect_equal(r2$annotation_failed, "xyz:XYZ100")
  x <- read()
  expect_equal(x$asset_class[x$coin == "xyz:XYZ100"], "equity")
  expect_equal(x$annotation_category[x$coin == "xyz:XYZ100"], "stocks")
  expect_equal(x$annotation_state[x$coin == "xyz:XYZ100"], "asked")
  expect_length(r2$class_changes, 0L)
  # an exact mapping row beats the annotation
  tax2 <- hl_read_taxonomy(.tax_copy(.add_rows(.market_row("xyz:XYZ100", "equity", "index"))))
  asked$coins <- NULL
  r3 <- suppressMessages(hl_market_reference_run(post_with(.ann[["io:AAPL"]]), .spec_fn, out, tax2))
  expect_null(asked$coins)
  expect_equal(r3$class_changes, "xyz:XYZ100: equity -> equity_index")
  expect_equal(read()$annotation_state[read()$coin == "xyz:XYZ100"], "not_needed")
})

test_that("the published table gains two columns and loses or renames none (A2)", {
  out <- withr::local_tempdir()
  suppressMessages(hl_market_reference_run(.apm_post, .spec_fn, out, .tax))
  x <- arrow::read_parquet(file.path(out, "perp_markets.parquet"))
  before <- c("dex", "coin", "long_name", "category", "asset_class", "underlying", "class_source",
              "definition", "source_url", "source_fetched_at", "is_delisted", "max_leverage")
  expect_equal(setdiff(names(x), before), c("annotation_category", "annotation_state"))
  expect_length(setdiff(before, names(x)), 0L)
  expect_type(x$annotation_category, "character")
  expect_type(x$annotation_state, "character")
})
