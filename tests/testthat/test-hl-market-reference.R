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

# ── Asset class (#1111) ─────────────────────────────────────────────

.write_map <- function(lines) {
  p <- withr::local_tempfile(fileext = ".csv", .local_envir = parent.frame())
  writeLines(c("dex,coin,asset_class,underlying,source,source_date", lines), p)
  p
}

test_that("the committed mapping parses and every row names a source and a valid class", {
  m <- hl_read_class_map()
  expect_equal(names(m), HL_CLASS_MAP_COLS)
  expect_true(all(m$asset_class %in% HL_ASSET_CLASSES))
  expect_true(all(nzchar(m$source)))
  # every hand entry says so
  expect_true(all(grepl("^MANUAL: no source", m$source) | grepl("^https?://", m$source)))
  expect_true("*" %in% m$coin[m$dex == ""])           # the core exchange default
  # Red: a malformed mapping errors, it never loads
  expect_error(hl_read_class_map(.write_map("xyz,xyz:A,wizard,,MANUAL: no source,2026-12-09")),
               "unknown asset_class", class = "hl_class_map_malformed")
  expect_error(hl_read_class_map(.write_map("xyz,xyz:A,stock,,,2026-12-09")),
               "source", class = "hl_class_map_malformed")
  expect_error(hl_read_class_map(.write_map(c("xyz,xyz:A,stock,,MANUAL: no source,2026-12-09",
                                              "xyz,xyz:A,fx,,MANUAL: no source,2026-12-09"))),
               "twice", class = "hl_class_map_malformed")
  expect_error(hl_read_class_map(file.path(tempdir(), "no-such-map.csv")), class = "hl_bad_arg")
})

test_that("page categories map to asset classes; only a leveraged ETF is leveraged_etf", {
  expect_equal(.spec$category[.spec$coin == "xyz:SOXL"], "etf")
  expect_equal(hl_category_to_class(.spec$category, .spec$definition),
               c("equity_index", "commodity", "commodity", "fx", "stock", "leveraged_etf",
                 "stock", "stock", "stock", "equity_index"))
  expect_equal(hl_category_to_class("etf", "The fund tracks an index of gold miners"), "other")
  expect_true(is.na(hl_category_to_class(NA_character_, "x")))
})

test_that("classification: exact mapping row > page > exchange default > unclassified", {
  api <- hl_parse_perp_ref_universe(.apm)
  t0 <- hl_join_market_reference(api, .spec, .t_spec)$table
  cls <- function(map_lines) {
    x <- hl_classify_markets(t0, hl_read_class_map(.write_map(map_lines)))
    stats::setNames(x$asset_class, x$coin)
  }
  star <- ",*,crypto,,MANUAL: no source (core is crypto),2026-12-09"
  got <- cls(star)
  expect_equal(got[["BTC"]], "crypto")
  expect_equal(got[["xyz:TSLA"]], "stock")                       # from the page
  expect_equal(got[["xyz:XYZ100"]], HL_CLASS_UNCLASSIFIED)        # live, no source: never guessed
  expect_equal(got[["flx:TSLA"]], HL_CLASS_UNCLASSIFIED)          # same ticker, other exchange
  # an exact row beats the page and the default
  over <- cls(c(star, "xyz,xyz:TSLA,other,Tesla,MANUAL: no source,2026-12-09",
                "xyz,xyz:XYZ100,equity_index,,MANUAL: no source,2026-12-09"))
  expect_equal(over[["xyz:TSLA"]], "other")
  expect_equal(over[["xyz:XYZ100"]], "equity_index")
  # underlying and source
  x <- hl_classify_markets(t0, hl_read_class_map(.write_map(star)))
  expect_equal(x$underlying[x$coin == "BTC"], "BTC")
  expect_equal(x$underlying[x$coin == "xyz:TSLA"], "Tesla, Inc. common stock (Nasdaq: TSLA)")
  expect_true(is.na(x$underlying[x$coin == "xyz:XYZ100"]))
  expect_match(x$class_source[x$coin == "xyz:TSLA"], "^page: https://")
  expect_match(x$class_source[x$coin == "BTC"], "^mapping: MANUAL: no source")
  expect_true(is.na(x$class_source[x$coin == "xyz:XYZ100"]))
  expect_equal(nrow(x), nrow(t0))
})

test_that("coverage check: PASS / FAIL / INDETERMINATE, falsified by a planted market", {
  ok <- data.frame(dex = c("", "xyz"), coin = c("BTC", "xyz:A"), asset_class = c("crypto", "stock"),
                   is_delisted = c(FALSE, FALSE))
  expect_equal(hl_asset_class_coverage(ok)$status, 0L)
  # planted fault: a live market with no class row -> FAIL, and it is named
  planted <- rbind(ok, data.frame(dex = "xyz", coin = "xyz:NEW", asset_class = "unclassified",
                                  is_delisted = FALSE))
  r <- hl_asset_class_coverage(planted)
  expect_equal(r$status, 1L)
  expect_equal(r$unclassified, "xyz:NEW")
  # an NA class is unclassified too
  na_cls <- ok; na_cls$asset_class[2] <- NA
  expect_equal(hl_asset_class_coverage(na_cls)$status, 1L)
  # a delisted unclassified market is not a fault
  gone <- planted; gone$is_delisted[3] <- TRUE
  expect_equal(hl_asset_class_coverage(gone)$status, 0L)
  # cannot decide: 3, never 0
  expect_equal(hl_asset_class_coverage(NULL)$status, 3L)
  expect_equal(hl_asset_class_coverage(ok[0, ])$status, 3L)
  expect_equal(hl_asset_class_coverage(ok[c("dex", "coin", "is_delisted")])$status, 3L)
  all_gone <- ok; all_gone$is_delisted <- TRUE
  expect_equal(hl_asset_class_coverage(all_gone)$status, 3L)
  na_del <- ok; na_del$is_delisted[1] <- NA
  expect_equal(hl_asset_class_coverage(na_del)$status, 3L)
})

test_that("the script's main path, end to end on fixtures: table, coverage red then green", {
  # What hl-weekly.yml runs: the main path with an injected API reply and a saved
  # page, writing into a temp dir. No network, nothing published.
  out <- withr::local_tempdir()
  args <- c(paste0("--out-dir=", out), paste0("--raw-dir=", file.path(out, "raw")),
            paste0("--spec-file=", .spec_path))
  expect_equal(suppressMessages(.fetch_hl_market_reference_main(args, post_fn = .apm_post)), 0L)
  x <- arrow::read_parquet(file.path(out, "perp_markets.parquet"))
  expect_true(all(c("asset_class", "underlying", "class_source") %in% names(x)))
  expect_false(anyNA(x$asset_class))
  cl <- stats::setNames(x$asset_class, x$coin)
  expect_equal(cl[c("BTC", "SOL", "xyz:TSLA", "xyz:XYZ100")],
               c(BTC = "crypto", SOL = "crypto", `xyz:TSLA` = "stock",
                 `xyz:XYZ100` = HL_CLASS_UNCLASSIFIED))
  # a rerun upserts, it does not duplicate
  suppressMessages(.fetch_hl_market_reference_main(args, post_fn = .apm_post))
  expect_equal(nrow(arrow::read_parquet(file.path(out, "perp_markets.parquet"))), 6L)
  # the live xyz:XYZ100 has no source: the coverage check is RED (1) ...
  check <- c("--check-coverage", paste0("--out-dir=", out))
  expect_equal(suppressMessages(.fetch_hl_market_reference_main(check)), 1L)
  # ... and a normal run with the row supplied turns it GREEN (0)
  map <- .write_map(c(",*,crypto,,MANUAL: no source (core is crypto),2026-12-09",
                      "xyz,xyz:XYZ100,equity_index,,MANUAL: no source,2026-12-09"))
  expect_equal(suppressMessages(.fetch_hl_market_reference_main(
    c(args, paste0("--class-map=", map)), post_fn = .apm_post)), 0L)
  expect_equal(suppressMessages(.fetch_hl_market_reference_main(check)), 0L)
  # no table at all: INDETERMINATE, never PASS
  expect_equal(suppressMessages(.fetch_hl_market_reference_main(
    c("--check-coverage", paste0("--out-dir=", withr::local_tempdir())))), 3L)
  # a malformed mapping fails the run (3), it never writes unclassified guesses
  badmap <- .write_map("xyz,xyz:A,wizard,,MANUAL: no source,2026-12-09")
  out2 <- withr::local_tempdir()
  expect_equal(suppressMessages(.fetch_hl_market_reference_main(
    c(paste0("--out-dir=", out2), paste0("--raw-dir=", file.path(out2, "raw")),
      paste0("--spec-file=", .spec_path), paste0("--class-map=", badmap)),
    post_fn = .apm_post)), 3L)
  expect_false(file.exists(file.path(out2, "perp_markets.parquet")))
})

# ── Exchange annotation (#1111) ─────────────────────────────────────

# Real `perpAnnotation` replies, one per category word seen, plus a `null`.
.ann <- jsonlite::read_json(file.path(.fxdir, "perp_annotations.json"), simplifyVector = FALSE)

# A market table as hl_classify_markets leaves it, all open unless said otherwise.
.open_tbl <- function(coin, cls = HL_CLASS_UNCLASSIFIED, delisted = FALSE, src = NA_character_) {
  n <- length(coin)
  data.frame(dex = sub(":.*$", "", coin), coin = coin, asset_class = rep_len(cls, n),
             underlying = NA_character_, class_source = rep_len(src, n),
             is_delisted = rep_len(delisted, n), stringsAsFactors = FALSE)
}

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

test_that("each category word maps to its class; stocks never become `stock`", {
  asked <- new.env()
  x <- suppressMessages(hl_annotate_classes(.open_tbl(names(.ann)), .ann_post(.ann, asked)))
  got <- stats::setNames(x$table$asset_class, x$table$coin)
  expect_equal(got, c(`io:AAPL` = "equity", `para:AAOI` = "equity", `para:BTCD` = "crypto",
                      `para:10Y` = "rates", `io:OAI` = "pre_ipo",
                      `io:AMD` = HL_CLASS_UNCLASSIFIED))
  expect_equal(x$table$class_source, c("annotation: stocks", "annotation: stock",
                                       "annotation: crypto", "annotation: rates",
                                       "annotation: preipo", NA))
  expect_equal(x$table$underlying, c(NA, NA, "BTCD", NA, NA, NA))
  expect_equal(asked$coins, names(.ann))
  expect_equal(x$n_queried, 6L)
  expect_length(x$failed, 0L)
  expect_true(all(HL_ANNOTATION_TO_CLASS %in% HL_ASSET_CLASSES))
  expect_false("stock" %in% HL_ANNOTATION_TO_CLASS)
})

test_that("only live, still unclassified markets are asked about; no existing class changes", {
  tbl <- .open_tbl(c("a:KNOWN", "a:GONE", "a:OPEN"),
                   cls = c("stock", HL_CLASS_UNCLASSIFIED, HL_CLASS_UNCLASSIFIED),
                   delisted = c(FALSE, TRUE, FALSE), src = c("page: x", NA, NA))
  asked <- new.env()
  reply <- list(category = "crypto")
  x <- hl_annotate_classes(tbl, .ann_post(list(`a:KNOWN` = reply, `a:GONE` = reply,
                                               `a:OPEN` = reply), asked))
  expect_equal(asked$coins, "a:OPEN")
  expect_equal(x$table$asset_class, c("stock", HL_CLASS_UNCLASSIFIED, "crypto"))
  expect_equal(x$table$class_source[1], "page: x")
})

test_that("an unknown word leaves the market unclassified and is printed", {
  expect_message(
    x <- hl_annotate_classes(.open_tbl("a:NEW"),
                             .ann_post(list(`a:NEW` = list(category = "weather")))),
    "unknown annotation category \"weather\" for a:NEW")
  expect_equal(x$table$asset_class, HL_CLASS_UNCLASSIFIED)
  expect_true(is.na(x$table$class_source))
  expect_equal(x$unknown, c(`a:NEW` = "weather"))
})

test_that("a failed or malformed reply keeps a previous annotation class, and only that", {
  coins <- c("a:FAIL", "a:JUNK", "a:FRESH", "a:MAPPED", "a:GONE", "a:NONE")
  tbl <- .open_tbl(coins, delisted = c(FALSE, FALSE, FALSE, FALSE, TRUE, FALSE))
  old <- .open_tbl(coins[-3], cls = "equity", src = "annotation: stocks")
  old$class_source[old$coin == "a:MAPPED"] <- "mapping: MANUAL: no source"
  old$underlying[old$coin == "a:FAIL"] <- "Kept"
  boom <- simpleError("HTTP 500")
  replies <- list(`a:FAIL` = boom, `a:JUNK` = list(oops = 1), `a:FRESH` = boom,
                  `a:MAPPED` = boom, `a:NONE` = NULL)
  x <- suppressMessages(hl_annotate_classes(tbl, .ann_post(replies), old))
  got <- stats::setNames(x$table$asset_class, x$table$coin)
  expect_equal(got, c(`a:FAIL` = "equity", `a:JUNK` = "equity",
                      `a:FRESH` = HL_CLASS_UNCLASSIFIED, `a:MAPPED` = HL_CLASS_UNCLASSIFIED,
                      `a:GONE` = "equity", `a:NONE` = HL_CLASS_UNCLASSIFIED))
  expect_equal(x$table$class_source[1], "annotation: stocks")
  expect_equal(x$table$underlying[1], "Kept")
  expect_equal(x$failed, c("a:FAIL", "a:JUNK", "a:FRESH", "a:MAPPED"))
})

test_that("class changes against the previous table are all printed; new markets are not", {
  old <- .open_tbl(c("a:ONE", "a:TWO"), cls = c("crypto", HL_CLASS_UNCLASSIFIED))
  new <- .open_tbl(c("a:ONE", "a:TWO", "a:THREE"), cls = c("crypto", "equity", "rates"))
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
  suppressMessages(hl_market_reference_run(.apm_post, .spec_fn, out))
  r <- suppressMessages(hl_market_reference_run(post_with(.ann[["io:AAPL"]]), .spec_fn, out))
  # the page (xyz:TSLA) and the mapping's "*" row (BTC) still win: never asked about
  expect_equal(asked$coins, "xyz:XYZ100")
  cl <- stats::setNames(read()$asset_class, read()$coin)
  expect_equal(cl[c("BTC", "xyz:TSLA", "xyz:XYZ100")],
               c(BTC = "crypto", `xyz:TSLA` = "stock", `xyz:XYZ100` = "equity"))
  expect_equal(r$class_changes, "xyz:XYZ100: unclassified -> equity")
  r2 <- suppressMessages(hl_market_reference_run(post_with(simpleError("HTTP 500")), .spec_fn, out))
  expect_equal(r2$status, 0L)                       # never fails the publish
  expect_equal(r2$annotation_failed, "xyz:XYZ100")
  expect_equal(read()$asset_class[read()$coin == "xyz:XYZ100"], "equity")
  expect_length(r2$class_changes, 0L)
  # an exact mapping row beats the annotation
  map <- hl_read_class_map(.write_map(c(",*,crypto,,MANUAL: no source,2026-12-09",
                                        "xyz,xyz:XYZ100,equity_index,,MANUAL: no source,2026-12-09")))
  asked$coins <- NULL
  r3 <- suppressMessages(hl_market_reference_run(post_with(.ann[["io:AAPL"]]), .spec_fn, out, map))
  expect_null(asked$coins)
  expect_equal(r3$class_changes, "xyz:XYZ100: equity -> equity_index")
})
