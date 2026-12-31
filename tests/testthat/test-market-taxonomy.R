testthat::local_edition(3)
source(here::here("R", "market_taxonomy.R"))
source(here::here("scripts", "fetch_hl_market_reference.R"))

# R/market_taxonomy.R and data/market_taxonomy/*.csv (#870, #1111). NO network: the published
# table is a committed fixture (tests/testthat/fixtures/hyperliquid/perp_markets_funds.csv, see
# its README) or a few hand-built rows. Since #870 slice 2 the weekly job
# (scripts/fetch_hl_market_reference.R) takes every class from the mapping file; the blocks
# "A3", "the job's table on fixtures" and "the funds" keep that true on committed fixtures
# (they moved here from test-market-taxonomy-agreement.R, retired in slice 3 with its gate).

.dir <- here::here("data", "market_taxonomy")
.vocab_p <- file.path(.dir, "vocab.csv")
.venues_p <- file.path(.dir, "venues.csv")
.map_p <- file.path(.dir, "map_hyperliquid.csv")
.vocab <- mt_read_vocab(.vocab_p, .venues_p)
.map <- mt_read_map(.map_p, .vocab)
.funds <- utils::read.csv(here::here("tests", "testthat", "fixtures", "hyperliquid",
                                     "perp_markets_funds.csv"),
                          colClasses = "character", na.strings = "")
.funds$is_delisted <- .funds$is_delisted == "TRUE"
.funds$dex <- sub(":.*$", "", .funds$coin)

# The weekly job's own output on fixtures: the ten parsed page rows, a core market, a builder
# exchange the mapping has a default for (hyna), every annotated market of perp_annotations.json,
# a live market no source describes and a delisted one.
.fxdir <- here::here("tests", "testthat", "fixtures", "hyperliquid")
.spec_md <- paste(readLines(file.path(.fxdir, "trade_xyz_specification_index.md"), warn = FALSE,
                            encoding = "UTF-8"), collapse = "\n")
.spec <- hl_parse_spec_index(.spec_md)
.ann <- jsonlite::read_json(file.path(.fxdir, "perp_annotations.json"), simplifyVector = FALSE)
.t_spec <- as.POSIXct("2026-11-22 10:00:00", tz = "UTC")
.job_table <- function() {
  coins <- c(.spec$coin, "BTC", "OLDCORE", "hyna:ADA", names(.ann), "xyz:XYZ100", "xyz:GONE")
  api <- data.frame(dex = ifelse(grepl(":", coins, fixed = TRUE), sub(":.*$", "", coins), ""),
                    coin = coins,
                    is_delisted = coins %in% c("OLDCORE", "xyz:GONE"),
                    max_leverage = 10, stringsAsFactors = FALSE)
  t0 <- hl_join_market_reference(api, .spec, .t_spec)$table
  post <- function(body) .ann[[body$coin]]
  suppressMessages(hl_classify_markets(t0, list(vocab = .vocab, map = .map), post)$table)
}
.job <- .job_table()

# The deleted job constants and functions (A3). None may be defined or read under R/ or
# scripts/ (a mention in a comment is allowed: the job's header explains what replaced them).
.deleted <- c("HL_CATEGORY_TO_CLASS", "HL_ANNOTATION_TO_CLASS", "HL_LEVERAGED_ETF_RE",
              "hl_category_to_class", "HL_ASSET_CLASSES", "HL_CLASS_UNCLASSIFIED",
              "HL_ANNOTATION_PREFIX", "hl_asset_class_coverage", "hl_asset_class_check_main",
              "hl_read_class_map", "hl_annotate_classes", "HL_CLASS_MAP_FILE", "HL_CLASS_MAP_COLS",
              "hl_asset_class_map.csv")
# Uses of `names` in the code (comments stripped) of every .R file under `dirs`: "file: name".
.code_uses <- function(names, dirs = here::here(c("R", "scripts"))) {
  files <- list.files(dirs, pattern = "\\.[Rr]$", full.names = TRUE, recursive = TRUE)
  hits <- character()
  for (f in files) {
    code <- sub("#.*$", "", readLines(f, warn = FALSE))
    for (nm in names) {
      # the whole name only: MT_HL_ANNOTATION_PREFIX is not HL_ANNOTATION_PREFIX
      re <- paste0("(^|[^A-Za-z0-9_.])", gsub(".", "[.]", nm, fixed = TRUE), "($|[^A-Za-z0-9_])")
      if (any(grepl(re, code))) hits <- c(hits, paste0(basename(f), ": ", nm))
    }
  }
  hits
}

# A temporary copy of a committed file with its lines changed by `fn`.
.edit <- function(path, fn) {
  p <- withr::local_tempfile(fileext = ".csv", .local_envir = parent.frame())
  writeLines(fn(readLines(path, encoding = "UTF-8")), p)
  p
}
# A temporary mapping file: the committed header, then `rows`.
.map_with <- function(rows) {
  p <- withr::local_tempfile(fileext = ".csv", .local_envir = parent.frame())
  writeLines(c(readLines(.map_p, n = 1L), rows), p)
  p
}
# A published-table row (the columns mt_source_hyperliquid reads).
.pub <- function(coin, category = NA_character_, definition = NA_character_,
                 asset_class = "unclassified", class_source = NA_character_,
                 is_delisted = FALSE) {
  data.frame(dex = ifelse(grepl(":", coin, fixed = TRUE), sub(":.*$", "", coin), ""),
             coin = coin, category = category, definition = definition,
             asset_class = asset_class, class_source = class_source,
             is_delisted = is_delisted, stringsAsFactors = FALSE)
}
.apply_pub <- function(pub, map = .map) {
  mt_apply(mt_source_hyperliquid(pub, .vocab), map, .vocab)
}
.cls <- function(m) stats::setNames(paste(m$asset_class, m$asset_subclass, sep = "/"),
                                    m$venue_market_id)

test_that("the committed files parse: columns, words, pairs, venue, and a precedence per field", {
  expect_named(.vocab, c("values", "pairs", "words", "definitions", "venues"))
  expect_equal(unname(.vocab$words[c("no_statement", "not_read", "hl_core_segment")]),
               c("unspecified", "not_read", "core"))
  expect_equal(.vocab$venues$venue, "hyperliquid")
  # every output column has a definition, written once
  expect_true(all(MT_OUT_COLS %in% .vocab$definitions$column))
  expect_false(anyDuplicated(.vocab$definitions$column) > 0L)
  pr <- paste(.vocab$pairs$asset_class, .vocab$pairs$asset_subclass)
  expect_true("equity single_stock" %in% pr)
  expect_true("commodity leveraged_fund" %in% pr)   # leveraged wherever a fund is allowed
  expect_true("unspecified fund" %in% pr)           # a fund no rule decides
  expect_true("volatility unspecified" %in% pr)     # the no-statement subclass pairs with any class
  expect_false("equity yield" %in% pr)
  expect_s3_class(.map, "data.frame")
  expect_type(.map$precedence, "integer")
  expect_equal(length(unique(.map$precedence)), length(unique(.map$match_field)))
  expect_true(all(.map$match_field %in% MT_MATCH_FIELDS))
})

test_that("a malformed vocabulary aborts: duplicate row, parent not a class, missing word", {
  dup <- .edit(.vocab_p, function(l) c(l, l[grepl("\"perpetual\"", l)]))
  expect_snapshot(error = TRUE, mt_read_vocab(dup, .venues_p))
  bad_parent <- .edit(.vocab_p, function(l) sub("\"single_stock\",\"equity\"",
                                                "\"single_stock\",\"equities\"", l, fixed = TRUE))
  expect_snapshot(error = TRUE, mt_read_vocab(bad_parent, .venues_p))
  no_word <- .edit(.vocab_p, function(l) l[!grepl("^\"word\",\"not_read\"", l)])
  expect_snapshot(error = TRUE, mt_read_vocab(no_word, .venues_p))
  no_def <- .edit(.vocab_p, function(l) sub("\"A token designed to hold the value of a currency.\"",
                                            "\"\"", l, fixed = TRUE))
  expect_error(mt_read_vocab(no_def, .venues_p), "definition", class = "mt_vocab_malformed")
  bad_kind <- .edit(.venues_p, function(l) sub("\"exchange\"", "\"bazaar\"", l, fixed = TRUE))
  expect_error(mt_read_vocab(.vocab_p, bad_kind), "bazaar", class = "mt_vocab_malformed")
  expect_error(mt_read_vocab(file.path(tempdir(), "no-such-vocab.csv"), .venues_p),
               class = "mt_file_missing")
  # Green: the untouched files are fine
  expect_no_error(mt_read_vocab(.vocab_p, .venues_p))
})

test_that("a malformed mapping aborts; the allowed class and subclass pairs are accepted", {
  ok <- "\"annotation_category\",\"weather\",\"\",\"5\",\"%s\",\"%s\",\"\",\"a test row\""
  row <- function(cls, sub) sprintf(ok, cls, sub)
  expect_snapshot(error = TRUE, mt_read_map(.map_with(row("stock", "")), .vocab))
  expect_snapshot(error = TRUE, mt_read_map(.map_with(row("equity", "yield")), .vocab))
  expect_error(mt_read_map(.map_with(row("", "wizard")), .vocab), "subclass",
               class = "mt_map_malformed")
  expect_error(mt_read_map(.map_with("\"definition_regex\",\"(\",\"\",\"2\",\"equity\",\"\",\"\",\"x\""),
                           .vocab), "regular expression", class = "mt_map_malformed")
  expect_error(mt_read_map(.map_with(c(row("equity", ""), row("crypto", ""))), .vocab),
               "same", class = "mt_map_malformed")
  expect_error(mt_read_map(.map_with("\"annotation_category\",\"weather\",\"\",\"5\",\"equity\",\"\",\"\",\"\""),
                           .vocab), "source_note", class = "mt_map_malformed")
  expect_error(mt_read_map(.map_with("\"zodiac\",\"x\",\"\",\"5\",\"equity\",\"\",\"\",\"a test row\""),
                           .vocab), "unknown match_field", class = "mt_map_malformed")
  # two fields on one precedence cannot be ordered
  two <- c("\"segment\",\"abc\",\"\",\"4\",\"crypto\",\"\",\"\",\"a test row\"",
           "\"annotation_category\",\"weather\",\"\",\"4\",\"equity\",\"\",\"\",\"a test row\"")
  expect_error(mt_read_map(.map_with(two), .vocab), "precedence", class = "mt_map_malformed")
  # Green: these pairs are allowed
  expect_no_error(mt_read_map(.map_with(row("commodity", "leveraged_fund")), .vocab))
  expect_no_error(mt_read_map(.map_with(row("unspecified", "fund")), .vocab))
  expect_no_error(mt_read_map(.map_with(row("equity", "single_stock")), .vocab))
})

test_that("the published class_source has four defined shapes; any other aborts", {
  src <- mt_source_hyperliquid(rbind(
    .pub("BTC", class_source = "mapping: MANUAL: no source"),
    .pub("xyz:A", category = "stock", class_source = "page: https://example.org"),
    .pub("io:B", class_source = "annotation: stocks"),
    .pub("xyz:C")), .vocab)
  expect_equal(src$venue_segment, c("core", "xyz", "io", "xyz"))
  expect_equal(src$annotation_category, c(NA, NA, "stocks", NA))
  expect_equal(src$market_class, c("main_perp", rep("builder_perp", 3)))
  expect_equal(src$listing_status, rep("live", 4))
  expect_snapshot(error = TRUE,
                  mt_source_hyperliquid(.pub("xyz:D", class_source = "guess: x"), .vocab))
  expect_error(mt_source_hyperliquid(.pub("xyz:D", class_source = "annotation: "), .vocab),
               class = "mt_source_malformed")
  expect_error(mt_source_hyperliquid(.pub("xyz:D")[c("dex", "coin")], .vocab),
               class = "mt_source_malformed")
  bad_dex <- .pub("xyz:D"); bad_dex$dex <- "io"
  expect_error(mt_source_hyperliquid(bad_dex, .vocab), "disagree", class = "mt_source_malformed")
  expect_equal(mt_source_hyperliquid(.pub("xyz:E", is_delisted = NA), .vocab)$listing_status,
               "unspecified")
  expect_error(mt_source_hyperliquid(.pub("xyz:D"), .vocab, venue = "nowhere"),
               class = "mt_bad_arg")
})

test_that("mapping: owner cases pinned, and class_source NA is not_read, never an abort", {
  pub <- rbind(
    .pub("BTC", asset_class = "crypto", class_source = "mapping: MANUAL: no source"),
    .pub("xyz:TSLA", category = "stock", asset_class = "stock", class_source = "page: u"),
    .pub("io:AAPL", asset_class = "equity", class_source = "annotation: stocks"),
    .pub("io:OAI", asset_class = "pre_ipo", class_source = "annotation: preipo"),
    .pub("para:10Y", asset_class = "rates", class_source = "annotation: rates"),
    .pub("xyz:SP500", category = "index", asset_class = "equity_index", class_source = "page: u"),
    .pub("xyz:GOLD", category = "commodity", asset_class = "commodity", class_source = "page: u"),
    .pub("xyz:JPY", category = "fx", asset_class = "fx", class_source = "page: u"),
    .pub("xyz:NEW"))
  got <- .cls(.apply_pub(pub))
  expect_equal(got[["BTC"]], "crypto/unspecified")
  expect_equal(got[["xyz:TSLA"]], "equity/single_stock")
  expect_equal(got[["io:AAPL"]], "equity/unspecified")
  expect_equal(got[["io:OAI"]], "equity/private_company")
  expect_equal(got[["para:10Y"]], "rates/unspecified")
  expect_equal(got[["xyz:SP500"]], "equity/index")
  expect_equal(got[["xyz:GOLD"]], "commodity/single_commodity")
  expect_equal(got[["xyz:JPY"]], "fx/currency_pair")
  expect_equal(got[["xyz:NEW"]], "not_read/unspecified")
  m <- .apply_pub(pub)
  expect_equal(unique(m$instrument_type), "perpetual")
  expect_equal(m$mapped_by[m$venue_market_id == "xyz:TSLA"], "page_category: stock")
  expect_true(is.na(m$mapped_by[m$venue_market_id == "xyz:NEW"]))
})

test_that("a source value with no mapping row aborts naming it; nothing is guessed", {
  # abort mode (the default): an unknown annotation word in a published class_source
  weather <- .pub("io:W", class_source = "annotation: weather")
  expect_snapshot(error = TRUE, .apply_pub(weather))
  expect_error(.apply_pub(.pub("xyz:Z", category = "bond", class_source = "page: u")),
               "page_category: bond", class = "mt_unmapped")
  src <- mt_source_hyperliquid(.pub("xyz:Q"), .vocab)
  src$market_class <- "spot_pair"
  expect_error(mt_apply(src, .map, .vocab), "market_class: spot_pair", class = "mt_unmapped")
  # Green: the same market with a mapped word is fine
  expect_no_error(.apply_pub(.pub("io:W", class_source = "annotation: stocks")))
  # a market listed twice aborts
  twice <- rbind(.pub("xyz:T"), .pub("xyz:T"))
  expect_error(.apply_pub(twice), "twice", class = "mt_master_invalid")
  expect_error(mt_apply(mt_source_hyperliquid(twice, .vocab), .map, .vocab, on_unmapped = "mark"),
               "twice", class = "mt_master_invalid")
  expect_error(mt_apply(src, .map, .vocab, on_unmapped = "guess"), class = "mt_bad_arg")
})

test_that("mark mode: an unmapped value gives that market no class and names it; others unchanged", {
  pub <- rbind(.pub("io:W", class_source = "annotation: weather"),
               .pub("xyz:Z", category = "bond", class_source = "page: u"),
               .pub("xyz:TSLA", category = "stock", asset_class = "stock", class_source = "page: u"))
  m <- mt_apply(mt_source_hyperliquid(pub, .vocab), .map, .vocab, on_unmapped = "mark")
  expect_equal(m$unmapped, c(TRUE, TRUE, FALSE))
  expect_equal(m$unmapped_value, c("annotation_category: weather", "page_category: bond", NA))
  expect_equal(.cls(m), c(`io:W` = "unspecified/unspecified", `xyz:Z` = "unspecified/unspecified",
                          `xyz:TSLA` = "equity/single_stock"))
  expect_true(all(is.na(m$mapped_by[1:2])))
  expect_equal(m$mapped_source[3], .map$source_note[.map$match_field == "page_category" &
                                                     .map$match_value == "stock"])
  # an unmapped market class leaves no instrument type: marked too, never an abort
  src <- mt_source_hyperliquid(.pub("xyz:Q", class_source = "page: u"), .vocab)
  src$market_class <- "spot_pair"
  q <- mt_apply(src, .map, .vocab, on_unmapped = "mark")
  expect_equal(q$unmapped_value, "market_class: spot_pair; instrument_type: unset")
  # an invalid class/subclass pair made by two rows is marked, per row (abort mode aborts)
  odd <- rbind(.map, data.frame(match_field = "annotation_category", match_value = "oddword",
                                also_page_category = "", precedence = 5L, asset_class = "",
                                asset_subclass = "yield", instrument_type = "",
                                source_note = "a test row"))
  core <- .pub("BTC", asset_class = "crypto", class_source = "annotation: oddword")
  # a builder market no row classes takes subclass yield with class unspecified (answered, no
  # class row): unspecified / yield is not an allowed pair. BTC (last line) is classed by the
  # core segment first, so the annotation row never reaches it.
  b <-mt_apply(mt_source_hyperliquid(.pub("io:Y", class_source = "annotation: oddword"), .vocab),
                odd, .vocab, on_unmapped = "mark")
  expect_true(b$unmapped)
  expect_equal(b$unmapped_value, "pair: unspecified / yield")
  expect_equal(.cls(b)[["io:Y"]], "unspecified/unspecified")
  expect_error(mt_apply(mt_source_hyperliquid(.pub("io:Y", class_source = "annotation: oddword"),
                                              .vocab), odd, .vocab),
               class = "mt_master_invalid")
  expect_false(mt_apply(mt_source_hyperliquid(core, .vocab), odd, .vocab, on_unmapped = "mark")$unmapped)
  # coverage FAILs and names the value
  cov <- mt_coverage(m, .vocab)
  expect_equal(cov$status, "FAIL")
  expect_equal(cov$unmapped, c("io:W (annotation_category: weather)", "xyz:Z (page_category: bond)"))
  # Green: abort mode on the same mapped rows is unaffected (no unmapped column set)
  expect_false(any(.apply_pub(pub[3, ])$unmapped))
})

test_that("an annotation row fills only a market no earlier row classed (class and subclass together)", {
  # BTC is crypto by the core segment row; a word that would make it equity / private_company
  # must not set the subclass (crypto / private_company is not an allowed pair)
  core <- .pub("BTC", asset_class = "crypto", class_source = "annotation: preipo")
  m <- .apply_pub(core)
  expect_equal(.cls(m)[["BTC"]], "crypto/unspecified")
  expect_equal(m$mapped_by, "segment: core")
  # the same word on a market no row classed sets both
  io <- .apply_pub(.pub("io:OAI", asset_class = "pre_ipo", class_source = "annotation: preipo"))
  expect_equal(.cls(io)[["io:OAI"]], "equity/private_company")
})

test_that("annotation word and state: from the table when present, per row; else from class_source", {
  pub <- rbind(.pub("io:A", class_source = "annotation: stocks"),
               .pub("io:B"), .pub("io:C"), .pub("io:D"), .pub("io:E"))
  pub$annotation_category <- c(NA, "stocks", NA, NA, NA)
  pub$annotation_state <- c(NA, "asked", "asked", "failed", NA)
  src <- mt_source_hyperliquid(pub, .vocab)
  # io:A: both NA -> derived from class_source; the others from the table
  expect_equal(src$annotation_category, c("stocks", "stocks", NA, NA, NA))
  expect_equal(src$annotation_state, c("asked", "asked", "asked", "failed", NA))
  m <- mt_apply(src, .map, .vocab)
  # asked with a word: classed; asked with none: unspecified; failed: not_read; neither: not_read
  expect_equal(unname(.cls(m)), c("equity/unspecified", "equity/unspecified",
                                  "unspecified/unspecified", "not_read/unspecified",
                                  "not_read/unspecified"))
  # an undefined state word aborts
  bad <- pub; bad$annotation_state[2] <- "maybe"
  expect_error(mt_source_hyperliquid(bad, .vocab), "maybe", class = "mt_source_malformed")
  # a table without the two columns (published before slice 2): the slice-1 rule
  old <- .pub("io:F", class_source = "page: u")
  expect_equal(.cls(.apply_pub(old))[["io:F"]], "unspecified/unspecified")
})

test_that("the job's source frame needs no class columns; words and states are per market", {
  joined <- data.frame(dex = c("", "xyz", "io"), coin = c("BTC", "xyz:TSLA", "io:A"),
                       category = c(NA, "stock", NA), definition = NA_character_,
                       is_delisted = FALSE, stringsAsFactors = FALSE)
  s1 <- mt_source_hyperliquid_job(joined, vocab = .vocab)
  expect_true(all(is.na(s1$annotation_state)))
  expect_false("class_source" %in% names(s1))
  m1 <- mt_apply(s1, .map, .vocab, on_unmapped = "mark")
  expect_equal(unname(.cls(m1)), c("crypto/unspecified", "equity/single_stock", "not_read/unspecified"))
  m2 <- mt_apply(mt_source_hyperliquid_job(joined, c(NA, NA, "stocks"),
                                           c("not_needed", "not_needed", "asked"), .vocab),
                 .map, .vocab, on_unmapped = "mark")
  expect_equal(.cls(m2)[["io:A"]], "equity/unspecified")
  expect_equal(mt_hl_class_source(m2, c(NA, "https://p", NA)),
               c(paste0("mapping: ", .map$source_note[.map$match_field == "segment" &
                                                        .map$match_value == "core"]),
                 "page: https://p", "annotation: stocks"))
  expect_error(mt_source_hyperliquid_job(joined, words = "x", vocab = .vocab), class = "mt_bad_arg")
  expect_error(mt_source_hyperliquid_job(joined[c("dex", "coin")], vocab = .vocab),
               class = "mt_source_malformed")
  # every field that can set a class has a class_source prefix; the market class sets none
  expect_setequal(names(MT_HL_CLASS_SOURCE_BY_FIELD), setdiff(MT_MATCH_FIELDS, "market_class"))
  expect_true(all(is.na(.map$asset_class[.map$match_field == "market_class"]) |
                    !nzchar(.map$asset_class[.map$match_field == "market_class"])))
})

test_that("precedence is the file's: the segment default beats an annotation word", {
  core <- .pub("BTC", asset_class = "crypto", class_source = "annotation: rates")
  expect_equal(.cls(.apply_pub(core))[["BTC"]], "crypto/unspecified")
  # planted: annotation placed above the segment default changes the answer
  swapped <- .map
  swapped$precedence[swapped$match_field == "segment"] <- 5L
  swapped$precedence[swapped$match_field == "annotation_category"] <- 4L
  expect_equal(.cls(.apply_pub(core, swapped))[["BTC"]], "rates/unspecified")
  # a page row beats the segment default too (the job's order)
  hyna <- .pub("hyna:X", category = "stock", asset_class = "stock", class_source = "page: u")
  expect_equal(.cls(.apply_pub(hyna))[["hyna:X"]], "equity/single_stock")
})

test_that("funds are classed by what they hold: one pinned class per committed description", {
  m <- .apply_pub(.funds)
  expect_equal(nrow(m), nrow(.funds))
  cls <- stats::setNames(m$asset_class, m$venue_market_id)
  sub <- stats::setNames(m$asset_subclass, m$venue_market_id)
  # the equity funds
  eq <- setdiff(names(cls), "xyz:TLT")
  expect_true(all(cls[eq] == "equity"), info = paste(eq[cls[eq] != "equity"], collapse = " "))
  expect_equal(cls[["xyz:TLT"]], "rates")
  # a mixed fund (shares and a physical good) is classed by its main holding, equity: owner
  # decision 2026-12-31 (#1111), reversing the 2026-12-24 choice of `unspecified`. Its
  # published word stays `other` like every fund's (checked in the funds block below).
  expect_equal(cls[["xyz:URNM"]], "equity")
  expect_equal(cls[["xyz:KRE"]], "equity")      # a regional-bank index fund, from its description
  # a leveraged or inverse fund is leveraged_fund, wherever its holdings put its class
  lev <- stats::setNames(.funds$asset_class == "leveraged_etf", .funds$coin)
  expect_equal(sub == "leveraged_fund", lev[names(sub)])
  expect_equal(unname(sub[!lev[names(sub)]]), rep("fund", sum(!lev)))
  expect_true(any(lev) && any(!lev))
  # every fund comes from a page row: nothing is not_read
  expect_false(any(m$asset_class == "not_read"))
})

test_that("a fund of the page with no holdings match is unspecified, and coverage FAILs", {
  odd <- .pub("xyz:ODD", category = "etf", asset_class = "other", class_source = "page: u",
              definition = "ODD references 1 share of the Odd ETF (NYSE Arca: ODD). The fund holds a mix.")
  m <- .apply_pub(odd)
  expect_equal(.cls(m)[["xyz:ODD"]], "unspecified/fund")
  cov <- mt_coverage(m, .vocab)
  expect_equal(cov$status, "FAIL")
  expect_equal(cov$unspecified_class, "xyz:ODD")
  # the same row with no class_source was never read: not_read, which cannot be a PASS
  unread <- .pub("xyz:ODD")
  expect_equal(.cls(.apply_pub(unread))[["xyz:ODD"]], "not_read/unspecified")
  expect_equal(mt_coverage(.apply_pub(unread), .vocab)$status, "INDETERMINATE")
})

test_that("slice 3 (#1111): xyz:URNM, xyz:KRE and mkts:BVIV are classed; deleting a row brings the FAIL back", {
  # why: the weekly run of 2026-12-27 listed exactly these three live markets with no class
  # (coverage FAIL). BVIV was read and the exchange said nothing (state `asked`), as published.
  bviv <- transform(.pub("mkts:BVIV"), annotation_state = "asked", annotation_category = NA_character_)
  pub <- rbind(transform(.funds[.funds$coin %in% c("xyz:KRE", "xyz:URNM"), ],
                         annotation_state = NA_character_, annotation_category = NA_character_),
               bviv)
  m <- .apply_pub(pub)
  expect_equal(.cls(m)[["xyz:URNM"]], "equity/fund")
  expect_equal(.cls(m)[["xyz:KRE"]], "equity/fund")
  expect_equal(.cls(m)[["mkts:BVIV"]], "volatility/index")
  expect_equal(m$instrument_type[m$venue_market_id == "mkts:BVIV"], "perpetual")
  expect_equal(mt_coverage(m, .vocab)$status, "PASS")
  # the published word: the two funds stay `other`; BVIV reads volatility (the one word that changes)
  expect_equal(mt_legacy_hl_class(m, .vocab), c("other", "other", "volatility"))
  # BVIV's row is hand-entered: it says so, names where the page was read and the tracking issue
  note <- .map$source_note[.map$match_field == "market_id" & .map$match_value == "mkts:BVIV"]
  expect_match(note, "^MANUAL: no source \\(mkts exchange market page https://markets\\.xyz/")
  expect_match(note, "read 20[0-9]{2}-[0-9]{2}-[0-9]{2}; see #1292\\)")
  expect_equal(.map$precedence[.map$match_field == "market_id"][1], 1L)
  # planted: without its row each market is listed again, named, and coverage FAILs
  for (id in c("xyz:URNM", "xyz:KRE", "mkts:BVIV")) {
    key <- if (id == "mkts:BVIV") .map$match_value == id else
      .map$match_value == if (id == "xyz:URNM") "\\buranium-mining equities\\b" else "\\bregional bank stocks\\b"
    expect_equal(sum(key), 1L, info = id)
    r <- mt_coverage(.apply_pub(pub, .map[!key, ]), .vocab)
    expect_equal(r$status, "FAIL", info = id)
    expect_equal(r$unspecified_class, id, info = id)
  }
})

test_that("coverage: PASS / FAIL / INDETERMINATE, falsified by a planted market", {
  ok <- .apply_pub(rbind(
    .pub("BTC", asset_class = "crypto", class_source = "mapping: m"),
    .pub("xyz:TSLA", category = "stock", asset_class = "stock", class_source = "page: u")))
  r <- mt_coverage(ok, .vocab)
  expect_equal(r$status, "PASS")
  expect_equal(r$n_live, 2L)
  expect_equal(r$n_subclass_unspecified, 1L)         # BTC: counted, never failed
  expect_equal(names(r), c("status", "reason", "n_live", "unspecified_class", "not_read",
                           "unmapped", "n_subclass_unspecified"))
  # planted: a live market with class unspecified -> FAIL, and it is named
  planted <- ok
  planted$asset_class[2] <- "unspecified"; planted$asset_subclass[2] <- "fund"
  expect_equal(mt_coverage(planted, .vocab)$status, "FAIL")
  expect_equal(mt_coverage(planted, .vocab)$unspecified_class, "xyz:TSLA")
  # a delisted one is not a fault
  gone <- planted; gone$listing_status[2] <- "delisted"
  expect_equal(mt_coverage(gone, .vocab)$status, "PASS")
  # a live not_read market with nothing failing is INDETERMINATE, never PASS ...
  nr <- ok; nr$asset_class[2] <- "not_read"; nr$asset_subclass[2] <- "unspecified"
  expect_equal(mt_coverage(nr, .vocab)$status, "INDETERMINATE")
  expect_equal(mt_coverage(nr, .vocab)$not_read, "xyz:TSLA")
  # ... and with a FAIL as well it is FAIL
  both <- planted; both$asset_class[1] <- "not_read"
  expect_equal(mt_coverage(both, .vocab)$status, "FAIL")
  # cannot decide
  expect_equal(mt_coverage(ok, .vocab, source_state = "failed")$status, "INDETERMINATE")
  expect_equal(mt_coverage(ok[0, ], .vocab)$status, "INDETERMINATE")
  expect_equal(mt_coverage(NULL, .vocab)$status, "INDETERMINATE")
  expect_equal(mt_coverage(ok[setdiff(names(ok), "asset_class")], .vocab)$status, "INDETERMINATE")
  all_gone <- ok; all_gone$listing_status <- "delisted"
  expect_equal(mt_coverage(all_gone, .vocab)$status, "INDETERMINATE")
  unknown_status <- ok; unknown_status$listing_status[1] <- "unspecified"
  expect_equal(mt_coverage(unknown_status, .vocab)$status, "INDETERMINATE")
  expect_snapshot(str(mt_coverage(planted, .vocab)))
})

test_that("the published class word: read right to left; a pair with no word aborts, or is unclassified", {
  d <- data.frame(asset_class = c("equity", "equity", "equity", "equity", "crypto", "commodity",
                                  "fx", "rates", "equity", "commodity", "unspecified", "not_read",
                                  "rates"),
                  asset_subclass = c("single_stock", "unspecified", "index", "private_company",
                                     "unspecified", "single_commodity", "currency_pair",
                                     "unspecified", "fund", "leveraged_fund", "fund",
                                     "unspecified", "fund"),
                  stringsAsFactors = FALSE)
  expect_equal(mt_legacy_hl_class(d, .vocab),
               c("stock", "equity", "equity_index", "pre_ipo", "crypto", "commodity", "fx", "rates",
                 "other", "leveraged_etf", "other", "unclassified", "other"))
  # other / unspecified is a pair the published words do not have (the class `other` has none)
  expect_snapshot(error = TRUE,
                  mt_legacy_hl_class(data.frame(asset_class = "other",
                                                asset_subclass = "unspecified"), .vocab))
  # a no-answer class with a non-fund subclass is the unclassified word, never an abort
  expect_equal(mt_legacy_hl_class(data.frame(asset_class = c("unspecified", "not_read"),
                                             asset_subclass = "unspecified"), .vocab),
               c("unclassified", "unclassified"))
  # ... and a fund subclass decides first, for both no-answer classes
  expect_equal(mt_legacy_hl_class(data.frame(asset_class = c("not_read", "unspecified"),
                                             asset_subclass = c("leveraged_fund", "fund")), .vocab),
               c("leveraged_etf", "other"))
  # the weekly job's reader never aborts: a pair with no word is unclassified
  expect_equal(mt_legacy_hl_class(data.frame(asset_class = c("other", "equity"),
                                             asset_subclass = c("unspecified", "index")), .vocab,
                                  on_missing = "unclassified"),
               c("unclassified", "equity_index"))
  expect_error(mt_legacy_hl_class(data.frame(asset_class = "other", asset_subclass = "unspecified"),
                                  .vocab, on_missing = "guess"), class = "mt_bad_arg")
  expect_error(mt_legacy_hl_class(data.frame(x = 1), .vocab), class = "mt_bad_arg")
})

test_that("volatility is a published word: an index reads it, a fund of it still reads other (#1111)", {
  # why: mkts:BVIV is a volatility index; before this word it read `unclassified` although the
  # mapping knew its class. A fund subclass decides first, as for every other class.
  d <- data.frame(asset_class = rep("volatility", 4),
                  asset_subclass = c("index", "fund", "leveraged_fund", "unspecified"))
  expect_equal(mt_legacy_hl_class(d, .vocab), c("volatility", "other", "leveraged_etf", "volatility"))
  # the word is in the one table that writes the published words
  expect_true("volatility" %in% MT_LEGACY_HL$word)
})

test_that("A3: no deleted job constant is defined or read under R/ or scripts/", {
  expect_identical(.code_uses(.deleted), character())
  for (nm in .deleted[!grepl(".", .deleted, fixed = TRUE)]) {
    expect_false(exists(nm, inherits = TRUE), info = nm)
  }
  expect_false(file.exists(here::here("scripts", "hl_asset_class_map.csv")))
  # planted: a file that reads one is found
  d <- withr::local_tempdir()
  writeLines(c("# HL_ASSET_CLASSES in a comment is fine", "x <- HL_ASSET_CLASSES"),
             file.path(d, "planted.R"))
  expect_identical(.code_uses(.deleted, d), "planted.R: HL_ASSET_CLASSES")
})

test_that("no mapping row's source_note names a deleted job constant", {
  expect_false(any(vapply(.deleted, function(nm) any(grepl(nm, .map$source_note, fixed = TRUE)),
                          logical(1))))
})

test_that("the job's table on fixtures: the targets' path reads back as its class on every row", {
  expect_gte(nrow(.job), 20L)
  # fixture sanity: all four class_source shapes occur, and every job class word is covered
  expect_true(any(is.na(.job$class_source)))
  src <- mt_source_hyperliquid(.job, .vocab)
  m <- mt_apply(src, .map, .vocab)
  expect_equal(mt_legacy_hl_class(m, .vocab), .job$asset_class)
  expect_gte(length(unique(.job$asset_class)), 8L)
  expect_snapshot(print(table(m$asset_class, m$asset_subclass)))
  # a live market no source describes was asked and the exchange said nothing: unspecified;
  # a delisted one never asked is not_read
  expect_equal(m$asset_class[m$venue_market_id == "xyz:XYZ100"], "unspecified")
  expect_equal(m$asset_class[m$venue_market_id == "xyz:GONE"], "not_read")
  # planted: one mapping row's subclass changed is red against the job's published words
  bad <- .map
  bad$asset_subclass[bad$match_field == "page_category" & bad$match_value == "stock"] <- "index"
  mb <- mt_apply(src, bad, .vocab)
  expect_false(identical(mt_legacy_hl_class(mb, .vocab), .job$asset_class))
})

test_that("class_source shapes: exactly the job's prefixes plus NA are accepted", {
  seen <- unique(sub("^([^:]+: ).*$", "\\1", .job$class_source[!is.na(.job$class_source)]))
  expect_setequal(seen, MT_HL_CLASS_SOURCE_PREFIXES)
  bad <- .job
  bad$class_source[1] <- "guess: x"
  expect_error(mt_source_hyperliquid(bad, .vocab), class = "mt_source_malformed")
  # market class derived from the exchange code is the job's own reading of the coin
  src <- mt_source_hyperliquid(.job, .vocab)
  expect_equal(src$market_class, hl_classify_coin(.job$coin))
})

test_that("the funds: the mapping reads back as the published class for every fund", {
  m <- mt_apply(mt_source_hyperliquid(.funds, .vocab), .map, .vocab)
  expect_equal(mt_legacy_hl_class(m, .vocab), .funds$asset_class)
  expect_setequal(unique(.funds$asset_class), c("other", "leveraged_etf"))
  # planted: a leverage rule that never matches turns every leveraged fund into `other`
  no_lev <- .map
  no_lev$match_value[no_lev$asset_subclass == "leveraged_fund"] <- "NEVERMATCHES"
  m2 <- mt_apply(mt_source_hyperliquid(.funds, .vocab), no_lev, .vocab)
  expect_false(identical(mt_legacy_hl_class(m2, .vocab), .funds$asset_class))
})

test_that("a coverage result that is not PASS warns; PASS is silent; the value comes back", {
  ok <- .apply_pub(.pub("BTC", asset_class = "crypto", class_source = "mapping: m"))
  pass <- mt_coverage(ok, .vocab)
  expect_no_warning(out <- mt_coverage_warn(pass))
  expect_identical(out, pass)
  nr <- mt_coverage(.apply_pub(.pub("xyz:TSLA")), .vocab)
  expect_equal(nr$status, "INDETERMINATE")
  expect_snapshot(out_nr <- mt_coverage_warn(nr), cnd_class = TRUE)
  expect_identical(out_nr, nr)
  planted <- ok
  planted$asset_class[1] <- "unspecified"
  fl <- mt_coverage(planted, .vocab)
  expect_equal(fl$status, "FAIL")
  expect_snapshot(out_fl <- mt_coverage_warn(fl), cnd_class = TRUE)
  expect_identical(out_fl, fl)
  # an unmapped market is listed with what had no row
  um <- mt_coverage(mt_apply(mt_source_hyperliquid(.pub("io:W", class_source = "annotation: weather"),
                                                   .vocab), .map, .vocab, on_unmapped = "mark"), .vocab)
  expect_warning(mt_coverage_warn(um), "io:W \\(annotation_category: weather\\)")
})

test_that("an unmapped live market is listed once, beside a merely unspecified one; coverage FAILs", {
  ok <- .apply_pub(.pub(c("BTC", "ETH"), asset_class = "crypto", class_source = "mapping: m"))
  # io:W: a live market whose annotation word has no mapping row (marked unmapped, left with
  # a no-answer class); ETH: live, merely unspecified (no unmapped flag)
  um <- mt_apply(mt_source_hyperliquid(.pub("io:W", class_source = "annotation: weather"),
                                       .vocab), .map, .vocab, on_unmapped = "mark")
  ok$unmapped <- FALSE
  ok$unmapped_value <- NA_character_
  ok$asset_class[ok$venue_market_id == "ETH"] <- mt_word(.vocab, "no_statement")
  both <- rbind(ok, um[names(ok)])
  r <- mt_coverage(both, .vocab)
  expect_equal(r$status, "FAIL")
  expect_equal(r$unspecified_class, "ETH")
  expect_equal(r$unmapped, "io:W (annotation_category: weather)")
  expect_equal(r$not_read, character())
  expect_match(r$reason, "1 live market\\(s\\) read but with no asset class")
  expect_match(r$reason, "1 live market\\(s\\) with a source value no mapping row covers")
  ids <- c(r$unspecified_class, r$not_read, r$unmapped)
  expect_length(ids, 2L)
  expect_equal(sum(grepl("io:W", ids, fixed = TRUE)), 1L)
})

# ── The plan ────────────────────────────────────────────────────────

.cmd_symbols <- function(tg) unlist(lapply(tg$command$expr, all.names))

test_that("the plan returns exactly its targets; the three files are file targets", {
  source(here::here("R/plan_market_taxonomy.R"))
  tg <- plan_market_taxonomy()
  nm <- vapply(tg, function(t) t$settings$name, character(1))
  expect_equal(nm, c("mt_vocab_file", "mt_venues_file", "mt_map_hl_file", "mt_vocab", "mt_map_hl",
                     "mt_hl_markets_raw", "mt_hl_markets", "mt_coverage_hl"))
  fmt <- stats::setNames(vapply(tg, function(t) t$settings$format, character(1)), nm)
  expect_equal(unname(fmt[c("mt_vocab_file", "mt_venues_file", "mt_map_hl_file")]), rep("file", 3))
  # the file targets name files that exist
  for (t in tg[1:3]) expect_true(file.exists(eval(t$command$expr[[1]])))
  expect_true("hl_cob_hf_rev" %in% .cmd_symbols(tg[[6]]))
})

test_that("the coverage target runs on every build; the mapped table marks, never errors", {
  source(here::here("R/plan_market_taxonomy.R"))
  tg <- plan_market_taxonomy()
  nm <- vapply(tg, function(t) t$settings$name, character(1))
  cue_mode <- function(t) t$cue$mode
  expect_equal(cue_mode(tg[[which(nm == "mt_coverage_hl")]]), "always")
  # planted: only the coverage target has it (the others rebuild when an input changes)
  expect_true(all(vapply(tg[nm != "mt_coverage_hl"], cue_mode, character(1)) == "thorough"))
  apply_call <- tg[[which(nm == "mt_hl_markets")]]$command$expr[[1]]
  expect_identical(apply_call$on_unmapped, "mark")
})

test_that("nothing in the cost-of-beta chain reads a taxonomy target; duckplyr is never attached", {
  source(here::here("R/plan_hl_cost_of_beta.R"))
  source(here::here("R/plan_market_taxonomy.R"))
  mt_syms <- function(plan) {
    unique(unlist(lapply(plan, function(t) grep("^(mt_|qa_mt_)", .cmd_symbols(t), value = TRUE))))
  }
  expect_length(mt_syms(plan_hl_cost_of_beta()), 0L)
  # planted: a cost-of-beta target that reads a taxonomy target is found
  bad <- c(plan_hl_cost_of_beta(),
           list(targets::tar_target(hl_cob_planted, mt_apply(mt_hl_markets, mt_map_hl, mt_vocab))))
  expect_true("mt_hl_markets" %in% mt_syms(bad))
  src <- readLines(here::here("R/plan_market_taxonomy.R"))
  expect_false(any(grepl("library\\(\\s*duckplyr|require\\(\\s*duckplyr", src)))
  expect_true(any(grepl("duckplyr::read_parquet_duckdb", src, fixed = TRUE)))
})

test_that("docs/_targets.R parses and wires the plan once", {
  tf <- here::here("docs", "_targets.R")
  expect_no_error(parse(tf))
  lines <- readLines(tf)
  expect_equal(sum(grepl("^source\\(here::here\\(\"R/plan_market_taxonomy\\.R\"\\)\\)", lines)), 1L)
  expect_equal(sum(grepl("^\\s*plan_market_taxonomy\\(\\),", lines)), 1L)
})
