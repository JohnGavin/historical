testthat::local_edition(3)
source(here::here("R", "market_taxonomy.R"))
source(here::here("scripts", "fetch_hl_market_reference.R"))

# Since #870 slice 2 the weekly job (scripts/fetch_hl_market_reference.R) takes every class from
# the mapping file (data/market_taxonomy/map_hyperliquid.csv); its own class constants are
# deleted. These tests keep that true, with no network: the job's own output on committed
# fixtures read back through the targets' path (mt_source_hyperliquid on the published shape)
# agrees with the job's published word, and no definition or read of a deleted job constant
# remains under R/ or scripts/ (acceptance A3). This file and qa_mt_legacy_agrees go after the
# first clean weekly run of the slice-2 job (slice 3).

.dir <- here::here("data", "market_taxonomy")
.vocab <- mt_read_vocab(file.path(.dir, "vocab.csv"), file.path(.dir, "venues.csv"))
.map <- mt_read_map(file.path(.dir, "map_hyperliquid.csv"), .vocab)
.fxdir <- here::here("tests", "testthat", "fixtures", "hyperliquid")
.spec_md <- paste(readLines(file.path(.fxdir, "trade_xyz_specification_index.md"), warn = FALSE,
                            encoding = "UTF-8"), collapse = "\n")
.spec <- hl_parse_spec_index(.spec_md)
.ann <- jsonlite::read_json(file.path(.fxdir, "perp_annotations.json"), simplifyVector = FALSE)
.funds <- utils::read.csv(file.path(.fxdir, "perp_markets_funds.csv"),
                          colClasses = "character", na.strings = "")
.funds$is_delisted <- .funds$is_delisted == "TRUE"
.funds$dex <- sub(":.*$", "", .funds$coin)
.t_spec <- as.POSIXct("2026-11-22 10:00:00", tz = "UTC")

# The job's own output on fixtures: the ten parsed page rows, a core market, a builder
# exchange the mapping has a default for (hyna), every annotated market of
# perp_annotations.json, a live market no source describes and a delisted one.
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
  expect_equal(mt_legacy_agreement(m, .vocab)$status, "PASS")
  # planted: one mapping row's subclass changed is red
  bad <- .map
  bad$asset_subclass[bad$match_field == "page_category" & bad$match_value == "stock"] <- "index"
  mb <- mt_apply(src, bad, .vocab)
  expect_false(identical(mt_legacy_hl_class(mb, .vocab), .job$asset_class))
  expect_equal(mt_legacy_agreement(mb, .vocab)$status, "FAIL")
  expect_true("xyz:TSLA" %in% mt_legacy_agreement(mb, .vocab)$live_differ$venue_market_id)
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

test_that("the job's delisted and open markets: a delisted one is counted, never decisive", {
  src <- mt_source_hyperliquid(.job, .vocab)
  m <- mt_apply(src, .map, .vocab)
  expect_equal(sum(m$listing_status == "delisted"), sum(.job$is_delisted))
  # a delisted market published with a class the mapping would not give is only a count
  old <- m
  old$published_class[old$venue_market_id == "xyz:GONE"] <- "stock"
  r <- mt_legacy_agreement(old, .vocab)
  expect_equal(r$status, "PASS")
  expect_equal(r$n_delisted_differ, 1L)
  # while the same difference on a live market fails
  live <- m
  live$published_class[live$venue_market_id == "xyz:XYZ100"] <- "stock"
  expect_equal(mt_legacy_agreement(live, .vocab)$status, "FAIL")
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
