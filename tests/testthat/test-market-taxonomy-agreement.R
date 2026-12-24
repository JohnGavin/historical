testthat::local_edition(3)
source(here::here("R", "market_taxonomy.R"))
source(here::here("scripts", "fetch_hl_market_reference.R"))

# The mapping file (data/market_taxonomy/map_hyperliquid.csv) and the weekly job
# (scripts/fetch_hl_market_reference.R) both hold the Hyperliquid class rules until slice 2
# deletes the job's copy (#870, #1111). These tests keep the two homes honest, with no
# network: the job's own constants, and the job's own output on committed fixtures, are
# compared with what the mapping gives. The job script is sourced, never edited.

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
# exchange the committed class map has a default for (hyna), every annotated market of
# perp_annotations.json, a live market no source describes and a delisted one.
.job_table <- function() {
  coins <- c(.spec$coin, "BTC", "OLDCORE", "hyna:ADA", names(.ann), "xyz:XYZ100", "xyz:GONE")
  api <- data.frame(dex = ifelse(grepl(":", coins, fixed = TRUE), sub(":.*$", "", coins), ""),
                    coin = coins,
                    is_delisted = coins %in% c("OLDCORE", "xyz:GONE"),
                    max_leverage = 10, stringsAsFactors = FALSE)
  t0 <- hl_join_market_reference(api, .spec, .t_spec)$table
  cls <- hl_classify_markets(t0, hl_read_class_map())
  post <- function(body) .ann[[body$coin]]
  suppressMessages(hl_annotate_classes(cls, post)$table)
}
.job <- .job_table()

# What the mapping file and the job's constants must agree on; returns the problems found
# (character(), none, when they agree). `consts` and `class_map` are the job's.
.consts <- function() {
  list(annotation = HL_ANNOTATION_TO_CLASS, category = HL_CATEGORY_TO_CLASS,
       category_rules = names(HL_SPEC_CATEGORY_RULES), leveraged_re = HL_LEVERAGED_ETF_RE,
       classes = HL_ASSET_CLASSES, unclassified = HL_CLASS_UNCLASSIFIED,
       annotation_prefix = HL_ANNOTATION_PREFIX)
}
.job_precedence <- c("market_id", "definition_regex", "page_category", "segment",
                     "annotation_category", "market_class")

.disagreements <- function(map, vocab, consts, class_map) {
  problems <- character()
  note <- function(...) problems <<- c(problems, sprintf(...))
  word <- function(rows) {
    sub <- ifelse(nzchar(rows$asset_subclass), rows$asset_subclass, mt_word(vocab, "no_statement"))
    .mt_legacy_word(rows$asset_class, sub, vocab)
  }
  rows_of <- function(field) map[map$match_field == field, , drop = FALSE]
  by_value <- function(field, values_const, label) {
    rows <- rows_of(field)
    for (v in setdiff(names(values_const), rows$match_value)) note("%s %s has no mapping row", label, v)
    for (v in setdiff(rows$match_value, names(values_const))) note("%s %s is not in the job", label, v)
    both <- intersect(names(values_const), rows$match_value)
    w <- word(rows[match(both, rows$match_value), , drop = FALSE])
    for (i in which(is.na(w) | w != unname(values_const[both]))) {
      note("%s %s: mapping reads back as %s, the job says %s", label, both[i], w[i],
           unname(values_const[both])[i])
    }
  }
  by_value("annotation_category", consts$annotation, "annotation word")
  by_value("page_category", consts$category, "page category")
  for (v in setdiff(consts$category_rules, rows_of("page_category")$match_value)) {
    note("page category rule %s has no mapping row", v)
  }
  lev <- map[map$match_field == "definition_regex" & map$also_page_category == "etf" &
               map$asset_subclass == "leveraged_fund" & !nzchar(map$asset_class), , drop = FALSE]
  if (nrow(lev) != 1L) {
    note("expected one leverage row, found %d", nrow(lev))
  } else if (!identical(lev$match_value, consts$leveraged_re)) {
    note("the leverage regular expression differs from the job's")
  }
  # every row of the job's class map: a segment row for "*", a market row for a coin
  for (i in seq_len(nrow(class_map))) {
    r <- class_map[i, ]
    star <- identical(r$coin, "*")
    field <- if (star) "segment" else "market_id"
    value <- if (!star) r$coin else if (r$dex == "") mt_word(vocab, "hl_core_segment") else r$dex
    hit <- map[map$match_field == field & map$match_value == value, , drop = FALSE]
    if (nrow(hit) != 1L) {
      note("class map row %s/%s has no single %s row", r$dex, r$coin, field)
      next
    }
    legacy <- word(hit)
    if (is.na(legacy) || legacy != r$asset_class) {
      note("class map row %s/%s says %s, the mapping reads back as %s", r$dex, r$coin,
           r$asset_class, legacy)
    }
    if (!identical(hit$source_note, r$source)) {
      note("class map row %s/%s: the source differs", r$dex, r$coin)
    }
  }
  n_star <- sum(class_map$coin == "*")
  n_exact <- sum(class_map$coin != "*")
  if (nrow(rows_of("segment")) != n_star) note("the mapping has a segment row the class map lacks")
  if (nrow(rows_of("market_id")) != n_exact) note("the mapping has a market row the class map lacks")
  # every class word the job can publish is reachable from an allowed pair, and the
  # mapping produces no other
  reach <- unique(stats::na.omit(.mt_legacy_word(vocab$pairs$asset_class,
                                                 vocab$pairs$asset_subclass, vocab)))
  for (v in setdiff(consts$classes, reach)) note("class %s is reachable from no allowed pair", v)
  for (v in setdiff(reach, c(consts$classes, consts$unclassified))) {
    note("an allowed pair reads back as %s, which the job never publishes", v)
  }
  if (!identical(consts$unclassified, MT_LEGACY_UNCLASSIFIED)) note("the unclassified word differs")
  if (!identical(consts$annotation_prefix, MT_HL_ANNOTATION_PREFIX)) note("the annotation prefix differs")
  present <- .job_precedence[.job_precedence %in% map$match_field]
  have <- unique(map$match_field[order(map$precedence)])
  if (!identical(have, present)) {
    note("precedence order is %s, the job's is %s", paste(have, collapse = " > "),
         paste(present, collapse = " > "))
  }
  problems
}

test_that("the mapping agrees with every constant and every class-map row of the job", {
  expect_identical(.disagreements(.map, .vocab, .consts(), hl_read_class_map()), character())
  # the core segment word is the job's core exchange (an empty dex)
  expect_equal(mt_word(.vocab, "hl_core_segment"), "core")
})

test_that("planted: a sixth word, a changed regex character, a new class-map row each go red", {
  cm <- hl_read_class_map()
  k <- .consts()
  six <- k; six$annotation <- c(k$annotation, weather = "equity")
  expect_snapshot(.disagreements(.map, .vocab, six, cm))
  re <- k; re$leveraged_re <- sub("Bull", "Bul", k$leveraged_re, fixed = TRUE)
  expect_length(.disagreements(.map, .vocab, re, cm), 1L)
  extra <- rbind(cm, data.frame(dex = "io", coin = "*", asset_class = "crypto", underlying = "",
                                source = "MANUAL: no source", source_date = "2026-12-24"))
  expect_match(.disagreements(.map, .vocab, k, extra), "no single segment row", all = FALSE)
  word <- k; word$classes <- c(k$classes, "weather")
  expect_match(.disagreements(.map, .vocab, word, cm), "weather is reachable from no allowed pair")
  # a class-map row whose class differs from the mapping's
  wrong <- cm; wrong$asset_class[1] <- "fx"
  expect_match(.disagreements(.map, .vocab, k, wrong), "reads back as crypto", all = FALSE)
  # the precedence order itself
  swapped <- .map
  swapped$precedence[swapped$match_field == "segment"] <- 5L
  swapped$precedence[swapped$match_field == "annotation_category"] <- 4L
  expect_match(.disagreements(swapped, .vocab, k, cm), "precedence order", all = FALSE)
})

test_that("the job's table on fixtures: the mapping reads back as its class on every row", {
  expect_gte(nrow(.job), 20L)
  # fixture sanity: all four class_source shapes occur, and every job class word is covered
  expect_true(any(is.na(.job$class_source)))
  src <- mt_source_hyperliquid(.job, .vocab)
  m <- mt_apply(src, .map, .vocab)
  expect_equal(mt_legacy_hl_class(m, .vocab), .job$asset_class)
  expect_gte(length(unique(.job$asset_class)), 8L)
  expect_snapshot(print(table(m$asset_class, m$asset_subclass)))
  # a market no source describes was never read
  expect_equal(m$asset_class[m$venue_market_id == "xyz:XYZ100"], "not_read")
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

test_that("the funds: the mapping reads back as the job's class for every fund", {
  m <- mt_apply(mt_source_hyperliquid(.funds, .vocab), .map, .vocab)
  expect_equal(mt_legacy_hl_class(m, .vocab), .funds$asset_class)
  # the job's own function gives the same answers from the same descriptions
  expect_equal(hl_category_to_class(.funds$category, .funds$definition), .funds$asset_class)
  expect_setequal(unique(.funds$asset_class), c("other", "leveraged_etf"))
  # planted: a leverage rule that never matches turns every leveraged fund into `other`
  no_lev <- .map
  no_lev$match_value[no_lev$asset_subclass == "leveraged_fund"] <- "NEVERMATCHES"
  m2 <- mt_apply(mt_source_hyperliquid(.funds, .vocab), no_lev, .vocab)
  expect_false(identical(mt_legacy_hl_class(m2, .vocab), .funds$asset_class))
})
