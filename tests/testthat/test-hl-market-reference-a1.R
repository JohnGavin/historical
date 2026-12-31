testthat::local_edition(3)
source(here::here("scripts", "fetch_hl_market_reference.R"))

# Acceptance A1 of #870 slice 2 (#1111): the weekly job now takes each market's class from
# data/market_taxonomy/map_hyperliquid.csv. On every row of the published table it replaces
# it must give the same asset_class word, the same underlying and the same class_source.
# NO network: the published table's input columns are a committed fixture written by
# data-raw/make_perp_markets_fixture.R from a pinned dataset commit (see the fixtures
# README), and every annotation request is answered by a stub.

.fx <- utils::read.csv(here::here("tests", "testthat", "fixtures", "hyperliquid",
                                  "perp_markets_inputs.csv"),
                       colClasses = "character", na.strings = "", encoding = "UTF-8")
.fx$dex[is.na(.fx$dex)] <- ""                    # the core exchange is "" (an empty cell)
.fx$is_delisted <- .fx$is_delisted == "TRUE"
.tax <- hl_read_taxonomy(here::here("data", "market_taxonomy"))

# The columns the job has before it classes a market.
.inputs <- function(fx = .fx) {
  fx[c("dex", "coin", "long_name", "category", "definition", "source_url", "is_delisted")]
}
.is_ann <- !is.na(.fx$class_source) & startsWith(.fx$class_source, MT_HL_ANNOTATION_PREFIX)
# The word each annotation-classed market was published with.
.recorded <- stats::setNames(substring(.fx$class_source[.is_ann], nchar(MT_HL_ANNOTATION_PREFIX) + 1L),
                             .fx$coin[.is_ann])
# The live markets published with no class at all (no source described them).
.no_class_live <- .fx$coin[is.na(.fx$class_source) & !.fx$is_delisted]

# #1111 slice 3: one market of the pinned table changed on purpose. mkts:BVIV was published with
# no class; the mapping now has a market row for it (volatility / index, a hand-entered row with
# its source and issue #1292 in the note), so it is classed, not asked about, and its published
# word is `volatility`. Every other row is still the published one. This fixture is re-pinned
# after the next weekly run; until then each assertion below that would differ names BVIV.
.bviv <- "mkts:BVIV"
.bviv_note <- .tax$map$source_note[.tax$map$match_field == "market_id" &
                                     .tax$map$match_value == .bviv]
# The no-class live markets the job still has to ask the exchange about.
.open_live <- setdiff(.no_class_live, .bviv)
# The fixture's classes, with BVIV's word and class_source as the mapping now gives them.
.expected_class <- function() {
  w <- .fx$asset_class
  w[.fx$coin == .bviv] <- "volatility"
  w
}
.expected_source <- function() {
  s <- .fx$class_source
  s[.fx$coin == .bviv] <- paste0(MT_HL_MAPPING_PREFIX, .bviv_note)
  s
}

# A stub post_fn: the recorded word for a market published from an annotation, `no_class_reply`
# for a live market published with no class, and an abort for any other market (it must never
# be asked about). `override` = coin -> reply, used first.
.stub <- function(no_class_reply, asked, override = list()) {
  function(body) {
    if (!identical(body$type, "perpAnnotation")) {
      cli::cli_abort("unexpected request type {.val {body$type}}", class = "test_unexpected_ask")
    }
    coin <- body$coin
    asked$coins <- c(asked$coins, coin)
    if (coin %in% names(override)) return(override[[coin]])
    if (coin %in% names(.recorded)) return(list(category = .recorded[[coin]]))
    if (coin %in% .no_class_live) return(no_class_reply)
    cli::cli_abort("asked about {.val {coin}}, which no stub answer covers",
                   class = "test_unexpected_ask")
  }
}

# The three A1 assertions for a classified table against the fixture.
.expect_a1 <- function(x) {
  t <- x$table
  expect_equal(t$coin, .fx$coin)
  # every row's word is the published one, except mkts:BVIV (slice 3: unclassified -> volatility)
  want <- .expected_class()
  differ <- which(t$asset_class != want)
  expect_identical(t$asset_class, want,
                   info = paste(sprintf("%s: published %s, new %s", t$coin[differ],
                                        want[differ], t$asset_class[differ]),
                                collapse = "; "))
  expect_identical(t$underlying, .fx$underlying)
  # class_source: the same shape on every row, and in full for page: and annotation: rows. The
  # mapping: rows are the exchange defaults (segment rows), whose source_note the slice-2
  # rewrite did not touch, so they are equal in full too (old -> new pairs are identical).
  # mkts:BVIV is the one row that gains a class_source: its market row's note.
  shape <- function(x) ifelse(is.na(x), NA_character_, sub("^([a-z]+: ).*$", "\\1", x))
  expect_identical(shape(t$class_source), shape(.expected_source()))
  expect_identical(t$class_source, .expected_source())
  # the class changes against the published table: exactly mkts:BVIV, and nothing else
  expect_identical(suppressMessages(hl_report_class_changes(t, .fx)),
                   "mkts:BVIV: unclassified -> volatility")
}

test_that("the fixture is the published table of the pinned commit: 587 rows, 14 live with no class", {
  expect_equal(nrow(.fx), 587L)
  expect_false(anyDuplicated(.fx[c("dex", "coin")]) > 0L)
  expect_length(.no_class_live, 14L)
  expect_equal(sum(.is_ann), 61L)
  expect_setequal(unique(.recorded), c("stocks", "stock", "crypto", "preipo", "rates"))
})

test_that("A1: every row's class, underlying and class_source unchanged; open markets answer null", {
  asked <- new.env()
  x <- suppressMessages(hl_classify_markets(.inputs(), .tax, .stub(NULL, asked), old = .fx))
  .expect_a1(x)
  # asked: every live market no mapping row classes, and nothing else (mkts:BVIV has a market
  # row now, so it is no longer asked about)
  live_ann <- .fx$coin[.is_ann & !.fx$is_delisted]
  expect_setequal(asked$coins, c(live_ann, .open_live))
  expect_false(.bviv %in% asked$coins)
  expect_equal(x$n_queried, length(live_ann) + length(.open_live))
  expect_length(x$failed, 0L)
  # the open markets were read and say nothing: asked, no word
  open <- x$table[x$table$coin %in% .open_live, ]
  expect_equal(unique(open$annotation_state), "asked")
  expect_true(all(is.na(open$annotation_category)))
  # mkts:BVIV: a mapping row classed it, so it was not asked
  expect_equal(x$table$annotation_state[x$table$coin == .bviv], "not_needed")
  # a delisted annotation market keeps its word from the old-shape table (first-run bridge)
  gone_ann <- .fx$coin[.is_ann & .fx$is_delisted]
  if (length(gone_ann) > 0L) {
    g <- x$table[x$table$coin %in% gone_ann, ]
    expect_equal(unique(g$annotation_state), "asked")
    expect_equal(g$annotation_category, unname(.recorded[g$coin]))
  }
  expect_true(all(x$table$annotation_state %in% MT_HL_STATE))
  expect_equal(sum(x$table$annotation_state == "not_needed"),
               sum(!is.na(.fx$class_source) & !.is_ann) + 1L)   # every page / mapping row, + BVIV
})

test_that("A1: the open markets answering an unknown word give the same table, and are named", {
  asked <- new.env()
  x <- suppressMessages(hl_classify_markets(.inputs(), .tax,
                                            .stub(list(category = "zz_not_a_word"), asked),
                                            old = .fx))
  .expect_a1(x)
  expect_setequal(names(x$unmapped), .open_live)      # BVIV has a market row: never asked
  expect_equal(unique(unname(x$unmapped)), "annotation_category: zz_not_a_word")
  open <- x$table[x$table$coin %in% .open_live, ]
  expect_equal(unique(open$annotation_category), "zz_not_a_word")     # published, not lost
  cov <- mt_coverage(x$master, .tax$vocab)
  expect_equal(cov$status, "FAIL")
  expect_setequal(sub(" \\(.*$", "", cov$unmapped), .open_live)
})

test_that("the real rule: a null reply this run for a market that had an annotation class unclassifies it", {
  live_ann <- .fx$coin[.is_ann & !.fx$is_delisted]
  victim <- live_ann[1]
  asked <- new.env()
  x <- suppressMessages(hl_classify_markets(.inputs(), .tax,
                                            .stub(NULL, asked, override = stats::setNames(list(NULL), victim)),
                                            old = .fx))
  t <- x$table
  expect_equal(t$asset_class[t$coin == victim], MT_LEGACY_UNCLASSIFIED)
  expect_true(is.na(t$class_source[t$coin == victim]))
  expect_equal(t$annotation_state[t$coin == victim], "asked")
  # every other row is unchanged
  keep <- t$coin != victim
  expect_identical(t$asset_class[keep], .expected_class()[keep])
})

test_that("planted: one changed mapping row is red against the published classes", {
  bad <- .tax
  i <- bad$map$match_field == "page_category" & bad$map$match_value == "stock"
  bad$map$asset_subclass[i] <- "index"
  x <- suppressMessages(hl_classify_markets(.inputs(), bad, .stub(NULL, new.env()), old = .fx))
  differ <- x$table$coin[x$table$asset_class != .expected_class()]
  expect_gt(length(differ), 0L)
  expect_true(all(.fx$category[match(differ, .fx$coin)] == "stock"))
})

# ── The new shape through the other weekly steps (U2, U3) ───────────

.new_shape <- function() {
  x <- suppressMessages(hl_classify_markets(.inputs(), .tax, .stub(NULL, new.env()), old = .fx))
  t <- x$table
  t$source_fetched_at <- as.POSIXct(NA, tz = "UTC")
  t$max_leverage <- 10
  t[HL_MARKETS_COLS]
}
.old_shape <- function() {
  o <- .fx[c("dex", "coin", "long_name", "category", "asset_class", "underlying", "class_source",
             "definition", "source_url", "is_delisted")]
  o$source_fetched_at <- as.POSIXct(NA, tz = "UTC")
  o$max_leverage <- 10
  o
}

test_that("hl_upsert onto an old-shape file keeps every row and adds the two columns (U3)", {
  d <- withr::local_tempdir()
  p <- file.path(d, HL_MARKETS_FILE)
  old <- .old_shape()
  old <- rbind(old, transform(old[1, ], coin = "xyz:ONLY_OLD", dex = "xyz"))
  arrow::write_parquet(old, p)
  hl_upsert(.new_shape(), p, HL_MARKETS_KEYS)
  got <- as.data.frame(arrow::read_parquet(p))
  expect_true(all(HL_MARKETS_COLS %in% names(got)))
  expect_equal(nrow(got), nrow(.fx) + 1L)
  # a row kept from the old file but gone from the API has NA state (read as not_asked)
  expect_true(is.na(got$annotation_state[got$coin == "xyz:ONLY_OLD"]))
  expect_false(anyNA(got$annotation_state[got$coin != "xyz:ONLY_OLD"]))
})

test_that("a second upsert onto a new-shape file keeps a market gone from the API, state and word", {
  d <- withr::local_tempdir()
  p <- file.path(d, HL_MARKETS_FILE)
  nw <- .new_shape()
  gone <- nw$coin[1]
  nw$annotation_state[1] <- MT_HL_STATE[["asked"]]
  nw$annotation_category[1] <- "weather"
  arrow::write_parquet(nw, p)
  hl_upsert(nw[-1, ], p, HL_MARKETS_KEYS)
  got <- as.data.frame(arrow::read_parquet(p))
  expect_equal(nrow(got), nrow(nw))
  expect_equal(got$annotation_state[got$coin == gone], MT_HL_STATE[["asked"]])
  expect_equal(got$annotation_category[got$coin == gone], "weather")
})

test_that("the history guard and the stage step accept the new shape; the gate never reads it (U2)", {
  source(here::here("scripts", "hl_history_guard.R"))
  source(here::here("scripts", "hl_day_partitions.R"))
  old_dir <- withr::local_tempdir()
  new_dir <- withr::local_tempdir()
  arrow::write_parquet(.old_shape(), file.path(old_dir, HL_MARKETS_FILE))
  arrow::write_parquet(.new_shape(), file.path(new_dir, HL_MARKETS_FILE))
  g <- hl_hist_guard_one(file.path(old_dir, HL_MARKETS_FILE), file.path(new_dir, HL_MARKETS_FILE),
                         hl_hist_spec("perp_markets"))
  expect_equal(g$verdict, "PASS")
  # unchanged (last week's table published again) also passes
  same <- hl_hist_guard_one(file.path(old_dir, HL_MARKETS_FILE), file.path(old_dir, HL_MARKETS_FILE),
                            hl_hist_spec("perp_markets"))
  expect_equal(same$verdict, "PASS")
  # planted: a lost market is still caught with the new shape
  lost <- .new_shape()[-1, ]
  arrow::write_parquet(lost, file.path(new_dir, HL_MARKETS_FILE))
  expect_equal(hl_hist_guard_one(file.path(old_dir, HL_MARKETS_FILE),
                                 file.path(new_dir, HL_MARKETS_FILE),
                                 hl_hist_spec("perp_markets"))$verdict, "FAIL")
  arrow::write_parquet(.new_shape(), file.path(new_dir, HL_MARKETS_FILE))
  stage <- withr::local_tempdir()
  suppressMessages(hl_part_stage_tables(new_dir, stage))
  staged <- arrow::read_parquet(file.path(stage, HL_MARKETS_FILE))
  expect_equal(names(staged), HL_MARKETS_COLS)
  # the quality gate reads bar tables only: it never names the market table
  gate <- readLines(here::here("scripts", "hl_quality_gate.R"), warn = FALSE)
  expect_false(any(grepl("perp_markets", gate, fixed = TRUE)))
})
