#!/usr/bin/env Rscript
# Hyperliquid market reference table: long name, category, definition, source (#1084)
#
# WHAT THIS IS
#   One row per perpetual market on every Hyperliquid exchange (the API's
#   `allPerpMetas`), joined to what the exchange itself publishes about the
#   market. Only trade.xyz (dex "xyz") publishes such a page today, its
#   specification index:
#     https://docs.trade.xyz/perpetuals/specifications-and-schedules/specification-index
#   read in its Markdown form (the same URL plus ".md"). Every other exchange
#   has NO parser yet, so its long_name / category / definition / source_url are
#   NA. Nothing is typed in by hand, not even as a constant: a market the source
#   does not describe stays NA. These are PERPETUAL FUTURES, not the securities
#   they reference.
#
# Why a new table and not data/dist/metadata.parquet: metadata.parquet is keyed
# by ticker and rewritten whole by scripts/fetch_metadata.py (yfinance); it holds
# no Hyperliquid rows and has no (exchange, market) key. A second writer would
# race that script, and the same long name would live in two places.
#
# Output (under --out-dir, default data/dist; gitignored, never committed):
#   perp_markets.parquet  upsert on (dex, coin)
#     dex, coin           exchange ("" = core) and market, as in every other table
#     long_name           the security / index name read from the description
#                         (see hl_spec_long_name); NA unless the page gives one
#     category           stock | etf | fx | commodity | index, DERIVED from the
#                         description wording by the rules in HL_SPEC_CATEGORY_RULES
#                         (the page has no category column); NA when no rule fits
#     asset_class         the published class word of the market (#1111). Its ONE home is
#                         the mapping file data/market_taxonomy/map_hyperliquid.csv (#870,
#                         slice 2), read through R/market_taxonomy.R: mt_apply() turns the
#                         page category, the description wording, the exchange (segment) and
#                         the exchange's own annotation of the market (info `perpAnnotation`,
#                         asked only for live markets no mapping row classes) into our columns,
#                         and mt_legacy_hl_class() reads them back as this word. A market no
#                         source classes is "unclassified" (MT_LEGACY_UNCLASSIFIED), never
#                         guessed. No allPerpMetas / perpDexs field carries a class.
#     underlying          long_name, else the ticker (class HL_TICKER_UNDERLYING_CLASS)
#     class_source        where asset_class came from, by the mapping row that set it:
#                         "page: <url>" (page category or description wording) /
#                         "mapping: <source_note>" (an exact market or the exchange's
#                         default) / "annotation: <word>"; NA when no row set a class
#     annotation_category the exchange's annotation word, exactly as read (NA when none was
#                         read, or none was needed); a word the mapping lacks is published
#                         here, the market is unclassified and the coverage check FAILs
#     annotation_state    one of MT_HL_STATE (R/market_taxonomy.R): not_needed (a mapping row
#                         classed the market), asked (a reply was read, this run or an
#                         earlier one; the word may be NA), failed (a live market asked, no
#                         reply ever read), not_asked (delisted, never asked). Derived each
#                         run for every market the API returns. A market that leaves the API
#                         keeps its last published state and word (hl_upsert keeps old-only
#                         rows unchanged); NA occurs only for a row of a table written
#                         before this column existed (read as not_asked)
#     definition          the page's full description text, HTML entities decoded
#     source_url          the page the row came from (that page has no per-row
#                         anchor)
#     source_fetched_at   when that page was fetched (UTC); NA = no source row
#     is_delisted         from the API (`isDelisted`, absent = FALSE)
#     max_leverage        from the API (`maxLeverage`); the page's own copy is
#                         not stored (one home per value)
#   A market that drops off the page keeps its last known source columns (and the
#   older source_fetched_at shows how stale they are): delisted markets leave the
#   page, and their names must not vanish with them.
# The raw Markdown is kept append-only under --raw-dir (default
# data/raw/hyperliquid/<UTC date>/spec_trade_xyz_specification-index.md); a parse
# can be reproduced from that copy with --spec-file=PATH (source_fetched_at is then
# the file's modification time).
#
# Usage: Rscript scripts/fetch_hl_market_reference.R [--out-dir=data/dist]
#          [--raw-dir=data/raw/hyperliquid] [--spec-file=PATH] [--taxonomy-dir=PATH]
#        Rscript scripts/fetch_hl_market_reference.R --check-coverage [--out-dir=data/dist]
#          [--taxonomy-dir=PATH]
#   --taxonomy-dir is the folder of vocab.csv, venues.csv and map_hyperliquid.csv (default
#   data/market_taxonomy, found from this script's own location).
#   --check-coverage reads <out-dir>/perp_markets.parquet, maps it (mt_apply, unmapped
#   values marked) and reports mt_coverage(): exit 0 PASS (every live market has a class) |
#   1 FAIL (a live market read with no class, or with a value no mapping row covers: listed)
#   | 3 INDETERMINATE (table or taxonomy file missing or unreadable, column missing, no live
#   market, or a live market not read). A normal run only WARNS about coverage, so an
#   unclassified market never blocks the weekly publish. A failed or malformed annotation
#   reply does not fail the run either: that market keeps the annotation word of the
#   previously published table, if it had one, else it is unclassified; the number of failed
#   replies is reported. Every market whose class differs from the previously published
#   table is printed ("class changes against the previously published table: N").
#
# Exit status: 0 ok | 2 usage | 3 INDETERMINATE: a taxonomy file is missing or malformed,
#   or the API reply failed (in both cases NOTHING is written), or the page could not be
#   fetched or is malformed. On a page failure the API columns (is_delisted, max_leverage)
#   are still written and the source columns carried forward; the exit status is still 3,
#   never 0. A market on the API but not on the page is NOT an error (NA, counted); a page
#   row that is not on the API is reported.

suppressPackageStartupMessages({
  library(dplyr)
  library(arrow)
  library(cli)
  library(httr2)
})

.ref_find_fetcher <- function(name = "fetch_hyperliquid.R") {
  from_file <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  cands <- character()
  if (length(from_file) > 0L) {
    cands <- c(cands, file.path(dirname(normalizePath(sub("^--file=", "", from_file[1]),
                                                       mustWork = FALSE)),
                                name))
  }
  cands <- c(cands, file.path("scripts", name))
  if (requireNamespace("here", quietly = TRUE)) {
    cands <- c(cands, here::here("scripts", name))
  }
  hit <- cands[file.exists(cands)]
  if (length(hit) == 0L) {
    cli::cli_abort(c("x" = "Cannot locate {.file scripts/{name}}",
                     "i" = "tried: {.file {cands}}"))
  }
  hit[1]
}
source(.ref_find_fetcher())

# A path relative to the repository root (a file or a folder), found the same way: from this
# script's own location, then the working directory, then here::here(). Aborts (class
# hl_taxonomy_missing) when none exists.
.ref_find_repo_path <- function(rel) {
  from_file <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  cands <- character()
  if (length(from_file) > 0L) {
    root <- dirname(dirname(normalizePath(sub("^--file=", "", from_file[1]), mustWork = FALSE)))
    cands <- c(cands, file.path(root, rel))
  }
  cands <- c(cands, rel)
  if (requireNamespace("here", quietly = TRUE)) cands <- c(cands, here::here(rel))
  hit <- cands[file.exists(cands)]
  if (length(hit) == 0L) {
    cli::cli_abort(c("x" = "Cannot locate {.file {rel}}", "i" = "tried: {.file {cands}}"),
                   class = "hl_taxonomy_missing")
  }
  hit[1]
}
source(.ref_find_repo_path(file.path("R", "market_taxonomy.R")))

HL_SPEC_DEX <- "xyz"
HL_SPEC_PAGE_URL <- "https://docs.trade.xyz/perpetuals/specifications-and-schedules/specification-index"
HL_SPEC_MD_URL <- paste0(HL_SPEC_PAGE_URL, ".md")
HL_SPEC_RAW_STEM <- "spec_trade_xyz_specification-index"
HL_MARKETS_FILE <- "perp_markets.parquet"
HL_MARKETS_KEYS <- c("dex", "coin")
HL_SPEC_TIMEOUT_S <- 30
# Columns the page supplies; carried forward when a market leaves the page.
HL_SPEC_SOURCE_COLS <- c("long_name", "category", "definition", "source_url",
                         "source_fetched_at")

# Category rules: the FIRST matching rule wins; no match = NA. The page has no
# category column, so this is derived from the wording of the description. ETF
# before stock (an ETF description also says "1 share of"), stock before index.
HL_SPEC_CATEGORY_RULES <- c(
  etf       = "\\b(ETF|ETN)\\b|\\bThe (actively managed )?fund\\b",
  stock     = "^\\S+ references (1|one) .*\\b(share|shares|ADS|stock)\\b",
  fx        = "spot exchange rate",
  commodity = "references the USD (spot )?price of 1 ",
  index     = "\\b[Ii]ndex\\b"
)

# Asset class (#1111, #870 slice 2): the class of every market comes from the mapping file
# data/market_taxonomy/map_hyperliquid.csv, read through R/market_taxonomy.R (the one home of
# the class rules, the class words and the annotation states). This script holds none.
HL_TAXONOMY_DIR <- file.path("data", "market_taxonomy")
HL_TAXONOMY_FILES <- c(vocab = "vocab.csv", venues = "venues.csv", map = "map_hyperliquid.csv")
# The class whose markets' underlying is their ticker when the page gives no long name
# (checked against the vocabulary by hl_read_taxonomy).
HL_TICKER_UNDERLYING_CLASS <- "crypto"
# The published columns, in order.
HL_MARKETS_COLS <- c("dex", "coin", "long_name", "category", "asset_class", "underlying",
                     "class_source", "annotation_category", "annotation_state", "definition",
                     "source_url", "source_fetched_at", "is_delisted", "max_leverage")
HL_COVERAGE_EXIT <- c(PASS = 0L, FAIL = 1L, INDETERMINATE = 3L)

hl_spec_malformed <- function(why) {
  cli::cli_abort(c("x" = "The specification page is not in the expected form",
                   "i" = why),
                 class = "hl_spec_malformed")
}

# ── Pure parsers (no network) ───────────────────────────────────────

# Decode numeric (&#38; &#x20;) and the common named HTML entities. &amp; is
# decoded LAST so "&amp;#38;" is not decoded twice.
hl_html_decode <- function(x) {
  for (i in seq_along(x)) {
    s <- x[i]
    if (is.na(s)) next
    ents <- unique(unlist(regmatches(s, gregexpr("&#[xX]?[0-9A-Fa-f]+;", s))))
    for (e in ents) {
      code <- if (grepl("^&#[xX]", e)) {
        strtoi(sub("^&#[xX]([0-9A-Fa-f]+);$", "\\1", e), 16L)
      } else {
        strtoi(sub("^&#([0-9]+);$", "\\1", e), 10L)
      }
      if (is.na(code) || code < 1L) hl_spec_malformed(sprintf("bad HTML entity %s", e))
      s <- gsub(e, intToUtf8(code), s, fixed = TRUE)
    }
    for (pair in list(c("&lt;", "<"), c("&gt;", ">"), c("&quot;", "\""),
                      c("&apos;", "'"), c("&nbsp;", " "), c("&amp;", "&"))) {
      s <- gsub(pair[1], pair[2], s, fixed = TRUE)
    }
    x[i] <- s
  }
  x
}

# HTML fragment -> plain text: <br> becomes a space, other tags are dropped,
# entities decoded, whitespace squeezed.
hl_html_text <- function(x) {
  x <- gsub("<br\\s*/?>", " ", x, perl = TRUE)
  x <- gsub("<[^>]*>", "", x, perl = TRUE)
  x <- hl_html_decode(x)
  trimws(gsub("[[:space:]]+", " ", x))
}

# Security-style descriptions only: "<NAME> references 1 share of the <LONG NAME>
# (<EXCHANGE>: <SYMBOL>), quoted in USD ...". The long name is the text after the
# quantity phrase up to and including the first "(EXCHANGE: SYMBOL)" group, the
# form the issue shows ("Direxion Daily Semiconductor Bull 3X Shares (NYSE Arca:
# SOXL)"). Anything that does not fit (indices, commodities, FX) is NA: the
# description is still stored whole in `definition`.
hl_spec_long_name <- function(description) {
  re <- paste0("^\\S+ references (?:1|one) ",
               "(?:(?:[A-Za-z]+ ){0,2}(?:[A-Z]-)?share of )?(?:the )?",
               "(.+?\\([^():]+: [^()]+\\))")
  m <- regexec(re, description, perl = TRUE)
  hit <- regmatches(description, m)
  vapply(hit, function(h) if (length(h) == 2L) h[2] else NA_character_, character(1))
}

hl_spec_category <- function(description) {
  vapply(description, function(d) {
    if (is.na(d)) return(NA_character_)
    for (nm in names(HL_SPEC_CATEGORY_RULES)) {
      if (grepl(HL_SPEC_CATEGORY_RULES[[nm]], d, perl = TRUE)) return(nm)
    }
    NA_character_
  }, character(1), USE.NAMES = FALSE)
}

# One `perpAnnotation` reply -> its category word, or NA when the exchange has no
# annotation for the market (a JSON `null`). Reading null as "none" is safe ONLY because
# the coin asked about came from the venue's own market list. Only `category` is
# required (`displayName`, `description`, `keywords` are optional and not read). Any
# other shape aborts (class hl_annotation_malformed): malformed is not "none".
hl_parse_perp_annotation <- function(reply) {
  if (is.null(reply)) return(NA_character_)
  word <- if (is.list(reply)) reply[["category"]] else NULL
  if (!is.character(word) || length(word) != 1L || is.na(word) || !nzchar(trimws(word))) {
    cli::cli_abort(c("x" = "The annotation reply is not in the expected form",
                     "i" = "it needs one non-empty string {.field category}"),
                   class = "hl_annotation_malformed")
  }
  word
}

# Specification-index Markdown (an HTML table with one <tr data-market-coin="...">
# per market) -> one row per market: dex, coin, long_name, category, definition,
# source_url. Aborts (class hl_spec_malformed) when the header lacks the
# Instrument / Description columns, when there is no market row at all (never a
# silent zero-row result), when a row has a different number of cells than the
# header, when a coin is not on `dex`, or when a coin appears twice. An empty
# description cell is NA, not an error.
hl_parse_spec_index <- function(md, dex = HL_SPEC_DEX, source_url = HL_SPEC_PAGE_URL) {
  if (!is.character(md) || length(md) != 1L || is.na(md) || !nzchar(trimws(md))) {
    hl_spec_malformed("the page text is empty")
  }
  th <- regmatches(md, gregexpr("(?s)<th[^>]*>(.*?)</th>", md, perl = TRUE))[[1]]
  header <- hl_html_text(th)
  need <- c("Instrument", "Description")
  if (!all(need %in% header)) {
    hl_spec_malformed(sprintf("table header lacks column(s): %s",
                              paste(setdiff(need, header), collapse = ", ")))
  }
  trs <- regmatches(md, gregexpr(
    "(?s)<tr\\s+data-market-coin=\"[^\"]+\"\\s*>.*?</tr>", md, perl = TRUE))[[1]]
  if (length(trs) == 0L) {
    hl_spec_malformed("no market rows (<tr data-market-coin=...>) found")
  }
  one <- function(tr) {
    coin <- sub("(?s)^<tr\\s+data-market-coin=\"([^\"]+)\".*$", "\\1", tr, perl = TRUE)
    tds <- regmatches(tr, gregexpr("(?s)<td[^>]*>(.*?)</td>", tr, perl = TRUE))[[1]]
    if (length(tds) != length(header)) {
      hl_spec_malformed(sprintf("row %s has %d cells, the header has %d",
                                coin, length(tds), length(header)))
    }
    if (!startsWith(coin, paste0(dex, ":"))) {
      hl_spec_malformed(sprintf("row %s is not a market of exchange %s", coin, dex))
    }
    txt <- hl_html_text(tds)
    def <- txt[header == "Description"]
    data.frame(dex = dex, coin = coin,
               definition = if (nzchar(def)) def else NA_character_,
               stringsAsFactors = FALSE)
  }
  out <- bind_rows(lapply(trs, one))
  if (anyDuplicated(out$coin) > 0L) {
    hl_spec_malformed(sprintf("market(s) listed twice: %s",
                              paste(unique(out$coin[duplicated(out$coin)]), collapse = ", ")))
  }
  out$long_name <- hl_spec_long_name(out$definition)
  out$category <- hl_spec_category(out$definition)
  out$source_url <- source_url
  out[c("dex", "coin", "long_name", "category", "definition", "source_url")]
}

# allPerpMetas -> dex, coin, is_delisted, max_leverage for every perp market of
# every exchange. `isDelisted` is absent on live markets (= FALSE). Wallet,
# deployer and fee fields are not read.
hl_parse_perp_ref_universe <- function(apm) {
  if (!is.list(apm) || length(apm) == 0L) {
    cli::cli_abort("allPerpMetas payload is empty or not a list", class = "hl_empty_markets")
  }
  rows <- lapply(apm, function(m) {
    u <- m$universe
    if (is.null(u) || length(u) == 0L) {
      cli::cli_abort("allPerpMetas holds an exchange with an empty universe",
                     class = "hl_empty_markets")
    }
    hl_require_fields(u, c("name", "maxLeverage"), "universe")
    data.frame(
      coin = vapply(u, function(r) as.character(r$name), character(1)),
      is_delisted = vapply(u, function(r) isTRUE(r$isDelisted), logical(1)),
      max_leverage = hl_num(lapply(u, `[[`, "maxLeverage"), "maxLeverage"),
      stringsAsFactors = FALSE
    )
  })
  df <- bind_rows(rows)
  cls <- hl_classify_coin(df$coin)
  if (!all(cls %in% c("main_perp", "builder_perp"))) {
    cli::cli_abort("allPerpMetas holds a non-perp market form", class = "hl_unknown_market_class")
  }
  if (anyDuplicated(df$coin) > 0L) {
    cli::cli_abort("allPerpMetas lists a market twice", class = "hl_duplicate_keys")
  }
  df$dex <- ifelse(cls == "builder_perp", sub(":.*$", "", df$coin), "")
  df[c("dex", "coin", "is_delisted", "max_leverage")]
}

# API universe LEFT JOIN page rows on (dex, coin): a market the page does not
# describe gets NA source columns; a page row that is not on the API is returned
# in `spec_not_on_api` (reported, not dropped silently). `spec = NULL` means no
# page was read: every source column is NA.
hl_join_market_reference <- function(api, spec = NULL, source_fetched_at = NA) {
  src_at <- as.POSIXct(source_fetched_at, tz = "UTC")
  if (is.null(spec)) {
    spec <- data.frame(dex = character(), coin = character(), long_name = character(),
                       category = character(), definition = character(),
                       source_url = character(), stringsAsFactors = FALSE)
  }
  tbl <- api |>
    left_join(spec, by = c("dex", "coin")) |>
    mutate(source_fetched_at = if_else(is.na(definition) & is.na(long_name) &
                                         is.na(source_url),
                                       as.POSIXct(NA, tz = "UTC"), src_at)) |>
    select(dex, coin, long_name, category, definition, source_url,
           source_fetched_at, is_delisted, max_leverage)
  list(table = as.data.frame(tbl),
       spec_not_on_api = setdiff(spec$coin, api$coin))
}

# A market with no source row this run keeps the source columns of its previous
# row (when that had a source), so a market that leaves the page does not lose
# its name. `old` = the previous table or NULL.
hl_carry_forward_source <- function(new, old) {
  if (is.null(old) || nrow(old) == 0L) return(new)
  key <- function(d) paste(d$dex, d$coin, sep = "\r")
  i <- which(is.na(new$source_fetched_at))
  j <- match(key(new)[i], key(old))
  has <- !is.na(j) & !is.na(old$source_fetched_at[j])
  for (col in HL_SPEC_SOURCE_COLS) {
    new[[col]][i[has]] <- old[[col]][j[has]]
  }
  new
}

# ── Asset class (#1111): from the mapping file (#870, slice 2) ──────

hl_taxonomy_missing <- function(why) {
  cli::cli_abort(c("x" = "The market taxonomy files cannot be used", "i" = "{why}"),
                 class = "hl_taxonomy_missing")
}

# data/market_taxonomy/ -> list(vocab, map, dir): the vocabulary and the Hyperliquid mapping,
# read and validated by R/market_taxonomy.R. A missing folder aborts (class
# hl_taxonomy_missing); a missing file aborts (class mt_file_missing); a malformed one aborts
# with the reader's class (mt_vocab_malformed, mt_map_malformed). The job reads them before
# anything else, so on any of these it writes nothing.
hl_read_taxonomy <- function(dir = .ref_find_repo_path(HL_TAXONOMY_DIR)) {
  if (!is.character(dir) || length(dir) != 1L || is.na(dir) || !dir.exists(dir)) {
    hl_taxonomy_missing(sprintf("no taxonomy folder at %s", paste(dir, collapse = " ")))
  }
  vocab <- mt_read_vocab(file.path(dir, HL_TAXONOMY_FILES[["vocab"]]),
                         file.path(dir, HL_TAXONOMY_FILES[["venues"]]))
  map <- mt_read_map(file.path(dir, HL_TAXONOMY_FILES[["map"]]), vocab)
  if (!HL_TICKER_UNDERLYING_CLASS %in% mt_allowed(vocab, "asset_class")) {
    hl_taxonomy_missing(sprintf("the vocabulary has no asset class %s (HL_TICKER_UNDERLYING_CLASS)",
                                HL_TICKER_UNDERLYING_CLASS))
  }
  list(vocab = vocab, map = map, dir = dir)
}

# One pass of the mapping over the market table; words / states NULL = none yet (pass 1).
# Never aborts for one market: an unmapped value is marked (mt_apply on_unmapped = "mark").
hl_map_markets <- function(tbl, taxonomy, words = NULL, states = NULL) {
  mt_apply(mt_source_hyperliquid_job(tbl, words, states, taxonomy$vocab), taxonomy$map,
           taxonomy$vocab, on_unmapped = "mark")
}

# The previously published annotation record of each market of `tbl`: list(word, asked).
# `old` NULL = none. A table published before slice 2 has no annotation columns: its
# "annotation: <word>" class_source is read instead, per row (mt_hl_annotation_record).
hl_previous_annotation <- function(tbl, old) {
  n <- nrow(tbl)
  if (is.null(old) || nrow(old) == 0L) {
    return(list(word = rep(NA_character_, n), asked = rep(FALSE, n)))
  }
  key <- function(d) paste(d$dex, d$coin, sep = "\r")
  rec <- mt_hl_annotation_record(old)
  j <- match(key(tbl), key(old))
  st <- rec$state[j]
  list(word = rec$word[j], asked = !is.na(st) & st == MT_HL_STATE[["asked"]])
}

# Adds asset_class, underlying, class_source, annotation_category and annotation_state to the
# market table. The class comes from data/market_taxonomy/map_hyperliquid.csv ONLY:
#   pass 1  the mapping without annotations; a market a row classes is `not_needed`.
#   asking  every LIVE market no row classed is asked about (info `perpAnnotation`, one
#           request each through `post_fn`, so pacing and raw saving apply).
#   state   per market, first match: a row classed it (not_needed); a reply was read this
#           run (asked, with its word, which may be NA); the previous table says asked
#           (asked, with the previous word: a failed reply or a delisted market keeps it);
#           live (failed); else not_asked.
#   pass 2  the mapping with those words; a market whose word, page category or market class
#           has no row is marked and gets no class.
# asset_class is the published word, mt_legacy_hl_class(on_missing = "unclassified"):
# MT_LEGACY_UNCLASSIFIED for a market with no class. class_source by the row that set the
# class (mt_hl_class_source). underlying: the page's long name, else the ticker of a market of
# class HL_TICKER_UNDERLYING_CLASS, else NA.
# Returns list(table, master (the mapped table), n_queried, failed (coins whose reply failed),
# unmapped (named: coin -> what had no mapping row)).
hl_classify_markets <- function(tbl, taxonomy, post_fn, old = NULL) {
  n <- nrow(tbl)
  pass1 <- hl_map_markets(tbl, taxonomy)
  decided <- !is.na(pass1$mapped_by)
  prev <- hl_previous_annotation(tbl, old)
  words <- rep(NA_character_, n)
  read_now <- rep(FALSE, n)
  failed <- character()
  ask <- which(!decided & !tbl$is_delisted)
  for (i in ask) {
    coin <- tbl$coin[i]
    word <- tryCatch(
      hl_parse_perp_annotation(post_fn(list(type = "perpAnnotation", coin = coin))),
      error = function(e) e)
    if (inherits(word, "error")) {
      message("annotation reply failed for ", coin, ": ", conditionMessage(word))
      failed <- c(failed, coin)
      next
    }
    words[i] <- word
    read_now[i] <- TRUE
  }
  states <- rep(NA_character_, n)
  states[decided] <- MT_HL_STATE[["not_needed"]]
  states[!decided & read_now] <- MT_HL_STATE[["asked"]]
  carried <- !decided & !read_now & prev$asked
  states[carried] <- MT_HL_STATE[["asked"]]
  words[carried] <- prev$word[carried]
  rest <- is.na(states)
  states[rest & !tbl$is_delisted] <- MT_HL_STATE[["failed"]]
  states[rest & tbl$is_delisted] <- MT_HL_STATE[["not_asked"]]
  master <- hl_map_markets(tbl, taxonomy, words, states)
  unmapped <- stats::setNames(master$unmapped_value[master$unmapped], tbl$coin[master$unmapped])
  for (k in seq_along(unmapped)) {
    message("no mapping row for ", names(unmapped)[k], " (", unmapped[[k]], "): left ",
            MT_LEGACY_UNCLASSIFIED)
  }
  und <- tbl$long_name
  tick <- is.na(und) & master$asset_class == HL_TICKER_UNDERLYING_CLASS
  und[tick] <- sub("^[^:]*:", "", tbl$coin[tick])
  tbl$asset_class <- mt_legacy_hl_class(master, taxonomy$vocab, on_missing = "unclassified")
  tbl$underlying <- und
  tbl$class_source <- mt_hl_class_source(master, tbl$source_url)
  tbl$annotation_category <- words
  tbl$annotation_state <- states
  list(table = tbl[intersect(HL_MARKETS_COLS, names(tbl))], master = master,
       n_queried = length(ask), failed = failed, unmapped = unmapped)
}

# Prints every market whose class differs from the previously published table and
# returns those lines. A market that is new to the table is not a change.
hl_report_class_changes <- function(tbl, old) {
  if (is.null(old) || is.null(old$asset_class)) {
    message("class changes: not compared (no previously published class)")
    return(character())
  }
  key <- function(d) paste(d$dex, d$coin, sep = "\r")
  was <- as.character(old$asset_class)[match(key(tbl), key(old))]
  i <- which(!is.na(was) & was != tbl$asset_class)
  lines <- sprintf("%s: %s -> %s", tbl$coin[i], was[i], tbl$asset_class[i])
  message(sprintf("class changes against the previously published table: %d", length(lines)))
  for (l in lines) message("  ", l)
  lines
}

# Coverage check of <out_dir>/perp_markets.parquet: mt_coverage() of the table mapped with
# on_unmapped = "mark". Prints the verdict; returns the exit status 0 PASS (every live market
# has a class) | 1 FAIL (a live market was read with no class, or has a value no mapping row
# covers: listed) | 3 INDETERMINATE (the table or a taxonomy file is missing or unreadable, a
# column is missing, there is no live market, or a live market was not read). Every error
# inside is 3, never R's own exit 1.
hl_coverage_check_main <- function(out_dir = "data/dist", taxonomy_dir = NULL) {
  path <- file.path(out_dir, HL_MARKETS_FILE)
  r <- tryCatch({
    tax <- if (is.null(taxonomy_dir)) hl_read_taxonomy() else hl_read_taxonomy(taxonomy_dir)
    if (!file.exists(path)) {
      list(status = "INDETERMINATE", reason = "the market table is missing")
    } else {
      tbl <- as.data.frame(arrow::read_parquet(path))
      m <- mt_apply(mt_source_hyperliquid(tbl, tax$vocab), tax$map, tax$vocab,
                    on_unmapped = "mark")
      mt_coverage(m, tax$vocab)
    }
  }, error = function(e) list(status = "INDETERMINATE", reason = conditionMessage(e)))
  if (identical(r$status, "PASS")) {
    message(sprintf("PASS: all %d live markets have an asset class", r$n_live))
  } else if (identical(r$status, "FAIL")) {
    message(sprintf("FAIL: %s: %s", r$reason,
                    paste(c(r$unspecified_class, r$unmapped), collapse = " ")))
  } else {
    message("INDETERMINATE: ", r$reason, " (", path, ")")
    if (length(r$not_read) > 0L) message("  not read: ", paste(r$not_read, collapse = " "))
  }
  HL_COVERAGE_EXIT[[if (r$status %in% names(HL_COVERAGE_EXIT)) r$status else "INDETERMINATE"]]
}

# ── Network ─────────────────────────────────────────────────────────

# Fetch the Markdown page; keep the exact bytes under raw_dir (append-only).
# Returns list(text, fetched_at, path). HTTP errors and empty bodies abort as
# hl_source_unavailable.
hl_fetch_spec_page <- function(url = HL_SPEC_MD_URL, raw_dir = "data/raw/hyperliquid",
                               timeout = HL_SPEC_TIMEOUT_S) {
  resp <- tryCatch(
    httr2::request(url) |>
      httr2::req_timeout(timeout) |>
      httr2::req_retry(max_tries = 3,
                       is_transient = function(r) httr2::resp_status(r) %in%
                         c(500L, 502L, 503L, 504L),
                       backoff = ~ 2^.x) |>
      httr2::req_error(is_error = function(r) FALSE) |>
      httr2::req_perform(),
    error = function(e) hl_unavailable(conditionMessage(e))
  )
  status <- httr2::resp_status(resp)
  if (status >= 400L) hl_unavailable(sprintf("HTTP %d from %s", status, url))
  text <- httr2::resp_body_string(resp)
  fetched_at <- Sys.time()
  if (!nzchar(trimws(text))) hl_unavailable("the page body is empty")
  path <- hl_save_raw(NULL, text, raw_dir, now = fetched_at,
                      stem = HL_SPEC_RAW_STEM, ext = "md")
  list(text = text, fetched_at = fetched_at, path = path)
}

# A saved copy instead of the network (reproducing a parse). The fetch time is
# the file's modification time.
hl_read_spec_file <- function(path) {
  if (!file.exists(path)) {
    cli::cli_abort(c("x" = "Spec file not found", "i" = "{.file {path}}"),
                   class = "hl_bad_arg")
  }
  list(text = paste(readLines(path, warn = FALSE, encoding = "UTF-8"), collapse = "\n"),
       fetched_at = file.mtime(path), path = path)
}

# ── Orchestration ───────────────────────────────────────────────────
# `post_fn(body)` and `spec_fn()` are injectable; `taxonomy` is hl_read_taxonomy()'s list,
# read FIRST, so a missing or malformed taxonomy file writes nothing. Returns list(status,
# reason, n_markets, by_dex, n_unclassified, n_named, n_described, spec_not_on_api,
# annotation_failed, annotation_unmapped, class_changes, coverage).
hl_market_reference_run <- function(post_fn, spec_fn, out_dir = "data/dist",
                                    taxonomy = hl_read_taxonomy()) {
  force(taxonomy)
  indeterminate <- function(why, ...) {
    cli::cli_alert_danger("INDETERMINATE: {why}")
    list(status = 3L, reason = why, ...)
  }
  api <- tryCatch(hl_parse_perp_ref_universe(post_fn(list(type = "allPerpMetas"))),
                  error = function(e) e)
  if (inherits(api, "error")) {
    return(indeterminate(paste("allPerpMetas:", conditionMessage(api)), n_markets = 0L))
  }
  spec <- tryCatch({
    s <- spec_fn()
    list(rows = hl_parse_spec_index(s$text), fetched_at = s$fetched_at)
  }, error = function(e) e)
  spec_ok <- !inherits(spec, "error")
  joined <- hl_join_market_reference(api, if (spec_ok) spec$rows else NULL,
                                     if (spec_ok) spec$fetched_at else NA)
  path <- file.path(out_dir, HL_MARKETS_FILE)
  old <- if (file.exists(path)) as.data.frame(arrow::read_parquet(path)) else NULL
  cls <- hl_classify_markets(hl_carry_forward_source(joined$table, old), taxonomy, post_fn, old)
  tbl <- cls$table
  changes <- hl_report_class_changes(tbl, old)
  if (length(cls$failed) > 0L) {
    cli::cli_alert_warning("{length(cls$failed)} of {cls$n_queried} annotation repl{?y/ies} failed (not an error here)")
  }
  hl_upsert(tbl, path, HL_MARKETS_KEYS)
  cover <- mt_coverage(cls$master, taxonomy$vocab)
  if (!identical(cover$status, "PASS")) {
    ids <- c(cover$unspecified_class, cover$not_read, cover$unmapped)
    cli::cli_alert_warning("market coverage is {cover$status} (not an error here; the coverage check reports it): {cover$reason}: {.val {ids}}")
  }

  live_unclassified <- tbl$asset_class == MT_LEGACY_UNCLASSIFIED & !tbl$is_delisted
  by_dex <- tbl |>
    group_by(dex) |>
    summarise(n_markets = dplyr::n(), n_described = sum(!is.na(definition)),
              n_long_name = sum(!is.na(long_name)),
              n_delisted = sum(is_delisted),
              n_unclassified = sum(asset_class == MT_LEGACY_UNCLASSIFIED & !is_delisted),
              .groups = "drop") |>
    as.data.frame()
  if (length(joined$spec_not_on_api) > 0L) {
    cli::cli_alert_warning("{length(joined$spec_not_on_api)} page market{?s} not on the API: {.val {joined$spec_not_on_api}}")
  }
  res <- list(status = 0L, reason = "", n_markets = nrow(tbl), by_dex = by_dex,
              n_unclassified = sum(live_unclassified),
              n_named = sum(!is.na(tbl$long_name)),
              n_described = sum(!is.na(tbl$definition)),
              spec_not_on_api = joined$spec_not_on_api,
              annotation_failed = cls$failed, annotation_unmapped = cls$unmapped,
              class_changes = changes, coverage = cover$status)
  if (!spec_ok) {
    return(c(indeterminate(paste("specification page:", conditionMessage(spec))),
             res[setdiff(names(res), c("status", "reason"))]))
  }
  cli::cli_alert_success("{nrow(tbl)} market{?s}, {res$n_described} with a definition, {res$n_named} with a long name")
  res
}

.fetch_hl_market_reference_main <- function(args = commandArgs(trailingOnly = TRUE),
                                            post_fn = NULL, spec_fn = NULL) {
  known <- c("out-dir", "raw-dir", "spec-file", "taxonomy-dir")
  bad <- args[!grepl(paste0("^--(", paste(known, collapse = "|"), ")=.+$"), args) &
                args != "--check-coverage"]
  if (length(bad) > 0L) {
    message("usage: fetch_hl_market_reference.R [--out-dir=D] [--raw-dir=D] [--spec-file=PATH]",
            " [--taxonomy-dir=D]\n",
            "       fetch_hl_market_reference.R --check-coverage [--out-dir=D] [--taxonomy-dir=D]\n",
            "unknown or malformed argument(s): ", paste(bad, collapse = " "))
    return(2L)
  }
  opt <- function(name, default) {
    hit <- grep(paste0("^--", name, "="), args, value = TRUE)
    if (length(hit) == 0L) default else sub(paste0("^--", name, "="), "", hit[1])
  }
  tax_dir <- opt("taxonomy-dir", NA_character_)
  if ("--check-coverage" %in% args) {
    return(hl_coverage_check_main(opt("out-dir", "data/dist"),
                                  if (is.na(tax_dir)) NULL else tax_dir))
  }
  raw_dir <- opt("raw-dir", "data/raw/hyperliquid")
  if (is.null(post_fn)) post_fn <- hl_make_post(raw_dir)
  if (is.null(spec_fn)) {
    sf <- opt("spec-file", NA_character_)
    spec_fn <- if (is.na(sf)) function() hl_fetch_spec_page(raw_dir = raw_dir) else
      function() hl_read_spec_file(sf)
  }
  res <- tryCatch(
    hl_market_reference_run(post_fn, spec_fn, out_dir = opt("out-dir", "data/dist"),
                            taxonomy = if (is.na(tax_dir)) hl_read_taxonomy()
                            else hl_read_taxonomy(tax_dir)),
    error = function(e) {
      message("INDETERMINATE: ", conditionMessage(e))
      list(status = 3L)
    })
  if (!is.null(res$by_dex)) {
    message(paste(utils::capture.output(print(res$by_dex, row.names = FALSE)), collapse = "\n"))
  }
  res$status
}

if (sys.nframe() == 0L) {
  quit(save = "no", status = .fetch_hl_market_reference_main())
}
