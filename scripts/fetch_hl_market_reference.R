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
#     asset_class         the ONE home of a market's class (#1111): one of HL_ASSET_CLASSES
#                         (defined, with their meanings, below), or "unclassified" (no
#                         source describes it; never guessed). From
#                         scripts/hl_asset_class_map.csv (an exact row, a source per row) >
#                         the page-derived `category` > that file's "*" row for the
#                         exchange > the exchange's own annotation of the market (info
#                         `perpAnnotation`, asked only for live markets still unclassified;
#                         HL_ANNOTATION_TO_CLASS). No allPerpMetas / perpDexs field carries
#                         a class.
#     underlying          the mapping's value, else long_name, else the ticker (crypto)
#     class_source        where asset_class came from ("page: <url>" / "mapping: <source>" /
#                         "annotation: <category word>")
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
#          [--raw-dir=data/raw/hyperliquid] [--spec-file=PATH] [--class-map=PATH]
#        Rscript scripts/fetch_hl_market_reference.R --check-coverage [--out-dir=data/dist]
#   --check-coverage reads <out-dir>/perp_markets.parquet and exits 0 PASS (every live
#   market has a class) | 1 FAIL (lists the unclassified) | 3 INDETERMINATE (table
#   unreadable, column missing, no live market). A normal run only WARNS about
#   unclassified markets, so an unclassified market never blocks the weekly publish.
#   A failed or malformed annotation reply does not fail the run either: that market
#   keeps the annotation class of the previously published table, if it had one, else it
#   is unclassified; the number of failed replies is reported. Every market whose class
#   differs from the previously published table is printed.
#
# Exit status: 0 ok | 2 usage | 3 INDETERMINATE (the API reply failed, or the page
#   could not be fetched or is malformed). On a page failure the API columns
#   (is_delisted, max_leverage) are still written and the source columns carried
#   forward; the exit status is still 3, never 0. A market on the API but not on
#   the page is NOT an error (NA, counted); a page row that is not on the API is
#   reported.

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

# Asset classes (#1111): the one home of the class list. "unclassified" is not a
# class a source can give; it marks a market no source describes (counted by the
# coverage check, never guessed).
# Two need a definition:
#   equity  the deployer's equities bucket (annotation "stocks" / "stock"); single stocks,
#           funds and leveraged funds are NOT separated. Never read it as `stock`.
#   crypto  a crypto perpetual; from an annotation it includes crypto indices (para:BTCD).
HL_ASSET_CLASSES <- c("crypto", "equity_index", "stock", "equity", "commodity", "fx", "rates",
                      "leveraged_etf", "pre_ipo", "other")
HL_CLASS_UNCLASSIFIED <- "unclassified"
HL_CLASS_MAP_FILE <- "hl_asset_class_map.csv"
HL_CLASS_MAP_COLS <- c("dex", "coin", "asset_class", "underlying", "source", "source_date")
# Page category (HL_SPEC_CATEGORY_RULES) -> asset_class. An ETF is a leveraged_etf
# only when its description says so (HL_LEVERAGED_ETF_RE), else "other".
HL_CATEGORY_TO_CLASS <- c(stock = "stock", index = "equity_index", fx = "fx",
                          commodity = "commodity", etf = "other")
HL_LEVERAGED_ETF_RE <- "\\b[1-9][xX]\\b|\\b(Bull|Bear|Leveraged|Ultra)\\b"
# Annotation `category` (info `perpAnnotation`, written by the market's deployer) ->
# asset_class. ONE home. A word that is not here leaves the market unclassified.
HL_ANNOTATION_TO_CLASS <- c(stocks = "equity", stock = "equity", crypto = "crypto",
                            preipo = "pre_ipo", rates = "rates")
HL_ANNOTATION_PREFIX <- "annotation: "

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

# ── Asset class (#1111) ─────────────────────────────────────────────

hl_class_map_malformed <- function(why) {
  cli::cli_abort(c("x" = "The asset-class mapping file is not valid", "i" = why),
                 class = "hl_class_map_malformed")
}

# Committed mapping CSV -> data.frame(dex, coin, asset_class, underlying, source,
# source_date). Aborts (class hl_class_map_malformed) on a wrong column set, an
# unknown class, an empty source, or a (dex, coin) listed twice.
hl_read_class_map <- function(path = .ref_find_fetcher(HL_CLASS_MAP_FILE)) {
  if (!file.exists(path)) {
    cli::cli_abort(c("x" = "Asset-class mapping file not found", "i" = "{.file {path}}"),
                   class = "hl_bad_arg")
  }
  m <- utils::read.csv(path, comment.char = "#", colClasses = "character",
                       na.strings = character(), stringsAsFactors = FALSE)
  if (!identical(names(m), HL_CLASS_MAP_COLS)) {
    hl_class_map_malformed(sprintf("columns must be %s", paste(HL_CLASS_MAP_COLS, collapse = ", ")))
  }
  bad <- setdiff(m$asset_class, HL_ASSET_CLASSES)
  if (length(bad) > 0L) {
    hl_class_map_malformed(sprintf("unknown asset_class: %s", paste(bad, collapse = ", ")))
  }
  if (any(!nzchar(trimws(m$source))) || any(!nzchar(m$coin))) {
    hl_class_map_malformed("every row needs a coin (or *) and a source")
  }
  if (anyDuplicated(m[c("dex", "coin")]) > 0L) {
    hl_class_map_malformed("a (dex, coin) is listed twice")
  }
  m
}

# Page category (+ description) -> asset_class; NA when there is no category.
hl_category_to_class <- function(category, definition) {
  out <- unname(HL_CATEGORY_TO_CLASS[category])
  lev <- !is.na(category) & category == "etf" & !is.na(definition) &
    grepl(HL_LEVERAGED_ETF_RE, definition, perl = TRUE)
  out[lev] <- "leveraged_etf"
  out
}

# Adds asset_class, underlying, class_source to the market table. ONE home for the
# class of a market. Order: an exact (dex, coin) row of the mapping, else the class
# derived from the exchange's own page (category), else the mapping's "*" row for
# the exchange, else "unclassified". underlying: the mapping's value, else the page's
# long_name, else (crypto only) the ticker after the "dex:" prefix, else NA.
hl_classify_markets <- function(tbl, map) {
  n <- nrow(tbl)
  cls <- rep(NA_character_, n)
  und <- rep(NA_character_, n)
  src <- rep(NA_character_, n)
  exact <- match(paste(tbl$dex, tbl$coin, sep = "\r"), paste(map$dex, map$coin, sep = "\r"))
  star_rows <- which(map$coin == "*")
  star_row <- star_rows[match(tbl$dex, map$dex[star_rows])]
  page <- hl_category_to_class(tbl$category, tbl$definition)
  use_map <- function(i, k) {
    r <- map[k, ]
    cls[i] <<- r$asset_class
    src[i] <<- paste0("mapping: ", r$source)
    if (nzchar(r$underlying)) und[i] <<- r$underlying
  }
  for (i in seq_len(n)) {
    if (!is.na(exact[i])) {
      use_map(i, exact[i])
    } else if (!is.na(page[i])) {
      cls[i] <- page[i]
      src[i] <- paste0("page: ", tbl$source_url[i])
    } else if (!is.na(star_row[i])) {
      use_map(i, star_row[i])
    }
  }
  und <- ifelse(is.na(und), tbl$long_name, und)
  und <- ifelse(is.na(und) & !is.na(cls) & cls == "crypto", sub("^[^:]*:", "", tbl$coin), und)
  tbl$asset_class <- ifelse(is.na(cls), HL_CLASS_UNCLASSIFIED, cls)
  tbl$underlying <- und
  tbl$class_source <- src
  tbl[c("dex", "coin", "long_name", "category", "asset_class", "underlying", "class_source",
        "definition", "source_url", "source_fetched_at", "is_delisted", "max_leverage")]
}

# Fills live markets that are still "unclassified" from the exchange's annotation, one
# `perpAnnotation` request each through `post_fn` (so pacing and raw saving apply). A
# market that already has a class is never asked about and never changed. `old` = the
# previously published table or NULL; its annotation class is kept for a market whose
# reply failed or was malformed, and for a delisted market (not asked about).
# Returns list(table, n_queried, failed, unknown): `failed` = coins whose reply failed,
# `unknown` = named vector coin -> category word that HL_ANNOTATION_TO_CLASS lacks.
hl_annotate_classes <- function(tbl, post_fn, old = NULL) {
  key <- function(d) paste(d$dex, d$coin, sep = "\r")
  j <- if (is.null(old)) rep(NA_integer_, nrow(tbl)) else match(key(tbl), key(old))
  old_col <- function(name) {
    if (is.null(old[[name]])) rep(NA_character_, nrow(tbl)) else as.character(old[[name]])[j]
  }
  prev_cls <- old_col("asset_class")
  prev_src <- old_col("class_source")
  prev_und <- old_col("underlying")
  had <- !is.na(prev_cls) & !is.na(prev_src) & startsWith(prev_src, HL_ANNOTATION_PREFIX)
  n_queried <- 0L
  failed <- character()
  unknown <- character()
  keep_previous <- function(i) {
    if (!had[i]) return(invisible())
    tbl$asset_class[i] <<- prev_cls[i]
    tbl$class_source[i] <<- prev_src[i]
    if (is.na(tbl$underlying[i])) tbl$underlying[i] <<- prev_und[i]
  }
  for (i in which(tbl$asset_class == HL_CLASS_UNCLASSIFIED)) {
    if (tbl$is_delisted[i]) {
      keep_previous(i)
      next
    }
    coin <- tbl$coin[i]
    n_queried <- n_queried + 1L
    word <- tryCatch(
      hl_parse_perp_annotation(post_fn(list(type = "perpAnnotation", coin = coin))),
      error = function(e) e)
    if (inherits(word, "error")) {
      message("annotation reply failed for ", coin, ": ", conditionMessage(word))
      failed <- c(failed, coin)
      keep_previous(i)
      next
    }
    if (is.na(word)) next
    cls <- unname(HL_ANNOTATION_TO_CLASS[word])
    if (is.na(cls)) {
      message("unknown annotation category ", encodeString(word, quote = "\""), " for ", coin,
              ": left unclassified")
      unknown[[coin]] <- word
      next
    }
    tbl$asset_class[i] <- cls
    tbl$class_source[i] <- paste0(HL_ANNOTATION_PREFIX, word)
    if (cls == "crypto" && is.na(tbl$underlying[i])) tbl$underlying[i] <- sub("^[^:]*:", "", coin)
  }
  list(table = tbl, n_queried = n_queried, failed = failed, unknown = unknown)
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

# Coverage check: PASS (0) when every live (not delisted) market has a class other
# than "unclassified"; FAIL (1) listing the unclassified ones; INDETERMINATE (3) when
# the table is empty or unreadable, lacks a needed column, or has no live market (a
# check that passes on nothing is not a check). Returns list(status, reason,
# n_live, unclassified).
hl_asset_class_coverage <- function(tbl) {
  ind <- function(why) list(status = 3L, reason = why, n_live = NA_integer_,
                            unclassified = character())
  if (!is.data.frame(tbl) || nrow(tbl) == 0L) return(ind("the market table is empty or unreadable"))
  need <- c("dex", "coin", "asset_class", "is_delisted")
  if (!all(need %in% names(tbl))) {
    return(ind(sprintf("the market table lacks column(s): %s",
                       paste(setdiff(need, names(tbl)), collapse = ", "))))
  }
  if (anyNA(tbl$is_delisted)) return(ind("is_delisted has NA, so live markets cannot be told apart"))
  live <- tbl[!tbl$is_delisted, , drop = FALSE]
  if (nrow(live) == 0L) return(ind("the table has no live market"))
  bad <- is.na(live$asset_class) | live$asset_class == HL_CLASS_UNCLASSIFIED
  list(status = if (any(bad)) 1L else 0L, reason = "", n_live = nrow(live),
       unclassified = live$coin[bad])
}

# Reads <out_dir>/perp_markets.parquet and checks it. Prints the verdict; returns
# the exit status 0 / 1 / 3.
hl_asset_class_check_main <- function(out_dir = "data/dist") {
  path <- file.path(out_dir, HL_MARKETS_FILE)
  tbl <- tryCatch(arrow::read_parquet(path), error = function(e) NULL)
  r <- hl_asset_class_coverage(tbl)
  if (r$status == 3L) {
    message("INDETERMINATE: ", r$reason, " (", path, ")")
  } else if (r$status == 1L) {
    message(sprintf("FAIL: %d of %d live markets have no asset class: %s", length(r$unclassified),
                    r$n_live, paste(r$unclassified, collapse = " ")))
  } else {
    message(sprintf("PASS: all %d live markets have an asset class", r$n_live))
  }
  r$status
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
# `post_fn(body)` and `spec_fn()` are injectable. Returns list(status, reason,
# n_markets, by_dex, n_named, n_described, spec_not_on_api).
hl_market_reference_run <- function(post_fn, spec_fn, out_dir = "data/dist",
                                    class_map = hl_read_class_map()) {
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
  old <- if (file.exists(path)) arrow::read_parquet(path) else NULL
  ann <- hl_annotate_classes(hl_classify_markets(hl_carry_forward_source(joined$table, old),
                                                 class_map),
                             post_fn, old)
  tbl <- ann$table
  changes <- hl_report_class_changes(tbl, old)
  if (length(ann$failed) > 0L) {
    cli::cli_alert_warning("{length(ann$failed)} of {ann$n_queried} annotation repl{?y/ies} failed (not an error here)")
  }
  hl_upsert(tbl, path, HL_MARKETS_KEYS)
  cover <- hl_asset_class_coverage(tbl)
  if (cover$status == 1L) {
    cli::cli_alert_warning("{length(cover$unclassified)} of {cover$n_live} live market{?s} unclassified (not an error here; the coverage check reports it): {.val {cover$unclassified}}")
  }

  by_dex <- tbl |>
    group_by(dex) |>
    summarise(n_markets = dplyr::n(), n_described = sum(!is.na(definition)),
              n_long_name = sum(!is.na(long_name)),
              n_delisted = sum(is_delisted),
              n_unclassified = sum(asset_class == HL_CLASS_UNCLASSIFIED & !is_delisted),
              .groups = "drop") |>
    as.data.frame()
  if (length(joined$spec_not_on_api) > 0L) {
    cli::cli_alert_warning("{length(joined$spec_not_on_api)} page market{?s} not on the API: {.val {joined$spec_not_on_api}}")
  }
  res <- list(status = 0L, reason = "", n_markets = nrow(tbl), by_dex = by_dex,
              n_unclassified = length(cover$unclassified),
              n_named = sum(!is.na(tbl$long_name)),
              n_described = sum(!is.na(tbl$definition)),
              spec_not_on_api = joined$spec_not_on_api,
              annotation_failed = ann$failed, annotation_unknown = ann$unknown,
              class_changes = changes)
  if (!spec_ok) {
    return(c(indeterminate(paste("specification page:", conditionMessage(spec))),
             res[setdiff(names(res), c("status", "reason"))]))
  }
  cli::cli_alert_success("{nrow(tbl)} market{?s}, {res$n_described} with a definition, {res$n_named} with a long name")
  res
}

.fetch_hl_market_reference_main <- function(args = commandArgs(trailingOnly = TRUE),
                                            post_fn = NULL, spec_fn = NULL) {
  known <- c("out-dir", "raw-dir", "spec-file", "class-map")
  bad <- args[!grepl(paste0("^--(", paste(known, collapse = "|"), ")=.+$"), args) &
                args != "--check-coverage"]
  if (length(bad) > 0L) {
    message("usage: fetch_hl_market_reference.R [--out-dir=D] [--raw-dir=D] [--spec-file=PATH]",
            " [--class-map=PATH]\n       fetch_hl_market_reference.R --check-coverage [--out-dir=D]\n",
            "unknown or malformed argument(s): ", paste(bad, collapse = " "))
    return(2L)
  }
  opt <- function(name, default) {
    hit <- grep(paste0("^--", name, "="), args, value = TRUE)
    if (length(hit) == 0L) default else sub(paste0("^--", name, "="), "", hit[1])
  }
  if ("--check-coverage" %in% args) {
    return(hl_asset_class_check_main(opt("out-dir", "data/dist")))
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
                            class_map = if (is.na(opt("class-map", NA_character_))) hl_read_class_map()
                            else hl_read_class_map(opt("class-map", NA_character_))),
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
