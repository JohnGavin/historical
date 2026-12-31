# Our own market vocabulary and the Hyperliquid perpetual mapping (#870, #1111), slice 1.
#
# WHAT THIS IS
#   Three committed files under data/market_taxonomy/ are the homes:
#     vocab.csv           every column's definition, every allowed value (a subclass with
#                         its parent class), and the special words, by role
#     venues.csv          the venues (the only place venue values are written)
#     map_hyperliquid.csv rule rows that turn what Hyperliquid's published table says
#                         (page category, description wording, segment, annotation
#                         word, market class) into asset_class, asset_subclass and
#                         instrument_type
#   This file reads them, applies the mapping, checks coverage, and states in one place
#   how the new words read back as the class word the weekly job publishes
#   (mt_legacy_hl_class). Since slice 2 the weekly job (scripts/fetch_hl_market_reference.R)
#   sources this file and takes every market's class from the mapping, so the mapping file
#   is the ONE home of a Hyperliquid perpetual's class, for the job and the targets alike.
#
# THE TWO NO-ANSWER WORDS (roles, never classes a source can give)
#   unspecified  we read the source and it does not say   (role "no_statement")
#   not_read     we did not read the source, or cannot tell whether we did (role "not_read")
#   Code reaches them through mt_word(vocab, role), never by typing the word.
#
# MAPPING FILE, one row per rule. Columns: match_field, match_value, also_page_category,
#   precedence, asset_class, asset_subclass, instrument_type, source_note.
#   An empty value cell says nothing about that column. Per output column the FIRST
#   matching row that says something wins, rows ordered by `precedence` and, within one
#   precedence, by file order. The precedence order: an exact market, the description
#   wording, the page category, the exchange's default, the exchange's annotation, the
#   market class. An annotation row fills a market only while no earlier row has set its
#   asset class (the exchange is asked only about such markets).
#   A source value with no row (a new page category, annotation word or market class) is
#   unmapped. mt_apply(on_unmapped = "abort") aborts naming it; on_unmapped = "mark" (the
#   weekly job, the targets and --check-coverage) gives that market no class, marks it
#   (`unmapped`, `unmapped_value`) and mt_coverage() FAILs naming the value.
#   A market no row sets the asset class of is `unspecified` when the exchange was asked
#   and answered (annotation_state `asked`), else `not_read`. A table published before
#   slice 2 has no annotation_state: there `not_read` means class_source NA.
#
# Three outcomes for every check: mt_coverage() and mt_legacy_agreement() return a status
#   word PASS / FAIL / INDETERMINATE (never a silent PASS on thin input).

MT_VOCAB_COLS <- c("kind", "column", "value", "parent", "definition")
MT_VENUES_COLS <- c("venue", "venue_kind", "name", "source", "source_date")
MT_MAP_COLS <- c("match_field", "match_value", "also_page_category", "precedence",
                 "asset_class", "asset_subclass", "instrument_type", "source_note")
# The kinds of source value a mapping row can match. Their ORDER is not stored here: it
# is the `precedence` column of the mapping file.
MT_MATCH_FIELDS <- c("market_id", "definition_regex", "page_category", "segment",
                     "annotation_category", "market_class")
MT_WORD_ROLES <- c("no_statement", "not_read", "hl_core_segment")
MT_OUT_COLS <- c("asset_class", "asset_subclass", "instrument_type")
MT_LIVE <- "live"
# The four shapes of the published `class_source`: NA, or one of these prefixes.
MT_HL_ANNOTATION_PREFIX <- "annotation: "
MT_HL_PAGE_PREFIX <- "page: "
MT_HL_MAPPING_PREFIX <- "mapping: "
MT_HL_CLASS_SOURCE_PREFIXES <- c(MT_HL_PAGE_PREFIX, MT_HL_MAPPING_PREFIX, MT_HL_ANNOTATION_PREFIX)
# The published `annotation_state` (slice 2): was the exchange's annotation of the market
# asked for, and was a reply read? One home of these four words.
#   not_needed  a mapping row (page category, description, segment, market) set the class
#   asked       a reply was read, this run or an earlier one; the word may be NA (none)
#   failed      a live market was asked, and no reply has ever been read
#   not_asked   a delisted market never asked; no reply on record
# A market that leaves the API keeps its last published state (the upsert keeps old-only rows
# unchanged). NA occurs only for a row of a table written before this column existed; it
# reads as not_asked.
MT_HL_STATE <- c(not_needed = "not_needed", asked = "asked", failed = "failed",
                 not_asked = "not_asked")
MT_STATUS <- c("PASS", "FAIL", "INDETERMINATE")

# How the new columns read back as the class word the weekly job publishes, right to left
# (a subclass `fund` or `leveraged_fund` decides first; `*` = any subclass; a no-answer
# class with any other subclass is MT_LEGACY_UNCLASSIFIED). Since slice 2 mt_legacy_hl_class()
# is the ONLY writer of the published asset_class word.
MT_LEGACY_HL <- data.frame(
  asset_class = c("equity", "equity", "equity", "equity", "crypto", "commodity", "fx", "rates",
                  "volatility"),
  asset_subclass = c("single_stock", "unspecified", "index", "private_company",
                     "*", "*", "*", "*", "*"),
  word = c("stock", "equity", "equity_index", "pre_ipo", "crypto", "commodity", "fx", "rates",
           "volatility"),
  stringsAsFactors = FALSE
)
MT_LEGACY_UNCLASSIFIED <- "unclassified"
MT_LEGACY_LEVERAGED <- "leveraged_etf"
MT_LEGACY_FUND <- "other"

# `why` is passed through "{why}" so a brace or a backslash in a value (a regular expression)
# is shown as written, never read as markup.
mt_vocab_malformed <- function(why) {
  cli::cli_abort(c("x" = "The market vocabulary is not valid", "i" = "{why}"),
                 class = "mt_vocab_malformed")
}

mt_map_malformed <- function(why) {
  cli::cli_abort(c("x" = "The market mapping file is not valid", "i" = "{why}"),
                 class = "mt_map_malformed")
}

mt_read_csv <- function(path, cols, what, abort_fn) {
  if (!is.character(path) || length(path) != 1L || is.na(path) || !file.exists(path)) {
    cli::cli_abort(c("x" = "{what} file not found", "i" = "{.file {path}}"),
                   class = "mt_file_missing")
  }
  d <- utils::read.csv(path, colClasses = "character", na.strings = character(),
                       stringsAsFactors = FALSE, check.names = FALSE, encoding = "UTF-8")
  if (!identical(names(d), cols)) {
    abort_fn(sprintf("%s columns must be %s", what, paste(cols, collapse = ", ")))
  }
  d
}

# ── Vocabulary ──────────────────────────────────────────────────────

# Reads vocab.csv and venues.csv -> list(values, pairs, words, definitions, venues).
#   values       kind "value" rows: column, value, parent, definition
#   pairs        every allowed (asset_class, asset_subclass)
#   words        named character vector: role -> word
#   definitions  one row per column: column, definition
# Aborts (class mt_vocab_malformed) on: a wrong column set, an unknown kind, a duplicate
# row, an empty definition, a subclass whose parent is not a class, a missing or doubled
# word role, an unknown venue_kind, a duplicated venue, an empty venue source.
mt_read_vocab <- function(vocab_path, venues_path) {
  v <- mt_read_csv(vocab_path, MT_VOCAB_COLS, "vocab", mt_vocab_malformed)
  ven <- mt_read_csv(venues_path, MT_VENUES_COLS, "venues", mt_vocab_malformed)
  bad_kind <- setdiff(unique(v$kind), c("column", "word", "value"))
  if (length(bad_kind) > 0L) {
    mt_vocab_malformed(sprintf("unknown kind: %s", paste(bad_kind, collapse = ", ")))
  }
  if (any(!nzchar(trimws(v$definition)))) {
    mt_vocab_malformed("every row needs a definition")
  }
  key <- paste(v$kind, v$column, v$value, v$parent, sep = "\r")
  if (anyDuplicated(key) > 0L) {
    mt_vocab_malformed(sprintf("a row is listed twice: %s",
                               paste(unique(gsub("\r", " / ", key[duplicated(key)])),
                                     collapse = "; ")))
  }
  w <- v[v$kind == "word", , drop = FALSE]
  missing_roles <- setdiff(MT_WORD_ROLES, w$column)
  if (length(missing_roles) > 0L) {
    mt_vocab_malformed(sprintf("a word row is missing for role: %s",
                               paste(missing_roles, collapse = ", ")))
  }
  if (anyDuplicated(w$column) > 0L || !all(w$column %in% MT_WORD_ROLES)) {
    mt_vocab_malformed("each word role needs exactly one row, and only the known roles")
  }
  words <- stats::setNames(w$value, w$column)
  vals <- v[v$kind == "value", c("column", "value", "parent", "definition"), drop = FALSE]
  rownames(vals) <- NULL
  classes <- c(vals$value[vals$column == "asset_class"], words[["no_statement"]],
               words[["not_read"]])
  sub <- vals[vals$column == "asset_subclass", , drop = FALSE]
  bad_parent <- setdiff(sub$parent, classes)
  if (length(bad_parent) > 0L) {
    mt_vocab_malformed(sprintf("a subclass has a parent that is not a class: %s",
                               paste(bad_parent, collapse = ", ")))
  }
  pairs <- unique(rbind(
    data.frame(asset_class = sub$parent, asset_subclass = sub$value,
               stringsAsFactors = FALSE),
    data.frame(asset_class = classes, asset_subclass = words[["no_statement"]],
               stringsAsFactors = FALSE)))
  rownames(pairs) <- NULL
  if (any(!nzchar(ven$venue)) || anyDuplicated(ven$venue) > 0L) {
    mt_vocab_malformed("every venue needs a name, listed once")
  }
  kinds <- vals$value[vals$column == "venue_kind"]
  bad_vk <- setdiff(ven$venue_kind, kinds)
  if (length(bad_vk) > 0L) {
    mt_vocab_malformed(sprintf("unknown venue_kind: %s", paste(bad_vk, collapse = ", ")))
  }
  if (any(!nzchar(trimws(ven$source))) || any(!nzchar(trimws(ven$source_date)))) {
    mt_vocab_malformed("every venue needs a source and a source_date")
  }
  defs <- v[v$kind == "column", c("column", "definition"), drop = FALSE]
  rownames(defs) <- NULL
  list(values = vals, pairs = pairs, words = words, definitions = defs, venues = ven)
}

# The word of a role ("no_statement", "not_read", "hl_core_segment").
mt_word <- function(vocab, role) {
  if (!is.character(role) || length(role) != 1L || !role %in% names(vocab$words)) {
    cli::cli_abort(c("x" = "Unknown word role", "i" = "roles: {.val {names(vocab$words)}}"),
                   class = "mt_bad_arg")
  }
  unname(vocab$words[[role]])
}

# Every value a column may hold (the no-answer words included where they belong).
mt_allowed <- function(vocab, column) {
  rows <- vocab$values$value[vocab$values$column == column]
  switch(column,
         asset_class = c(rows, mt_word(vocab, "no_statement"), mt_word(vocab, "not_read")),
         asset_subclass = unique(vocab$pairs$asset_subclass),
         listing_status = c(rows, mt_word(vocab, "no_statement")),
         rows)
}

# ── Mapping file ────────────────────────────────────────────────────

# Reads the mapping -> data frame in file order, `precedence` integer. Aborts (class
# mt_map_malformed) on: a wrong column set, an unknown match_field, a value outside the
# vocabulary, a class-subclass pair that is not allowed, an invalid regular expression,
# an empty match_value or source_note, a precedence that is not a whole number, differs
# within one match_field or is shared by two match_fields, or two rows with the same
# (match_field, match_value, also_page_category).
mt_read_map <- function(path, vocab) {
  m <- mt_read_csv(path, MT_MAP_COLS, "mapping", mt_map_malformed)
  if (nrow(m) == 0L) mt_map_malformed("the mapping has no row")
  bad_field <- setdiff(unique(m$match_field), MT_MATCH_FIELDS)
  if (length(bad_field) > 0L) {
    mt_map_malformed(sprintf("unknown match_field: %s", paste(bad_field, collapse = ", ")))
  }
  if (any(!nzchar(m$match_value))) mt_map_malformed("every row needs a match_value")
  if (any(!nzchar(trimws(m$source_note)))) mt_map_malformed("every row needs a source_note")
  if (!all(grepl("^[1-9][0-9]*$", m$precedence))) {
    mt_map_malformed("precedence must be a whole number, 1 or more")
  }
  m$precedence <- as.integer(m$precedence)
  per_field <- unique(m[c("match_field", "precedence")])
  if (anyDuplicated(per_field$match_field) > 0L || anyDuplicated(per_field$precedence) > 0L) {
    mt_map_malformed("each match_field needs one precedence, and no two fields may share one")
  }
  for (col in MT_OUT_COLS) {
    ok <- !nzchar(m[[col]]) | m[[col]] %in% mt_allowed(vocab, col)
    if (!all(ok)) {
      mt_map_malformed(sprintf("%s outside the vocabulary: %s", col,
                               paste(unique(m[[col]][!ok]), collapse = ", ")))
    }
  }
  both <- nzchar(m$asset_class) & nzchar(m$asset_subclass)
  pair_ok <- paste(m$asset_class, m$asset_subclass) %in%
    paste(vocab$pairs$asset_class, vocab$pairs$asset_subclass)
  if (any(both & !pair_ok)) {
    bad <- both & !pair_ok
    mt_map_malformed(sprintf("class and subclass are not an allowed pair: %s",
                             paste(paste(m$asset_class[bad], m$asset_subclass[bad], sep = " / "),
                                   collapse = "; ")))
  }
  sub_only <- !nzchar(m$asset_class) & nzchar(m$asset_subclass)
  if (any(sub_only & !m$asset_subclass %in% vocab$pairs$asset_subclass)) {
    mt_map_malformed("a subclass is not allowed under any class")
  }
  for (i in which(m$match_field == "definition_regex")) {
    valid <- tryCatch({
      grepl(m$match_value[i], "", perl = TRUE)
      TRUE
    }, error = function(e) FALSE, warning = function(w) FALSE)
    if (!valid) {
      mt_map_malformed(sprintf("row %d: the regular expression is invalid: %s", i,
                               m$match_value[i]))
    }
  }
  key <- paste(m$match_field, m$match_value, m$also_page_category, sep = "\r")
  if (anyDuplicated(key) > 0L) {
    mt_map_malformed("two rows have the same match_field, match_value and also_page_category")
  }
  m
}

# ── Source frame ────────────────────────────────────────────────────

mt_source_malformed <- function(why) {
  cli::cli_abort(c("x" = "The Hyperliquid market table is not in the expected form",
                   "i" = "{why}"),
                 class = "mt_source_malformed")
}

# The standard source frame from per-market vectors; shared by mt_source_hyperliquid() (the
# published table) and mt_source_hyperliquid_job() (the weekly job, before it has a class).
.mt_hl_frame <- function(dex, coin, category, definition, is_delisted, ann_word, ann_state,
                         vocab, venue) {
  if (!venue %in% vocab$venues$venue) {
    cli::cli_abort(c("x" = "Unknown venue", "i" = "{.val {venue}} is not a row of the venues file"),
                   class = "mt_bad_arg")
  }
  if (anyNA(dex) || anyNA(coin) || any(!nzchar(coin))) {
    mt_source_malformed("dex and coin must be present on every row")
  }
  core_ok <- dex == "" & !grepl(":", coin, fixed = TRUE)
  builder_ok <- dex != "" & startsWith(coin, paste0(dex, ":"))
  if (!all(core_ok | builder_ok)) {
    mt_source_malformed(sprintf("coin and dex disagree for: %s",
                                paste(utils::head(coin[!(core_ok | builder_ok)], 5L),
                                      collapse = ", ")))
  }
  bad_state <- !is.na(ann_state) & !ann_state %in% MT_HL_STATE
  if (any(bad_state)) {
    mt_source_malformed(sprintf("annotation_state has an undefined word: %s",
                                paste(unique(ann_state[bad_state]), collapse = ", ")))
  }
  status <- ifelse(is.na(is_delisted), mt_word(vocab, "no_statement"),
                   ifelse(is_delisted, "delisted", MT_LIVE))
  data.frame(
    venue = venue,
    venue_segment = ifelse(dex == "", mt_word(vocab, "hl_core_segment"), dex),
    venue_market_id = coin,
    listing_status = status,
    market_class = ifelse(dex == "", "main_perp", "builder_perp"),
    page_category = as.character(category),
    definition = as.character(definition),
    annotation_category = as.character(ann_word),
    annotation_state = as.character(ann_state),
    stringsAsFactors = FALSE
  )
}

# The annotation word and state of each row of a published table -> list(word, state).
# Chosen PER ROW: a row whose annotation_category and annotation_state are both NA (or a
# table without those columns, published before slice 2) is derived from class_source as
# before: "annotation: <word>" gives that word with state `asked`; anything else NA, NA.
# Any other row takes both from the table.
mt_hl_annotation_record <- function(perp_markets) {
  n <- nrow(perp_markets)
  col <- function(nm) {
    if (nm %in% names(perp_markets)) as.character(perp_markets[[nm]]) else rep(NA_character_, n)
  }
  word <- col("annotation_category")
  state <- col("annotation_state")
  cs <- col("class_source")
  derive <- is.na(word) & is.na(state) & !is.na(cs) & startsWith(cs, MT_HL_ANNOTATION_PREFIX)
  word[derive] <- substring(cs[derive], nchar(MT_HL_ANNOTATION_PREFIX) + 1L)
  state[derive] <- MT_HL_STATE[["asked"]]
  list(word = word, state = state)
}

# The published perp_markets table -> the standard source frame, one row per market, in
# input order. Needs dex, coin, category, definition, asset_class, class_source,
# is_delisted; annotation_category and annotation_state are read when present (per row,
# mt_hl_annotation_record). class_source has four defined shapes (NA, "page: ...",
# "mapping: ...", "annotation: <word>"); any other aborts (class mt_source_malformed).
mt_source_hyperliquid <- function(perp_markets, vocab, venue = "hyperliquid") {
  need <- c("dex", "coin", "category", "definition", "asset_class", "class_source",
            "is_delisted")
  if (!is.data.frame(perp_markets) || !all(need %in% names(perp_markets))) {
    mt_source_malformed(sprintf("needs a table with column(s): %s", paste(need, collapse = ", ")))
  }
  cs <- as.character(perp_markets$class_source)
  shaped <- vapply(cs, function(x) {
    is.na(x) || any(startsWith(x, MT_HL_CLASS_SOURCE_PREFIXES) &
                      nchar(x) > nchar(MT_HL_CLASS_SOURCE_PREFIXES))
  }, logical(1), USE.NAMES = FALSE)
  if (!all(shaped)) {
    mt_source_malformed(sprintf("class_source has an undefined shape: %s",
                                paste(unique(sub("^(.{0,12}).*$", "\\1", cs[!shaped])),
                                      collapse = ", ")))
  }
  rec <- mt_hl_annotation_record(perp_markets)
  src <- .mt_hl_frame(perp_markets$dex, perp_markets$coin, perp_markets$category,
                      perp_markets$definition, perp_markets$is_delisted, rec$word, rec$state,
                      vocab, venue)
  src$class_source <- cs
  src$published_class <- perp_markets$asset_class
  src
}

# The weekly job's market table (dex, coin, category, definition, is_delisted), before it has
# any class, plus the annotation word and state of each market (NULL = none yet) -> the
# standard source frame. No asset_class or class_source is needed.
mt_source_hyperliquid_job <- function(joined, words = NULL, states = NULL, vocab,
                                      venue = "hyperliquid") {
  need <- c("dex", "coin", "category", "definition", "is_delisted")
  if (!is.data.frame(joined) || !all(need %in% names(joined))) {
    mt_source_malformed(sprintf("needs a table with column(s): %s", paste(need, collapse = ", ")))
  }
  n <- nrow(joined)
  fill <- function(x, what) {
    if (is.null(x)) return(rep(NA_character_, n))
    if (length(x) != n) {
      cli::cli_abort(c("x" = "{what} must have one value per market",
                       "i" = "{length(x)} value{?s} for {n} market{?s}"), class = "mt_bad_arg")
    }
    as.character(x)
  }
  .mt_hl_frame(joined$dex, joined$coin, joined$category, joined$definition, joined$is_delisted,
               fill(words, "words"), fill(states, "states"), vocab, venue)
}

# ── Apply ───────────────────────────────────────────────────────────

# Which rows of `src` does mapping row `r` match?
.mt_hits <- function(r, src) {
  hit <- switch(r$match_field,
    market_id = src$venue_market_id == r$match_value,
    definition_regex = !is.na(src$definition) & grepl(r$match_value, src$definition, perl = TRUE),
    page_category = !is.na(src$page_category) & src$page_category == r$match_value,
    segment = src$venue_segment == r$match_value,
    annotation_category = !is.na(src$annotation_category) &
      src$annotation_category == r$match_value,
    market_class = src$market_class == r$match_value
  )
  if (nzchar(r$also_page_category)) {
    hit <- hit & !is.na(src$page_category) & src$page_category == r$also_page_category
  }
  hit
}

# Braces in a value must reach the message as written (cli reads { } as markup).
.mt_esc <- function(x) gsub("}", "}}", gsub("{", "{{", x, fixed = TRUE), fixed = TRUE)

mt_unmapped_abort <- function(found) {
  parts <- vapply(names(found), function(f) {
    .mt_esc(sprintf("%s: %s", f, paste(found[[f]], collapse = ", ")))
  }, character(1))
  cli::cli_abort(c("x" = "A source value has no mapping row",
                   stats::setNames(parts, rep("i", length(parts))),
                   "i" = "add a row to the mapping file, or fix the source"),
                 class = "mt_unmapped")
}

# Adds `what` to the "; "-separated marks of rows `i`.
.mt_mark <- function(marks, i, what) {
  marks[i] <- ifelse(is.na(marks[i]), what, paste(marks[i], what, sep = "; "))
  marks
}

# src (mt_source_*) + mapping -> src plus asset_class, asset_subclass, instrument_type,
# mapped_by, mapped_source (the source_note of the row that set the class), unmapped and
# unmapped_value. src needs class_source or annotation_state (the no-class rule reads them).
#   on_unmapped = "abort" (default): a source value with no mapping row aborts (class
#     mt_unmapped), naming the field and value; the result is validated (mt_validate_master).
#   on_unmapped = "mark": such a market, or one the rows leave with a class/subclass pair the
#     vocabulary does not allow or with no instrument_type, gets NO class and is marked:
#     unmapped TRUE, unmapped_value naming what ("annotation_category: weather"; several are
#     joined by "; "). Nothing aborts per market; the unmarked rows are validated.
# A duplicate market key aborts in both modes.
mt_apply <- function(src, map, vocab, on_unmapped = "abort") {
  if (!is.character(on_unmapped) || length(on_unmapped) != 1L ||
      !on_unmapped %in% c("abort", "mark")) {
    cli::cli_abort(c("x" = "{.arg on_unmapped} must be \"abort\" or \"mark\""), class = "mt_bad_arg")
  }
  need <- c("venue", "venue_segment", "venue_market_id", "listing_status", "market_class",
            "page_category", "definition", "annotation_category")
  if (!is.data.frame(src) || !all(need %in% names(src)) ||
      !any(c("class_source", "annotation_state") %in% names(src))) {
    cli::cli_abort(c("x" = "The source frame lacks column(s)",
                     "i" = "{.field {setdiff(need, names(src))}}, and one of {.field class_source} or {.field annotation_state}"),
                   class = "mt_bad_arg")
  }
  n <- nrow(src)
  marks <- rep(NA_character_, n)
  found <- list()
  for (f in c("page_category", "annotation_category", "market_class")) {
    v <- src[[f]]
    unm <- !is.na(v) & !v %in% map$match_value[map$match_field == f]
    if (any(unm)) {
      found[[f]] <- unique(v[unm])
      marks <- .mt_mark(marks, which(unm), paste0(f, ": ", v[unm]))
    }
  }
  if (on_unmapped == "abort" && length(found) > 0L) mt_unmapped_abort(found)
  out <- stats::setNames(lapply(MT_OUT_COLS, function(.) rep(NA_character_, n)), MT_OUT_COLS)
  mapped_by <- rep(NA_character_, n)
  mapped_source <- rep(NA_character_, n)
  ord <- order(map$precedence, seq_len(nrow(map)))
  for (k in ord) {
    r <- map[k, , drop = FALSE]
    hit <- .mt_hits(r, src)
    # an annotation row fills only a market no earlier row has classed (one mask per row,
    # taken before its columns, so it sets class and subclass together)
    if (r$match_field == "annotation_category") hit <- hit & is.na(out$asset_class)
    for (col in MT_OUT_COLS) {
      if (!nzchar(r[[col]])) next
      open <- hit & is.na(out[[col]])
      out[[col]][open] <- r[[col]]
      if (col == "asset_class") {
        mapped_by[open] <- paste0(r$match_field, ": ", r$match_value)
        mapped_source[open] <- r$source_note
      }
    }
  }
  state <- if ("annotation_state" %in% names(src)) src$annotation_state else rep(NA_character_, n)
  cs <- if ("class_source" %in% names(src)) src$class_source else rep(NA_character_, n)
  answered <- (!is.na(state) & state == MT_HL_STATE[["asked"]]) | (is.na(state) & !is.na(cs))
  no_class_word <- ifelse(answered, mt_word(vocab, "no_statement"), mt_word(vocab, "not_read"))
  no_class <- is.na(out$asset_class)
  out$asset_class[no_class] <- no_class_word[no_class]
  out$asset_subclass[is.na(out$asset_subclass)] <- mt_word(vocab, "no_statement")
  if (on_unmapped == "mark") {
    no_type <- is.na(out$instrument_type)
    marks <- .mt_mark(marks, which(no_type), "instrument_type: unset")
    pair_ok <- paste(out$asset_class, out$asset_subclass) %in%
      paste(vocab$pairs$asset_class, vocab$pairs$asset_subclass)
    marks <- .mt_mark(marks, which(!pair_ok),
                      sprintf("pair: %s / %s", out$asset_class[!pair_ok], out$asset_subclass[!pair_ok]))
    m <- !is.na(marks)
    out$asset_class[m] <- no_class_word[m]
    out$asset_subclass[m] <- mt_word(vocab, "no_statement")
    mapped_by[m] <- NA_character_
    mapped_source[m] <- NA_character_
  }
  res <- cbind(src, as.data.frame(out, stringsAsFactors = FALSE), mapped_by = mapped_by,
               mapped_source = mapped_source, stringsAsFactors = FALSE)
  res$unmapped <- on_unmapped == "mark" & !is.na(marks)
  res$unmapped_value <- ifelse(res$unmapped, marks, NA_character_)
  if (on_unmapped == "mark") {
    if (anyDuplicated(res[c("venue", "venue_market_id")]) > 0L) {
      cli::cli_abort(c("x" = "The mapped market table breaks the vocabulary",
                       "i" = "a market appears twice"), class = "mt_master_invalid")
    }
    mt_validate_master(res[!res$unmapped, , drop = FALSE], vocab)
  } else {
    mt_validate_master(res, vocab)
  }
  res
}

# Checks a mapped table against the vocabulary; aborts (class mt_master_invalid) on a value
# outside it, a class-subclass pair that is not allowed, or a duplicate (venue, market).
# Returns its input.
mt_validate_master <- function(master, vocab) {
  fail <- function(why) {
    cli::cli_abort(c("x" = "The mapped market table breaks the vocabulary", "i" = "{why}"),
                   class = "mt_master_invalid")
  }
  for (col in c("asset_class", "asset_subclass", "instrument_type", "listing_status")) {
    bad <- is.na(master[[col]]) | !master[[col]] %in% mt_allowed(vocab, col)
    if (any(bad)) {
      fail(sprintf("%s has a value outside the vocabulary: %s", col,
                   paste(unique(master[[col]][bad]), collapse = ", ")))
    }
  }
  ok <- paste(master$asset_class, master$asset_subclass) %in%
    paste(vocab$pairs$asset_class, vocab$pairs$asset_subclass)
  if (!all(ok)) {
    fail(sprintf("class and subclass are not an allowed pair: %s",
                 paste(unique(paste(master$asset_class, master$asset_subclass,
                                    sep = " / ")[!ok]), collapse = "; ")))
  }
  if (anyDuplicated(master[c("venue", "venue_market_id")]) > 0L) {
    fail("a market appears twice")
  }
  master
}

# The published class_source prefix by the match_field of the row that set the class (the
# market class never sets one). Read by mt_hl_class_source().
MT_HL_CLASS_SOURCE_BY_FIELD <- c(market_id = MT_HL_MAPPING_PREFIX,
                                 definition_regex = MT_HL_PAGE_PREFIX,
                                 page_category = MT_HL_PAGE_PREFIX,
                                 segment = MT_HL_MAPPING_PREFIX,
                                 annotation_category = MT_HL_ANNOTATION_PREFIX)

# A mapped table (mt_apply) and each market's page URL -> the published class_source:
# "page: <source_url>", "mapping: <source_note of the row>", "annotation: <word>", or NA when
# no row set the class.
mt_hl_class_source <- function(master, source_url) {
  field <- sub(": .*$", "", master$mapped_by)
  prefix <- unname(MT_HL_CLASS_SOURCE_BY_FIELD[field])
  detail <- ifelse(prefix == MT_HL_PAGE_PREFIX, as.character(source_url),
                   ifelse(prefix == MT_HL_MAPPING_PREFIX, master$mapped_source,
                          master$annotation_category))
  ifelse(is.na(prefix), NA_character_, paste0(prefix, detail))
}

# ── Coverage ────────────────────────────────────────────────────────

# list(status, reason, n_live, unspecified_class, not_read, unmapped, n_subclass_unspecified).
# INDETERMINATE: source_state is not "read", the table is empty or lacks a column,
# listing_status has the no-statement word or NA, there is no live market, or (with no
# FAIL) a live market is not_read. FAIL: a live market has class `unspecified`, or a live
# market is marked unmapped by mt_apply(on_unmapped = "mark") (listed in `unmapped` as
# "<market> (<what had no row>)"); FAIL outranks the not_read INDETERMINATE. Else PASS. A
# subclass `unspecified` is counted, never failed. A mixed fund (its holdings no rule
# decides) is listed as unspecified.
mt_coverage <- function(master, vocab, source_state = "read") {
  res <- function(status, reason = "", n_live = NA_integer_, unspec = character(),
                  not_read = character(), unmapped = character(), n_sub = NA_integer_) {
    list(status = status, reason = reason, n_live = n_live, unspecified_class = unspec,
         not_read = not_read, unmapped = unmapped, n_subclass_unspecified = n_sub)
  }
  if (!identical(source_state, "read")) {
    return(res("INDETERMINATE", sprintf("the source was not read (state: %s)",
                                        paste(source_state, collapse = ","))))
  }
  if (!is.data.frame(master) || nrow(master) == 0L) {
    return(res("INDETERMINATE", "the market table is empty or unreadable"))
  }
  need <- c("venue_market_id", "listing_status", "asset_class", "asset_subclass")
  if (!all(need %in% names(master))) {
    return(res("INDETERMINATE", sprintf("the market table lacks column(s): %s",
                                        paste(setdiff(need, names(master)), collapse = ", "))))
  }
  if (anyNA(master$listing_status) ||
      any(master$listing_status == mt_word(vocab, "no_statement"))) {
    return(res("INDETERMINATE",
               "listing_status is unspecified for some market, so live markets cannot be told apart"))
  }
  live <- master[master$listing_status == MT_LIVE, , drop = FALSE]
  if (nrow(live) == 0L) return(res("INDETERMINATE", "the table has no live market"))
  um <- if ("unmapped" %in% names(live)) !is.na(live$unmapped) & live$unmapped else
    rep(FALSE, nrow(live))
  # A market flagged unmapped is listed once, in `unmapped` with the value that had no row,
  # and not again as unspecified or not_read.
  unspec <- live$venue_market_id[!um & live$asset_class == mt_word(vocab, "no_statement")]
  nr <- live$venue_market_id[!um & live$asset_class == mt_word(vocab, "not_read")]
  n_sub <- sum(live$asset_subclass == mt_word(vocab, "no_statement"))
  unm <- sprintf("%s (%s)", live$venue_market_id[um],
                 if ("unmapped_value" %in% names(live)) live$unmapped_value[um] else character())
  if (length(unspec) > 0L || length(unm) > 0L) {
    why <- c(if (length(unspec) > 0L) {
      sprintf("%d live market(s) read but with no asset class", length(unspec))
    }, if (length(unm) > 0L) {
      sprintf("%d live market(s) with a source value no mapping row covers", length(unm))
    })
    return(res("FAIL", paste(why, collapse = "; "), nrow(live), unspec, nr, unm, n_sub))
  }
  if (length(nr) > 0L) {
    return(res("INDETERMINATE", sprintf("%d live market(s) were not read", length(nr)),
               nrow(live), unspec, nr, unm, n_sub))
  }
  res("PASS", "", nrow(live), unspec, nr, unm, n_sub)
}

# ── Reporting a coverage result that is not PASS ────────────────────

# Called in the target, so a FAIL or INDETERMINATE shows in the build output. PASS is silent.
# Lists the unspecified, the not_read and the unmapped markets. Returns its argument
# unchanged and never aborts.
mt_coverage_warn <- function(cov) {
  if (!identical(cov$status, "PASS")) {
    ids <- c(cov$unspecified_class, cov$not_read, cov$unmapped)
    cli::cli_warn(c("!" = "Market coverage is {cov$status}",
                    "i" = .mt_esc(cov$reason),
                    "i" = if (length(ids) > 0L) {
                      .mt_esc(sprintf("Markets affected: %s", paste(ids, collapse = ", ")))
                    } else {
                      "No market is listed as affected"
                    }))
  }
  cov
}

# ── Reading back as the job's class word ────────────────────────────

# The class word the weekly job publishes for (asset_class, asset_subclass) pairs; NA when
# the pair has none. A subclass fund / leveraged_fund decides first; then a no-answer class
# (unspecified, not_read) is MT_LEGACY_UNCLASSIFIED; then MT_LEGACY_HL.
.mt_legacy_word <- function(cls, sub, vocab) {
  out <- rep(NA_character_, length(cls))
  out[sub == "leveraged_fund"] <- MT_LEGACY_LEVERAGED
  out[sub == "fund"] <- MT_LEGACY_FUND
  no_answer <- cls %in% c(mt_word(vocab, "no_statement"), mt_word(vocab, "not_read"))
  out[is.na(out) & no_answer] <- MT_LEGACY_UNCLASSIFIED
  rest <- which(is.na(out))
  exact <- match(paste(cls[rest], sub[rest]),
                 paste(MT_LEGACY_HL$asset_class, MT_LEGACY_HL$asset_subclass))
  wild_tbl <- MT_LEGACY_HL[MT_LEGACY_HL$asset_subclass == "*", ]
  wild <- match(cls[rest], wild_tbl$asset_class)
  out[rest] <- ifelse(!is.na(exact), MT_LEGACY_HL$word[exact], wild_tbl$word[wild])
  out
}

# The published class word for each row of a mapped table. A pair with no word (for
# example other / unspecified, a class the published words do not have) aborts (class
# mt_no_legacy_word) by default; on_missing = "unclassified" (the weekly job) gives it
# MT_LEGACY_UNCLASSIFIED instead, so one market never stops the job.
mt_legacy_hl_class <- function(master, vocab, on_missing = "abort") {
  if (!is.data.frame(master) || !all(c("asset_class", "asset_subclass") %in% names(master))) {
    cli::cli_abort(c("x" = "The mapped table lacks asset_class or asset_subclass"),
                   class = "mt_bad_arg")
  }
  if (!is.character(on_missing) || length(on_missing) != 1L ||
      !on_missing %in% c("abort", "unclassified")) {
    cli::cli_abort(c("x" = "{.arg on_missing} must be \"abort\" or \"unclassified\""),
                   class = "mt_bad_arg")
  }
  w <- .mt_legacy_word(master$asset_class, master$asset_subclass, vocab)
  if (anyNA(w)) {
    if (on_missing == "unclassified") {
      w[is.na(w)] <- MT_LEGACY_UNCLASSIFIED
      return(w)
    }
    pr <- unique(paste(master$asset_class, master$asset_subclass, sep = " / ")[is.na(w)])
    cli::cli_abort(c("x" = "A class and subclass have no word in today's published classes",
                     "i" = "{.val {pr}}"),
                   class = "mt_no_legacy_word")
  }
  w
}

# Does the mapping reproduce the class the weekly job published? Live rows decide (FAIL when
# one differs, or has no class word at all); delisted rows that differ are a reported count.
# INDETERMINATE: the table is
# empty or lacks a column, or has no live market.
# list(status, reason, n_live, live_differ (data frame), n_delisted_differ).
mt_legacy_agreement <- function(master, vocab) {
  res <- function(status, reason = "", n_live = NA_integer_, differ = NULL, n_del = NA_integer_) {
    list(status = status, reason = reason, n_live = n_live,
         live_differ = if (is.null(differ)) data.frame(venue_market_id = character(),
                                                        published = character(),
                                                        mapped = character(),
                                                        stringsAsFactors = FALSE) else differ,
         n_delisted_differ = n_del)
  }
  need <- c("venue_market_id", "listing_status", "published_class", "asset_class",
            "asset_subclass")
  if (!is.data.frame(master) || nrow(master) == 0L || !all(need %in% names(master))) {
    return(res("INDETERMINATE", "the mapped table is empty or lacks a needed column"))
  }
  if (anyNA(master$listing_status) ||
      any(master$listing_status == mt_word(vocab, "no_statement"))) {
    return(res("INDETERMINATE", "listing_status is unspecified for some market"))
  }
  live <- master$listing_status == MT_LIVE
  if (!any(live)) return(res("INDETERMINATE", "the table has no live market"))
  # not mt_legacy_hl_class(): a pair with no word is a difference to report, not an abort
  mapped <- .mt_legacy_word(master$asset_class, master$asset_subclass, vocab)
  differ <- is.na(master$published_class) | is.na(mapped) | master$published_class != mapped
  d <- data.frame(venue_market_id = master$venue_market_id[differ & live],
                  published = master$published_class[differ & live],
                  mapped = mapped[differ & live], stringsAsFactors = FALSE)
  n_del <- sum(differ & !live)
  if (nrow(d) > 0L) {
    return(res("FAIL", sprintf("%d live market(s) differ", nrow(d)), sum(live), d, n_del))
  }
  res("PASS", "", sum(live), NULL, n_del)
}

# The gate target body: returns the agreement result on PASS and aborts otherwise (a FAIL
# lists the markets that differ; an INDETERMINATE says why it cannot decide).
mt_legacy_agreement_gate <- function(master, vocab) {
  r <- mt_legacy_agreement(master, vocab)
  if (r$status == "PASS") return(r)
  if (r$status == "FAIL") {
    cli::cli_abort(c("x" = "The mapping does not reproduce the published class for live markets",
                     "i" = "{r$reason}",
                     stats::setNames(.mt_esc(sprintf("%s: published %s, mapped %s",
                                                     r$live_differ$venue_market_id,
                                                     r$live_differ$published,
                                                     r$live_differ$mapped)),
                                     rep("i", nrow(r$live_differ)))),
                   class = "mt_legacy_disagree")
  }
  cli::cli_abort(c("x" = "Cannot tell whether the mapping reproduces the published class",
                   "i" = "{r$reason}"),
                 class = "mt_legacy_indeterminate")
}
