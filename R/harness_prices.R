# Research harness, part 1 (#1270): daily bars, pinned to one dataset version, cut at the
# end of the Holdout partition.
#
# D1 (the cut): no harness run reads a bar or funding row dated after
# bt_partition_dates()$equity$holdout_end. The cut is applied inside the read (the
# query asks only for earlier dates) and checked again on what came back; asking for a
# later date aborts. Data after the cut is reserved for one one-shot evaluation of a
# strategy chosen beforehand; the function that opens it is not built.
#
# Funding sign: a positive rate means longs pay shorts (R/hl_cob_inputs.R, the
# doc of hl_cob_annualise_funding(): "positive means longs pay shorts").
#
# Source R/glossary.R, R/plan_partitions.R and R/hl_cob_inputs.R before this file.

#' The last date a harness run may read
#' @noRd
hx_cut_date <- function() {
  if (!exists("bt_partition_dates", mode = "function")) {
    cli::cli_abort(c(
      "x" = "{.fn bt_partition_dates} is not loaded, so the data cut cannot be read.",
      "i" = "Source R/glossary.R and R/plan_partitions.R first."
    ))
  }
  bt_partition_dates()$equity$holdout_end
}

# A dataset version is a full 40-character commit hash, never a branch name.
hx_check_version <- function(version) {
  if (!is.character(version) || length(version) != 1L || is.na(version) ||
      !grepl("^[0-9a-f]{40}$", version)) {
    cli::cli_abort(c(
      "x" = "{.arg version} must be a 40-character lowercase commit hash.",
      "i" = "Got {.val {version}}. A branch name moves; a hash does not."
    ))
  }
  invisible(version)
}

#' Read one published table at a pinned version, never past the cut
#'
#' The default `source` of [hx_read_tables()]. A test passes its own function with the
#' same arguments.
#' @param table "perp_daily", "perp_funding_daily" or "perp_markets".
#' @param version 40-character commit hash of the Hugging Face dataset.
#' @param cut Last date to read (dated tables only).
#' @return Tibble.
#' @noRd
hx_source_hf <- function(table, version, cut) {
  hx_check_version(version)
  cols <- list(
    perp_daily = c("date", "dex", "coin", "source", "open", "high", "low", "close", "volume_base"),
    perp_funding_daily = c("date", "coin", "funding_sum", "n_hours"),
    perp_markets = c("dex", "coin", "asset_class", "is_delisted")
  )
  if (!table %in% names(cols)) {
    cli::cli_abort(c("x" = "Unknown table {.val {table}}.", "i" = "Known: {.val {names(cols)}}."))
  }
  url <- sprintf("hf://datasets/%s@%s/hyperliquid/%s.parquet", .HL_COB_HF_REPO, version, table)
  x <- dplyr::select(duckplyr::read_parquet_duckdb(url), dplyr::all_of(cols[[table]]))
  if (table != "perp_markets") x <- dplyr::filter(x, date <= !!cut)
  tibble::as_tibble(dplyr::collect(x))
}

#' Read the three tables of one version
#'
#' @param version 40-character commit hash.
#' @param source Function(table, version, cut) returning a data frame.
#' @param cut Last date to read; default the end of Holdout.
#' @return List: daily, funding, markets, version, cut.
#' @noRd
hx_read_tables <- function(version, source = hx_source_hf, cut = hx_cut_date()) {
  hx_check_version(version)
  daily   <- tibble::as_tibble(source("perp_daily", version, cut))
  funding <- tibble::as_tibble(source("perp_funding_daily", version, cut))
  markets <- tibble::as_tibble(source("perp_markets", version, cut))
  .hx_need_cols(daily, c("date", "coin", "open", "high", "low", "close", "volume_base"), "perp_daily")
  .hx_need_cols(funding, c("date", "coin", "funding_sum"), "perp_funding_daily")
  .hx_need_cols(markets, c("coin", "asset_class", "is_delisted"), "perp_markets")
  for (nm in c("daily", "funding")) {
    x <- get(nm)
    if (!inherits(x$date, "Date")) {
      cli::cli_abort(c("x" = "{.field date} of {.val {nm}} must be a Date, not {.cls {class(x$date)}}."))
    }
    if (nrow(x) > 0L && max(x$date) > cut) {
      cli::cli_abort(c(
        "x" = "The {.val {nm}} table holds rows after the data cut {.val {format(cut)}}.",
        "i" = "The newest is {.val {format(max(x$date))}}. Nothing past the cut may be read."
      ))
    }
  }
  if (anyDuplicated(markets$coin) > 0L) {
    cli::cli_abort(c("x" = "{.val perp_markets} lists a coin twice, so a coin does not name one market."))
  }
  list(daily = daily, funding = funding, markets = markets, version = version, cut = cut)
}

#' Daily bars of one market
#'
#' Checks that abort: a duplicate or unsorted date, a missing or non-positive close, a
#' missing high or low, a high below the low, two funding rows for one date. A gap in the dates is returned in the
#' `gaps` attribute and counted, never filled. A day with no funding row has funding NA
#' and is named in `missing_funding`; a day with fewer than 24 hourly rows is named in
#' `partial_funding` (its sum is kept). Funding is never filled with zero.
#'
#' @param market Coin name.
#' @param bar "1d". Shorter bars are not built (issue 1270 gates them on history length;
#'   nearly all of them lie after the cut).
#' @param from,to First and last date (inclusive); `to` may not be after the cut.
#' @param version 40-character dataset commit hash.
#' @param tables Output of [hx_read_tables()] (read once and reused), or NULL to read.
#' @param source Passed to [hx_read_tables()] when `tables` is NULL.
#' @return Tibble: date, open, high, low, close, volume_usd, funding, source. Attributes:
#'   gaps, missing_funding, partial_funding (Dates), market, version.
#' @noRd
hx_prices <- function(market, bar = "1d", from, to, version, tables = NULL,
                      source = hx_source_hf) {
  if (!identical(bar, "1d")) {
    cli::cli_abort(c(
      "x" = "Bar {.val {bar}} is not available; only {.val 1d} is built.",
      "i" = "Shorter bars are gated on history length (issue 1270), and nearly all of them lie after the data cut."
    ))
  }
  hx_check_version(version)
  from <- as.Date(from); to <- as.Date(to)
  if (length(market) != 1L || is.na(market) || !nzchar(market)) {
    cli::cli_abort(c("x" = "{.arg market} must be one coin name."))
  }
  if (length(from) != 1L || length(to) != 1L || is.na(from) || is.na(to) || from > to) {
    cli::cli_abort(c("x" = "{.arg from} and {.arg to} must be two dates with from <= to."))
  }
  cut <- hx_cut_date()
  if (to > cut) {
    cli::cli_abort(c(
      "x" = "Asked for bars up to {.val {format(to)}}, after the data cut {.val {format(cut)}}.",
      "i" = "Those bars are reserved for the one-shot evaluation (#1270)."
    ))
  }
  if (is.null(tables)) tables <- hx_read_tables(version, source, cut)
  if (!identical(tables$version, version)) {
    cli::cli_abort(c("x" = "{.arg tables} were read at version {.val {tables$version}}, not {.val {version}}."))
  }
  d <- tables$daily[tables$daily$coin == market & tables$daily$date >= from &
                      tables$daily$date <= to, , drop = FALSE]
  if (nrow(d) == 0L) {
    cli::cli_abort(c("x" = "No bars for {.val {market}} between {.val {format(from)}} and {.val {format(to)}}."))
  }
  if (anyDuplicated(d$date) > 0L) {
    cli::cli_abort(c("x" = "{.val {market}} has a duplicate date, first {.val {format(d$date[anyDuplicated(d$date)])}}."))
  }
  if (is.unsorted(d$date)) {
    cli::cli_abort(c("x" = "The bars of {.val {market}} are not sorted by date."))
  }
  if (anyNA(d$close) || any(d$close <= 0)) {
    cli::cli_abort(c("x" = "{.val {market}} has a missing or non-positive close on {.val {format(d$date[is.na(d$close) | d$close <= 0][1])}}."))
  }
  if (anyNA(d$high) || anyNA(d$low) || any(d$high < d$low)) {
    cli::cli_abort(c("x" = "{.val {market}} has a missing high or low, or a high below its low."))
  }
  f <- tables$funding[tables$funding$coin == market, , drop = FALSE]
  f_in <- f$date[f$date >= from & f$date <= to]
  if (anyDuplicated(f_in) > 0L) {
    cli::cli_abort(c(
      "x" = "{.val {market}} has two funding rows for {.val {format(f_in[anyDuplicated(f_in)])}}.",
      "i" = "Which one is right is not known, so none is taken."
    ))
  }
  fi <- match(d$date, f$date)
  funding <- f$funding_sum[fi]
  n_hours <- if ("n_hours" %in% names(f)) f$n_hours[fi] else rep(NA_integer_, nrow(d))
  src <- if ("source" %in% names(d)) as.character(d$source) else rep(NA_character_, nrow(d))
  out <- tibble::tibble(
    date = d$date, open = d$open, high = d$high, low = d$low, close = d$close,
    volume_usd = d$volume_base * d$close, funding = funding, source = src
  )
  full <- seq(min(d$date), max(d$date), by = "day")
  attr(out, "gaps") <- full[!full %in% d$date]
  attr(out, "missing_funding") <- d$date[is.na(funding)]
  attr(out, "partial_funding") <- d$date[!is.na(n_hours) & n_hours < 24L]
  attr(out, "market") <- market
  attr(out, "version") <- version
  out
}

#' Data completeness of some markets over a range (a count, not a return)
#' @param tables Output of [hx_read_tables()].
#' @param coins Coin names.
#' @param from,to Range.
#' @return Tibble per coin: first, last, n_bars, n_gaps, n_missing_funding, n_partial_funding.
#' @noRd
hx_data_completeness <- function(tables, coins, from, to) {
  rows <- lapply(coins, function(cn) {
    p <- hx_prices(cn, "1d", from, to, tables$version, tables = tables)
    tibble::tibble(coin = cn, first = min(p$date), last = max(p$date), n_bars = nrow(p),
                   n_gaps = length(attr(p, "gaps")),
                   n_missing_funding = length(attr(p, "missing_funding")),
                   n_partial_funding = length(attr(p, "partial_funding")))
  })
  if (length(rows) == 0L) {
    return(tibble::tibble(coin = character(), first = as.Date(character()),
                          last = as.Date(character()), n_bars = integer(), n_gaps = integer(),
                          n_missing_funding = integer(), n_partial_funding = integer()))
  }
  dplyr::bind_rows(rows)
}
