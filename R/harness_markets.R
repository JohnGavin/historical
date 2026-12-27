# Research harness, part 1 (#1270): which markets a study may use.
#
# The rule is numbers in one committed file (data/harness/market_rule.csv). A market is
# judged ONLY from bars dated before the date asked about, so a market that was liquid then
# and delisted later is included (no survivor bias), and a change to any later bar cannot
# change the answer. The venue's is_delisted flag is never read here.
#
# Not the same question as hl_liquid_set() in R/hl_cob_inputs.R: that one is "the top N live
# markets today"; this one is "which markets could have been chosen on that date".
#
# Source R/glossary.R, R/plan_partitions.R and R/hl_cob_inputs.R before this file.

hx_rule_path <- function() here::here("data", "harness", "market_rule.csv")

#' Read the market rule
#' @param path The CSV (key, value, reason; `#` lines are comments).
#' @return Named list: min_median_traded_usd, window_days, crypto_top_n, min_bars.
#' @noRd
hx_read_rule <- function(path = hx_rule_path()) {
  need <- c("min_median_traded_usd", "window_days", "crypto_top_n", "min_bars")
  d <- utils::read.csv(path, comment.char = "#", stringsAsFactors = FALSE,
                       colClasses = "character")
  if (!all(c("key", "value") %in% names(d))) {
    cli::cli_abort(c("x" = "{.file {path}} needs the columns {.field key} and {.field value}."))
  }
  if (anyDuplicated(d$key) > 0L || !setequal(d$key, need)) {
    cli::cli_abort(c(
      "x" = "{.file {path}} must hold exactly the keys {.val {need}}.",
      "i" = "Found {.val {d$key}}."
    ))
  }
  if (!all(grepl("^[0-9]+(\\.[0-9]+)?$", d$value))) {
    cli::cli_abort(c("x" = "Every value in {.file {path}} must be a plain positive number.",
                     "i" = "Found {.val {d$value}}."))
  }
  as.list(stats::setNames(as.numeric(d$value), d$key))
}

# Abort naming the columns a table lacks.
.hx_need_cols <- function(x, need, what) {
  if (!is.data.frame(x) || !all(need %in% names(x))) {
    cli::cli_abort(c("x" = "{.arg {what}} must be a data frame with the columns {.field {need}}."))
  }
  invisible(x)
}

#' Markets eligible on one date, from bars dated before it
#'
#' For every coin with bars before `date`: the window is the `window_days` calendar days
#' ending the day before `date`. Eligible = a bar on every day of the window (fewer is not
#' eligible), median traded value (volume_base x close) at or above the floor, and at least
#' `min_bars` bars before `date`. Crypto is then limited to the top `crypto_top_n` by that
#' median (ties by coin name). A coin missing from `markets` has class "unclassified".
#' The class is a fixed property of the market, not a dated fact.
#'
#' @param daily Data frame: coin, date, close, volume_base. No row after the data cut.
#' @param markets Data frame: coin, asset_class (other columns are ignored on purpose).
#' @param date The date asked about; only bars before it are read.
#' @param rule From [hx_read_rule()].
#' @param cut The data cut; asking about bars after it aborts.
#' @return Tibble: coin, asset_class, median_traded_usd, n_bars_window, n_bars_history,
#'   rank_in_class (rank among eligible of its class). Attribute `faults`: a tibble (coin,
#'   date, field) of window bars with a missing close or volume for a coin that would
#'   otherwise be eligible: it passes the liquidity floor without them, has a bar on every
#'   day of the window and at least `min_bars` bars before `date`, and, for crypto, could
#'   reach the top `crypto_top_n` (ranked at the most favourable value its missing bars
#'   could give, against the coins with no missing bar; this errs towards naming a coin, never
#'   towards hiding one). Such a coin is left out (its median is unknown), so the fault is
#'   named instead of looking like an illiquid market. A coin below the floor anyway, with
#'   too few bars, or that could not be in the top N is not named.
#' @noRd
hx_markets_asof <- function(daily, markets, date, rule = hx_read_rule(),
                            cut = hx_cut_date()) {
  .hx_need_cols(daily, c("coin", "date", "close", "volume_base"), "daily")
  .hx_need_cols(markets, c("coin", "asset_class"), "markets")
  date <- as.Date(date)
  if (length(date) != 1L || is.na(date)) {
    cli::cli_abort(c("x" = "{.arg date} must be one date."))
  }
  if (date - 1 > cut) {
    cli::cli_abort(c(
      "x" = "Market selection as of {.val {format(date)}} would read bars after the data cut {.val {format(cut)}}.",
      "i" = "Those bars are reserved for the one-shot evaluation (#1270)."
    ))
  }
  if (nrow(daily) > 0L && max(daily$date) > cut) {
    cli::cli_abort(c(
      "x" = "{.arg daily} holds bars after the data cut {.val {format(cut)}}.",
      "i" = "The newest is {.val {format(max(daily$date))}}; read the tables with hx_read_tables()."
    ))
  }
  before <- daily[daily$date < date, , drop = FALSE]
  in_win <- before$date >= date - rule$window_days
  traded <- before$volume_base * before$close
  hist <- table(before$coin)
  win  <- before[in_win, , drop = FALSE]
  tv   <- traded[in_win]
  no_faults <- tibble::tibble(coin = character(), date = as.Date(character()),
                              field = character())
  if (nrow(win) == 0L) {
    out0 <- tibble::tibble(coin = character(), asset_class = character(),
                           median_traded_usd = numeric(), n_bars_window = integer(),
                           n_bars_history = integer(), rank_in_class = integer())
    attr(out0, "faults") <- no_faults
    return(out0)
  }
  by_coin <- split(tv, win$coin)
  out <- tibble::tibble(
    coin = names(by_coin),
    median_traded_usd = vapply(by_coin, stats::median, numeric(1), USE.NAMES = FALSE),
    n_bars_window = as.integer(unname(lengths(by_coin)))
  )
  out$n_bars_history <- as.integer(hist[out$coin])
  med_narm <- vapply(by_coin, stats::median, numeric(1), na.rm = TRUE, USE.NAMES = FALSE)
  bad_bar <- is.na(win$close) | is.na(win$volume_base)
  cls <- markets$asset_class[match(out$coin, markets$coin)]
  out$asset_class <- ifelse(is.na(cls), "unclassified", cls)
  has_na <- vapply(by_coin, anyNA, logical(1), USE.NAMES = FALSE)
  # only a coin that would otherwise be eligible (enough bars in the window and in its history)
  faulty_ok <- !is.na(med_narm) & med_narm >= rule$min_median_traded_usd &
    out$n_bars_window >= rule$window_days & out$n_bars_history >= rule$min_bars & has_na
  # a crypto coin is also named only if it could reach the top crypto_top_n. Most favourable
  # value its missing bars could give: each missing traded value counted as infinite, so the
  # coin is ranked as high as it could possibly be. Rivals are the coins with no missing bar
  # (a coin with one has no median and is not selected), counted only when strictly higher;
  # other faulty coins are ignored, which can only rank it higher. So no coin that could be
  # in the top N is hidden; the cost is that some that finally would not be are still named.
  best_med <- vapply(by_coin, function(x) {
    x[is.na(x)] <- Inf
    stats::median(x)
  }, numeric(1), USE.NAMES = FALSE)
  rival <- out$asset_class == "crypto" & !has_na & !is.na(out$median_traded_usd) &
    out$median_traded_usd >= rule$min_median_traded_usd &
    out$n_bars_window >= rule$window_days & out$n_bars_history >= rule$min_bars
  n_above <- vapply(best_med, function(u) sum(out$median_traded_usd[rival] > u),
                    numeric(1), USE.NAMES = FALSE)
  could_rank <- out$asset_class != "crypto" | n_above < rule$crypto_top_n
  faulty <- names(by_coin)[faulty_ok & could_rank]
  faults <- no_faults
  if (any(bad_bar & win$coin %in% faulty)) {
    sel <- bad_bar & win$coin %in% faulty
    faults <- tibble::tibble(coin = win$coin[sel], date = win$date[sel],
                             field = ifelse(is.na(win$close[sel]), "close", "volume_base"))
    faults <- faults[order(faults$coin, faults$date), , drop = FALSE]
  }
  keep <- out$n_bars_window >= rule$window_days & !is.na(out$median_traded_usd) &
    out$median_traded_usd >= rule$min_median_traded_usd &
    out$n_bars_history >= rule$min_bars
  out <- out[keep, , drop = FALSE]
  out <- out[order(out$asset_class, -out$median_traded_usd, out$coin), , drop = FALSE]
  out$rank_in_class <- integer(nrow(out))
  for (cl in unique(out$asset_class)) {
    out$rank_in_class[out$asset_class == cl] <- seq_len(sum(out$asset_class == cl))
  }
  out <- out[out$asset_class != "crypto" | out$rank_in_class <= rule$crypto_top_n, , drop = FALSE]
  out <- out[, c("coin", "asset_class", "median_traded_usd", "n_bars_window",
                 "n_bars_history", "rank_in_class")]
  attr(out, "faults") <- faults
  out
}

#' Delisted markets that have no bars at all
#'
#' A past market list cannot include a market with no history, so a list built from the
#' bars is survivor-biased by exactly these. Reported, never hidden.
#' @param daily,markets As for [hx_markets_asof()]; `markets` also needs `is_delisted`.
#' @return List: n_delisted, n_without_bars.
#' @noRd
hx_delisted_without_bars <- function(daily, markets) {
  .hx_need_cols(daily, "coin", "daily")
  .hx_need_cols(markets, c("coin", "is_delisted"), "markets")
  gone <- markets$coin[!is.na(markets$is_delisted) & markets$is_delisted]
  list(n_delisted = length(gone), n_without_bars = sum(!gone %in% daily$coin))
}
