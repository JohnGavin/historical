# Cost-of-beta table assembly (#1105): pure functions that turn the parsed inputs of
# R/hl_cob_inputs.R into one row per market x side x funding window. Nothing is fetched here.
# Every number on the page comes from the table this builds; a cell that cannot be known
# is NA with its reason in a status column, never a zero.
# Requires R/hl_cob_inputs.R to be sourced first: these functions use its constants
# (.HL_COB_DEPTH_SIZES_USD, .HL_COB_BOOT_REPS). docs/hyperliquid.qmd sources both, in that order.

#' Funding windows of the liquid set
#'
#' Three windows per market, all ending at the latest funding hour: since the market's first
#' traded bar; for a builder exchange whose funding multiplier was changed
#' (`data/hl_cob/xyz_funding_multiplier_change.csv`), since that change (an earlier rate was
#' computed under another formula, so it is not comparable); and one window common to the
#' whole set (from the latest listing), so markets are compared over the same days.
#'
#' @param set Liquid set (dex, coin).
#' @param daily Daily bars: dex, coin, date, traded.
#' @param funding_change The `funding_change` config table: dex, change_date.
#' @param end Date: last day of every window.
#' @return Tibble: dex, coin, window ("since_listing", "since_multiplier_change", "common"),
#'   start, end. A market with no traded bar has no rows.
#' @noRd
hl_cob_windows <- function(set, daily, funding_change, end) {
  traded <- daily[daily$traded %in% TRUE, ]
  if (nrow(traded) == 0L) {
    cli::cli_abort(c("x" = "No market of the liquid set has a traded bar."))
  }
  first <- traded |>
    dplyr::group_by(.data$dex, .data$coin) |>
    dplyr::summarise(first_traded = min(.data$date), .groups = "drop")
  m <- dplyr::left_join(set[c("dex", "coin")], first, by = c("dex", "coin"))
  m <- m[!is.na(m$first_traded), ]
  if (nrow(m) == 0L) {
    cli::cli_abort(c("x" = "No market of the liquid set has a traded bar."))
  }
  fc <- funding_change
  fc$change_date <- as.Date(fc$change_date)
  out <- list(
    tibble::tibble(dex = m$dex, coin = m$coin, window = "since_listing", start = m$first_traded),
    tibble::tibble(dex = m$dex, coin = m$coin, window = "common", start = max(m$first_traded))
  )
  chg <- dplyr::left_join(m, fc[c("dex", "change_date")], by = "dex")
  chg <- chg[!is.na(chg$change_date), ]
  if (nrow(chg) > 0L) {
    out[[3L]] <- tibble::tibble(dex = chg$dex, coin = chg$coin, window = "since_multiplier_change",
                                start = pmax(chg$first_traded, chg$change_date))
  }
  w <- dplyr::bind_rows(out)
  w$end <- as.Date(end)
  w
}

#' Funding statistics for every market and window
#' @param funding Hourly funding: dex, coin, time (POSIXct UTC), rate_per_hour.
#' @param windows From [hl_cob_windows()].
#' @return Tibble: one row per market and window with the columns of
#'   [hl_cob_funding_stats()] plus dex, coin, window, start, end.
#' @noRd
hl_cob_funding_all <- function(funding, windows, reps = .HL_COB_BOOT_REPS) {
  rows <- lapply(seq_len(nrow(windows)), function(i) {
    w <- windows[i, ]
    f <- funding[funding$dex == w$dex & funding$coin == w$coin, ]
    st <- hl_cob_funding_stats(f$time, f$rate_per_hour, w$start, w$end, reps = reps)
    dplyr::bind_cols(w, st)
  })
  dplyr::bind_rows(rows)
}

#' Volatility and last price of every market
#'
#' Volatility is annualised over the market's WHOLE traded history, not per funding window.
#' @param daily Daily bars: dex, coin, date, close, traded.
#' @param set Liquid set.
#' @return Tibble: dex, coin, vol_365, vol_252_weekday, last_close, n_bars.
#' @noRd
hl_cob_vol_all <- function(daily, set) {
  d <- dplyr::semi_join(daily[daily$traded %in% TRUE & !is.na(daily$close), ], set, by = c("dex", "coin"))
  d <- d[order(d$dex, d$coin, d$date), ]
  g <- split(d, paste(d$dex, d$coin, sep = "\r"))
  rows <- lapply(g, function(x) {
    tibble::tibble(dex = x$dex[1L], coin = x$coin[1L],
                   vol_365 = hl_cob_volatility(x$date, x$close),
                   vol_252_weekday = hl_cob_volatility(x$date, x$close, weekday_only = TRUE),
                   last_close = x$close[nrow(x)], n_bars = nrow(x))
  })
  dplyr::bind_rows(rows)
}

# Column name of the book-depth figure `what` ("med", "p90", "status") at a size in USD.
.hl_cob_book_col <- function(what, size_usd) sprintf("book_%s_%s", what, format(size_usd, scientific = FALSE, trim = TRUE))

# Impact notional of a market from the committed table: BTC and ETH by name, other core
# coins OTHER_CORE, a builder market has none.
.hl_cob_impact_notional <- function(coin, dex, tbl) {
  by_name <- tbl$notional_usd[match(coin, tbl$scope)]
  other <- tbl$notional_usd[match("OTHER_CORE", tbl$scope)]
  ifelse(dex != "", NA_real_, ifelse(is.na(by_name), other, by_name))
}

#' ETF route inputs of each mapped perp
#'
#' @param map The `perp_etf_map` config: coin, etf, etf_kind.
#' @param expense The `expense_ratios` config: etf, expense_ratio_pct.
#' @param yields Tibble: etf, distribution_yield (NA where not computed), and a scalar `rf`
#'   attribute is NOT used: pass `rf` separately.
#' @param rf Risk-free rate (fraction a year) or NA.
#' @return Tibble: coin, etf, etf_kind, expense_ratio, distribution_yield, rf, etf_reason
#'   (NA when every input is present).
#' @noRd
hl_cob_etf_inputs <- function(map, expense, yields, rf, rf_reason = NA_character_) {
  m <- map
  m$expense_ratio <- expense$expense_ratio_pct[match(m$etf, expense$etf)] / 100
  m$distribution_yield <- yields$distribution_yield[match(m$etf, yields$etf)]
  m$yield_reason <- yields$reason[match(m$etf, yields$etf)]
  m$rf <- rf
  # A futures fund never shows a cost (owner, 2026-12-09): its price embeds the roll, so its
  # carry is not comparable to a spot ETF's. Its inputs are blanked so no cost can be computed.
  fut <- m$etf_kind %in% "futures_fund"
  m$expense_ratio[fut] <- NA_real_
  m$distribution_yield[fut] <- NA_real_
  m$etf_reason <- dplyr::case_when(
    fut ~ "not compared: futures fund",
    is.na(m$expense_ratio) ~ "no expense ratio read for this ETF",
    is.na(m$distribution_yield) & !is.na(m$yield_reason) ~ m$yield_reason,
    is.na(m$distribution_yield) ~ "distribution yield not computed for this ETF",
    is.na(m$rf) ~ ifelse(is.na(rf_reason), "risk-free rate unavailable", rf_reason),
    TRUE ~ NA_character_
  )
  m[c("coin", "etf", "etf_kind", "expense_ratio", "distribution_yield", "rf", "etf_reason")]
}

#' The page's note on a snapshot-sourced distribution yield
#' @param used [.hl_cob_snapshot_used()]: etf, snapshot_asof.
#' @return One character string; "" when no yield came from the snapshot.
#' @noRd
hl_cob_snapshot_sentence <- function(used) {
  if (is.null(used) || nrow(used) == 0L) return("")
  sprintf("Yahoo did not answer at build, so the distribution yield of %s comes from the committed snapshot (date of each in brackets).",
          paste0(used$etf, " (", format(used$snapshot_asof), ")", collapse = ", "))
}

# Add `asset_class` to the set from the published market table, by (dex, coin). Each way the
# class cannot be read aborts with its own condition class; nothing is mapped to a default.
.hl_cob_join_class <- function(set, markets) {
  if (!is.data.frame(markets) || !all(c("dex", "coin", "asset_class") %in% names(markets))) {
    cli::cli_abort(c("x" = "The market table needs the columns dex, coin and asset_class."),
                   class = "hl_cob_markets_no_class")
  }
  key <- paste(markets$dex, markets$coin, sep = "\r")
  if (anyDuplicated(key) > 0L) {
    cli::cli_abort(c("x" = "The market table has more than one row for the same (dex, coin)."),
                   class = "hl_cob_markets_duplicate_key")
  }
  j <- match(paste(set$dex, set$coin, sep = "\r"), key)
  if (anyNA(j)) {
    cli::cli_abort(c("x" = "{sum(is.na(j))} market{?s} of the set {?has/have} no row in the market table."),
                   class = "hl_cob_markets_missing_market")
  }
  set$asset_class <- markets$asset_class[j]
  if (anyNA(set$asset_class)) {
    cli::cli_abort(c("x" = "{sum(is.na(set$asset_class))} market{?s} of the set {?has/have} no stored asset class."),
                   class = "hl_cob_markets_na_class")
  }
  set
}

#' The cost-of-beta table
#'
#' One row per market x side x funding window. Positive numbers are costs paid by that
#' side; a negative cost is income. For a short, the funding interval flips (its low end
#' is the long's high end).
#'
#' @param set Liquid set ([hl_liquid_set()]).
#' @param funding_all [hl_cob_funding_all()].
#' @param vol [hl_cob_vol_all()].
#' @param params [hl_parse_ctx_market_params()].
#' @param dex_params [hl_cob_latest_dex_params()] (possibly empty).
#' @param spread [hl_impact_spread_summary()].
#' @param cfg Named list from [hl_cob_read_config()].
#' @param etf [hl_cob_etf_inputs()].
#' @param markets The published market table: dex, coin, asset_class (one row per market). The
#'   stored class is shown unchanged, including the word the table uses for "no source describes
#'   this market"; this function never writes that word and never infers a class.
#' @param borrow Borrow cost of a short ETF, or NA when there is no source.
#' @param depth [hl_book_depth_summary()], or NULL when no order-book snapshot is published yet.
#'   A long pays the BUY cost to open and a short the SELL cost, so each side's rows carry the
#'   opening direction's median and percentile per size (`book_med_<size>`, `book_p90_<size>`,
#'   `book_status_<size>`) and the market's quoted spread (`book_spread_bps`).
#' @return Tibble.
#' @noRd
hl_cob_build_table <- function(set, funding_all, vol, params, dex_params, spread, cfg, etf,
                               markets, borrow = NA_real_, depth = NULL) {
  taker <- cfg$fee_schedule$taker_rate[cfg$fee_schedule$tier == 0]
  if (length(taker) != 1L) {
    cli::cli_abort(c("x" = "The fee schedule needs exactly one tier-0 row."))
  }
  base <- set[c("dex", "coin", "rank", "selection", "traded_value_median_usd")] |>
    .hl_cob_join_class(markets) |>
    dplyr::left_join(params[c("dex", "coin", "sz_decimals", "growth_mode", "deployer_fee_scale")],
                     by = c("dex", "coin")) |>
    dplyr::left_join(vol, by = c("dex", "coin")) |>
    dplyr::left_join(dex_params, by = "coin") |>
    dplyr::left_join(spread, by = c("dex", "coin")) |>
    dplyr::left_join(etf, by = "coin")
  # A market with no snapshot row has no spread status after the join: say so.
  base$spread_status[is.na(base$spread_status)] <- "INDETERMINATE: no 5-minute snapshots for this market"
  base$vol_status <- ifelse(!is.na(base$vol_365), "ok",
                            ifelse(is.na(base$n_bars), "NA: no traded daily bar for this market",
                                   "NA: fewer than 2 consecutive daily returns"))
  is_builder <- base$dex != ""
  base$fee_multiplier <- hl_fee_multiplier(is_builder, base$deployer_fee_scale,
                                           ifelse(is.na(base$growth_mode), FALSE, base$growth_mode))
  base$round_trip_taker_bps <- hl_round_trip_taker_bps(taker, base$fee_multiplier)
  base$fee_status <- ifelse(is.na(base$round_trip_taker_bps),
                            ifelse(is.na(base$sz_decimals), "NA: market parameters not read",
                                   "NA: deployer fee scale not in the reply"), "ok")
  base$impact_notional_usd <- .hl_cob_impact_notional(base$coin, base$dex, cfg$impact_notional)
  base$impact_notional_note <- ifelse(is.na(base$impact_notional_usd),
                                      "not stated for builder-deployed markets", "contract specifications")
  mn <- hl_min_notional(base$sz_decimals, base$last_close)
  base$min_notional_usd <- mn$min_notional_usd
  base$min_order_status <- ifelse(!is.na(base$min_notional_usd), "ok",
                                  ifelse(is.na(base$sz_decimals), "NA: market parameters not read",
                                         "NA: no traded close to price one size step"))
  base$baseline_long <- ifelse(is.na(base$multiplier), NA_real_,
                               hl_cob_interest_baseline(base$multiplier, base$interest_per_8h))
  base$baseline_status <- ifelse(
    !is.na(base$baseline_long), "ok",
    ifelse(!is_builder, "NA: core perp, another funding formula (not modelled)",
           "NA: funding multiplier not yet published (perp_dex_params)"))

  full <- dplyr::left_join(base, funding_all[c("dex", "coin", "window", "start", "end", "n_days",
                                                "mean", "mean_lo", "mean_hi", "median", "median_lo",
                                                "median_hi", "status")],
                            by = c("dex", "coin"))
  names(full)[names(full) == "status"] <- "funding_status"
  # A market with no funding rows is kept, with its window and status stated, not dropped.
  nofund <- is.na(full$window)
  full$window[nofund] <- "since_listing"
  full$funding_status[nofund] <- "INDETERMINATE: no traded bar for this market, so no funding window"
  # A window that starts before the market's dex changed its funding multiplier mixes two
  # formulas (hl_cob_windows() calls them not comparable), so the baseline is not subtracted.
  # The date has one home: the funding_change config.
  fc <- cfg$funding_change
  full$change_date <- as.Date(fc$change_date)[match(full$dex, fc$dex)]
  full$pre_change <- !is.na(full$change_date) & !is.na(full$start) & full$start < full$change_date
  both <- lapply(c("long", "short"), function(side) {
    x <- full
    x$side <- side
    # Order-book depth of the OPENING trade: a long buys, a short sells. The book is collected
    # for the liquid set only, so every market of this table is a candidate.
    open_dir <- if (side == "long") "buy" else "sell"
    key <- paste(x$dex, x$coin, sep = "\r")
    x$book_spread_bps <- NA_real_
    for (s in .HL_COB_DEPTH_SIZES_USD) {
      d <- if (is.null(depth)) NULL else depth[depth$side == open_dir & depth$size_usd == s, ]
      j <- if (is.null(d)) rep(NA_integer_, nrow(x)) else match(key, paste(d$dex, d$coin, sep = "\r"))
      x[[.hl_cob_book_col("med", s)]] <- if (is.null(d)) NA_real_ else d$cost_median_bps[j]
      x[[.hl_cob_book_col("p90", s)]] <- if (is.null(d)) NA_real_ else d$cost_p90_bps[j]
      x[[.hl_cob_book_col("status", s)]] <- if (is.null(d)) {
        "NA: order-book snapshots not published yet"
      } else ifelse(is.na(j), "NA: no order-book snapshots for this market", d$status[j])
      if (!is.null(d) && s == .HL_COB_DEPTH_SIZES_USD[1L]) x$book_spread_bps <- d$spread_median_bps[j]
    }
    sgn <- if (side == "long") 1 else -1
    lo <- if (side == "long") x$mean_lo else -x$mean_hi
    hi <- if (side == "long") x$mean_hi else -x$mean_lo
    x$funding_paid <- sgn * x$mean
    x$funding_paid_lo <- lo
    x$funding_paid_hi <- hi
    x$funding_median_paid <- sgn * x$median
    x$baseline_paid <- sgn * x$baseline_long
    x$funding_above_baseline <- ifelse(x$pre_change, NA_real_, x$funding_paid - x$baseline_paid)
    x$above_baseline_status <- ifelse(
      x$baseline_status != "ok", x$baseline_status,
      ifelse(x$pre_change,
             paste0("NA: window starts before the funding multiplier change of ", format(x$change_date)),
             ifelse(!is.na(x$funding_above_baseline), "ok",
                    ifelse(grepl("^INDETERMINATE", x$funding_status), x$funding_status,
                           "NA: funding mean not available"))))
    x$carry_per_vol <- x$funding_paid / x$vol_365
    x$carry_per_vol_lo <- lo / x$vol_365
    x$carry_per_vol_hi <- hi / x$vol_365
    x$etf_cost <- mapply(function(rf, dy, er) {
      hl_etf_route_cost(side, rf, dy, er, borrow = borrow)
    }, x$rf, x$distribution_yield, x$expense_ratio)
    x$etf_status <- ifelse(is.na(x$etf), "NA: no matching ETF mapped",
                           ifelse(!is.na(x$etf_reason), paste0("NA: ", x$etf_reason),
                                  ifelse(is.na(x$etf_cost) & side == "short",
                                         "NA: no source for the borrow cost of a short", "ok")))
    x
  })
  out <- dplyr::bind_rows(both)
  out[order(out$rank, out$window, out$side), ]
}

#' Display columns of the cost-of-beta table for one side and one funding window
#'
#' Percent and basis-point columns are formatted as text here so the page holds no
#' arithmetic; a cell that is NA shows its status instead of a blank.
#' @param tbl [hl_cob_build_table()].
#' @param side "long" or "short".
#' @param window One of the table's windows.
#' @return Data frame, one row per market, ordered by rank.
#' @noRd
hl_cob_page_table <- function(tbl, side = c("long", "short"), window = "since_listing") {
  side <- match.arg(side)
  x <- tbl[tbl$side == side & tbl$window == window, ]
  pct <- function(v) ifelse(is.na(v), NA_character_, sprintf("%.1f%%", 100 * v))
  num <- function(v, d = 2) ifelse(is.na(v), NA_character_, formatC(v, format = "f", digits = d))
  rng <- function(lo, hi) ifelse(is.na(lo) | is.na(hi), NA_character_,
                                 sprintf("%.1f%% to %.1f%%", 100 * lo, 100 * hi))
  # Why a funding figure is missing: the INDETERMINATE reason, else a generic one.
  funding_why <- ifelse(grepl("^INDETERMINATE", x$funding_status), x$funding_status,
                        "NA: funding not available")
  spread <- function(v, what) {
    ifelse(x$spread_status != "ok", x$spread_status,
           ifelse(is.na(v), paste0("NA: no ", what, " snapshots"), num(v, 1)))
  }
  out <- data.frame(
    market = x$coin, class = x$asset_class, rank = x$rank, selection = x$selection,
    days = x$n_days,
    funding_a_year = ifelse(grepl("^INDETERMINATE", x$funding_status), x$funding_status, pct(x$funding_paid)),
    funding_90pct_interval = ifelse(is.na(x$funding_paid_lo) | is.na(x$funding_paid_hi), funding_why,
                                    rng(x$funding_paid_lo, x$funding_paid_hi)),
    volatility = ifelse(is.na(x$vol_365), x$vol_status, pct(x$vol_365)),
    funding_per_volatility = ifelse(is.na(x$carry_per_vol),
                                    ifelse(is.na(x$vol_365), x$vol_status, funding_why),
                                    num(x$carry_per_vol)),
    above_interest_baseline = ifelse(is.na(x$funding_above_baseline), x$above_baseline_status,
                                     pct(x$funding_above_baseline)),
    round_trip_taker_bps = ifelse(is.na(x$round_trip_taker_bps), x$fee_status, num(x$round_trip_taker_bps, 1)),
    spread_weekday_bps = spread(x$spread_weekday_bps, "weekday"),
    spread_weekend_bps = spread(x$spread_weekend_bps, "weekend"),
    impact_notional_usd = ifelse(is.na(x$impact_notional_usd), x$impact_notional_note,
                                 formatC(x$impact_notional_usd, format = "d", big.mark = ",")),
    min_order_usd = ifelse(is.na(x$min_notional_usd), x$min_order_status, num(x$min_notional_usd, 2)),
    etf = ifelse(is.na(x$etf), "no ETF mapped", x$etf),
    etf_cost_a_year = ifelse(x$etf_status == "ok", pct(x$etf_cost), x$etf_status),
    stringsAsFactors = FALSE
  )
  # Order-book columns (#1103), after the 5-minute spreads: the quoted spread, then the cost of
  # the opening trade at each fixed size, "median (90th percentile)" in bps against mid.
  book <- data.frame(book_spread_bps = ifelse(is.na(x$book_spread_bps), x[[.hl_cob_book_col("status", .HL_COB_DEPTH_SIZES_USD[1L])]],
                                              num(x$book_spread_bps, 2)),
                     stringsAsFactors = FALSE)
  for (s in .HL_COB_DEPTH_SIZES_USD) {
    med <- x[[.hl_cob_book_col("med", s)]]
    p90 <- x[[.hl_cob_book_col("p90", s)]]
    book[[sprintf("book_cost_%s_usd_bps", format(s, scientific = FALSE, trim = TRUE))]] <- ifelse(
      is.na(med), x[[.hl_cob_book_col("status", s)]],
      ifelse(is.na(p90), paste0(num(med, 1), " (90th pct: book too thin)"),
             paste0(num(med, 1), " (90th pct ", num(p90, 1), ")")))
  }
  at <- match("spread_weekend_bps", names(out))
  out <- cbind(out[seq_len(at)], book, out[-seq_len(at)])
  out[order(out$rank), ]
}

# ── Page prose helpers: every statement is read from a target, never typed ───

# "negative", "positive" or "zero"; NA stays "not available".
.hl_cob_sign_word <- function(v) {
  ifelse(is.na(v), "not available", ifelse(v < 0, "negative", ifelse(v > 0, "positive", "zero")))
}

#' The CMR sentence of the page, from the verdict and the cost-sensitivity target
#'
#' The strategy's verdict and the signs of its leaderboard and own-cost net CAGR are read
#' from the targets, so the text cannot contradict them.
#' @param cmr The `cmr_cost_sensitivity` target (basis, net_cagr).
#' @param verdict The `strategy_verdict` target (strategy_id, verdict), or NULL.
#' @param id The strategy's `code_name`.
#' @return Character scalar.
#' @noRd
hl_cob_cmr_sentence <- function(cmr, verdict, id = "cmr") {
  v <- if (is.null(verdict)) NA_character_ else verdict$verdict[match(id, verdict$strategy_id)]
  lb <- cmr$net_cagr[match("leaderboard", cmr$basis)]
  own <- cmr$net_cagr[match("own_cost", cmr$basis)]
  fmt <- function(x) if (is.na(x)) "n/a" else sprintf("%.1f%%", 100 * x)
  sprintf(
    "CMR (commodity mean reversion) has the verdict %s. Its leaderboard net CAGR is %s (%s) while its own-cost series is %s (%s).",
    if (is.na(v)) "not available" else v, fmt(lb), .hl_cob_sign_word(lb), fmt(own), .hl_cob_sign_word(own))
}

#' The multiplier-change sentence of the page, from the config table
#' @param funding_change The `funding_change` config: dex, change_date.
#' @return Character scalar (empty when there is no row).
#' @noRd
hl_cob_change_sentence <- function(funding_change) {
  if (is.null(funding_change) || nrow(funding_change) == 0L) return("")
  paste(sprintf("Before %s the `%s` exchange computed funding with a different multiplier,",
                format(as.Date(funding_change$change_date)), funding_change$dex), collapse = " ")
}

#' Strategy legs missing from the liquid set, for the page
#' @param missing_legs `hl_cob_notes$missing_legs`: coin, reason.
#' @return Data frame (coin, reason); zero rows when every leg is present.
#' @noRd
hl_cob_missing_legs_table <- function(missing_legs) {
  if (is.null(missing_legs) || nrow(missing_legs) == 0L) {
    return(data.frame(coin = character(), reason = character(), stringsAsFactors = FALSE))
  }
  data.frame(coin = missing_legs$coin, reason = missing_legs$reason, stringsAsFactors = FALSE)
}
