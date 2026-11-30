# Cost-of-beta table assembly (#1105): pure functions that turn the parsed inputs of
# R/hl_cob_inputs.R into one row per market x side x funding window. Nothing is fetched here.
# Every number on the page comes from the table this builds; a cell that cannot be known
# is NA with its reason in a status column, never a zero.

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
  m$etf_reason <- dplyr::case_when(
    is.na(m$expense_ratio) ~ "no expense ratio read for this ETF",
    is.na(m$distribution_yield) & !is.na(m$yield_reason) ~ m$yield_reason,
    is.na(m$distribution_yield) ~ "distribution yield not computed for this ETF",
    is.na(m$rf) ~ ifelse(is.na(rf_reason), "risk-free rate unavailable", rf_reason),
    TRUE ~ NA_character_
  )
  m[c("coin", "etf", "etf_kind", "expense_ratio", "distribution_yield", "rf", "etf_reason")]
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
#' @param borrow Borrow cost of a short ETF, or NA when there is no source.
#' @return Tibble.
#' @noRd
hl_cob_build_table <- function(set, funding_all, vol, params, dex_params, spread, cfg, etf,
                               borrow = NA_real_) {
  taker <- cfg$fee_schedule$taker_rate[cfg$fee_schedule$tier == 0]
  if (length(taker) != 1L) {
    cli::cli_abort(c("x" = "The fee schedule needs exactly one tier-0 row."))
  }
  base <- set[c("dex", "coin", "rank", "selection", "traded_value_median_usd")] |>
    dplyr::left_join(params[c("dex", "coin", "sz_decimals", "growth_mode", "deployer_fee_scale")],
                     by = c("dex", "coin")) |>
    dplyr::left_join(vol, by = c("dex", "coin")) |>
    dplyr::left_join(dex_params, by = "coin") |>
    dplyr::left_join(spread, by = c("dex", "coin")) |>
    dplyr::left_join(etf, by = "coin")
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
  full$funding_status[nofund] <- "INDETERMINATE: no funding rows for this market"
  both <- lapply(c("long", "short"), function(side) {
    x <- full
    x$side <- side
    sgn <- if (side == "long") 1 else -1
    lo <- if (side == "long") x$mean_lo else -x$mean_hi
    hi <- if (side == "long") x$mean_hi else -x$mean_lo
    x$funding_paid <- sgn * x$mean
    x$funding_paid_lo <- lo
    x$funding_paid_hi <- hi
    x$funding_median_paid <- sgn * x$median
    x$baseline_paid <- sgn * x$baseline_long
    x$funding_above_baseline <- x$funding_paid - x$baseline_paid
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
  out <- data.frame(
    market = x$coin, rank = x$rank, selection = x$selection,
    days = x$n_days,
    funding_a_year = ifelse(grepl("^INDETERMINATE", x$funding_status), x$funding_status, pct(x$funding_paid)),
    funding_90pct_interval = rng(x$funding_paid_lo, x$funding_paid_hi),
    volatility = pct(x$vol_365),
    funding_per_volatility = num(x$carry_per_vol),
    above_interest_baseline = ifelse(is.na(x$funding_above_baseline), x$baseline_status, pct(x$funding_above_baseline)),
    round_trip_taker_bps = ifelse(is.na(x$round_trip_taker_bps), x$fee_status, num(x$round_trip_taker_bps, 1)),
    spread_weekday_bps = ifelse(x$spread_status == "ok", num(x$spread_weekday_bps, 1), x$spread_status),
    spread_weekend_bps = ifelse(x$spread_status == "ok", num(x$spread_weekend_bps, 1), x$spread_status),
    impact_notional_usd = ifelse(is.na(x$impact_notional_usd), x$impact_notional_note,
                                 formatC(x$impact_notional_usd, format = "d", big.mark = ",")),
    min_order_usd = num(x$min_notional_usd, 2),
    etf = x$etf,
    etf_cost_a_year = ifelse(x$etf_status == "ok", pct(x$etf_cost), x$etf_status),
    stringsAsFactors = FALSE
  )
  out[order(out$rank), ]
}
