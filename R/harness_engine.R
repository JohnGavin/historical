# Research harness, part 1 (#1270): the engine and the one trend strategy.
#
# Timing. A weight DECIDED at the close of bar t is FILLED at the close of bar t + delay
# (delay >= 1; 0 would be a fill at the price the decision was made on, so it aborts) and
# first EARNS the return from close t + delay to close t + delay + 1. Returns are simple.
# Weights drift between rebalances. A trade costs |change in weight| x (fee + half spread),
# taken off the return of the fill day; after a trade the weights are exactly the target.
# Funding: a positive rate means longs pay shorts (R/hl_cob_inputs.R, hl_cob_annualise_funding()),
# so a position of weight w pays w x funding that day (a short, w < 0, receives it).
# Trades worth less than the venue minimum at `capital` are skipped (no trade, no cost).
# A held position with a missing return or missing funding aborts. A market whose bars
# end while held exits at its last close, with cost, and the exit is reported.
#
# This engine is new. The older engines (log returns summed across coins, no funding, no
# delay argument) are left as they are.
#
# Source R/glossary.R, R/plan_partitions.R and R/hl_cob_inputs.R before this file.

#' Run one weight path through prices, costs and funding
#'
#' @param weights Matrix (rows = dates, columns = markets) of target weights decided at
#'   each bar's close. A row that is all NA means "no decision at this bar".
#' @param prices List: `close` and `funding`, matrices shaped like `weights`
#'   (row names = ISO dates, column names = markets).
#' @param costs Named numeric: cost per unit of notional traded, per market.
#' @param delay Whole number >= 1: bars between decision and fill.
#' @param capital Account size in US dollars (only to apply the minimum trade).
#' @param min_trade_usd Smallest trade the venue accepts.
#' @return List: `daily` (date, net, price_return, funding_cost, trade_cost, turnover,
#'   n_skipped), `exits` (market, date), `weights_end`.
#' @noRd
hx_run <- function(weights, prices, costs, delay, capital,
                   min_trade_usd = .HL_COB_MIN_ORDER_USD) {
  close <- prices$close; funding <- prices$funding
  ok_mat <- function(x) is.matrix(x) && is.numeric(x)
  if (!ok_mat(weights) || !ok_mat(close) || !ok_mat(funding) ||
      !identical(dim(weights), dim(close)) || !identical(dim(funding), dim(close)) ||
      !identical(dimnames(weights), dimnames(close)) ||
      !identical(dimnames(funding), dimnames(close))) {
    cli::cli_abort(c("x" = "{.arg weights}, close and funding must be numeric matrices of one shape and dimnames."))
  }
  if (!is.numeric(delay) || length(delay) != 1L || is.na(delay) || delay < 1 ||
      delay != round(delay)) {
    cli::cli_abort(c(
      "x" = "{.arg delay} must be a whole number of at least 1.",
      "i" = "Got {.val {delay}}. A fill at the close the decision was made on is not possible."
    ))
  }
  delay <- as.integer(delay)
  cols <- colnames(close); dates <- as.Date(rownames(close))
  if (is.null(cols) || anyNA(dates) || is.unsorted(dates, strictly = TRUE)) {
    cli::cli_abort(c("x" = "Matrices need market column names and strictly increasing ISO-date row names."))
  }
  if (!is.numeric(costs) || !setequal(names(costs), cols) || anyNA(costs) || any(costs < 0)) {
    cli::cli_abort(c("x" = "{.arg costs} must be non-negative numbers named for every market."))
  }
  costs <- costs[cols]
  if (!is.numeric(capital) || length(capital) != 1L || is.na(capital) || capital <= 0) {
    cli::cli_abort(c("x" = "{.arg capital} must be one positive number."))
  }
  row_na <- rowSums(is.na(weights))
  if (any(row_na != 0L & row_na != ncol(weights))) {
    cli::cli_abort(c("x" = "A weight row must be all numbers (a decision) or all NA (none)."))
  }
  n <- nrow(close); m <- ncol(close)
  last_idx <- vapply(seq_len(m), function(j) {
    k <- which(!is.na(close[, j])); if (length(k) == 0L) 0L else max(k)
  }, integer(1))

  w <- stats::setNames(numeric(m), cols)
  out <- data.frame(date = dates, net = 0, price_return = 0, funding_cost = 0,
                    trade_cost = 0, turnover = 0, n_skipped = 0L)
  exits <- list()
  for (i in seq_len(n)) {
    gross <- 0; fund <- 0; w_d <- w
    if (i > 1L) {
      held <- which(w != 0)
      if (length(held) > 0L) {
        r <- close[i, held] / close[i - 1L, held] - 1
        f <- funding[i, held]
        if (anyNA(r) || anyNA(f)) {
          what <- if (anyNA(r)) "return" else "funding"
          j <- held[is.na(if (what == "return") r else f)][1L]
          cli::cli_abort(c(
            "x" = "A held position has a missing {what}: {.val {cols[j]}} on {.val {format(dates[i])}}.",
            "i" = "A gap while holding is never filled or treated as zero."
          ))
        }
        gross <- sum(w[held] * r); fund <- sum(w[held] * f)
        if (1 + gross - fund <= 0) {
          cli::cli_abort(c("x" = "The account is wiped out on {.val {format(dates[i])}}."))
        }
        w_d[held] <- w[held] * (1 + r) / (1 + gross - fund)
      }
    }
    trade_cost <- 0; turnover <- 0; skipped <- 0L; w_new <- w_d
    src <- i - delay
    if (src >= 1L && row_na[src] == 0L) {
      target <- weights[src, ]
      bad <- which(target != 0 & is.na(close[i, ]))
      if (length(bad) > 0L) {
        cli::cli_abort(c(
          "x" = "A target weight on {.val {cols[bad[1L]]}} has no price at its fill date {.val {format(dates[i])}}."
        ))
      }
      trade <- target - w_d
      small <- trade != 0 & abs(trade) * capital < min_trade_usd
      skipped <- sum(small)
      trade[small] <- 0
      trade_cost <- sum(abs(trade) * costs)
      turnover <- sum(abs(trade))
      traded <- trade != 0
      w_new[traded] <- target[traded]
    }
    gone <- which(last_idx == i & i < n & w_new != 0)
    for (j in gone) {
      trade_cost <- trade_cost + abs(w_new[j]) * costs[j]
      turnover <- turnover + abs(w_new[j])
      w_new[j] <- 0
      exits[[length(exits) + 1L]] <- data.frame(market = cols[j], date = dates[i])
    }
    out$price_return[i] <- gross; out$funding_cost[i] <- fund
    out$trade_cost[i] <- trade_cost; out$turnover[i] <- turnover
    out$n_skipped[i] <- skipped
    out$net[i] <- gross - fund - trade_cost
    w <- w_new
  }
  list(
    daily = tibble::as_tibble(out),
    exits = if (length(exits) == 0L) data.frame(market = character(), date = as.Date(character()))
            else do.call(rbind, exits),
    weights_end = w
  )
}

# ── The one strategy: long when the trailing return is above zero, else flat ──────────────

# Strategy names a study may use, with the grid parameters each needs (one home).
.HX_STRATEGIES <- list(trend_sign = list(params = "lookback"))

#' Bars a strategy needs before the window starts
#' @noRd
hx_warmup <- function(study) {
  if (!study$strategy %in% names(.HX_STRATEGIES)) {
    cli::cli_abort(c("x" = "Unknown strategy {.val {study$strategy}}.",
                     "i" = "Known: {.val {names(.HX_STRATEGIES)}}."))
  }
  need <- .HX_STRATEGIES[[study$strategy]]$params
  if (!setequal(names(study$params), need)) {
    cli::cli_abort(c("x" = "Strategy {.val {study$strategy}} takes the parameters {.val {need}}, not {.val {names(study$params)}}."))
  }
  as.integer(max(study$params$lookback))
}

#' Fee of one taker trade (base tier of the committed fee table)
#' @noRd
hx_fee_taker <- function(study) {
  fees <- hl_cob_read_config(hl_cob_config_paths())$fee_schedule
  k <- which(fees$tier == study$fee_tier)
  if (length(k) != 1L) {
    cli::cli_abort(c("x" = "Fee tier {.val {study$fee_tier}} is not exactly once in the committed fee table."))
  }
  fees$taker_rate[k]
}

#' Cost per unit traded for each market (fee + half spread of its class) x a multiplier
#' @noRd
hx_costs <- function(panel, study, fee, mult) {
  cls <- panel$class
  hs <- unlist(study$half_spread_bps)
  if (!all(cls %in% names(hs))) {
    cli::cli_abort(c("x" = "{.field half_spread_bps} has no value for the class{?es} {.val {setdiff(cls, names(hs))}}."))
  }
  stats::setNames((fee + hs[cls] / 1e4) * mult, names(cls))
}

#' The panel of one study: daily matrices and the markets eligible at each month start
#'
#' Reads bars from `warm-up` days before the window to its end. For "liquid_crypto" the set
#' of markets is chosen at each month start from bars before that date ([hx_markets_asof()]).
#' @param tables From [hx_read_tables()].
#' @param study From [hx_read_study()].
#' @param rule From [hx_read_rule()].
#' @return List: dates, close, funding (matrices), coins, class, eligible (months x coins),
#'   n_eligible (per month start), n_slots, gaps, missing_funding, partial_funding.
#' @noRd
hx_build_panel <- function(tables, study, rule) {
  warm <- hx_warmup(study)
  months <- seq(as.Date(format(study$from, "%Y-%m-01")), study$to, by = "month")
  if (identical(study$markets, "liquid_crypto")) {
    sets <- lapply(months, function(ms) {
      a <- hx_markets_asof(tables$daily, tables$markets, ms, rule, tables$cut)
      a$coin[a$asset_class == "crypto"]
    })
    n_slots <- as.integer(rule$crypto_top_n)
  } else {
    sets <- rep(list(study$markets), length(months))
    n_slots <- length(study$markets)
  }
  names(sets) <- format(months)
  coins <- sort(unique(unlist(sets)))
  if (length(coins) == 0L) {
    cli::cli_abort(c("x" = "No market is eligible at any month start of the window."))
  }
  read_from <- study$from - warm - 1L
  dates <- seq(read_from, study$to, by = "day")
  close <- funding <- matrix(NA_real_, length(dates), length(coins),
                             dimnames = list(format(dates), coins))
  gaps <- missing_f <- partial_f <- integer()
  for (cn in coins) {
    p <- hx_prices(cn, "1d", read_from, study$to, tables$version, tables = tables)
    k <- match(p$date, dates)
    close[k, cn] <- p$close
    funding[k, cn] <- p$funding
    gaps[cn] <- length(attr(p, "gaps"))
    missing_f[cn] <- length(attr(p, "missing_funding"))
    partial_f[cn] <- length(attr(p, "partial_funding"))
  }
  eligible <- matrix(FALSE, length(months), length(coins), dimnames = list(format(months), coins))
  for (ms in names(sets)) eligible[ms, sets[[ms]]] <- TRUE
  cls <- tables$markets$asset_class[match(coins, tables$markets$coin)]
  cls[is.na(cls)] <- "unclassified"
  list(dates = dates, close = close, funding = funding, coins = coins,
       class = stats::setNames(cls, coins), eligible = eligible,
       n_eligible = stats::setNames(vapply(sets, length, integer(1)), names(sets)),
       n_slots = n_slots, gaps = gaps, missing_funding = missing_f, partial_funding = partial_f)
}

#' Weights decided at the close of each rebalance day
#'
#' On every `horizon`-th window day, each market eligible at that month's start gets
#' 1 / n_slots when `signal` is FALSE (the benchmark), or when its trailing `lookback`-day
#' return is above zero (the strategy); otherwise 0. Empty slots are cash. Only closes up to
#' the decision day are used. An eligible market with no close on the decision day or
#' `lookback` days earlier aborts.
#' @return Matrix shaped like `panel$close`; rows that are not decisions are NA.
#' @noRd
hx_trend_weights <- function(panel, study, lookback, horizon, signal = TRUE) {
  close <- panel$close
  W <- matrix(NA_real_, nrow(close), ncol(close), dimnames = dimnames(close))
  win <- which(panel$dates >= study$from & panel$dates <= study$to)
  for (t in win[seq(1L, length(win), by = horizon)]) {
    el <- panel$eligible[format(panel$dates[t], "%Y-%m-01"), ]
    on <- el
    if (signal) {
      if (t - lookback < 1L) {
        cli::cli_abort(c("x" = "Not enough bars before {.val {format(panel$dates[t])}} for a {lookback}-day look-back."))
      }
      ret <- close[t, ] / close[t - lookback, ] - 1
      if (any(el & is.na(ret))) {
        cli::cli_abort(c(
          "x" = "An eligible market has no close on {.val {format(panel$dates[t])}} or {lookback} days earlier.",
          "i" = "Market: {.val {names(ret)[el & is.na(ret)][1]}}."
        ))
      }
      on <- el & ret > 0
    }
    W[t, ] <- ifelse(on, 1 / panel$n_slots, 0)
  }
  W
}

#' Run every trial and its benchmark, but only once the log holds exactly this study's trials
#'
#' The check re-reads the research log ([hx_assert_logged()]); there is no flag that skips it.
#' A benchmark is the same markets held at 1 / n_slots, reset on the same schedule, with the
#' same funding, costs, delay and capital; one run per (horizon, cost, delay).
#' @return List: strategy (named by trial id), benchmark (named by bench_key), bench_key
#'   (one per trial), dates (the window).
#' @noRd
hx_run_study <- function(study, trials, panel, base_dir = NULL) {
  hx_assert_logged(study, trials, base_dir)
  fee <- hx_fee_taker(study)
  win <- panel$dates >= study$from & panel$dates <= study$to
  px <- list(close = panel$close[win, , drop = FALSE], funding = panel$funding[win, , drop = FALSE])
  run_one <- function(lookback, horizon, signal, cost, delay) {
    W <- hx_trend_weights(panel, study, lookback, horizon, signal)[win, , drop = FALSE]
    hx_run(W, px, hx_costs(panel, study, fee, cost), delay, study$capital_usd)
  }
  strat <- lapply(seq_len(nrow(trials)), function(i) {
    s <- trials$settings[[i]]
    run_one(s$lookback, s$horizon, TRUE, s$cost, s$delay)
  })
  names(strat) <- trials$trial_id
  bkey <- paste(trials$horizon, trials$cost, trials$delay, sep = "|")
  bench <- list()
  for (k in unique(bkey)) {
    i <- match(k, bkey); s <- trials$settings[[i]]
    # the benchmark does not look back: any lookback gives the same weights
    bench[[k]] <- run_one(s$lookback, s$horizon, FALSE, s$cost, s$delay)
  }
  list(strategy = strat, benchmark = bench, bench_key = bkey, dates = panel$dates[win])
}
