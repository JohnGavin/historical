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
# A held position with a missing return or missing funding aborts; so does a target on a
# market with no close at its fill date, when the market has later bars (a gap in the middle
# of a series is never filled). A market whose bars END (no later bar at all) exits at its
# last close, with cost, and the exit is reported; after its last bar it is cash in both
# arms ([hx_trend_weights()]), and a weight decided on or before the last bar whose fill date
# is after it is not filled and is counted (n_unfilled). The end of the study window is not
# an end of bars: a market with a close on the last window day never exits.
# Before the run, [hx_preflight()] finds from the data alone every (market, date) at which
# this engine would abort, so the study is not logged when it cannot finish.
#
# This engine is new. The older engines (log returns summed across coins, no funding, no
# delay argument) are left as they are.
#
# Source R/glossary.R, R/plan_partitions.R and R/hl_cob_inputs.R before this file.

#' Row index of each market's last bar (0 when it has none)
#' @param close Matrix (rows = dates, columns = markets).
#' @noRd
hx_last_bar <- function(close) {
  vapply(seq_len(ncol(close)), function(j) {
    k <- which(!is.na(close[, j])); if (length(k) == 0L) 0L else max(k)
  }, integer(1))
}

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
#'   n_skipped, n_unfilled), `exits` (market, date), `weights_end`.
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
  last_idx <- hx_last_bar(close)

  w <- stats::setNames(numeric(m), cols)
  out <- data.frame(date = dates, net = 0, price_return = 0, funding_cost = 0,
                    trade_cost = 0, turnover = 0, n_skipped = 0L, n_unfilled = 0L)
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
    trade_cost <- 0; turnover <- 0; skipped <- 0L; unfilled <- 0L; w_new <- w_d
    src <- i - delay
    if (src >= 1L && row_na[src] == 0L) {
      target <- weights[src, ]
      no_px <- target != 0 & is.na(close[i, ])
      # no close and no later bar: the market has stopped trading, the weight is not filled
      stopped <- no_px & i > last_idx
      bad <- which(no_px & !stopped)
      if (length(bad) > 0L) {
        cli::cli_abort(c(
          "x" = "A target weight on {.val {cols[bad[1L]]}} has no price at its fill date {.val {format(dates[i])}}.",
          "i" = "The market has later bars, so this is a gap, not the end of its trading."
        ))
      }
      unfilled <- sum(stopped)
      target[stopped] <- w_d[stopped]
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
    out$n_unfilled[i] <- unfilled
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
#'   n_eligible (per month start), n_slots, gaps, missing_funding, partial_funding (counts
#'   per coin over the study window only, as in the dry run's [hx_data_completeness()]),
#'   completeness (that table), faults (market-selection window bars with a missing close or
#'   volume for a crypto coin that would pass the floor without them).
#' @noRd
hx_build_panel <- function(tables, study, rule) {
  warm <- hx_warmup(study)
  months <- seq(as.Date(format(study$from, "%Y-%m-01")), study$to, by = "month")
  faults <- list()
  if (identical(study$markets, "liquid_crypto")) {
    .hx_need_rule(study)
    if (!identical(hx_canonical_json(study$market_rule), hx_canonical_json(hx_rule_canonical(rule)))) {
      cli::cli_abort(c(
        "x" = "The market rule used to choose the markets is not the one the study carries.",
        "i" = "The study hash covers the rule, so a different rule is a different study."
      ))
    }
    sets <- lapply(months, function(ms) {
      a <- hx_markets_asof(tables$daily, tables$markets, ms, rule, tables$cut)
      f <- attr(a, "faults")
      cls <- tables$markets$asset_class[match(f$coin, tables$markets$coin)]
      f <- f[!is.na(cls) & cls == "crypto", , drop = FALSE]
      if (nrow(f) > 0L) faults[[length(faults) + 1L]] <<- cbind(month = format(ms), f)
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
  for (cn in coins) {
    p <- hx_prices(cn, "1d", read_from, study$to, tables$version, tables = tables)
    k <- match(p$date, dates)
    close[k, cn] <- p$close
    funding[k, cn] <- p$funding
  }
  # counts for the window only (never the warm-up), by the same function as the dry run
  comp <- hx_data_completeness(tables, coins, study$from, study$to)
  gaps <- stats::setNames(comp$n_gaps, comp$coin)
  missing_f <- stats::setNames(comp$n_missing_funding, comp$coin)
  partial_f <- stats::setNames(comp$n_partial_funding, comp$coin)
  eligible <- matrix(FALSE, length(months), length(coins), dimnames = list(format(months), coins))
  for (ms in names(sets)) eligible[ms, sets[[ms]]] <- TRUE
  cls <- tables$markets$asset_class[match(coins, tables$markets$coin)]
  cls[is.na(cls)] <- "unclassified"
  list(dates = dates, close = close, funding = funding, coins = coins,
       class = stats::setNames(cls, coins), eligible = eligible,
       n_eligible = stats::setNames(as.integer(lengths(sets)), names(sets)),
       n_slots = n_slots, gaps = gaps, missing_funding = missing_f, partial_funding = partial_f,
       completeness = comp,
       faults = if (length(faults) == 0L) {
         data.frame(month = character(), coin = character(), date = as.Date(character()),
                    field = character())
       } else do.call(rbind, faults))
}

#' Weights decided at the close of each rebalance day
#'
#' On every `horizon`-th window day, each market eligible at that month's start gets
#' 1 / n_slots when `signal` is FALSE (the benchmark), or when its trailing `lookback`-day
#' return is above zero (the strategy); otherwise 0. Empty slots are cash. Only closes up to
#' the decision day are used. An eligible market with no close on the decision day or
#' `lookback` days earlier aborts, unless the decision day is after the market's last bar
#' (the market has stopped trading): then its weight is 0 in both arms. A weight decided on
#' or before the last bar is what it always was; the only thing that uses the later data is
#' this choice between an abort and cash, never a decision.
#' @return Matrix shaped like `panel$close`; rows that are not decisions are NA.
#' @noRd
hx_trend_weights <- function(panel, study, lookback, horizon, signal = TRUE) {
  close <- panel$close
  W <- matrix(NA_real_, nrow(close), ncol(close), dimnames = dimnames(close))
  win <- which(panel$dates >= study$from & panel$dates <= study$to)
  last <- hx_last_bar(close)
  for (t in win[seq(1L, length(win), by = horizon)]) {
    el <- panel$eligible[format(panel$dates[t], "%Y-%m-01"), ] & t <= last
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


# ── Preflight: everything that could abort the run, found from the data alone ─────────────
#
# A study is logged once and the log is append-only, so a run that aborts after logging
# leaves a study that can never be corrected. The preflight therefore works out, WITHOUT any
# return, which (market, date) cells the engine would need a close or a funding row for, and
# lists those that have none.
#
# The cells come from masks of held / not held, replayed with the engine's own timing: a
# weight decided on day s is filled on day s + delay; from the next day the market is held
# and needs a close and a funding row each day, until a later fill or the end of its bars
# takes it out. A coin that left the eligible set at a month start is therefore still held
# until the next rebalance day (up to `horizon` days) plus `delay` days.
# Trades are assumed to happen (the venue minimum skips a trade only when a drifted weight
# is below it; that cannot add a held market, it can only keep an exited one for as long as
# its weight stays under about 0.1 per cent, which needs a loss of 99 per cent, so it is not
# modelled). The benchmark holds every market the strategy can hold (its weights are 1 /
# n_slots on the whole eligible set, the strategy's on a subset, both reset on the same days
# with the same fills), so checking the benchmark covers both arms; the tests check this.

#' Cells at which the engine would abort for one weight matrix and one delay
#'
#' @param W,close,funding Matrices of one shape over the run window (as [hx_run()] takes).
#' @param delay Whole number >= 1.
#' @return Data frame: market, date, what ("no close while held", "no funding while held"
#'   or "no close at fill"); zero rows when the run cannot abort on data. Attribute `held`:
#'   logical matrix shaped like `close`, TRUE where the market is held at the start of the day.
#' @noRd
hx_exposure_problems <- function(W, close, funding, delay) {
  n <- nrow(close); cols <- colnames(close); dates <- as.Date(rownames(close))
  last <- hx_last_bar(close)
  decided <- rowSums(is.na(W)) == 0L
  on <- rep(FALSE, ncol(close))
  held <- matrix(FALSE, n, ncol(close), dimnames = dimnames(close))
  out <- list()
  note <- function(j, i, what) {
    if (length(j) > 0L) {
      out[[length(out) + 1L]] <<- data.frame(market = cols[j], date = dates[i], what = what,
                                             stringsAsFactors = FALSE)
    }
  }
  for (i in seq_len(n)) {
    held[i, ] <- on
    if (i > 1L) {
      note(which(on & is.na(close[i, ])), i, "no close while held")
      note(which(on & is.na(funding[i, ])), i, "no funding while held")
    }
    src <- i - delay
    if (src >= 1L && decided[src]) {
      tgt <- W[src, ] != 0
      gone <- i > last
      note(which(tgt & !gone & is.na(close[i, ])), i, "no close at fill")
      on[!gone] <- tgt[!gone]
    }
    on[last == i & i < n] <- FALSE
  }
  res <- if (length(out) == 0L) {
    data.frame(market = character(), date = as.Date(character()), what = character(),
               stringsAsFactors = FALSE)
  } else do.call(rbind, out)
  attr(res, "held") <- held
  res
}

#' Problems with the cost inputs of a study (fee tier, half spread by class)
#' @return Character vector, empty when there are none.
#' @noRd
hx_check_costs <- function(panel, study) {
  fee_problem <- tryCatch({ hx_fee_taker(study); character() },
                          error = function(e) conditionMessage(e))
  miss <- setdiff(panel$class, names(unlist(study$half_spread_bps)))
  class_problem <- if (length(miss) > 0L) {
    paste0("half_spread_bps has no value for the class(es): ", paste(miss, collapse = ", "))
  } else character()
  c(fee_problem, class_problem)
}

#' Find, before anything is logged, every way the run could abort on the data
#'
#' Needs no return. Covers: held or filled cells with no close or funding row for each
#' (horizon, delay) of the study; eligible markets with no close on a decision day or
#' `lookback` days earlier for each (horizon, look-back); month starts with fewer eligible
#' markets than slots; the fee tier and the half-spread classes; market-selection bars with a
#' missing close or volume.
#' @param study,trials,panel As for [hx_run_study()].
#' @return List: `ok`, `cells` (horizon, delay, lookback, market, date, what), `n_cells`
#'   (distinct market, date, what), `months_short`, `cost_problems`, `faults`,
#'   `ending` (markets whose bars end before the window does: market, last).
#' @noRd
hx_preflight <- function(study, trials, panel) {
  win <- panel$dates >= study$from & panel$dates <= study$to
  close <- panel$close[win, , drop = FALSE]
  funding <- panel$funding[win, , drop = FALSE]
  pairs <- unique(data.frame(horizon = trials$horizon, delay = trials$delay))
  cells <- list()
  for (k in seq_len(nrow(pairs))) {
    W <- hx_trend_weights(panel, study, 1L, pairs$horizon[k], signal = FALSE)[win, , drop = FALSE]
    p <- hx_exposure_problems(W, close, funding, pairs$delay[k])
    if (nrow(p) > 0L) {
      cells[[length(cells) + 1L]] <- cbind(horizon = pairs$horizon[k], delay = pairs$delay[k],
                                           lookback = NA_real_, p)
    }
  }
  # the signal needs a close on the decision day and `lookback` days earlier
  last <- hx_last_bar(panel$close)
  hl <- unique(data.frame(horizon = trials$horizon, lookback = trials$lookback))
  wi <- which(win)
  for (k in seq_len(nrow(hl))) {
    for (t in wi[seq(1L, length(wi), by = hl$horizon[k])]) {
      el <- panel$eligible[format(panel$dates[t], "%Y-%m-01"), ] & t <= last
      lb <- hl$lookback[k]
      if (t - lb < 1L) {
        j <- which(el); what <- "no bars for the look-back"
      } else {
        j <- which(el & (is.na(panel$close[t, ]) | is.na(panel$close[t - lb, ])))
        what <- "no close for the signal"
      }
      if (length(j) > 0L) {
        cells[[length(cells) + 1L]] <- data.frame(
          horizon = hl$horizon[k], delay = NA_real_, lookback = lb,
          market = colnames(panel$close)[j], date = panel$dates[t], what = what,
          stringsAsFactors = FALSE)
      }
    }
  }
  cells <- if (length(cells) == 0L) {
    data.frame(horizon = numeric(), delay = numeric(), lookback = numeric(),
               market = character(), date = as.Date(character()), what = character(),
               stringsAsFactors = FALSE)
  } else do.call(rbind, cells)
  n_cells <- nrow(unique(cells[, c("market", "date", "what")]))
  months_short <- names(panel$n_eligible)[panel$n_eligible < panel$n_slots]
  cost_problems <- hx_check_costs(panel, study)
  lb <- hx_last_bar(close)
  gone <- which(lb < nrow(close))
  ending <- data.frame(market = colnames(close)[gone],
                       last = as.Date(rownames(close))[ifelse(lb[gone] == 0L, NA_integer_, lb[gone])],
                       stringsAsFactors = FALSE)
  faults <- panel$faults
  # the data must reach the end of the window in at least one market, else the days after the
  # last bar would be logged as cash
  lbar <- hx_last_bar(panel$close)
  data_end <- if (any(lbar > 0L)) max(panel$dates[lbar[lbar > 0L]]) else as.Date(NA)
  stops_early <- is.na(data_end) || data_end < study$to
  ok <- n_cells == 0L && length(months_short) == 0L && length(cost_problems) == 0L &&
    nrow(faults) == 0L && !stops_early
  list(ok = ok, cells = cells, n_cells = n_cells, months_short = months_short,
       cost_problems = cost_problems, faults = faults, ending = ending,
       data_end = data_end, stops_early = stops_early, window_end = as.Date(study$to))
}

#' The preflight as lines of text (counts and cell names; no return)
#' @param pf From [hx_preflight()].
#' @param n_first How many cells to name.
#' @noRd
hx_preflight_lines <- function(pf, n_first = 6L) {
  cl <- unique(pf$cells[, c("market", "date", "what")])
  cl <- cl[order(cl$date, cl$market), , drop = FALSE]
  first <- if (nrow(cl) == 0L) "" else paste0(
    " First: ", paste(utils::head(paste0(cl$market, " ", format(cl$date), " (", cl$what, ")"),
                                  n_first), collapse = "; "), ".")
  c(
    "preflight (from the data alone; counts only, nothing about performance):",
    paste0("  markets whose bars end before the window does: ",
           if (nrow(pf$ending) == 0L) "none" else
             paste(paste0(pf$ending$market, " (last bar ", format(pf$ending$last), ")"), collapse = ", ")),
    if (isTRUE(pf$stops_early)) paste0(
      "  the data stops too early: the latest bar in any market is ",
      if (is.na(pf$data_end)) "none" else format(pf$data_end),
      ", before the end of the window, ", format(pf$window_end)),
    paste0("  held or filled (market, date) cells with a missing close or funding row, over every ",
           "horizon and delay of the study: ", pf$n_cells, ".", first),
    paste0("  month starts with fewer eligible markets than slots: ",
           if (length(pf$months_short) == 0L) "none" else paste(pf$months_short, collapse = ", ")),
    paste0("  cost inputs (fee tier, half spread by class): ",
           if (length(pf$cost_problems) == 0L) "ok" else paste(pf$cost_problems, collapse = " | ")),
    paste0("  market-selection bars with a missing close or volume: ",
           if (nrow(pf$faults) == 0L) "none" else paste0(
             nrow(pf$faults), ". First: ", paste(utils::head(paste0(
               pf$faults$coin, " ", format(pf$faults$date), " (", pf$faults$field, ")"), n_first),
               collapse = "; "))),
    paste0("preflight: ", if (pf$ok) "OK" else paste0(
      "FAILED; the run would abort, choose its markets on faulty data, ",
      "or cover days the data does not reach"))
  )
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
