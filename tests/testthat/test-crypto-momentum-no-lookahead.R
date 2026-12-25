testthat::local_edition(3)

# Refs #1192, Refs #1105. The crypto momentum backtests ranked coins on the
# rebalance date with a signal that includes that day's return, then let the
# new positions earn that same day's return (`rebalance_date <= date`). The
# rule: a position chosen with information up to and including day t earns
# returns from the next return date on. Each rebalance's cost stays on its own
# rebalance date, so the first rebalance gets a zero-return row to carry it.
#
# Both backtest functions are tested with the same synthetic cases and an
# independent reference implementation (plain loops, no joins).

suppressPackageStartupMessages(library(dplyr))
source(here::here("R/crypto_momentum.R"), local = TRUE)
source(here::here("R/crypto_momentum_helpers.R"), local = TRUE)

tickers <- LETTERS[1:6]
n_long <- 2L
n_short <- 2L
cost_bps <- 30

# Ranking order (best first) for the k-th signal date. Date 1 puts F in the
# middle (zero weight); date 2 puts F first (long, newly).
order_for <- function(k) {
  if (k == 1L) return(c("A", "B", "F", "C", "D", "E"))
  if (k == 2L) return(c("F", "A", "B", "C", "E", "D"))
  rot <- (k - 3L) %% 6L
  tickers[((seq_along(tickers) - 1L + rot) %% 6L) + 1L]
}

make_signals <- function(sig_dates) {
  dplyr::bind_rows(lapply(seq_along(sig_dates), function(k) {
    ord <- order_for(k)
    tibble::tibble(date = sig_dates[k], ticker = ord,
                   signal = rev(seq_along(ord)) / 10)
  }))
}

make_returns <- function(cal, t1, t2) {
  out <- tidyr::expand_grid(date = cal, ticker = tickers)
  i <- match(out$date, cal)
  j <- match(out$ticker, tickers)
  out$ret <- 0.002 * sin(i * 3 + j)
  # A is a huge winner ON the first rebalance date; F ON the second.
  out$ret[out$date == t1 & out$ticker == "A"] <- 0.5
  out$ret[out$date == t2 & out$ticker == "F"] <- 0.5
  out
}

# Independent reference: book chosen at each signal date, earned strictly after.
ref_book <- function(signals, d) {
  s <- signals[signals$date == d, ]
  s <- s[order(-s$signal), ]
  n <- nrow(s)
  w <- ifelse(seq_len(n) <= n_long, 1 / n_long,
              ifelse(seq_len(n) > n - n_short, -1 / n_short, 0))
  stats::setNames(w, s$ticker)
}

ref_port_ret <- function(signals, returns, rebs) {
  books <- lapply(rebs, function(d) ref_book(signals, d))
  cal <- sort(unique(returns$date))
  out <- lapply(cal, function(d) {
    prev <- which(rebs < d)
    if (length(prev) == 0L) return(NULL)
    book <- books[[max(prev)]]
    r <- returns[returns$date == d & returns$ticker %in% names(book), ]
    data.frame(date = d, port_ret = sum(book[r$ticker] * r$ret, na.rm = TRUE))
  })
  dplyr::bind_rows(out)
}

ref_turnover <- function(signals, rebs) {
  books <- lapply(rebs, function(d) ref_book(signals, d))
  prev <- stats::setNames(rep(0, length(tickers)), tickers)
  vapply(books, function(b) {
    cur <- stats::setNames(rep(0, length(tickers)), tickers)
    cur[names(b)] <- b
    t <- sum(abs(cur - prev)) / 2
    prev <<- cur
    t
  }, numeric(1))
}

cases <- list(
  monthly = list(
    fn = backtest_crypto_momentum,
    cal = seq(as.Date("2024-01-01"), as.Date("2024-03-31"), by = "day"),
    sig = as.Date(c("2024-01-31", "2024-02-29", "2024-03-31"))
  ),
  weekly = list(
    fn = backtest_weekly_momentum,
    cal = seq(as.Date("2024-01-01"), as.Date("2024-02-11"), by = "day"),
    sig = as.Date(c("2024-01-07", "2024-01-14", "2024-01-21",
                    "2024-01-28", "2024-02-04", "2024-02-11"))
  )
)

run_bt <- function(case, signals, returns) {
  case$fn(signals, returns, cost_bps = cost_bps,
          n_long = n_long, n_short = n_short)$performance
}

for (nm in names(cases)) {
  case <- cases[[nm]]
  t1 <- case$sig[1]
  t2 <- case$sig[2]
  signals <- make_signals(case$sig)
  returns <- make_returns(case$cal, t1, t2)

  test_that(paste0(nm, " T1: new positions do not earn the rebalance day's return"), {
    perf <- run_bt(case, signals, returns)

    # First rebalance: A's 0.5 return on t1 is not earned.
    expect_equal(perf$port_ret[perf$date == t1], 0)
    expect_true(all(perf$port_ret[perf$date <= t1] == 0))

    # A is long from t1, so day t1+1 does earn A's (small) return.
    expect_equal(perf$port_ret[perf$date == t1 + 1],
                 sum(ref_book(signals, t1)[returns$ticker[returns$date == t1 + 1]] *
                       returns$ret[returns$date == t1 + 1]))

    # Second rebalance: F (big return on t2, newly long) is not earned on t2;
    # the previous book (F weight 0) is. Day t2+1 earns the new book.
    ref <- ref_port_ret(signals, returns, case$sig)
    expect_lt(abs(perf$port_ret[perf$date == t2]), 0.02)
    expect_equal(perf$port_ret[perf$date == t2], ref$port_ret[ref$date == t2])
    expect_equal(perf$port_ret[perf$date == t2 + 1], ref$port_ret[ref$date == t2 + 1])

    # The whole gross return path matches the independent reference.
    got <- perf[perf$date %in% ref$date, ]
    expect_equal(got$port_ret, ref$port_ret)
  })

  test_that(paste0(nm, " T2: day-t and later information does not leak backwards"), {
    base <- run_bt(case, signals, returns)

    # (a) Invariant, does NOT discriminate the fix: changing returns and
    # signals strictly after t2 leaves every row up to t2 unchanged.
    ret_a <- returns
    ret_a$ret[ret_a$date > t2] <- ret_a$ret[ret_a$date > t2] * -3 + 0.01
    sig_a <- signals
    sig_a$signal[sig_a$date > t2] <- -sig_a$signal[sig_a$date > t2]
    alt_a <- run_bt(case, sig_a, ret_a)
    expect_equal(alt_a[alt_a$date <= t2, c("date", "port_ret", "cost")],
                 base[base$date <= t2, c("date", "port_ret", "cost")])

    # (b) Discriminating: change ONLY the t2 signals (reverse the ranking).
    # The return earned ON t2 must not move; dates before t2 are identical.
    sig_b <- signals
    sig_b$signal[sig_b$date == t2] <- -sig_b$signal[sig_b$date == t2]
    alt_b <- run_bt(case, sig_b, returns)
    expect_equal(alt_b$port_ret[alt_b$date == t2], base$port_ret[base$date == t2])
    expect_equal(alt_b[alt_b$date < t2, c("date", "port_ret", "cost")],
                 base[base$date < t2, c("date", "port_ret", "cost")])

    # (c) Discriminating: change ONLY day t2's returns (and F's huge one).
    # Before t2 nothing moves; on t2 the move comes only through the previous
    # book (which holds F at weight 0, so F's change is not earned).
    ret_c <- returns
    ret_c$ret[ret_c$date == t2] <- ret_c$ret[ret_c$date == t2] * -2
    alt_c <- run_bt(case, signals, ret_c)
    expect_equal(alt_c[alt_c$date < t2, c("date", "port_ret", "cost")],
                 base[base$date < t2, c("date", "port_ret", "cost")])
    ref_c <- ref_port_ret(signals, ret_c, case$sig)
    expect_equal(alt_c$port_ret[alt_c$date == t2], ref_c$port_ret[ref_c$date == t2])
  })

  test_that(paste0(nm, " T3: first rebalance row is zero-return and carries its cost"), {
    perf <- run_bt(case, signals, returns)
    first <- perf[perf$date <= t1, ]

    expect_equal(nrow(first), 1L)
    expect_equal(first$date, t1)
    expect_equal(first$port_ret, 0)
    expect_equal(first$cost, ref_turnover(signals, case$sig)[1] * cost_bps / 10000)
    expect_gt(first$cost, 0)
    expect_equal(first$net_ret, -first$cost)
    # No other date is duplicated or dropped relative to the returns calendar.
    expect_equal(anyDuplicated(perf$date), 0L)
    expect_equal(perf$date, sort(unique(returns$date))[sort(unique(returns$date)) >= t1])
  })

  test_that(paste0(nm, " T4: each cost sits on its rebalance date and the total is conserved"), {
    perf <- run_bt(case, signals, returns)
    turn <- ref_turnover(signals, case$sig)

    # The rebalance on the final date is not charged (#1196: never held).
    kept <- case$sig < max(case$cal)
    for (k in which(kept)) {
      expect_equal(perf$cost[perf$date == case$sig[k]], turn[k] * cost_bps / 10000)
    }
    expect_true(all(perf$cost[!perf$date %in% case$sig[kept]] == 0))
    expect_true(isTRUE(all.equal(sum(perf$cost), sum(turn[kept]) * cost_bps / 10000,
                                 tolerance = 1e-9)))
  })

  test_that(paste0(nm, " gap day: a coin with no return row after the rebalance"), {
    ret_gap <- returns[!(returns$ticker == "F" & returns$date == t2 + 1), ]
    perf <- NULL
    expect_no_error(perf <- run_bt(case, signals, ret_gap))
    ref <- ref_port_ret(signals, ret_gap, case$sig)
    expect_equal(perf$port_ret[perf$date == t2 + 1], ref$port_ret[ref$date == t2 + 1])
    # F's next available return is earned.
    expect_equal(perf$port_ret[perf$date == t2 + 2], ref$port_ret[ref$date == t2 + 2])
    kept <- case$sig < max(case$cal)
    expect_true(isTRUE(all.equal(sum(perf$cost),
                                 sum(ref_turnover(signals, case$sig)[kept]) * cost_bps / 10000,
                                 tolerance = 1e-9)))
  })

  test_that(paste0(nm, " mid-sample: the previous book earns the rebalance day"), {
    perf <- run_bt(case, signals, returns)
    prev_book <- ref_book(signals, t1)
    r <- returns[returns$date == t2, ]
    expect_equal(perf$port_ret[perf$date == t2], sum(prev_book[r$ticker] * r$ret))
    # F's 0.5 on t2 would add 0.25 under the old rule; it must be absent.
    expect_lt(abs(perf$port_ret[perf$date == t2] - sum(prev_book[r$ticker] * r$ret)), 1e-12)
  })

  test_that(paste0(nm, " a rebalance date outside the returns calendar is not charged"), {
    extra_sig <- c(case$sig, max(case$sig) + 28)
    sig_x <- make_signals(extra_sig)
    ret_x <- returns[returns$date <= max(case$sig), ]
    perf <- NULL
    expect_no_error(perf <- run_bt(case, sig_x, ret_x))
    expect_true(all(perf$date <= max(case$sig)))
    turn <- ref_turnover(sig_x, extra_sig)
    expect_true(isTRUE(all.equal(sum(perf$cost),
                                 sum(turn[which(case$sig < max(case$cal))]) * cost_bps / 10000,
                                 tolerance = 1e-9)))
  })
}

test_that("no rebalance/signal join uses <= date in the two backtest files", {
  for (f in c("R/crypto_momentum.R", "R/crypto_momentum_helpers.R")) {
    lines <- readLines(here::here(f), warn = FALSE)
    expect_false(any(grepl("rebalance_date <= date", lines, fixed = TRUE)), info = f)
    expect_true(any(grepl("rebalance_date < date", lines, fixed = TRUE)), info = f)
  }
})
