# Order-book imbalance test machinery (#1132): feature, forward-mid matching, the registered
# regression with Newey-West standard errors, and Lan-DeMets interim boundaries.
#
# STATUS: BLINDED. This file is built and tested on SYNTHETIC data only. The test is
# pre-registered in #1132 (body, and the comment "Interim look on 2027-01-15"); nothing here
# changes a registered parameter. Any function that would read real book data goes through
# `.hl_obi_require_unblind()`, which stops unless the environment variable HL_OBI_UNBLIND is
# "1". Unblinding is a deliberate act of the owner, not a date.
#
# Layout: pure functions over data in memory (tested on synthetic fixtures), then one guarded
# reader wrapper. No arrow, no network and no path to the dataset appear in this file.
#
# What the registration fixes (one home each, below): the top 5 levels; pass 0 only (the first
# full-precision snapshot); the book's own `time` field; slots at every minute divisible by 5;
# a 5-minute horizon; a pair dropped when either snapshot is missing, more than 30 s off its
# slot, or has fewer than 5 levels on a side; correlation with a Newey-West t (12 lags);
# K = 8 markets with Bonferroni; a one-sided budget of 0.05 / 16 per market; the sample
# complete at 18,900 clean pairs; Lan-DeMets O'Brien-Fleming spending for the interim look.

# ── Constants (the registered parameters; one home each) ────────────────────
.HL_OBI_DEPTH         <- 5L        # levels a side summed into the imbalance
.HL_OBI_PASS          <- 0L        # the first full-precision snapshot of a run
.HL_OBI_SLOT_S        <- 300L      # slots: every minute divisible by 5
.HL_OBI_HORIZON_S     <- 300L      # target: mid change over the next 5 minutes
.HL_OBI_TOLERANCE_S   <- 30L       # a snapshot further than this from its slot is dropped
.HL_OBI_NW_LAGS       <- 12L       # Newey-West lags (one hour of 5-minute steps)
.HL_OBI_K_MARKETS     <- 8L        # trials counted under #1107
.HL_OBI_ALPHA_FWER    <- 0.05      # family-wise error rate over the K markets
.HL_OBI_ALPHA_MARKET  <- .HL_OBI_ALPHA_FWER / (2 * .HL_OBI_K_MARKETS)  # one-sided: 0.003125
.HL_OBI_N_TARGET      <- 18900L    # clean pairs per market at which the sample is complete
.HL_OBI_UNBLIND_VAR   <- "HL_OBI_UNBLIND"

# ── Guard: real book data is read only when the owner has unblinded ─────────

#' Stop unless the owner has unblinded the order-book test
#'
#' @return `TRUE` invisibly when `HL_OBI_UNBLIND` is "1"; otherwise aborts with class
#'   `hl_obi_blinded`.
.hl_obi_require_unblind <- function() {
  if (!identical(Sys.getenv(.HL_OBI_UNBLIND_VAR, unset = ""), "1")) {
    cli::cli_abort(
      c("x" = "The order-book imbalance test is blinded: real book data is not read.",
        "i" = "Pre-registered in #1132; a look before the registered date is an unregistered look.",
        "i" = "Setting the environment variable HL_OBI_UNBLIND to \"1\" unblinds it (the owner's decision)."),
      class = "hl_obi_blinded")
  }
  invisible(TRUE)
}

#' Read one market's real book snapshots through a supplied reader (guarded)
#'
#' The only function of this file that touches real data, and it does so only through
#' `reader`, after the guard. Tests pass a fake reader.
#' @param reader A function `function(coin, days)` returning a data frame of snapshots.
#' @param coin Market name.
#' @param days Days (character, "YYYY-MM-DD") to read.
#' @return Whatever `reader` returns.
hl_obi_read_book <- function(reader, coin, days) {
  .hl_obi_require_unblind()
  if (!is.function(reader)) cli::cli_abort(c("x" = "{.arg reader} must be a function."))
  reader(coin, days)
}

# ── Feature ─────────────────────────────────────────────────────────────────

#' Order-book imbalance from the top levels of one side pair
#'
#' (bid size - ask size) / (bid size + ask size), each summed over the first `depth` levels.
#' A book with fewer than `depth` levels on either side has no feature (NA): it is dropped,
#' not padded.
#' @param bid_sz,ask_sz Numeric vectors of sizes, best level first.
#' @param depth Levels a side.
#' @return A single number in [-1, 1], or `NA_real_`.
hl_obi_feature <- function(bid_sz, ask_sz, depth = .HL_OBI_DEPTH) {
  bid_sz <- as.numeric(unlist(bid_sz))
  ask_sz <- as.numeric(unlist(ask_sz))
  if (length(bid_sz) < depth || length(ask_sz) < depth) return(NA_real_)
  b <- sum(bid_sz[seq_len(depth)])
  a <- sum(ask_sz[seq_len(depth)])
  if (!is.finite(b) || !is.finite(a) || b < 0 || a < 0 || (b + a) == 0) return(NA_real_)
  (b - a) / (b + a)
}

#' Mid price of a book: the average of the level-1 bid and ask
#' @param bid_px,ask_px Numeric vectors of prices, best level first.
#' @return A single number, or `NA_real_` when a level-1 price is missing or not positive.
hl_obi_mid <- function(bid_px, ask_px) {
  b <- as.numeric(unlist(bid_px))[1]
  a <- as.numeric(unlist(ask_px))[1]
  if (!is.finite(b) || !is.finite(a) || b <= 0 || a <= 0) return(NA_real_)
  (b + a) / 2
}

# ── Forward-mid matching ────────────────────────────────────────────────────

#' Pair each slot's snapshot with the one a horizon later
#'
#' Takes one market's snapshots (`pass`, `book_time` POSIXct from the book's own time field,
#' list columns `bid_px`, `bid_sz`, `ask_px`, `ask_sz`, as the collector's snapshot table), keeps pass 0,
#' assigns each snapshot to its nearest slot, drops those more than `tol_s` off the slot or
#' without `depth` levels on a side or without a usable mid, and pairs slot s with slot
#' s + horizon. The target is the change in log mid in basis points.
#' @param book Data frame of snapshots for ONE market.
#' @param depth,slot_s,horizon_s,tol_s Registered parameters (defaults).
#' @return A list: `pairs` (data frame: `step` integer slot index, `feature`, `target_bps`)
#'   and `counts` (named integer vector: snapshots, off_slot, thin, bad_price, duplicate,
#'   steps_available, pairs_possible, pairs, pairs_dropped, zero_change).
hl_obi_pairs <- function(book, depth = .HL_OBI_DEPTH, slot_s = .HL_OBI_SLOT_S,
                         horizon_s = .HL_OBI_HORIZON_S, tol_s = .HL_OBI_TOLERANCE_S) {
  need <- c("pass", "book_time", "bid_px", "bid_sz", "ask_px", "ask_sz")
  if (!is.data.frame(book) || !all(need %in% names(book))) {
    cli::cli_abort(c("x" = "{.arg book} must be a data frame with columns {.field {need}}."))
  }
  if (horizon_s %% slot_s != 0L) cli::cli_abort(c("x" = "The horizon must be a whole number of slots."))
  hz <- as.integer(horizon_s %/% slot_s)
  empty <- list(pairs = data.frame(step = integer(), feature = numeric(), target_bps = numeric()),
                counts = c(snapshots = 0L, off_slot = 0L, thin = 0L, bad_price = 0L, duplicate = 0L,
                           steps_available = 0L, pairs_possible = 0L, pairs = 0L, pairs_dropped = 0L,
                           zero_change = 0L))
  b <- book[!is.na(book$pass) & book$pass == .HL_OBI_PASS, , drop = FALSE]
  n_snap <- nrow(b)
  if (n_snap == 0L) return(empty)
  tm <- as.numeric(b$book_time)
  step <- round(tm / slot_s)
  off <- abs(tm - step * slot_s)
  ok_slot <- is.finite(off) & off <= tol_s
  n_off <- sum(!ok_slot)
  feat <- vapply(seq_len(n_snap), function(i) hl_obi_feature(b$bid_sz[[i]], b$ask_sz[[i]], depth), numeric(1))
  mid  <- vapply(seq_len(n_snap), function(i) hl_obi_mid(b$bid_px[[i]], b$ask_px[[i]]), numeric(1))
  thin <- ok_slot & is.na(feat)
  bad  <- ok_slot & !is.na(feat) & is.na(mid)
  keep <- ok_slot & !is.na(feat) & !is.na(mid)
  d <- data.frame(step = step[keep], off = off[keep], feature = feat[keep], mid = mid[keep])
  d <- d[order(d$step, d$off), , drop = FALSE]
  dup <- duplicated(d$step)
  n_dup <- sum(dup)
  d <- d[!dup, , drop = FALSE]
  counts <- c(snapshots = n_snap, off_slot = n_off, thin = sum(thin), bad_price = sum(bad),
              duplicate = n_dup, steps_available = nrow(d))
  if (nrow(d) == 0L) { empty$counts[names(counts)] <- as.integer(counts); return(empty) }
  fwd <- match(d$step + hz, d$step)
  has <- !is.na(fwd)
  pairs <- data.frame(step = as.integer(d$step[has]), feature = d$feature[has],
                      target_bps = 1e4 * (log(d$mid[fwd[has]]) - log(d$mid[has])))
  possible <- max(0L, as.integer(max(d$step) - min(d$step)) - hz + 1L)
  counts <- c(counts, pairs_possible = possible, pairs = nrow(pairs),
              pairs_dropped = possible - nrow(pairs), zero_change = sum(pairs$target_bps == 0))
  list(pairs = pairs, counts = stats::setNames(as.integer(counts), names(counts)))
}

# ── The registered statistic: correlation with a Newey-West t ───────────────

#' Correlation of feature and target with a Newey-West t-statistic
#'
#' Regresses the standardised target on the standardised feature (with an intercept), so the
#' slope IS the Pearson correlation. The standard error is Newey-West (Bartlett weights
#' 1 - l / (lags + 1), no pre-whitening, no small-sample correction: the same as
#' `sandwich::NeweyWest(fit, lag = lags, prewhite = FALSE, adjust = FALSE)`). Steps are placed
#' on their time grid, and a missing step contributes a zero score, so a gap is not treated as
#' adjacent observations.
#' @param x,y Numeric vectors (feature, target) of equal length.
#' @param step Integer grid position of each pair (default consecutive).
#' @param lags Newey-West lags.
#' @return A list: `n`, `cor`, `se`, `t`, `lags`. `t` and `se` are `NA` when it cannot be
#'   decided (fewer than `lags + 3` pairs, or no variation in `x` or `y`).
hl_obi_newey_west <- function(x, y, step = seq_along(x), lags = .HL_OBI_NW_LAGS) {
  if (!is.numeric(x) || !is.numeric(y) || length(x) != length(y) || length(step) != length(x)) {
    cli::cli_abort(c("x" = "{.arg x}, {.arg y} and {.arg step} must be numeric vectors of one length."))
  }
  ok <- is.finite(x) & is.finite(y) & !is.na(step)
  x <- x[ok]; y <- y[ok]; step <- as.integer(step[ok])
  n <- length(x)
  na <- list(n = n, cor = NA_real_, se = NA_real_, t = NA_real_, lags = lags)
  if (n < lags + 3L || anyDuplicated(step) > 0L || stats::sd(x) == 0 || stats::sd(y) == 0) return(na)
  o <- order(step); x <- x[o]; y <- y[o]; step <- step[o]
  zx <- (x - mean(x)) / stats::sd(x)
  zy <- (y - mean(y)) / stats::sd(y)
  X <- cbind(1, zx)
  bread <- solve(crossprod(X))
  beta <- as.numeric(bread %*% crossprod(X, zy))
  e <- as.numeric(zy - X %*% beta)
  span <- step[n] - step[1] + 1L
  U <- matrix(0, span, 2L)
  U[step - step[1] + 1L, ] <- X * e
  meat <- crossprod(U)
  for (l in seq_len(min(lags, span - 1L))) {
    g <- crossprod(U[(l + 1L):span, , drop = FALSE], U[seq_len(span - l), , drop = FALSE])
    meat <- meat + (1 - l / (lags + 1)) * (g + t(g))
  }
  v <- bread %*% meat %*% bread
  se <- sqrt(v[2, 2])
  list(n = n, cor = beta[2], se = se, t = beta[2] / se, lags = lags)
}

#' The registered test on one market's snapshots
#' @param book One market's snapshots (see [hl_obi_pairs()]).
#' @return A list: the [hl_obi_newey_west()] result plus `counts` from [hl_obi_pairs()].
hl_obi_analyse <- function(book) {
  p <- hl_obi_pairs(book)
  res <- hl_obi_newey_west(p$pairs$feature, p$pairs$target_bps, p$pairs$step)
  res$counts <- p$counts
  res
}

#' Read one market through a reader (guarded) and run the registered test
#' @param reader,coin,days See [hl_obi_read_book()].
#' @return See [hl_obi_analyse()].
hl_obi_run_market <- function(reader, coin, days) {
  hl_obi_analyse(hl_obi_read_book(reader, coin, days))
}

# ── Lan-DeMets O'Brien-Fleming-type group-sequential boundaries ─────────────

#' Lan-DeMets O'Brien-Fleming-type spending function
#'
#' alpha*(t) = 2 * (1 - Phi(z_{1 - alpha/2} / sqrt(t))), the cumulative one-sided error spent
#' at information fraction `t` (Lan and DeMets 1983, Biometrika 70:659-663; the form of
#' `gsDesign::sfLDOF`). It spends `alpha` in total at t = 1.
#' @param t Information fraction(s) in (0, 1].
#' @param alpha Total one-sided error.
#' @return Numeric vector, cumulative error spent.
hl_obi_spend <- function(t, alpha = .HL_OBI_ALPHA_MARKET) {
  if (!is.numeric(t) || anyNA(t) || any(t <= 0) || any(t > 1)) {
    cli::cli_abort(c("x" = "Information fractions must lie in (0, 1]."))
  }
  2 * (1 - stats::pnorm(stats::qnorm(1 - alpha / 2) / sqrt(t)))
}

#' Upper boundaries (on the z scale) for looks at the given information fractions
#'
#' Exact for independent increments: each look's bound is the value whose crossing
#' probability, with no earlier crossing, equals the error spent since the previous look.
#' Computed by numerical integration of the density of the score statistic (midpoint rule,
#' step 0.01). One-sided, upper bound only.
#' @param fractions Strictly increasing information fractions in (0, 1].
#' @param alpha Total one-sided error.
#' @return Numeric vector of z bounds, one per look.
hl_obi_boundaries <- function(fractions, alpha = .HL_OBI_ALPHA_MARKET) {
  if (!is.numeric(fractions) || length(fractions) < 1L || anyNA(fractions) || is.unsorted(fractions, strictly = TRUE)) {
    cli::cli_abort(c("x" = "{.arg fractions} must be strictly increasing numbers."))
  }
  spend <- hl_obi_spend(fractions, alpha)   # also validates the range
  incr <- diff(c(0, spend))
  k <- length(fractions)
  bounds <- numeric(k)
  bounds[1] <- stats::qnorm(1 - incr[1])
  if (k == 1L) return(bounds)
  h <- 0.01
  grid <- function(cut) {
    edges <- seq(-10, cut, length.out = ceiling((cut + 10) / h) + 1L)
    w <- diff(edges)
    list(s = edges[-1] - w / 2, w = w)
  }
  g <- grid(bounds[1] * sqrt(fractions[1]))
  f <- stats::dnorm(g$s / sqrt(fractions[1])) / sqrt(fractions[1]) * g$w   # mass in each cell
  for (j in 2:k) {
    delta <- fractions[j] - fractions[j - 1L]
    tail_at <- function(b) sum(f * (1 - stats::pnorm((b * sqrt(fractions[j]) - g$s) / sqrt(delta))))
    bounds[j] <- stats::uniroot(function(b) tail_at(b) - incr[j], c(0, 12), tol = 1e-10)$root
    if (j < k) {
      g2 <- grid(bounds[j] * sqrt(fractions[j]))
      f <- vapply(g2$s, function(s) sum(f * stats::dnorm((s - g$s) / sqrt(delta)) / sqrt(delta)), numeric(1)) * g2$w
      g <- g2
    }
  }
  bounds
}

# ── Decision rules (as registered) ──────────────────────────────────────────

#' Interim verdict for one market
#'
#' Registered: PASS if t exceeds the interim bar in the expected positive direction;
#' otherwise no verdict (never a FAIL: an early null is underpowered); a t below minus the bar
#' is reported as a finding and is not a PASS.
#' @param t Newey-West t.
#' @param bar Interim bar from [hl_obi_boundaries()].
#' @return One of "INTERIM_PASS", "OPPOSITE_SIGN_FINDING", "NOT_YET_DECIDED".
hl_obi_interim_verdict <- function(t, bar) {
  if (is.na(t) || is.na(bar)) return("NOT_YET_DECIDED")
  if (t > bar) "INTERIM_PASS" else if (t < -bar) "OPPOSITE_SIGN_FINDING" else "NOT_YET_DECIDED"
}

#' Final verdict for one market
#'
#' Registered: INDETERMINATE below the powered sample; PASS if t > bar; a t < -bar is an
#' opposite-sign finding (not a PASS); otherwise FAIL.
#' @param t Newey-West t.
#' @param n Clean pairs.
#' @param bar Final bar from [hl_obi_boundaries()] (its last element).
#' @param n_required Powered sample.
#' @return One of "PASS", "OPPOSITE_SIGN_FINDING", "FAIL", "INDETERMINATE".
hl_obi_final_verdict <- function(t, n, bar, n_required = .HL_OBI_N_TARGET) {
  if (is.na(t) || is.na(bar) || n < n_required) return("INDETERMINATE")
  if (t > bar) "PASS" else if (t < -bar) "OPPOSITE_SIGN_FINDING" else "FAIL"
}
