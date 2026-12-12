testthat::local_edition(3)
# Order-book imbalance test machinery (#1132, R/hl_obi.R). SYNTHETIC data only: the test is
# blinded, no real book is read here, and the guard is exercised with a fake reader. Each gate
# is made to fail once on a planted fault (described beside it), so a pass is not a ritual.

source(here::here("R/hl_obi.R"))

# ── synthetic book builder ──────────────────────────────────────────────────

# One snapshot row. `bid_sz`/`ask_sz` are numeric vectors (best first); prices are derived.
.obi_snap <- function(time_s, bid_sz, ask_sz, mid = 100, pass = 0L) {
  tibble::tibble(
    coin = "SYN", pass = pass,
    book_time = as.POSIXct(time_s, origin = "1970-01-01", tz = "UTC"),
    bid_px = list(mid - 0.5 - seq_along(bid_sz) * 0.1 + 0.1),
    bid_sz = list(bid_sz),
    ask_px = list(mid + 0.5 + seq_along(ask_sz) * 0.1 - 0.1),
    ask_sz = list(ask_sz))
}

.t0 <- 1700000100   # divisible by 300: a slot boundary
stopifnot(.t0 %% 300 == 0)

# ── feature ─────────────────────────────────────────────────────────────────

test_that("imbalance is (bid - ask) / (bid + ask) over the top 5 levels (hand fixture)", {
  # bid 1+2+3+4+5 = 15, ask 5 x 1 = 5: (15 - 5) / 20 = 0.5; a 6th level is ignored
  expect_equal(hl_obi_feature(1:5, rep(1, 5)), 0.5)
  expect_equal(hl_obi_feature(c(1:5, 1000), c(rep(1, 5), 1000)), 0.5)
  expect_equal(hl_obi_feature(rep(1, 5), rep(1, 5)), 0)
  expect_equal(hl_obi_feature(rep(1, 5), rep(0, 5)), 1)
  expect_equal(hl_obi_feature(rep(0, 5), rep(1, 5)), -1)
})

test_that("a thin or empty book has no feature (dropped, never padded)", {
  expect_true(is.na(hl_obi_feature(1:4, 1:5)))
  expect_true(is.na(hl_obi_feature(1:5, 1:4)))
  expect_true(is.na(hl_obi_feature(rep(0, 5), rep(0, 5))))
  expect_true(is.na(hl_obi_feature(numeric(), numeric())))
})

test_that("the mid is the level-1 average", {
  expect_equal(hl_obi_mid(c(99.5, 99.4), c(100.5, 100.6)), 100)
  expect_true(is.na(hl_obi_mid(numeric(), 1)))
  expect_true(is.na(hl_obi_mid(0, 1)))
})

# ── forward-mid matching ────────────────────────────────────────────────────

test_that("a pair is the slot's feature and the 5-minute log-mid change in bps", {
  book <- dplyr::bind_rows(
    .obi_snap(.t0,       c(3, 3, 3, 3, 3), rep(1, 5), mid = 100),
    .obi_snap(.t0 + 300, rep(1, 5),        rep(1, 5), mid = 101))
  r <- hl_obi_pairs(book)
  expect_equal(nrow(r$pairs), 1L)
  expect_equal(r$pairs$feature, (15 - 5) / 20)
  expect_equal(r$pairs$target_bps, 1e4 * log(101 / 100))
  expect_equal(unname(r$counts[["pairs"]]), 1L)
  expect_equal(unname(r$counts[["pairs_dropped"]]), 0L)
})

test_that("only pass 0 is used (the aggregated or second pass never enters)", {
  book <- dplyr::bind_rows(
    .obi_snap(.t0,       rep(2, 5), rep(1, 5), mid = 100, pass = 0L),
    .obi_snap(.t0 + 20,  rep(9, 5), rep(1, 5), mid = 100, pass = 1L),
    .obi_snap(.t0 + 40,  rep(9, 5), rep(1, 5), mid = 100, pass = 2L),
    .obi_snap(.t0 + 300, rep(1, 5), rep(1, 5), mid = 100, pass = 0L))
  r <- hl_obi_pairs(book)
  expect_equal(unname(r$counts[["snapshots"]]), 2L)
  expect_equal(r$pairs$feature, (10 - 5) / 15)
})

test_that("a snapshot more than 30 s off its slot is dropped and counted; 30 s is kept", {
  book <- dplyr::bind_rows(
    .obi_snap(.t0 + 30,  rep(2, 5), rep(1, 5)),          # exactly 30 s: kept
    .obi_snap(.t0 + 300 + 31, rep(1, 5), rep(1, 5)))     # 31 s: dropped
  r <- hl_obi_pairs(book)
  expect_equal(unname(r$counts[["off_slot"]]), 1L)
  expect_equal(nrow(r$pairs), 0L)
  # planted fault: widen the tolerance beyond the registered 30 s and the pair appears,
  # so the gate can go red
  r2 <- hl_obi_pairs(book, tol_s = 31L)
  expect_equal(nrow(r2$pairs), 1L)
})

test_that("a snapshot with fewer than 5 levels a side is dropped and counted", {
  book <- dplyr::bind_rows(
    .obi_snap(.t0,       rep(2, 5), rep(1, 5)),
    .obi_snap(.t0 + 300, rep(2, 4), rep(1, 5)),
    .obi_snap(.t0 + 600, rep(2, 5), rep(1, 5)))
  r <- hl_obi_pairs(book)
  expect_equal(unname(r$counts[["thin"]]), 1L)
  expect_equal(nrow(r$pairs), 0L)               # slots 0 and 2 are not 5 minutes apart
  expect_equal(unname(r$counts[["pairs_possible"]]), 2L)
  expect_equal(unname(r$counts[["pairs_dropped"]]), 2L)
})

test_that("a missing slot drops the pairs that need it and reports the number", {
  steps <- c(0, 1, 3, 4)     # slot 2 is missing
  book <- dplyr::bind_rows(lapply(steps, function(s) .obi_snap(.t0 + 300 * s, rep(2, 5), rep(1, 5), mid = 100 + s)))
  r <- hl_obi_pairs(book)
  expect_equal(unname(r$counts[["pairs"]]), 2L)          # 0->1 and 3->4
  expect_equal(unname(r$counts[["pairs_possible"]]), 4L)
  expect_equal(unname(r$counts[["pairs_dropped"]]), 2L)
  expect_equal(diff(range(r$pairs$step)), 3L)
})

test_that("zero mid changes are counted", {
  book <- dplyr::bind_rows(
    .obi_snap(.t0,       rep(2, 5), rep(1, 5), mid = 100),
    .obi_snap(.t0 + 300, rep(2, 5), rep(1, 5), mid = 100))
  expect_equal(unname(hl_obi_pairs(book)$counts[["zero_change"]]), 1L)
})

test_that("the pairing refuses a book without the registered columns", {
  expect_error(hl_obi_pairs(data.frame(x = 1)), "must be a data frame")
})

# ── Newey-West ──────────────────────────────────────────────────────────────

# An independent, loop-based Newey-West t for the slope of standardised y on standardised x
# (Bartlett weights, no pre-whitening, no small-sample correction), written without matrices
# for the meat so it shares no code path with R/hl_obi.R.
.nw_ref <- function(x, y, lags) {
  n <- length(x)
  zx <- (x - mean(x)) / sd(x); zy <- (y - mean(y)) / sd(y)
  sxx <- sum((zx - mean(zx))^2)
  b <- sum((zx - mean(zx)) * zy) / sxx
  a <- mean(zy) - b * mean(zx)
  e <- zy - a - b * zx
  # slope's influence: (x_t - xbar) e_t; the bread for the slope of a regression with an
  # intercept is 1 / sxx (Frisch-Waugh)
  u <- (zx - mean(zx)) * e
  meat <- sum(u * u)
  for (l in seq_len(lags)) meat <- meat + 2 * (1 - l / (lags + 1)) * sum(u[(l + 1):n] * u[1:(n - l)])
  se <- sqrt(meat) / sxx
  b / se
}

test_that("Newey-West t matches the independent loop implementation", {
  set.seed(11)
  n <- 400
  x <- as.numeric(stats::filter(rnorm(n), 0.6, "recursive"))
  y <- 0.3 * x + as.numeric(stats::filter(rnorm(n), 0.3, "recursive"))
  for (lg in c(0L, 1L, 4L, 12L)) {
    expect_equal(hl_obi_newey_west(x, y, lags = lg)$t, .nw_ref(x, y, lg), tolerance = 1e-8)
  }
})

test_that("Newey-West t matches sandwich::NeweyWest where it is installed", {
  skip_if_not_installed("sandwich")   # not declared in flake.nix: the loop reference above is the standing check
  set.seed(12)
  n <- 500
  x <- as.numeric(stats::filter(rnorm(n), 0.5, "recursive"))
  y <- 0.2 * x + rnorm(n)
  fit <- stats::lm(scale(y) ~ scale(x))
  v <- sandwich::NeweyWest(fit, lag = 12, prewhite = FALSE, adjust = FALSE)
  tt <- unname(stats::coef(fit)[2] / sqrt(v[2, 2]))
  expect_equal(hl_obi_newey_west(x, y)$t, tt, tolerance = 1e-8)
})

test_that("Newey-West hand-checked case: lags 0 on five points", {
  # x = 1..5 (mean 3, sum of squares 10), y = c(1, 3, 2, 5, 4) (mean 3, sum of squares 10).
  # sum((x - 3) y) = -2 - 3 + 0 + 5 + 8 = 8, so the correlation is 8 / 10 = 0.8.
  # Standardised slope b = 0.8; sd = sqrt(2.5). Residual numerators (y - 3) - 0.8 (x - 3) =
  # -0.4, 0.8, -1, 1.2, -0.6, so the slope scores u = (x - 3) * numerator / 2.5 =
  # (0.8, -0.8, 0, 1.2, -1.2) / 2.5, sum of u^2 = 4.16 / 6.25 = 0.6656. The slope's bread is
  # 1 / sum(zx^2) = 1 / 4, so se = sqrt(0.6656) / 4 and t = 0.8 / se = 3.9223 (White, lags 0).
  x <- 1:5; y <- c(1, 3, 2, 5, 4)
  r <- hl_obi_newey_west(as.numeric(x), as.numeric(y), lags = 0L)
  expect_equal(r$cor, 0.8)
  expect_equal(r$se, sqrt(0.6656) / 4)
  expect_equal(r$t, 0.8 / (sqrt(0.6656) / 4))
  expect_equal(r$t, .nw_ref(as.numeric(x), as.numeric(y), 0L), tolerance = 1e-10)
  expect_true(is.finite(r$t))
})

test_that("a gap in the steps is not treated as adjacent observations", {
  set.seed(13)
  n <- 300
  x <- rnorm(n); y <- 0.2 * x + rnorm(n)
  a <- hl_obi_newey_west(x, y, step = seq_len(n))
  b <- hl_obi_newey_west(x, y, step = seq_len(n) + c(rep(0L, 150), rep(20L, 150)))
  expect_equal(a$cor, b$cor)
  expect_false(isTRUE(all.equal(a$se, b$se)))
})

test_that("a series too short, or with no variation, is undecidable (NA), not zero", {
  expect_true(is.na(hl_obi_newey_west(rnorm(10), rnorm(10))$t))
  expect_true(is.na(hl_obi_newey_west(rep(1, 100), rnorm(100))$t))
  expect_error(hl_obi_newey_west(1:3, 1:2), "one length")
})

# ── detection and false-positive rate on synthetic series ───────────────────

.syn_series <- function(n, beta, seed, rho = 0.5) {
  set.seed(seed)
  x <- as.numeric(stats::filter(rnorm(n), rho, "recursive"))
  list(x = x, y = beta * x + rnorm(n))
}

test_that("a planted positive effect is detected (the null is not)", {
  # correlation about 0.1 at n = 3,000: t about 5.5, far above the registered final bar
  bar <- tail(hl_obi_boundaries(c(0.62, 1)), 1)
  t_plant <- vapply(1:20, function(s) { d <- .syn_series(3000, 0.1, s); hl_obi_newey_west(d$x, d$y)$t }, numeric(1))
  expect_true(all(t_plant > bar))
  # planted fault: the same effect with the wrong sign must be an opposite-sign finding
  t_flip <- vapply(1:20, function(s) { d <- .syn_series(3000, -0.1, s); hl_obi_newey_west(d$x, d$y)$t }, numeric(1))
  expect_true(all(t_flip < -bar))
  expect_equal(hl_obi_final_verdict(t_plant[1], 18900L, bar), "PASS")
  expect_equal(hl_obi_final_verdict(t_flip[1], 18900L, bar), "OPPOSITE_SIGN_FINDING")
  # planted fault: no effect is not a PASS
  d0 <- .syn_series(3000, 0, 1)
  expect_false(hl_obi_newey_west(d0$x, d0$y)$t > bar)
})

test_that("under the null the false-positive rate is near nominal (many seeds)", {
  n_seeds <- 4000L
  n_obs <- 1500L
  t0 <- vapply(seq_len(n_seeds), function(s) { d <- .syn_series(n_obs, 0, 1000L + s); hl_obi_newey_west(d$x, d$y)$t }, numeric(1))
  # two nominal levels: the registered per-market one-sided level, and a looser 5% one-sided
  # that has enough hits to measure
  r_reg <- mean(t0 > stats::qnorm(1 - .HL_OBI_ALPHA_MARKET))
  r_05  <- mean(t0 > stats::qnorm(0.95))
  message(sprintf("hl_obi null: %d seeds x %d obs; rate at registered alpha %.6f = %.5f; at 0.05 = %.4f",
                  n_seeds, n_obs, .HL_OBI_ALPHA_MARKET, r_reg, r_05))
  # binomial 99.9% band around the nominal rate, widened by the finite-sample tail of the normal
  # approximation that the registration itself flags as weakest in the tail
  expect_gt(r_05, 0.05 - 4 * sqrt(0.05 * 0.95 / n_seeds))
  expect_lt(r_05, 0.05 + 4 * sqrt(0.05 * 0.95 / n_seeds) + 0.01)
  expect_lt(r_reg, 4 * .HL_OBI_ALPHA_MARKET)
  expect_gt(r_reg, 0)   # the test can reject at all: a rate of exactly zero would mean a dead statistic
  expect_lt(abs(mean(t0)), 0.1)
})

# ── Lan-DeMets boundaries ───────────────────────────────────────────────────

test_that("the registered parameters are as pre-registered", {
  expect_equal(.HL_OBI_ALPHA_MARKET, 0.05 / 16)
  expect_equal(.HL_OBI_ALPHA_MARKET, 0.003125)
  expect_equal(c(.HL_OBI_DEPTH, .HL_OBI_NW_LAGS, .HL_OBI_N_TARGET, .HL_OBI_HORIZON_S, .HL_OBI_TOLERANCE_S),
               c(5L, 12L, 18900L, 300L, 30L))
})

test_that("boundaries match published Lan-DeMets O'Brien-Fleming-type values", {
  # Published (gsDesign::sfLDOF, one-sided 0.025; Lan and DeMets 1983, Biometrika 70:659;
  # Jennison and Turnbull 2000, ch. 7): two equally spaced looks 2.963, 1.969; three 3.710,
  # 2.511, 1.993.
  expect_equal(hl_obi_boundaries(c(0.5, 1), 0.025), c(2.963, 1.969), tolerance = 5e-4)
  expect_equal(hl_obi_boundaries(c(1, 2, 3) / 3, 0.025), c(3.710, 2.511, 1.993), tolerance = 5e-4)
  # a single look at fraction 1 is the plain one-sided normal bound
  expect_equal(hl_obi_boundaries(1, 0.025), stats::qnorm(0.975), tolerance = 1e-6)
})

test_that("the registered interim and final bars match the table in #1132", {
  # "about 3.94 / 2.736 at 0.52; about 3.58 / 2.741 at 0.62"
  b52 <- hl_obi_boundaries(c(0.52, 1))
  b62 <- hl_obi_boundaries(c(0.62, 1))
  expect_equal(b52, c(3.94, 2.736), tolerance = 2e-3)
  expect_equal(b62, c(3.58, 2.741), tolerance = 2e-3)
  # the final bar barely moves from the unadjusted 2.73 (the point of O'Brien-Fleming spending)
  expect_lt(abs(b62[2] - stats::qnorm(1 - .HL_OBI_ALPHA_MARKET)), 0.02)
})

test_that("spending is increasing and totals alpha at fraction 1", {
  tt <- c(0.2, 0.5, 0.8, 1)
  s <- hl_obi_spend(tt)
  expect_true(all(diff(s) > 0))
  expect_equal(s[4], .HL_OBI_ALPHA_MARKET)
  expect_error(hl_obi_spend(1.2), "(0, 1]", fixed = TRUE)
  expect_error(hl_obi_boundaries(c(0.6, 0.5)), "increasing")
})

test_that("a later interim look raises no bar above an earlier one's final", {
  # the interim bar falls as information accrues
  expect_gt(hl_obi_boundaries(c(0.52, 1))[1], hl_obi_boundaries(c(0.62, 1))[1])
})

test_that("interim verdicts never FAIL", {
  expect_equal(hl_obi_interim_verdict(4, 3.58), "INTERIM_PASS")
  expect_equal(hl_obi_interim_verdict(0.2, 3.58), "NOT_YET_DECIDED")
  expect_equal(hl_obi_interim_verdict(-4, 3.58), "OPPOSITE_SIGN_FINDING")
  expect_equal(hl_obi_interim_verdict(NA_real_, 3.58), "NOT_YET_DECIDED")
})

test_that("final verdicts: INDETERMINATE below the powered sample, FAIL inside the bar", {
  expect_equal(hl_obi_final_verdict(5, 18899L, 2.74), "INDETERMINATE")
  expect_equal(hl_obi_final_verdict(NA_real_, 20000L, 2.74), "INDETERMINATE")
  expect_equal(hl_obi_final_verdict(2.74, 18900L, 2.74), "FAIL")      # not strictly above
  expect_equal(hl_obi_final_verdict(-2.8, 18900L, 2.74), "OPPOSITE_SIGN_FINDING")
  expect_equal(hl_obi_final_verdict(0.1, 18900L, 2.74), "FAIL")
})

# ── the blinding guard ──────────────────────────────────────────────────────

test_that("reading real book data stops unless HL_OBI_UNBLIND is 1", {
  calls <- 0L
  fake <- function(coin, days) { calls <<- calls + 1L; .obi_snap(.t0, rep(1, 5), rep(1, 5)) }
  withr::with_envvar(c(HL_OBI_UNBLIND = NA), {
    expect_error(hl_obi_read_book(fake, "SYN", "2027-01-01"), class = "hl_obi_blinded")
    expect_error(hl_obi_run_market(fake, "SYN", "2027-01-01"), class = "hl_obi_blinded")
  })
  expect_equal(calls, 0L)    # the reader was never called
  for (v in c("", "0", "true", "yes", "TRUE", " 1")) {
    withr::with_envvar(c(HL_OBI_UNBLIND = v), {
      expect_error(hl_obi_read_book(fake, "SYN", "2027-01-01"), class = "hl_obi_blinded")
    })
  }
  expect_equal(calls, 0L)
  # planted fault: with the flag set exactly to "1" the reader IS called, so the gate can pass
  withr::with_envvar(c(HL_OBI_UNBLIND = "1"), {
    out <- hl_obi_read_book(fake, "SYN", "2027-01-01")
    expect_s3_class(out, "data.frame")
    res <- hl_obi_run_market(fake, "SYN", "2027-01-01")
    expect_true(is.list(res))
  })
  expect_equal(calls, 2L)
})

test_that("the file itself has no path to real data (no reader, no network, no dataset name)", {
  src <- paste(readLines(here::here("R/hl_obi.R"), warn = FALSE), collapse = "\n")
  expect_false(grepl("read_parquet|arrow::|hf://|httr2|curl::|download|perp_l2_book|open_dataset", src))
})

test_that("no target of the pipeline uses the order-book test (blinded: not wired in)", {
  tg <- paste(readLines(here::here("docs", "_targets.R"), warn = FALSE), collapse = "\n")
  expect_false(grepl("hl_obi", tg))
})
