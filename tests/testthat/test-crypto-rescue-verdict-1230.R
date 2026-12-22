testthat::local_edition(3)

# Refs #1230: the crypto rescue test gives PASS / FAIL / INDETERMINATE from the
# uncertainty of the Sharpe ratio and from the comparison with the alternative,
# with no typed threshold: every level comes from `inference_params`.

suppressMessages(pkgload::load_all(
  here::here("packages/historicaldata"), quiet = TRUE
))
source(here::here("R/crypto_momentum_helpers.R"), local = TRUE)
source(here::here("R/plan_inference_params.R"), local = TRUE)
source(here::here("R/plan_crypto_momentum.R"), local = TRUE)
source(here::here("R/glossary.R"), local = TRUE)
source(here::here("R/column_popover.R"), local = TRUE)

PPY <- 365L
N <- 3000L
SD_DAILY <- 0.01  # daily standard deviation of the synthetic log returns

# The parameter home, read from its target definition (never retyped here).
HOME <- eval(plan_inference_params()[[1]]$command$expr)
BLOCK <- 21L

# Series whose sample arithmetic annual Sharpe is exactly `sharpe` (the sample
# is standardised, so the tests do not depend on a lucky draw).
make_ret <- function(sharpe, seed, n = N) {
  set.seed(seed)
  z <- stats::rnorm(n)
  z <- (z - mean(z)) / stats::sd(z)
  mu <- sharpe * SD_DAILY / sqrt(PPY)
  mu + SD_DAILY * z
}

verdict_of <- function(r, k = 1L, gap = NULL, ...) {
  args <- modifyList(
    list(
      net_ret = r, periods_per_year = PPY, k_trials = k,
      alpha = HOME$alpha, ci_level = HOME$ci_level,
      target_power = HOME$target_power, block_size = BLOCK,
      n_draws = HOME$n_draws, seed = HOME$seed, gap = gap
    ),
    list(...)
  )
  do.call(crypto_sharpe_verdict, args)
}

dated <- function(r) {
  tibble::tibble(date = as.Date("2020-01-01") + seq_along(r) - 1L, ret = r)
}

gap_of <- function(strategy, alternative, label = "alt") {
  crypto_paired_gap(
    dated(strategy), dated(alternative), label,
    periods_per_year = PPY, ci_level = HOME$ci_level, n_draws = HOME$n_draws,
    block_size = BLOCK, min_n = HOME$min_n, seed = HOME$seed
  )
}

# ── Verdict rule ─────────────────────────────────────────────────────────────

test_that("strong positive series is PASS (no alternative supplied)", {
  expect_equal(verdict_of(make_ret(3, 1))$verdict, "PASS")
})

test_that("weak positive series is INDETERMINATE, not PASS (sign alone is not enough)", {
  r <- make_ret(0.2, 2)
  expect_gt(mean(r) / stats::sd(r), 0)  # the old rule (sharpe > 0) would pass this
  out <- verdict_of(r)
  expect_equal(out$verdict, "INDETERMINATE")
  expect_lt(out$boot_lo, 0)
})

test_that("strong negative series is FAIL through the interval (boot_hi < 0)", {
  out <- verdict_of(make_ret(-3, 3))
  expect_lt(out$boot_hi, 0)
  expect_equal(out$verdict, "FAIL")
})

test_that("a weakly negative series whose interval spans zero is not FAIL", {
  out <- verdict_of(make_ret(-0.2, 3))
  expect_gt(out$boot_hi, 0)
  expect_equal(out$verdict, "INDETERMINATE")
})

test_that("K matters: PASS at K = 1, not PASS at K = 1000", {
  r <- make_ret(1, 4)
  expect_equal(verdict_of(r, k = 1L)$verdict, "PASS")
  expect_false(identical(verdict_of(r, k = 1000L)$verdict, "PASS"))
  expect_equal(verdict_of(r, k = 1000L)$k_trials, 1000L)
})

test_that("alpha comes from the argument: PASS at the owner default, not at a stricter alpha", {
  r <- make_ret(1.5, 4, n = 1000L)
  base <- verdict_of(r, k = 5L)
  # Precondition (fails loudly if the fixture drifts rather than passing vacuously):
  expect_gt(base$boot_lo, 0)
  expect_gt(base$dsr_pvalue, 0.05)
  expect_lte(base$dsr_pvalue, 0.10)
  expect_equal(verdict_of(r, k = 5L, alpha = 0.10)$verdict, "PASS")
  expect_equal(verdict_of(r, k = 5L, alpha = 0.05)$verdict, "INDETERMINATE")
})

test_that("the owner defaults live in the one home, not in the rule", {
  expect_equal(HOME$alpha, 0.10)
  expect_equal(HOME$ci_level, 0.90)
})

test_that("ci_level changes the interval width (90% narrower than 95%)", {
  r <- make_ret(1, 5)
  narrow <- verdict_of(r, ci_level = 0.90)
  wide <- verdict_of(r, ci_level = 0.95)
  expect_lt(narrow$boot_half_width, wide$boot_half_width)
  expect_equal(wide$boot_half_width, (wide$boot_hi - wide$boot_lo) / 2)
})

test_that("interval, periods and level are explicit: matches a direct call, differs from other settings", {
  r <- make_ret(1, 5)
  out <- verdict_of(r)
  tail_prob <- (1 - HOME$ci_level) / 2
  direct <- hd_block_boot_sharpe_ci(
    ret = r, n_draws = HOME$n_draws, block_size = BLOCK, ci_lo = tail_prob,
    ci_hi = 1 - tail_prob, seed = HOME$seed, periods_per_year = PPY
  )
  expect_equal(out$boot_lo, direct$sharpe_lo)
  expect_equal(out$boot_hi, direct$sharpe_hi)
  monthly <- hd_block_boot_sharpe_ci(
    ret = r, n_draws = HOME$n_draws, block_size = BLOCK, ci_lo = tail_prob,
    ci_hi = 1 - tail_prob, seed = HOME$seed, periods_per_year = 12L
  )
  expect_false(isTRUE(all.equal(out$boot_hi, monthly$sharpe_hi)))
  ninety_five <- hd_block_boot_sharpe_ci(
    ret = r, n_draws = HOME$n_draws, block_size = BLOCK, ci_lo = 0.025,
    ci_hi = 0.975, seed = HOME$seed, periods_per_year = PPY
  )
  expect_false(isTRUE(all.equal(out$boot_hi, ninety_five$sharpe_hi)))
})

test_that("same seed gives an identical row", {
  r <- make_ret(1, 6)
  expect_identical(verdict_of(r), verdict_of(r))
})

test_that("missing inference never yields PASS or FAIL", {
  out <- verdict_of(rep(0, 100))
  expect_equal(out$verdict, "INDETERMINATE")
})

test_that("a missing or out-of-range level aborts instead of defaulting", {
  r <- make_ret(1, 6)
  expect_error(crypto_sharpe_verdict(r, PPY, 1L), "alpha|argument")
  expect_error(verdict_of(r, alpha = 1.5), "strictly between")
  expect_error(verdict_of(r, ci_level = NA_real_), "strictly between")
})

test_that("the verdict series is in calendar order even when performance is not", {
  bt <- list(performance = tibble::tibble(
    date = as.Date("2020-01-01") + c(3, 4, 0, 1, 2),
    net_ret = c(0.4, 0.5, 0.1, 0.2, 0.3)
  ))
  expect_equal(crypto_ordered_net_ret(bt), c(0.1, 0.2, 0.3, 0.4, 0.5))
  # the target passes this ordered series, not bt$performance$net_ret
  src <- paste(readLines(here::here("R/plan_crypto_momentum.R")), collapse = "\n")
  expect_match(src, "net_ret = crypto_ordered_net_ret(bt)", fixed = TRUE)
})

# ── Smallest detectable Sharpe ───────────────────────────────────────────────

test_that("mde_sharpe follows the stated formula from the interval", {
  out <- verdict_of(make_ret(1, 5))
  z <- stats::qnorm(1 - (1 - HOME$ci_level) / 2)
  se_hat <- (out$boot_hi - out$boot_lo) / (2 * z)
  expect_equal(out$boot_half_width, (out$boot_hi - out$boot_lo) / 2)
  expect_equal(out$mde_sharpe, se_hat * (z + stats::qnorm(HOME$target_power)))
  # power above one half means the detectable Sharpe exceeds the half width
  expect_gt(out$mde_sharpe, out$boot_half_width)
})

test_that("less history gives a larger smallest detectable Sharpe", {
  long <- verdict_of(make_ret(1, 7, n = 3000L))
  short <- verdict_of(make_ret(1, 7, n = 600L))
  expect_gt(short$mde_sharpe, long$mde_sharpe)
})

test_that("target_power raises the smallest detectable Sharpe", {
  r <- make_ret(1, 7)
  expect_gt(
    verdict_of(r, target_power = 0.95)$mde_sharpe,
    verdict_of(r, target_power = 0.50)$mde_sharpe
  )
})

# ── Paired comparison with the alternative ───────────────────────────────────

test_that("clearly worse than the alternative is FAIL through the gap path only", {
  # Strategy does not PASS alone and its interval spans zero: FAIL cannot come
  # from boot_hi < 0, so it can only come from the gap path.
  s <- make_ret(0.2, 8)
  alt <- s + 0.002  # same noise, constant positive drift on the alternative
  g <- gap_of(s, alt)
  out <- verdict_of(s, gap = g)
  expect_lte(out$boot_lo, 0)
  expect_gte(out$boot_hi, 0)
  expect_lt(out$gap_hi, 0)
  expect_equal(out$verdict, "FAIL")
  # without the alternative the same series is INDETERMINATE
  expect_equal(verdict_of(s)$verdict, "INDETERMINATE")
})

test_that("a strategy that would PASS alone cannot PASS when clearly worse than its alternative", {
  s <- make_ret(3, 1)
  expect_equal(verdict_of(s)$verdict, "PASS")
  g <- gap_of(s, s + 0.002)
  out <- verdict_of(s, gap = g)
  expect_lt(out$gap_hi, 0)
  expect_false(identical(out$verdict, "PASS"))
  expect_equal(out$verdict, "FAIL")
})

test_that("a strategy that beats its alternative still PASSes", {
  s <- make_ret(3, 1)
  g <- gap_of(s, s - 0.002)
  out <- verdict_of(s, gap = g)
  expect_gt(out$gap_lo, 0)
  expect_equal(out$verdict, "PASS")
  expect_equal(out$alternative, "alt")
})

test_that("an alternative supplied with a missing gap bound never gives PASS or FAIL", {
  s <- make_ret(3, 1)
  g <- gap_of(s, s - 0.002)
  g$gap_lo <- NA_real_
  g$gap_hi <- NA_real_
  g$gap_reason <- "too few observations: 3 (need at least 21)"
  out <- verdict_of(s, gap = g)
  expect_equal(out$verdict, "INDETERMINATE")
  expect_equal(out$gap_reason, g$gap_reason)
  # with NO alternative supplied the same series PASSes
  expect_equal(verdict_of(s)$verdict, "PASS")
})

test_that("crypto_paired_gap pairs by date, not by position", {
  # Two series of equal length whose date ranges overlap only partly: the
  # strategy covers days 0..399, the alternative days 100..499.
  s <- dated(make_ret(1, 9, n = 400L))
  alt <- dated(make_ret(1, 10, n = 400L))
  alt$date <- alt$date + 100L
  g <- crypto_paired_gap(
    s, alt, "alt", periods_per_year = PPY, ci_level = HOME$ci_level,
    n_draws = HOME$n_draws, block_size = BLOCK, min_n = HOME$min_n,
    seed = HOME$seed
  )
  common <- intersect(s$date, alt$date)
  expect_equal(g$n_paired, length(common))
  expect_equal(g$n_paired, 300L)
  expect_true(is.na(g$gap_reason))
  expect_named(g, c("alternative", "gap_sharpe", "gap_lo", "gap_hi",
                    "gap_p_mean_diff", "n_paired", "gap_reason"))

  paired <- function(a, b) {
    hd_paired_sharpe_diff(
      a = a, b = b, periods_per_year = PPY, block_size = BLOCK,
      n_draws = HOME$n_draws, min_n = HOME$min_n, seed = HOME$seed,
      conf = HOME$ci_level
    )
  }
  # by hand on the intersected dates
  by_date <- paired(s$ret[s$date %in% common], alt$ret[alt$date %in% common])
  expect_equal(g$gap_sharpe, by_date$diff)
  expect_equal(g$gap_lo, by_date$ci_lo)
  expect_equal(g$gap_hi, by_date$ci_hi)
  # pairing row by row (what a positional join would do) gives another gap
  by_position <- paired(s$ret, alt$ret)
  expect_false(isTRUE(all.equal(g$gap_sharpe, by_position$diff)))
})

# ── Interpretation text names the condition that blocked PASS ────────────────

test_that("INDETERMINATE text: interval not above zero names the smallest detectable Sharpe", {
  row <- verdict_of(make_ret(0.2, 2))
  expect_equal(row$verdict, "INDETERMINATE")
  txt <- crypto_indeterminate_text(row, HOME$alpha)
  expect_match(txt, "^INDETERMINATE: ")
  expect_match(txt, "not distinguishable from zero at this history", fixed = TRUE)
  expect_match(txt, sprintf("smallest detectable Sharpe %.2f", row$mde_sharpe), fixed = TRUE)
  # a series with no alternative never mentions a comparison
  expect_no_match(txt, "comparison with")
  # and the interval-only case does not claim a positive interval
  expect_no_match(txt, "positive interval")
})

test_that("INDETERMINATE text: positive interval but deflated p above alpha names K, p and alpha", {
  r <- make_ret(1.5, 4, n = 1000L)
  strict <- 0.05
  row <- verdict_of(r, k = 5L, alpha = strict)
  expect_equal(row$verdict, "INDETERMINATE")
  expect_gt(row$boot_lo, 0)
  txt <- crypto_indeterminate_text(row, strict)
  expect_match(
    txt,
    sprintf(
      "positive interval, but not significant after allowing for 5 trials (deflated p %.3f > %.2f)",
      row$dsr_pvalue, strict
    ),
    fixed = TRUE
  )
  expect_no_match(txt, "not distinguishable")
  expect_no_match(txt, "comparison with")
})

test_that("INDETERMINATE text: missing gap bound names the alternative and the reason", {
  s <- make_ret(3, 1)
  g <- gap_of(s, s - 0.002)
  g$gap_lo <- NA_real_
  g$gap_hi <- NA_real_
  g$gap_reason <- "too few observations: 3 (need at least 21)"
  row <- verdict_of(s, gap = g)
  expect_equal(row$verdict, "INDETERMINATE")
  txt <- crypto_indeterminate_text(row, HOME$alpha)
  expect_match(
    txt,
    "comparison with alt could not be computed (too few observations: 3 (need at least 21))",
    fixed = TRUE
  )
  expect_no_match(txt, "not distinguishable")
  expect_no_match(txt, "not significant after allowing")
})

test_that("INDETERMINATE text: missing interval bound says it could not be computed", {
  row <- verdict_of(make_ret(0.2, 2))
  row$boot_lo <- NA_real_
  row$mde_sharpe <- NA_real_
  txt <- crypto_indeterminate_text(row, HOME$alpha)
  expect_match(txt, "could not be computed", fixed = TRUE)
  expect_no_match(txt, "not distinguishable", fixed = TRUE)
  # whole word only: "INDETERMINATE" itself contains the letters NA
  expect_no_match(txt, "\\bNA\\b")
})

test_that("the rescue target builds its INDETERMINATE text with the helper", {
  src <- paste(readLines(here::here("R/plan_crypto_momentum.R")), collapse = "\n")
  expect_match(src, "crypto_indeterminate_text(row, inference_params$alpha)", fixed = TRUE)
})

test_that("an interval wholly below zero is FAIL even when the gap bound is missing", {
  s <- make_ret(-3, 3)
  g <- gap_of(s, s - 0.002)
  g$gap_lo <- NA_real_
  g$gap_hi <- NA_real_
  g$gap_reason <- "too few observations: 3 (need at least 21)"
  out <- verdict_of(s, gap = g)
  expect_lt(out$boot_hi, 0)
  expect_true(is.na(out$gap_hi))
  expect_equal(out$verdict, "FAIL")
})

test_that("too few paired days gives NA bounds and a reason, not an error", {
  s <- dated(make_ret(1, 9, n = 400L))
  alt <- s[1:5, ]
  g <- crypto_paired_gap(
    s, alt, "alt", periods_per_year = PPY, ci_level = HOME$ci_level,
    n_draws = HOME$n_draws, block_size = BLOCK, min_n = HOME$min_n,
    seed = HOME$seed
  )
  expect_true(is.na(g$gap_hi))
  expect_match(g$gap_reason, "too few")
})

# ── No typed thresholds, one home for the parameters ─────────────────────────

# NUM_CONST tokens (with the integer suffix stripped) in lines `from` onward.
num_consts <- function(lines, from = 1L) {
  pd <- utils::getParseData(parse(text = lines, keep.source = TRUE))
  tok <- pd[pd$token == "NUM_CONST" & pd$line1 >= from, ]
  txt <- sub("L$", "", tok$text)
  txt[grepl("^[0-9.]", txt)]  # numbers only; TRUE/FALSE/NA_real_ are not thresholds
}
ALLOWED_CONSTS <- c("0", "1", "2")  # null value, unit, interval halving

test_that("the rule code contains no numeric literal other than 0, 1, 2", {
  helpers <- readLines(here::here("R/crypto_momentum_helpers.R"))
  plan <- readLines(here::here("R/plan_crypto_momentum.R"))
  h_from <- grep("^crypto_paired_gap <- function", helpers)
  p_from <- grep("tar_target\\(crypto_sharpe_inference", plan)
  expect_length(h_from, 1L)
  expect_length(p_from, 1L)
  found <- c(num_consts(helpers, h_from), num_consts(plan, p_from))
  expect_setequal(setdiff(found, ALLOWED_CONSTS), character(0))
  # positive control: the scanner does see a typed threshold
  expect_true("0.05" %in% num_consts(c(helpers, "x <- 0.05"), h_from))
})

test_that("sharpe_min is gone everywhere in the crypto code", {
  for (f in c("R/crypto_momentum_helpers.R", "R/plan_crypto_momentum.R",
              "R/plan_inference_params.R")) {
    expect_false(any(grepl("sharpe_min", readLines(here::here(f)))), info = f)
  }
})

test_that("the crypto inference targets read inference_params, so a change rebuilds exactly them", {
  tg <- plan_crypto_momentum()
  names(tg) <- vapply(tg, function(t) t$settings$name, character(1))
  deps_of <- function(nm) targets::tar_deps_raw(tg[[nm]]$command$expr[[1]])
  for (nm in c("crypto_sharpe_inference", "crypto_rescue_test")) {
    expect_true("inference_params" %in% deps_of(nm), info = nm)
  }
  # and nothing else in the crypto plan reads it
  others <- setdiff(names(tg), c("crypto_sharpe_inference", "crypto_rescue_test"))
  for (nm in others) {
    expect_false("inference_params" %in% deps_of(nm), info = nm)
  }
  expect_named(HOME, c("alpha", "ci_level", "target_power", "n_draws", "seed", "min_n"))
})

# ── Hover explanations ───────────────────────────────────────────────────────

test_that("mde_sharpe and gap_sharpe load from the glossary and build popovers", {
  gl <- load_column_glossary(here::here("data/column_glossary.yaml"))
  for (key in c("mde_sharpe", "gap_sharpe")) {
    expect_true(is.character(gl[[key]]$title) && nzchar(gl[[key]]$title), info = key)
    expect_true(is.character(gl[[key]]$short) && nzchar(gl[[key]]$short), info = key)
    html <- hd_glossary_popover(key, gl)
    expect_match(html, "data-bs-toggle=\"popover\"", fixed = TRUE)
    expect_match(html, gl[[key]]$title, fixed = TRUE)
    # the popover body is the glossary text (first words survive escaping)
    first_words <- paste(strsplit(gl[[key]]$short, " ")[[1]][3:6], collapse = " ")
    expect_match(html, first_words, fixed = TRUE)
  }
})

test_that("the gap popover says arithmetic vs growth-based; the mde popover says approximate and INDETERMINATE", {
  gl <- load_column_glossary(here::here("data/column_glossary.yaml"))
  expect_match(gl$gap_sharpe$short, "arithmetic", fixed = TRUE)
  expect_match(gl$gap_sharpe$short, "paired block bootstrap", fixed = TRUE)
  expect_match(gl$mde_sharpe$short, "approximate", fixed = TRUE)
  expect_match(gl$mde_sharpe$short, "INDETERMINATE", fixed = TRUE)
})

test_that("a glossary key with no usable title/short aborts, never a bare header", {
  gl <- list(only_title = list(title = "T"))
  expect_error(hd_glossary_popover("nope", gl), class = "hd_error_glossary_entry_missing")
  expect_error(hd_glossary_popover("only_title", gl), class = "hd_error_glossary_entry_missing")
})
