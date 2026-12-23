testthat::local_edition(3)
# The leaderboard prints the levels it uses (verdict p cut-offs, detection
# alpha and power, bootstrap interval level) read from where each is set, never
# typed (#1230). Guards:
#   (1) follows-the-home: change an input, the printed text changes
#   (2) today's text: at today's values the derived strings equal the text the
#       page published before this change (no visible change from the refactor)
#   (3) literal guard: no typed copy of a level in code (comments excluded)
#   (4) call guard: R/plan_leaderboard.R calls hd_detection_power() without
#       alpha or target_power, so the function's formals ARE the levels in use

source(here::here("R/glossary.R"))
source(here::here("R/column_popover.R"))
source(here::here("R/strategy_verdict.R"))
source(here::here("R/leaderboard_caption.R"))
source(here::here("R/plan_bootstrap_ci.R"))
source(here::here("packages/historicaldata/R/hd_detection_power.R"))

.lv_fixture <- function() {
  n <- 13L
  data.frame(
    strategy = paste0("S", seq_len(n)),
    credible = rep(TRUE, n),
    ssr = rep(1.5, n),
    net_cagr = rep(0.05, n),
    gross_convention = rep(1, n),
    is_cap = rep(FALSE, n),
    G_capped = rep(NA_real_, n),
    backstop_binds = rep(FALSE, n),
    detection_underpowered = rep(FALSE, n),
    sigma_target_used = rep(NA_real_, n),
    backstop_used = rep(NA_real_, n),
    cost_per_trade_bps = rep(10, n),
    redundant = rep(FALSE, n),
    stringsAsFactors = FALSE
  )
}

.lv_caption_text <- function(lv) {
  cap <- hd_leaderboard_caption(
    .lv_fixture(), gh_base = "https://github.com/JohnGavin/historical",
    git_sha = "abc123", kraw = 17L, keff = 9.4, has_sharpe_ci = TRUE,
    n_ci_crosses_zero = 4L, levels = lv
  )
  html <- as.character(htmltools::tagList(cap$short, cap$details))
  doc <- xml2::read_html(paste0("<html><body>", html, "</body></html>"))
  nodes <- xml2::xml_find_all(doc, "//*[@data-bs-content]")
  pop <- vapply(nodes, function(nd) xml2::xml_attr(nd, "data-bs-content"), character(1))
  paste(c(html, pop), collapse = "\n")
}

# The real homes, evaluated: the boot_params target's own command, the verdict
# rule list, and hd_detection_power() itself.
.lv_real_boot_params <- function() {
  tgt <- plan_bootstrap_ci()[[1]]
  eval(tgt$command$expr)
}
.lv_real_levels <- function() {
  hd_leaderboard_levels(.lv_real_boot_params(), detection_fn = hd_detection_power)
}

# ---- (1) follows the home --------------------------------------------------

test_that("(1) levels, line and caption follow their homes", {
  bp <- list(n_draws = 777L, block_size = 6L, ci_lo = 0.10, ci_hi = 0.90)
  rule <- STRATEGY_VERDICT_RULE
  rule$keep_dsr_p_below <- 0.01
  rule$fail_dsr_p_above <- 0.7
  rule$fail_net_cagr_below <- -0.02
  stub <- function(alpha = 0.025, target_power = 0.9) NULL
  lv <- hd_leaderboard_levels(bp, rule = rule, detection_fn = stub)

  expect_equal(lv$interval_level, 0.8)
  expect_equal(lv$n_draws, 777)
  expect_equal(lv$block_size, 6)
  expect_equal(lv$verdict_keep_p, 0.01)
  expect_equal(lv$verdict_fail_p, 0.7)
  expect_equal(lv$verdict_fail_net_cagr, -0.02)
  expect_equal(lv$detection_alpha, 0.025)
  expect_equal(lv$detection_power, 0.9)

  line <- hd_leaderboard_levels_line(lv)
  expect_match(line, "p below 0.01;", fixed = TRUE)
  expect_match(line, "net CAGR (compound annual growth rate) is below -0.02 and its p is above 0.7,",
               fixed = TRUE)
  expect_match(line, "hindsight or no-alpha result whatever its p", fixed = TRUE)
  expect_match(line, "alpha 0.025 at 90% power", fixed = TRUE)
  expect_match(line, "80% block-bootstrap (777 draws, 6-month blocks)", fixed = TRUE)

  txt <- .lv_caption_text(lv)
  expect_match(txt, "alpha=0.025 one-sided, 90% power", fixed = TRUE)
  expect_match(txt, "whose 80% CI spans zero", fixed = TRUE)
  expect_match(txt, "[80% block-bootstrap CI lo, hi] (777 draws, 6-month blocks", fixed = TRUE)
})

test_that("(1) each failure cut-off changes the line on its own", {
  base <- hd_leaderboard_levels_line(hd_leaderboard_levels(NULL, detection_fn = NULL))
  r1 <- STRATEGY_VERDICT_RULE
  r1$fail_net_cagr_below <- r1$fail_net_cagr_below - 0.125
  l1 <- hd_leaderboard_levels_line(hd_leaderboard_levels(NULL, rule = r1, detection_fn = NULL))
  expect_false(identical(l1, base))
  expect_match(l1, paste0("below ", hd_fmt_decimal(r1$fail_net_cagr_below), " and its p"),
               fixed = TRUE)
  r2 <- STRATEGY_VERDICT_RULE
  r2$fail_dsr_p_above <- r2$fail_dsr_p_above + 0.125
  l2 <- hd_leaderboard_levels_line(hd_leaderboard_levels(NULL, rule = r2, detection_fn = NULL))
  expect_false(identical(l2, base))
  expect_match(l2, paste0("its p is above ", hd_fmt_decimal(r2$fail_dsr_p_above), ","),
               fixed = TRUE)
})

test_that("(1) a level that cannot be read prints 'not available', never a number", {
  lv <- hd_leaderboard_levels(NULL, detection_fn = NULL)
  expect_true(all(is.na(unlist(lv[c("interval_level", "ci_lo", "ci_hi", "n_draws",
                                    "block_size", "detection_alpha", "detection_power")]))))
  line <- hd_leaderboard_levels_line(lv)
  expect_match(line, "alpha not available at not available power", fixed = TRUE)
  expect_match(line, "intervals are not available block-bootstrap", fixed = TRUE)
  expect_no_match(line, "[0-9]+ draws")
  # the caption built without levels carries no default number either
  txt <- .lv_caption_text(NULL)
  expect_match(txt, "alpha=not available one-sided", fixed = TRUE)
  expect_no_match(txt, "alpha=0\\.05|90% CI|1000 draws")
})

# ---- (2) today's text ------------------------------------------------------

test_that("(2) at today's values the derived text equals the text published before", {
  lv <- .lv_real_levels()
  expect_identical(hd_fmt_decimal(lv$detection_alpha), "0.05")
  expect_identical(hd_fmt_percent(lv$detection_power), "80%")
  expect_identical(hd_fmt_percent(lv$interval_level), "90%")
  expect_identical(hd_fmt_percent(lv$ci_lo), "5%")
  expect_identical(hd_fmt_percent(lv$ci_hi), "95%")
  expect_identical(hd_fmt_decimal(lv$verdict_keep_p), "0.05")
  expect_identical(hd_fmt_decimal(lv$verdict_fail_p), "0.5")
  expect_identical(hd_fmt_decimal(lv$verdict_fail_net_cagr), "0")
  expect_identical(
    paste0(.lv_count(lv$n_draws), " draws, block=", .lv_count(lv$block_size), "m"),
    "1000 draws, block=3m"
  )
  # Built from the rule and the real levels, not from typed numbers.
  r <- STRATEGY_VERDICT_RULE
  expect_identical(
    hd_leaderboard_levels_line(lv),
    paste0(
      "Settings in use for this table: a strategy is kept only with a deflated-Sharpe p below ",
      hd_fmt_decimal(r$keep_dsr_p_below),
      "; it fails when its net CAGR (compound annual growth rate) is below ",
      hd_fmt_decimal(r$fail_net_cagr_below), " and its p is above ",
      hd_fmt_decimal(r$fail_dsr_p_above),
      ", or when it is a hindsight or no-alpha result whatever its p; detection power assumes ",
      "alpha ", hd_fmt_decimal(lv$detection_alpha), " at ", hd_fmt_percent(lv$detection_power),
      " power; intervals are ", hd_fmt_percent(lv$interval_level), " block-bootstrap (",
      .lv_count(lv$n_draws), " draws, ", .lv_count(lv$block_size), "-month blocks)."
    )
  )
  txt <- .lv_caption_text(lv)
  expect_match(txt, "alpha=0.05 one-sided, 80% power", fixed = TRUE)
  expect_match(txt, "whose 90% CI spans zero.", fixed = TRUE)
  expect_match(txt, "[90% block-bootstrap CI lo, hi] (1000 draws, 3-month blocks", fixed = TRUE)
})

# ---- (3) literal guard -----------------------------------------------------

# Code lines only: comment-only lines are out of scope (they restate numbers
# for readers and are not displayed).
.lv_code_lines <- function(path) {
  x <- readLines(path, warn = FALSE)
  x[!grepl("^\\s*#", x)]
}

.lv_literal_patterns <- c(
  "alpha ?= ?0\\.05",
  "90% (CI|block)",
  "80% power",
  "5%, 95%",
  "[0-9]+ draws",
  "block=[0-9]+m",
  "p is above [0-9]",
  "net CAGR \\(compound annual growth rate\\) is below -?[0-9]"
)

test_that("(3) no typed copy of a level in the caption builder or the page", {
  for (f in c("R/leaderboard_caption.R", "docs/leaderboard.qmd")) {
    code <- .lv_code_lines(here::here(f))
    expect_gt(length(code), 100L)  # the file was actually read
    for (p in .lv_literal_patterns) {
      hits <- grep(p, code, value = TRUE)
      expect_identical(hits, character(0), info = paste(f, p))
    }
  }
})

test_that("(3) the literal guard itself catches a typed level", {
  typed <- c("x <- 1", "  # alpha=0.05 in a comment is ignored", "y <- 'alpha=0.05 one-sided'")
  tmp <- withr::local_tempfile(fileext = ".R")
  writeLines(typed, tmp)
  code <- .lv_code_lines(tmp)
  expect_length(grep(.lv_literal_patterns[1], code), 1L)
})

# ---- (4) call guard --------------------------------------------------------

# One walker: every hd_detection_power() call in a list of expressions.
.lv_find_calls <- function(exprs) {
  calls <- list()
  walk <- function(e) {
    if (is.call(e)) {
      if (identical(e[[1]], quote(hd_detection_power))) calls[[length(calls) + 1L]] <<- e
      for (k in Filter(is.call, as.list(e))) walk(k)
    }
  }
  for (e in exprs) walk(e)
  calls
}

test_that("(4) plan_leaderboard.R calls hd_detection_power() without alpha/target_power", {
  exprs <- parse(here::here("R/plan_leaderboard.R"), keep.source = FALSE)
  calls <- .lv_find_calls(exprs)
  expect_gte(length(calls), 1L)  # the call was found (else the guard is blind)
  for (cl in calls) {
    expect_false(any(c("alpha", "target_power") %in% names(cl)))
  }
})

test_that("(4) the call guard's walker finds a passed alpha", {
  e <- expression(f(hd_detection_power(sharpe_annual = 1, alpha = 0.01)))
  calls <- .lv_find_calls(e)
  expect_length(calls, 1L)
  expect_true("alpha" %in% names(calls[[1]]))
})
