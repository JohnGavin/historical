testthat::local_edition(3)
suppressMessages(pkgload::load_all(here::here("packages/historicaldata"), quiet = TRUE))
source(here::here("R/utils_align.R"))
source(here::here("R/falsification_keff.R"))

# Refs #1198 item 2. The correlation behind the effective number of tests used
# to be taken from a full join on date of three DAILY and three MONTHLY return
# series, which pairs each monthly return with the one daily return on the same
# date. The helpers must put every series on one monthly grid first, over one
# common window, so the correlation is of like with like.

# Synthetic inputs with a known monthly structure: a daily series and a monthly
# series that share a monthly factor have a high monthly correlation, while the
# same-date pairing of one monthly value with one daily value is close to noise.
make_inputs <- function(n_months = 60L, late_start = 12L, seed = 1198L) {
  set.seed(seed)
  months <- seq(as.Date("2015-01-01"), by = "month", length.out = n_months)
  f <- matrix(stats::rnorm(n_months * 3L, 0.01, 0.04), n_months, 3L)
  month_ret <- function(k, own = 0) f[, k] + stats::rnorm(n_months, 0, 0.004) + own

  daily_from_monthly <- function(r_m) {
    out <- lapply(seq_len(n_months), function(i) {
      d <- seq(months[i], by = "day",
               length.out = as.integer(format(seq(months[i], by = "month", length.out = 2L)[2L] - 1, "%d")))
      d <- d[as.integer(format(d, "%u")) <= 5L]
      noise <- stats::rnorm(length(d), 0, 0.01)
      lr <- noise - mean(noise) + log1p(r_m[i]) / length(d)
      tibble::tibble(date = d, strategy_ret = expm1(lr))
    })
    dplyr::bind_rows(out)
  }
  monthly_series <- function(r_m, from = 1L) {
    d <- as.Date(format(seq(months[1L], by = "month", length.out = n_months + 1L)[-1L] - 1, "%Y-%m-%d"))
    wd <- as.integer(format(d, "%u"))
    d <- d - ifelse(wd == 6L, 1L, ifelse(wd == 7L, 2L, 0L))
    tibble::tibble(date = d, strategy_ret = r_m)[from:n_months, ]
  }
  list(
    a = daily_from_monthly(month_ret(1L)),
    b = daily_from_monthly(month_ret(2L)),
    c = daily_from_monthly(month_ret(3L)),
    d = monthly_series(month_ret(1L)),                      # shares factor 1 with a
    e = monthly_series(month_ret(2L)),                      # shares factor 2 with b
    f = monthly_series(month_ret(3L), from = late_start + 1L) # starts later
  )
}

test_that("fals_align_monthly puts mixed-frequency series on one complete monthly grid", {
  s <- make_inputs()
  al <- fals_align_monthly(s, label = "test")
  expect_identical(colnames(al$mat), names(s))
  expect_identical(nrow(al$mat), 48L)          # 60 months, series f starts 12 months late
  expect_false(anyNA(al$mat))
  expect_length(al$dates, 48L)
  expect_s3_class(al$dates, "Date")
  # a daily series and the monthly series sharing its factor agree month by month
  expect_gt(stats::cor(al$mat[, "a"], al$mat[, "d"]), 0.8)
  expect_gt(stats::cor(al$mat[, "b"], al$mat[, "e"]), 0.8)
})

test_that("the old same-date pairing does not recover that structure (contrast)", {
  s <- make_inputs()
  joined <- dplyr::full_join(
    dplyr::rename(s$a, a = strategy_ret),
    dplyr::rename(s$d, d = strategy_ret),
    by = "date"
  )
  old <- stats::cor(joined$a, joined$d, use = "pairwise.complete.obs")
  expect_lt(abs(old), 0.5)
})

test_that("fals_align_monthly aborts, naming the caller, with fewer than 24 complete months", {
  s <- make_inputs(n_months = 40L, late_start = 20L)   # 20 complete months
  expect_error(fals_align_monthly(s, label = "fals_keff"), "fals_keff: only 20")
  expect_error(fals_align_monthly(s, label = "fals_tail_independence"),
               "fals_tail_independence: only 20")
})

test_that("fals_keff_compute returns the count on the monthly basis, with its provenance", {
  s <- make_inputs()
  out <- fals_keff_compute(s)
  al <- fals_align_monthly(s, label = "test")
  expect_identical(out$period, "month")
  expect_identical(out$n_obs, 48L)
  expect_identical(out$date_start, min(al$dates))
  expect_identical(out$date_end, max(al$dates))
  expect_equal(out$K_eff_frob, hd_keff_frob(al$mat)$K_eff_frob)
  expect_equal(out$sigma, stats::cor(al$mat))
  expect_gte(out$K_eff_strat, 1)
  expect_lte(out$K_eff_strat, 6)
  # shared factors make the six strategies worth clearly fewer than six tests
  expect_lt(out$K_eff_strat, 5)
})

test_that("the target calls the function and both alignment users share one helper (#1198)", {
  src <- paste(readLines(here::here("R", "plan_falsification.R"), warn = FALSE), collapse = "\n")
  keff_body <- sub("(?s).*tar_target\\(fals_keff,", "", src, perl = TRUE)
  keff_body <- sub("(?s)\\n    targets::tar_target\\(fals_delta_z.*", "", keff_body, perl = TRUE)
  expect_no_match(keff_body, "full_join")
  expect_match(keff_body, "fals_keff_compute\\(")
  tail_body <- sub("(?s).*tar_target\\(fals_tail_independence,", "", src, perl = TRUE)
  tail_body <- sub("(?s)\\n    targets::tar_target\\(fals_dsr_avoid_worst.*", "", tail_body, perl = TRUE)
  expect_match(tail_body, "fals_align_monthly\\(")
  expect_no_match(tail_body, "align_period\\(")
  helper_src <- paste(readLines(here::here("R", "falsification_keff.R"), warn = FALSE), collapse = "\n")
  expect_match(helper_src, "align_period\\(")
  expect_no_match(helper_src, "full_join")
  expect_match(helper_src, "fals_align_monthly\\(series, label = \"fals_keff\"\\)")
})

test_that("the pipeline sources the helper file after utils_align.R", {
  tgt <- readLines(here::here("docs", "_targets.R"), warn = FALSE)
  i_align <- grep('source\\(here::here\\("R/utils_align.R"\\)\\)', tgt)
  i_keff  <- grep('source\\(here::here\\("R/falsification_keff.R"\\)\\)', tgt)
  expect_length(i_keff, 1L)
  expect_lt(i_align, i_keff)
})

test_that("the page text states the monthly basis, the month count and that the count is approximate", {
  vig <- paste(readLines(here::here("R", "plan_falsification_vignette.R"), warn = FALSE), collapse = "\n")
  expect_match(vig, "fals_keff\\$n_obs")
  expect_match(vig, "The correlation is of monthly returns over the \", fals_keff\\$n_obs", fixed = FALSE)
  expect_match(vig, "ncol\\(fals_keff\\$sigma\\)")
  expect_no_match(vig, "all 6 strategies")
  expect_match(vig, "approximate")
})
