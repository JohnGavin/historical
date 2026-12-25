testthat::local_edition(3)

# #657 audit F3: decay_metrics gates each month on the min-stocks threshold
# that stk_max/stk_drif/xgb_drif portfolios enforce, and reports the count.

source(here::here("R/plan_alpha_decay.R"))

.thin_fixture <- function(n_thin = 36L, n_full = 60L) {
  rbind(
    data.frame(ym = "2020-01", ticker = sprintf("A%03d", seq_len(n_full))),
    data.frame(ym = "2020-02", ticker = sprintf("A%03d", seq_len(n_thin))),
    data.frame(ym = "2020-03", ticker = sprintf("A%03d", seq_len(n_full)))
  )
}

test_that("a thin month is excluded and counted", {
  out <- .decay_min_stocks_gate(.thin_fixture(), min_stocks = 50)
  expect_equal(out$n_dropped, 1L)
  expect_false("2020-02" %in% out$data$ym)
  expect_equal(nrow(out$data), 120L)
})

test_that("a panel with no thin month is unchanged", {
  fx <- .thin_fixture(n_thin = 60L)
  out <- .decay_min_stocks_gate(fx, min_stocks = 50)
  expect_equal(out$n_dropped, 0L)
  expect_equal(out$data, fx)
})

test_that("a month with exactly the minimum is kept", {
  out <- .decay_min_stocks_gate(.thin_fixture(n_thin = 50L), min_stocks = 50)
  expect_equal(out$n_dropped, 0L)
})

test_that("decay_metrics applies the gate with the shared n_deciles * 5 threshold and reports the count", {
  tl <- plan_alpha_decay()
  hit <- vapply(tl, function(t) identical(t$settings$name, "decay_metrics"), logical(1))
  cmd <- gsub("\\s+", " ", paste(deparse(tl[[which(hit)]]$command$expr), collapse = " "))
  expect_match(cmd, ".decay_min_stocks_gate(merged, stk_params$n_deciles * 5)", fixed = TRUE)
  expect_match(cmd, "months_thin_dropped", fixed = TRUE)
})
