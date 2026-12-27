testthat::local_edition(3)
hx_load_harness()

# The runner script end to end on synthetic fixture tables and a temporary log.
rscript <- file.path(R.home("bin"), "Rscript")
run_it <- function(args) {
  out <- suppressWarnings(system2(rscript, c(here::here("scripts", "run_study.R"), args),
                                  stdout = TRUE, stderr = TRUE))
  list(status = attr(out, "status") %||% 0L, out = out)
}
`%||%` <- function(a, b) if (is.null(a)) b else a

fixture <- function() {
  d <- withr::local_tempdir(.local_envir = parent.frame())
  tabs <- hx_synth_tables(seed = 21, coins = LETTERS[1:6], drift = -0.03^2 / 2,
                          volume_base = 6e6)
  arrow::write_parquet(tabs$daily, file.path(d, "perp_daily.parquet"))
  arrow::write_parquet(tabs$funding, file.path(d, "perp_funding_daily.parquet"))
  arrow::write_parquet(tabs$markets, file.path(d, "perp_markets.parquet"))
  y <- yaml::read_yaml(here::here("studies", "trend_crypto5.yaml"))
  y$from <- "2025-02-01"; y$to <- "2025-06-30"
  y$params$lookback <- c(20, 60)
  y$block_length <- 10
  f <- file.path(d, "study.yaml")
  yaml::write_yaml(y, f)
  list(dir = d, yaml = f)
}

test_that("the runner: dry run prints counts and no returns, writes nothing; a real run logs first", {
  fx <- fixture()
  log <- withr::local_tempdir()
  dry <- run_it(c(fx$yaml, "--dry-run", "--log-dir", log, "--source-dir", fx$dir))
  expect_equal(dry$status, 0L)
  expect_true(any(grepl("trials 16", dry$out)))
  expect_true(any(grepl("eligible markets at each month start", dry$out)))
  expect_false(any(grepl("sharpe|return|status:", dry$out, ignore.case = TRUE) &
                     !grepl("eligible|no-funding", dry$out)))
  expect_length(list.files(log, recursive = TRUE), 0L)
  real <- run_it(c(fx$yaml, "--log-dir", log, "--source-dir", fx$dir))
  expect_true(real$status %in% c(0L, 1L), info = paste(real$out, collapse = "\n"))
  expect_true(any(grepl("logged the study before the run", real$out)))
  expect_equal(nrow(hd_rlog_query("implementations", base_dir = log)), 16L)
  expect_equal(nrow(hd_rlog_query("results", base_dir = log)), 16L)
  expect_true(file.exists(file.path(log, "results", "report.md")))
  # a rerun compares only and writes no second set of rows
  again <- run_it(c(fx$yaml, "--log-dir", log, "--source-dir", fx$dir))
  expect_true(any(grepl("already logged", again$out)))
  expect_true(any(grepl("0 differ", again$out)))
  expect_equal(nrow(hd_rlog_query("results", base_dir = log)), 16L)
})

test_that("the runner refuses: usage, fixtures with the committed log, unknown study, bad date", {
  fx <- fixture()
  expect_equal(run_it(character())$status, 2L)
  expect_equal(run_it(c(fx$yaml, "--source-dir", fx$dir))$status, 2L)
  expect_equal(run_it(c(file.path(fx$dir, "nope.yaml"), "--dry-run"))$status, 2L)
  y <- yaml::read_yaml(fx$yaml); y$to <- "2026-06-30"; yaml::write_yaml(y, fx$yaml)
  r <- run_it(c(fx$yaml, "--dry-run", "--log-dir", withr::local_tempdir(), "--source-dir", fx$dir))
  expect_false(r$status == 0L)
  expect_true(any(grepl("data cut", r$out)))
})
