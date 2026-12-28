testthat::local_edition(3)
hx_load_harness()

# The runner script end to end on synthetic fixture tables and a temporary log.
rscript <- file.path(R.home("bin"), "Rscript")
# HX_RUNNER lets a scratch run point at another copy of the script (see helper-harness.R)
runner <- function() {
  r <- Sys.getenv("HX_RUNNER", unset = "")
  if (nzchar(r)) r else here::here("scripts", "run_study.R")
}
run_it <- function(args) {
  out <- suppressWarnings(system2(rscript, c(runner(), args), stdout = TRUE, stderr = TRUE))
  list(status = attr(out, "status") %||% 0L, out = out)
}
`%||%` <- function(a, b) if (is.null(a)) b else a

# `mod` changes the synthetic tables, `edit` the study list, before they are written.
fixture <- function(mod = identity, edit = identity) {
  d <- withr::local_tempdir(.local_envir = parent.frame())
  tabs <- mod(hx_synth_tables(seed = 21, coins = LETTERS[1:6], drift = -0.03^2 / 2,
                              volume_base = 6e6))
  arrow::write_parquet(tabs$daily, file.path(d, "perp_daily.parquet"))
  arrow::write_parquet(tabs$funding, file.path(d, "perp_funding_daily.parquet"))
  arrow::write_parquet(tabs$markets, file.path(d, "perp_markets.parquet"))
  y <- yaml::read_yaml(here::here("studies", "trend_crypto5.yaml"))
  y$from <- "2025-02-01"; y$to <- "2025-06-30"
  y$params$lookback <- c(20, 60)
  y$block_length <- 10
  y <- edit(y)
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
  expect_true(any(grepl("preflight: OK", dry$out)))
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

# A coin that is eligible in February and held until after March's month start has no funding
# row for the first days of March, and the old dry run (eligible days only) said "none".
spill <- function(t) {
  t$daily$volume_base[t$daily$coin == "F" & t$daily$date >= as.Date("2025-01-01")] <- 1e-9
  gap <- as.Date("2025-03-01") + 0:2
  t$funding <- t$funding[!(t$funding$coin == "F" & t$funding$date %in% gap), ]
  t
}

test_that("C8: a failed preflight stops a dry run and a real run before anything is logged", {
  fx <- fixture(mod = spill)
  log <- withr::local_tempdir()
  dry <- run_it(c(fx$yaml, "--dry-run", "--log-dir", log, "--source-dir", fx$dir))
  expect_equal(dry$status, 1L, info = paste(dry$out, collapse = "\n"))
  expect_true(any(grepl("preflight: FAILED", dry$out)))
  expect_true(any(grepl("F 2025-03-01 \\(no funding while held\\)", dry$out)))
  real <- run_it(c(fx$yaml, "--log-dir", log, "--source-dir", fx$dir))
  expect_equal(real$status, 1L)
  expect_true(any(grepl("the preflight failed; nothing logged", real$out)))
  expect_length(list.files(log, recursive = TRUE), 0L)
})

test_that("C16: a rerun that differs from the logged results leaves the existing report alone and exits 1", {
  fx <- fixture(); log <- withr::local_tempdir()
  first <- run_it(c(fx$yaml, "--log-dir", log, "--source-dir", fx$dir))
  expect_true(first$status %in% c(0L, 1L), info = paste(first$out, collapse = "\n"))
  rpt <- file.path(log, "results", "report.md")
  before <- unname(tools::md5sum(rpt))
  expect_false(is.na(before))
  # the same study and dataset version, but one coin's prices differ from 1 April on (it
  # stands in for a change of the code): the study hash is the same, the numbers are not
  shift <- function(t) {
    ix <- t$daily$coin == "D" & t$daily$date >= as.Date("2025-04-01")   # D is among the five most traded
    for (col in c("open", "high", "low", "close")) t$daily[[col]][ix] <- t$daily[[col]][ix] * 1.5
    t$daily$volume_base[ix] <- t$daily$volume_base[ix] / 1.5
    t
  }
  fx2 <- fixture(mod = shift)
  second <- run_it(c(fx2$yaml, "--log-dir", log, "--source-dir", fx2$dir))
  expect_equal(second$status, 1L, info = paste(second$out, collapse = "\n"))
  expect_true(any(grepl("already logged", second$out)))
  expect_true(any(grepl("[1-9][0-9]* differ", second$out)))
  expect_true(any(grepl("left alone", second$out)))
  expect_identical(unname(tools::md5sum(rpt)), before)
  expect_equal(nrow(hd_rlog_query("results", base_dir = log)), 16L)
  # a rerun that matches still writes the report
  unlink(rpt)
  again <- run_it(c(fx$yaml, "--log-dir", log, "--source-dir", fx$dir))
  expect_true(again$status %in% c(0L, 1L))
  expect_true(file.exists(rpt))
})

test_that("C17: an explicit market list of another length than the rule's top-n can run", {
  three <- function(y) { y$markets <- list("A", "B", "C"); y }
  fx <- fixture(edit = three); log <- withr::local_tempdir()
  real <- run_it(c(fx$yaml, "--log-dir", log, "--source-dir", fx$dir))
  expect_true(real$status %in% c(0L, 1L), info = paste(real$out, collapse = "\n"))
  expect_true(any(grepl("logged the study before the run", real$out)), info = paste(real$out, collapse = "\n"))
  expect_true(any(grepl("eligible markets at each month start \\(need 3\\)", real$out)))
  expect_equal(nrow(hd_rlog_query("results", base_dir = log)), 16L)
})

# The runner is a separate Rscript, so cli picks its bullet from the machine's locale (a
# cross mark in UTF-8, "x" otherwise); the snapshot uses "x" in every locale.
ascii_bullet <- function(x) gsub("\u2716", "x", x, fixed = TRUE)

test_that("the main aborts of the runner read well", {
  fx <- fixture(); log <- withr::local_tempdir()
  r <- run_it(c(fx$yaml, "--source-dir", fx$dir))
  expect_snapshot(cat(grep("run_study:", r$out, value = TRUE), sep = "\n"), transform = ascii_bullet)
  y <- yaml::read_yaml(fx$yaml); y$delay <- list(1.5); yaml::write_yaml(y, fx$yaml)
  r2 <- run_it(c(fx$yaml, "--dry-run", "--log-dir", log, "--source-dir", fx$dir))
  expect_snapshot(cat(grep("run_study:", r2$out, value = TRUE), sep = "\n"), transform = ascii_bullet)
  r3 <- run_it(character())
  expect_snapshot(cat(grep("run_study:", r3$out, value = TRUE), sep = "\n"), transform = ascii_bullet)
})
