testthat::local_edition(3)
# #1258: the five datasets no workflow refreshes say, in the registry and in RECOVERY.md, how each is
# really produced and uploaded. The comparison of each producer's output with the served file was made
# by hand on 2027-01-02 (docs/DATA_SOURCES.md); these tests hold what can be checked from the tree:
# every script a reason names exists, and RECOVERY.md gives the fail-closed command for each dataset.

suppressMessages(pkgload::load_all(here::here("packages", "historicaldata"), quiet = TRUE))

.dr_nsr <- c("factors", "metadata", "macro_vintages", "metadata_amendments", "kraken_ohlcvt")

# Names of the scripts/ files a reason text mentions.
.dr_scripts <- function(reason) {
  m <- regmatches(reason, gregexpr("scripts/[A-Za-z0-9_]+[.](R|py|sh)", reason))[[1]]
  unique(m)
}

test_that("each no-scheduled-refresh reason names a producer script that exists and is not the bare #1258 pointer", {
  ds <- hd_datasets()
  expect_setequal(names(Filter(function(d) identical(d$expected_update_days, "no-scheduled-refresh"), ds)), .dr_nsr)
  named <- lapply(.dr_nsr, function(nm) .dr_scripts(ds[[nm]]$no_scheduled_refresh_reason))
  names(named) <- .dr_nsr
  for (nm in .dr_nsr) {
    expect_gt(length(named[[nm]]), 0L)
    expect_true(all(file.exists(here::here(named[[nm]]))), info = nm)
    expect_false(grepl("Its upload is manual \\(issue #1258\\)", ds[[nm]]$no_scheduled_refresh_reason), info = nm)
  }
  expect_snapshot(print(named))
})

test_that("a reason naming a script that does not exist is found", {
  planted <- "Producer: scripts/no_such_script_1258.R writes it."
  expect_false(all(file.exists(here::here(.dr_scripts(planted)))))
})

test_that("RECOVERY.md gives the fail-closed command for each dataset, with its exact file name", {
  txt <- paste(readLines(here::here("RECOVERY.md"), warn = FALSE), collapse = "\n")
  for (nm in .dr_nsr) {
    expect_true(grepl(paste0("HD_HF_ALLOW_EXACT=", nm, ".parquet"), txt, fixed = TRUE), info = nm)
  }
  expect_true(grepl("HD_HF_REPO_VISIBILITY=public", txt, fixed = TRUE))
  expect_true(grepl("gh run rerun <run-id> --failed", txt, fixed = TRUE))
})
