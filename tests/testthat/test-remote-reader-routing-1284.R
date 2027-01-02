testthat::local_edition(3)
# #1284: root pipeline code reads registry and Hugging Face URLs through the one
# reader, hd_read_parquet(), which loads the httpfs extension first. A direct
# duckplyr::read_parquet_duckdb() on an hf:// URL fails on a machine without the
# extension (run 52810402149 of dashboard-freshness.yml).
#
# Scope of the scan: R/, scripts/ and docs/*.qmd. Out of scope: explorations/
# (exploratory files, not part of any pipeline), tests/ (fixtures read local
# temp files), packages/ (the package has its own guard in test-connect.R).

# File -> reason. One home for the exceptions; every entry states why.
.rr_allow <- c(
  "R/hl_quality_results.R" =
    "sourced without the package by scripts/hl_quality_gate.R:67, so hd_read_parquet() is not on its search path",
  "scripts/check_dataset_cadence.R" =
    "has its own httpfs set-up (cdc_ensure_httpfs) and is run without the package"
)

# Files of `root` that call read_parquet_duckdb( on a non-comment line and are not allow-listed.
.rr_offenders <- function(root, allow = names(.rr_allow)) {
  files <- c(
    list.files(file.path(root, "R"), pattern = "[.]R$", full.names = TRUE, recursive = TRUE),
    list.files(file.path(root, "scripts"), pattern = "[.](R|qmd)$", full.names = TRUE, recursive = TRUE),
    list.files(file.path(root, "docs"), pattern = "[.]qmd$", full.names = TRUE)
  )
  hit <- vapply(files, function(f) {
    src <- readLines(f, warn = FALSE)
    code <- src[!grepl("^\\s*#", src)]
    any(grepl("read_parquet_duckdb(", code, fixed = TRUE))
  }, logical(1))
  rel <- substring(files[hit], nchar(root) + 2L)
  sort(setdiff(rel, allow))
}

test_that("no root file reads a URL through read_parquet_duckdb() outside the allow-list", {
  root <- here::here()
  expect_identical(.rr_offenders(root), character())
  # every allow-listed file exists and really still has the call (a stale entry hides nothing but is dead weight)
  for (f in names(.rr_allow)) {
    src <- readLines(file.path(root, f), warn = FALSE)
    expect_true(any(grepl("read_parquet_duckdb(", src[!grepl("^\\s*#", src)], fixed = TRUE)), info = f)
  }
  expect_snapshot(print(.rr_allow))
})

test_that("the scan finds a planted direct call and ignores a comment", {
  root <- withr::local_tempdir()
  dir.create(file.path(root, "R"))
  dir.create(file.path(root, "scripts"))
  dir.create(file.path(root, "docs"))
  writeLines(c("# duckplyr::read_parquet_duckdb(url) is named in a comment only",
               "x <- hd_read_parquet(url)"),
             file.path(root, "R", "ok.R"))
  expect_identical(.rr_offenders(root), character())
  writeLines("x <- duckplyr::read_parquet_duckdb(url)", file.path(root, "R", "planted.R"))
  writeLines(c("```{r}", "x <- duckplyr::read_parquet_duckdb(url)", "```"),
             file.path(root, "docs", "planted.qmd"))
  expect_identical(.rr_offenders(root), c("R/planted.R", "docs/planted.qmd"))
  expect_snapshot(print(.rr_offenders(root)))
})

test_that("hd_read_parquet is exported with the seams after src", {
  suppressMessages(pkgload::load_all(here::here("packages", "historicaldata"), quiet = TRUE))
  expect_true("hd_read_parquet" %in% getNamespaceExports("historicaldata"))
  expect_identical(names(formals(historicaldata::hd_read_parquet)), c("src", "ensure", "reader"))
})

test_that("LIVE: hd_read_parquet reads an hf:// file in a fresh process; the same read without httpfs set-up fails", {
  skip_if_not(identical(Sys.getenv("HD_TEST_LIVE"), "1"), "HD_TEST_LIVE != 1")
  skip_if_not_installed("callr")
  pkg <- file.path(here::here(), "packages", "historicaldata")
  # A fresh process and an empty HOME: DuckDB's extension directory is then
  # empty, so httpfs is neither installed nor loaded unless the reader does it.
  run <- function(noop) {
    home <- withr::local_tempdir()
    callr::r(
      function(pkg, noop) {
        suppressMessages(pkgload::load_all(pkg, quiet = TRUE))
        url <- hd_datasets()[["factors"]]$url
        lf <- if (noop) hd_read_parquet(url, ensure = function() NULL) else hd_read_parquet(url)
        nrow(dplyr::collect(utils::head(lf, 3L)))
      },
      args = list(pkg = pkg, noop = noop),
      env = c(HOME = home),
      error = "error"
    ) |> tryCatch(error = function(e) e)
  }
  good <- run(FALSE)
  expect_identical(good, 3L)
  bad <- run(TRUE)
  expect_s3_class(bad, "error")
  expect_match(conditionMessage(bad), "httpfs", ignore.case = TRUE)
})
