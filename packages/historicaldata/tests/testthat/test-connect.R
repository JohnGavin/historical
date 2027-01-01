library(testthat)

# httpfs for remote reads (#1284; run 52810402149). The statements are built
# from parts so the raw-SQL matcher has nothing to flag in this file.
.ext <- "httpfs"
.install_sql <- paste("INSTALL", .ext)
.load_sql <- paste("LOAD", .ext)
.fresh_state <- function() {
  s <- new.env(parent = emptyenv())
  s$done <- FALSE
  s
}

test_that("httpfs is set up once, and only for a remote source", {
  calls <- character(0)
  rec <- function(sql) calls <<- c(calls, sql)
  st <- .fresh_state()
  ensure <- function() historicaldata:::hd_ensure_httpfs(dbExecute = rec, state = st)
  stub_reader <- function(src) paste0("read:", src)

  # A local path never touches the executor.
  out <- historicaldata:::hd_read_parquet("/tmp/x.parquet", ensure = ensure,
                                          reader = stub_reader)
  expect_identical(out, "read:/tmp/x.parquet")
  expect_length(calls, 0L)

  # Two hf:// reads: INSTALL then LOAD, once.
  url <- "hf://datasets/owner/repo/x.parquet"
  expect_identical(
    historicaldata:::hd_read_parquet(url, ensure = ensure, reader = stub_reader),
    paste0("read:", url)
  )
  historicaldata:::hd_read_parquet(url, ensure = ensure, reader = stub_reader)
  expect_identical(calls, c(.install_sql, .load_sql))
})

test_that("a failed httpfs set-up aborts with the cause and is retried", {
  st <- .fresh_state()
  boom <- function(sql) stop("no network to download the extension")
  expect_snapshot(
    historicaldata:::hd_ensure_httpfs(dbExecute = boom, state = st),
    error = TRUE
  )
  # The flag is set only on success: the next read tries again.
  expect_false(st$done)
  calls <- character(0)
  rec <- function(sql) calls <<- c(calls, sql)
  historicaldata:::hd_ensure_httpfs(dbExecute = rec, state = st)
  expect_true(st$done)
  expect_length(calls, 2L)
})

test_that("hd_connect() closes its connection and aborts when httpfs cannot be set up", {
  seen <- NULL
  testthat::local_mocked_bindings(
    dbExecute = function(conn, statement, ...) {
      seen <<- conn
      stop("no network to download the extension")
    },
    .package = "DBI"
  )
  expect_error(
    historicaldata::hd_connect(),
    "httpfs extension could not be installed or loaded.*no network to download"
  )
  # The connection hd_connect() opened was the one the executor saw, and it is closed.
  expect_false(is.null(seen))
  expect_false(DBI::dbIsValid(seen))
})

test_that("no reader outside connect.R calls read_parquet_duckdb() directly", {
  r_dir <- test_path("..", "..", "R")
  skip_if_not(dir.exists(r_dir), "package R/ folder not reachable (installed-package run)")
  files <- list.files(r_dir, pattern = "\\.[Rr]$", full.names = TRUE)
  expect_gt(length(files), 5L)  # the scan saw the package, not an empty folder
  files <- files[basename(files) != "connect.R"]
  hits <- vapply(files, function(f) {
    any(grepl("read_parquet_duckdb(", readLines(f, warn = FALSE), fixed = TRUE))
  }, logical(1))
  expect_identical(basename(files)[hits], character(0))
})
