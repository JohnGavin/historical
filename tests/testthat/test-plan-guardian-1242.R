testthat::local_edition(3)

# R/plan_guardian.R after #1242: the pipeline reads the committed weekly file
# data/raw/guardian_monthly.parquet (no Guardian API call, no key). It aborts,
# naming the reason, when that file is missing, malformed or empty; the
# downstream targets abort on a missing or empty input instead of storing NULL.

.pg_source <- function() {
  env <- new.env(parent = globalenv())
  sys.source(here::here("R", "plan_guardian.R"), envir = env)
  env
}

.pg_targets <- function(env) {
  tl <- env$plan_guardian()
  names(tl) <- vapply(tl, function(t) t$settings$name, "")
  tl
}

.pg_run <- function(tl, name, vars = list()) {
  eval(tl[[name]]$command$expr, envir = list2env(vars, parent = globalenv()))
}

.pg_empty_counts <- function() {
  tibble::tibble(year_month = character(), keyword = character(), n_articles = integer())
}

.pg_params <- function() {
  list(
    keywords = c("recession", "inflation", "interest rate",
                 "stock market", "central bank", "trade war"),
    from     = "2020-01-01"
  )
}

# Write a fixture parquet in a temp dir that is removed at the end of the test.
.pg_fixture <- function(df, env = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = env)
  path <- file.path(dir, "guardian_monthly.parquet")
  arrow::write_parquet(df, path)
  path
}

.pg_counts <- function(tl, path) {
  .pg_run(tl, "gdn_monthly_counts", list(gdn_file = path, gdn_params = .pg_params()))
}

test_that("the plan defines the six targets whatever GUARDIAN_API_KEY holds", {
  env <- .pg_source()
  expected <- c("gdn_params", "gdn_file", "gdn_monthly_counts",
                "gdn_summary", "gdn_vs_spy", "gdn_caption")
  withr::local_envvar(GUARDIAN_API_KEY = "")
  expect_identical(names(.pg_targets(env)), expected)
  withr::local_envvar(GUARDIAN_API_KEY = "SENTINELKEY123")
  expect_identical(names(.pg_targets(env)), expected)
})

test_that("gdn_file is a file target on the committed weekly parquet", {
  env <- .pg_source()
  tl <- .pg_targets(env)
  expect_identical(tl$gdn_file$settings$format, "file")
  expect_match(
    as.character(eval(tl$gdn_file$command$expr, envir = globalenv())),
    "data/raw/guardian_monthly.parquet$"
  )
})

test_that("gdn_monthly_counts returns exactly the filtered rows and three columns", {
  env <- .pg_source()
  tl <- .pg_targets(env)
  fixture <- tibble::tibble(
    year_month = c("2024-02", "2024-01", "2019-12", "2024-01", "2024-01"),
    keyword    = c("inflation", "inflation", "inflation", "recession", "not a keyword"),
    n_articles = c(7L, 5L, 99L, 3L, 42L),
    extra      = "dropped"
  )
  out <- .pg_counts(tl, .pg_fixture(fixture))
  expect_s3_class(out, "tbl_df")
  expect_identical(names(out), c("year_month", "keyword", "n_articles"))
  expect_identical(out$keyword, c("inflation", "inflation", "recession"))
  expect_identical(out$year_month, c("2024-01", "2024-02", "2024-01"))
  expect_identical(out$n_articles, c(5L, 7L, 3L))
})

test_that("gdn_monthly_counts aborts when the file is missing", {
  env <- .pg_source()
  tl <- .pg_targets(env)
  gone <- file.path(withr::local_tempdir(), "absent.parquet")
  expect_error(.pg_counts(tl, gone), "not found")
})

test_that("gdn_monthly_counts aborts when a column is missing", {
  env <- .pg_source()
  tl <- .pg_targets(env)
  path <- .pg_fixture(tibble::tibble(year_month = "2024-01", keyword = "inflation"))
  expect_error(.pg_counts(tl, path), "lacks column.*n_articles")
})

test_that("gdn_monthly_counts aborts on a malformed year_month", {
  env <- .pg_source()
  tl <- .pg_targets(env)
  path <- .pg_fixture(tibble::tibble(
    year_month = c("2024-01", "2024-1"), keyword = "inflation", n_articles = c(1L, 2L)
  ))
  expect_error(.pg_counts(tl, path), "not YYYY-MM")
})

test_that("gdn_monthly_counts aborts when no row survives the filter", {
  env <- .pg_source()
  tl <- .pg_targets(env)
  path <- .pg_fixture(tibble::tibble(
    year_month = c("2019-12", "2024-01"),
    keyword    = c("inflation", "not a keyword"),
    n_articles = c(1L, 2L)
  ))
  expect_error(.pg_counts(tl, path), "No Guardian counts")
})

test_that("the downstream targets abort on a NULL or zero-row input, never return NULL", {
  env <- .pg_source()
  tl <- .pg_targets(env)
  for (nm in c("gdn_summary", "gdn_vs_spy")) {
    expect_error(.pg_run(tl, nm, list(gdn_monthly_counts = NULL)), "No stored Guardian counts")
    expect_error(
      .pg_run(tl, nm, list(gdn_monthly_counts = .pg_empty_counts())),
      "No stored Guardian counts"
    )
  }
  expect_error(.pg_run(tl, "gdn_caption", list(gdn_summary = NULL)), "No Guardian summary")
  expect_error(
    .pg_run(tl, "gdn_caption", list(gdn_summary = tibble::tibble(total_articles = integer()))),
    "No Guardian summary"
  )
})

test_that("a non-empty summary still gives its caption", {
  env <- .pg_source()
  tl <- .pg_targets(env)
  cap <- .pg_run(tl, "gdn_caption", list(
    gdn_summary = tibble::tibble(keyword = "recession", total_articles = 1200L)
  ))
  expect_match(cap, "1 keywords tracked, 1,200 sampled Guardian business articles", fixed = TRUE)
  expect_match(cap, "not a full article count", fixed = TRUE)
})

test_that("no message in the plan file says the word the build log is grepped for", {
  txt <- readLines(here::here("R", "plan_guardian.R"), warn = FALSE)
  expect_false(any(grepl("errored", txt, fixed = TRUE)))
})
