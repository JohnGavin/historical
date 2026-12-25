testthat::local_edition(3)

# R/plan_guardian.R after #1242: with no GUARDIAN_API_KEY the targets are not
# defined (one INDETERMINATE line); the downstream targets abort on a missing or
# empty input instead of storing NULL. Nothing here calls the Guardian API.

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

test_that("gdn_key_state reads only whether a key is set", {
  env <- .pg_source()
  withr::local_envvar(GUARDIAN_API_KEY = "")
  expect_identical(env$gdn_key_state(), "absent")
  withr::local_envvar(GUARDIAN_API_KEY = "SENTINELKEY123")
  expect_identical(env$gdn_key_state(), "set")
})

test_that("with no key the plan defines no target and says so once", {
  env <- .pg_source()
  withr::local_envvar(GUARDIAN_API_KEY = "")
  expect_message(out <- env$plan_guardian(), "INDETERMINATE: no GUARDIAN_API_KEY", fixed = TRUE)
  expect_length(out, 0L)
})

test_that("with a key the plan defines the five targets", {
  env <- .pg_source()
  withr::local_envvar(GUARDIAN_API_KEY = "SENTINELKEY123")
  tl <- .pg_targets(env)
  expect_identical(
    names(tl),
    c("gdn_params", "gdn_monthly_counts", "gdn_summary", "gdn_vs_spy", "gdn_caption")
  )
})

test_that("the downstream targets abort on a NULL or zero-row input, never return NULL", {
  env <- .pg_source()
  withr::local_envvar(GUARDIAN_API_KEY = "SENTINELKEY123")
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

test_that("six keywords that all return zero rows abort as a failed fetch", {
  env <- .pg_source()
  withr::local_envvar(GUARDIAN_API_KEY = "SENTINELKEY123")
  tl <- .pg_targets(env)
  vars <- list(
    gdn_params = list(keywords = c("a", "b", "c", "d", "e", "f"), section = "business",
                      from = "2020-01-01", to = NULL),
    hd_guardian_monthly = function(...) .pg_empty_counts()
  )
  expect_error(
    suppressMessages(.pg_run(tl, "gdn_monthly_counts", vars)),
    "No Guardian articles for any of 6 keywords"
  )
})

test_that("a non-empty summary still gives its caption", {
  env <- .pg_source()
  withr::local_envvar(GUARDIAN_API_KEY = "SENTINELKEY123")
  tl <- .pg_targets(env)
  cap <- .pg_run(tl, "gdn_caption", list(
    gdn_summary = tibble::tibble(keyword = "recession", total_articles = 1200L)
  ))
  expect_match(cap, "1 keywords tracked, 1,200 total Guardian business articles", fixed = TRUE)
})

test_that("no message in the plan file says the word the build log is grepped for", {
  txt <- readLines(here::here("R", "plan_guardian.R"), warn = FALSE)
  expect_false(any(grepl("errored", txt, fixed = TRUE)))
})
