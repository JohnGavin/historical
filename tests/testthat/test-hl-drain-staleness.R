testthat::local_edition(3)

# The drain staleness check (scripts/check_hl_drain_staleness.sh, #1186) is bash and its tests
# are node's own, against a fake API on localhost. This runs them from the R suite so
# scripts/verify.sh covers them, and checks the workflow text. Without node or jq the node test
# is SKIPPED with a message, never passed. node_summary() is in helper-node-summary.R.
test_that("the staleness check's node tests pass (fresh, stale, unreadable, short page, titles)", {
  node <- Sys.which("node")
  testthat::skip_if(!nzchar(node), "node is not on PATH (nodejs is in the dev shell in flake.nix)")
  testthat::skip_if(!nzchar(Sys.which("jq")), "jq is not on PATH")
  test_file <- here::here("tests", "hl_drain_staleness", "staleness.test.mjs")
  out <- suppressWarnings(system2(node, c("--test", shQuote(test_file)), stdout = TRUE, stderr = TRUE))
  status <- attr(out, "status") %||% 0L
  expect_equal(status, 0L, info = paste(out, collapse = "\n"))
  expect_node_summary(out)
})

test_that("the daily verify runs the check and its code reaches the verdict", {
  testthat::skip_if_not_installed("yaml")
  wf <- yaml::read_yaml(here::here(".github", "workflows", "cloudflare-workers.yml"))
  steps <- wf$jobs$cloudflare$steps
  stale <- Filter(function(s) identical(s$id, "stale"), steps)
  expect_length(stale, 1L)
  expect_match(stale[[1]]$run, "bash scripts/check_hl_drain_staleness.sh", fixed = TRUE)
  verdict <- steps[[length(steps)]]
  expect_identical(verdict$env$STALE, "${{ steps.stale.outputs.code }}")
  expect_match(verdict$run, '"${STALE:-3}"; do', fixed = TRUE)
  tests <- paste(unlist(lapply(wf$jobs$test$steps, `[[`, "run")), collapse = "\n")
  expect_match(tests, "tests/hl_drain_staleness/staleness.test.mjs", fixed = TRUE)
})

# --- One home for the drain cadence (#1186) -------------------------------------------------
# The cadence of .github/workflows/hl-book-drain.yml is written once, in that file's header.
# Every other file points there and states no rate. The helpers read a file, drop leading `#`
# comment markers and collapse all whitespace (so a phrase wrapped over two comment lines is
# still found), and fail loudly on an empty list or a missing or zero-length file: a check that
# finds nothing because it read nothing must not pass.
cadence_text <- function(path) {
  if (!file.exists(path) || isTRUE(file.size(path) == 0)) {
    stop("cadence check: file missing or zero-length: ", basename(path), call. = FALSE)
  }
  lines <- readLines(path, warn = FALSE)
  lines <- sub("^[[:space:]]*#+[[:space:]]?", "", lines)
  gsub("[[:space:]]+", " ", paste(lines, collapse = " "))
}

cadence_rate_pattern <- "(?i)twice a day|every 3 hours|every three hours|about daily|a day apart|few hours"

# The matched text of every restated rate, named by file base name.
cadence_restatements <- function(paths) {
  if (length(paths) == 0L) stop("cadence check: empty file list", call. = FALSE)
  hits <- lapply(paths, function(p) {
    m <- regmatches(cadence_text(p), gregexpr(cadence_rate_pattern, cadence_text(p), perl = TRUE))[[1]]
    if (length(m)) paste0(basename(p), ": ", tolower(m)) else character()
  })
  unlist(hits)
}

cadence_home_missing <- function(path) {
  txt <- cadence_text(path)
  need <- c(
    "every 3 hours",
    "from a few hours to about a day apart",
    "catches up on everything in D1"
  )
  missing <- need[!vapply(need, grepl, logical(1), x = txt, fixed = TRUE)]
  once <- lengths(regmatches(txt, gregexpr("A late start loses nothing", txt, fixed = TRUE))) == 1L
  c(missing, if (!once) "A late start loses nothing (exactly once)")
}

cadence_home <- function() here::here(".github", "workflows", "hl-book-drain.yml")
cadence_others <- function() {
  c(
    here::here("cloudflare", "hl-book-collector", "README.md"),
    here::here("cloudflare", "hl-trades-collector", "README.md"),
    here::here("docs", "DATA_SOURCES.md"),
    here::here("scripts", "check_hl_book_coverage.R")
  )
}

test_that("the drain cadence has one home, in the workflow header", {
  expect_identical(cadence_home_missing(cadence_home()), character())
})

test_that("no other file restates the drain cadence and each points at its home", {
  expect_identical(unname(cadence_restatements(cadence_others())), character())
  for (p in cadence_others()) {
    expect_match(cadence_text(p), "hl-book-drain.yml", fixed = TRUE, info = basename(p))
  }
})

test_that("the cadence helpers refuse to read nothing", {
  d <- withr::local_tempdir()
  empty <- file.path(d, "empty.md")
  file.create(empty)
  expect_error(cadence_restatements(character()), "empty file list")
  expect_error(cadence_restatements(file.path(d, "absent.md")), "missing or zero-length")
  expect_error(cadence_restatements(empty), "missing or zero-length")
})

test_that("planted faults turn the cadence checks red", {
  d <- withr::local_tempdir()
  # F1: a rate restated in a copy of DATA_SOURCES.md, once plain, once wrapped over comment lines.
  ds <- file.path(d, "DATA_SOURCES.md")
  file.copy(here::here("docs", "DATA_SOURCES.md"), ds)
  cat("\nGitHub starts it about twice a day.\n", file = ds, append = TRUE)
  hits <- cadence_restatements(ds)
  expect_true(length(hits) >= 1L)
  wrapped <- file.path(d, "wrapped.R")
  writeLines(c("# GitHub starts that workflow only about twice", "# a day, so run by hand"), wrapped)
  expect_length(cadence_restatements(wrapped), 1L)
  expect_snapshot(c(hits, cadence_restatements(wrapped)))
  # F2: a copy of the workflow with the home sentence removed.
  wf <- file.path(d, "hl-book-drain.yml")
  src <- readLines(cadence_home())
  expect_true(any(grepl("a day apart", src, fixed = TRUE)))
  writeLines(sub("a day apart", "an unknown spacing", src, fixed = TRUE), wf)
  expect_true("from a few hours to about a day apart" %in% cadence_home_missing(wf))
  # F3: the late-start sentence typed twice.
  twice <- file.path(d, "twice.yml")
  writeLines(c(src, "# A late start loses nothing."), twice)
  expect_true("A late start loses nothing (exactly once)" %in% cadence_home_missing(twice))
})
