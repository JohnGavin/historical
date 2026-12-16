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
