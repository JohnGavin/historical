testthat::local_edition(3)

# The drain workflow runs the 7-day coverage check AFTER publication and feeds its exit code
# into the worst-code verdict, so a coverage FAIL is a red job but never holds back the
# publish (#1113). Text checks only: no workflow is run here.

wf <- readLines(here::here(".github", "workflows", "hl-ctx-drain.yml"), warn = FALSE)
.at <- function(pattern) grep(pattern, wf)[1]

test_that("the coverage step runs after the publish step and before the verdict", {
  expect_false(is.na(.at("check_hl_ctx_coverage\\.R")))
  expect_lt(.at("name: Publish the staged days"), .at("name: Coverage check"))
  expect_lt(.at("name: Coverage check"), .at("name: Verdict"))
})

test_that("the coverage step records its code and exits 0 so the verdict sees it", {
  start <- .at("name: Coverage check")
  block <- wf[start:(start + 12L)]
  expect_true(any(grepl("steps\\.coverage|id: coverage", c(block, wf))))
  expect_true(any(grepl('echo "code=\\$code" >> "\\$GITHUB_OUTPUT"', block)))
  expect_true(any(grepl("^\\s+exit 0$", block)))
})

test_that("the verdict takes the coverage code into the worst-code loop", {
  expect_true(any(grepl("COVERAGE: \\$\\{\\{ steps\\.coverage\\.outputs\\.code \\}\\}", wf)))
  expect_true(any(grepl('for c in .*"\\$\\{COVERAGE:-3\\}"', wf)))
})
