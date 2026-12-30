testthat::local_edition(3)

# .github/workflows/dashboard-freshness.yml, job `dataset-cadence` (#863): the schedule that
# runs scripts/check_dataset_cadence.R. The job cannot be run here; these are the facts a
# wrong edit would break, read from the file itself. The older job in the same file
# (`dashboard-freshness`) is deliberately not covered (it is unpinned and has no pipefail:
# a separate follow-up).

.wf_path <- function() here::here(".github", "workflows", "dashboard-freshness.yml")
.wf <- function() yaml::read_yaml(.wf_path())
.job <- function() .wf()$jobs[["dataset-cadence"]]
.runs_text <- function() {
  paste(vapply(.job()$steps, function(s) paste(s$run %||% "", collapse = "\n"), ""), collapse = "\n")
}

test_that("the dataset-cadence job exists and runs the cadence script", {
  expect_false(is.null(.job()))
  expect_match(.runs_text(), "scripts/check_dataset_cadence.R", fixed = TRUE)
  expect_match(.runs_text(), "nix develop --command Rscript", fixed = TRUE)
})

test_that("the script's exit status is not lost behind tee (pipefail, bash)", {
  step <- Filter(function(s) grepl("check_dataset_cadence", paste(s$run %||% "", collapse = "\n"), fixed = TRUE),
                 .job()$steps)[[1]]
  expect_identical(step$shell, "bash")
  expect_match(paste(step$run, collapse = "\n"), "set -o pipefail", fixed = TRUE)
})

test_that("gh can read workflow runs: actions: read, and a token and repo reach the step", {
  expect_identical(.wf()$permissions$actions, "read")
  step <- Filter(function(s) grepl("check_dataset_cadence", paste(s$run %||% "", collapse = "\n"), fixed = TRUE),
                 .job()$steps)[[1]]
  expect_match(step$env$GH_TOKEN, "secrets.GITHUB_TOKEN", fixed = TRUE)
  expect_match(step$env$GH_REPO, "github.repository", fixed = TRUE)
})

test_that("every action used by the dataset-cadence job is pinned by a full commit SHA", {
  uses <- unlist(lapply(.job()$steps, function(s) s$uses))
  expect_gt(length(uses), 0L)
  expect_true(all(grepl("@[0-9a-f]{40}$", uses)), info = paste(uses, collapse = "\n"))
})

test_that("the report is uploaded and a scheduled failure comments or opens an issue with gh", {
  steps <- .job()$steps
  up <- Filter(function(s) grepl("upload-artifact", s$uses %||% ""), steps)
  expect_length(up, 1L)
  expect_identical(up[[1]]$with$name, "dataset-cadence-output")
  expect_identical(up[[1]]$`if`, "always()")
  txt <- .runs_text()
  expect_match(txt, "gh issue create", fixed = TRUE)
  expect_match(txt, "gh issue comment", fixed = TRUE)
  expect_false(any(grepl("create-issue-from-file", unlist(lapply(steps, function(s) s$uses)))))
})

test_that("the triggers are unchanged: weekly cron and manual dispatch", {
  lines <- readLines(.wf_path(), warn = FALSE)
  expect_true(any(grepl("^\\s+- cron: '[^']+'", lines)))
  expect_true(any(grepl("^\\s+workflow_dispatch:", lines)))
})
