testthat::local_edition(3)

# .github/workflows/dashboard-freshness.yml, job `dataset-cadence` (#863): the schedule that
# runs scripts/check_dataset_cadence.R. The job cannot be run here; these are the facts a
# wrong edit would break, read from the file itself. The older job in the same file
# (`dashboard-freshness`) is covered for two things. Its "Check 1" step pipes the check into
# `tee`, and without `shell: bash` + `set -o pipefail` tee's exit 0 hid the check's own
# failure (#1283). Its schedule-failure step comments on the one open issue with the exact
# title, or opens it, rather than filing a new issue every failing week. Every `uses:` in this
# one file (both jobs) is pinned to a full SHA with a version comment (#1285); other workflows'
# refs are out of scope here. A repo-wide scan below applies the same `tee` rule
# to every workflow step that pipes into `tee`.

.wf_path <- function() here::here(".github", "workflows", "dashboard-freshness.yml")
.wf <- function() yaml::read_yaml(.wf_path())
.job <- function() .wf()$jobs[["dataset-cadence"]]
.fresh_job <- function() .wf()$jobs[["dashboard-freshness"]]
.fresh_step <- function() {
  Filter(function(s) grepl("check_dashboard_freshness", paste(s$run %||% "", collapse = "\n"), fixed = TRUE),
         .fresh_job()$steps)
}
# Pure check on RAW lines: every `uses:` line (comment lines excluded) must end in
# `@<40 hex> # v...`. Returns "line N: <text>" for each that does not.
.unpinned_uses <- function(lines) {
  is_uses <- grepl("^\\s*(-\\s+)?uses:", lines)
  ok <- grepl("@[0-9a-f]{40}\\s+# v[0-9][^ ]*\\s*$", lines)
  idx <- which(is_uses & !ok)
  sprintf("line %d: %s", idx, trimws(lines[idx]))
}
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

test_that("every `uses:` in the whole file, in every job, is a 40-hex SHA with a `# v...` comment (#1285)", {
  lines <- readLines(.wf_path(), warn = FALSE)
  # The scan must have seen the refs it exists for (a scan that matches nothing is no check).
  expect_gte(sum(grepl("^\\s*(-\\s+)?uses:", lines)), 6L)
  expect_identical(.unpinned_uses(lines), character(0))

  # Control: the same function on an edited copy must go red and name the line.
  broken <- sub("(actions/checkout)@[0-9a-f]{40} # v[0-9.]+", "\\1@v4", lines)
  expect_false(identical(broken, lines))
  hit <- .unpinned_uses(broken)
  expect_length(hit, length(which(broken != lines)))
  expect_match(hit[[1]], "actions/checkout@v4", fixed = TRUE)
  expect_match(hit[[1]], "^line [0-9]+:")

  # A SHA without the version comment is also flagged.
  no_comment <- sub(" # v[0-9.]+$", "", lines)
  expect_gt(length(.unpinned_uses(no_comment)), 0L)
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

test_that("the dashboard-freshness check step cannot lose its exit status behind tee (#1283)", {
  steps <- .fresh_step()
  expect_length(steps, 1L)
  step <- steps[[1]]
  expect_identical(step$shell, "bash")
  expect_match(paste(step$run, collapse = "\n"), "set -o pipefail", fixed = TRUE)
  expect_snapshot(cat(step$shell, "\n"))
  expect_snapshot(cat(step$run))
})

test_that("the dashboard-freshness schedule-failure step comments on the open issue, else opens one, with no duplicate per Monday", {
  steps <- .fresh_job()$steps
  expect_false(any(grepl("create-issue-from-file", unlist(lapply(steps, function(s) s$uses)))))
  hit <- Filter(function(s) grepl("gh issue create", paste(s$run %||% "", collapse = "\n"), fixed = TRUE), steps)
  expect_length(hit, 1L)
  s <- hit[[1]]
  txt <- paste(s$run, collapse = "\n")
  expect_identical(s$shell, "bash")
  expect_identical(s$`if`, "failure() && github.event_name == 'schedule'")
  expect_match(s$env$GH_TOKEN, "secrets.GITHUB_TOKEN", fixed = TRUE)
  expect_identical(s$env$TITLE, "dashboard-freshness: dead reference or unpublished source edit detected")
  expect_match(txt, "select(.title == env.TITLE)", fixed = TRUE)
  expect_match(txt, "gh issue comment", fixed = TRUE)
  expect_match(txt, "--body-file ./dashboard-freshness-out.md", fixed = TRUE)
  expect_identical(.wf()$permissions$issues, "write")
  expect_snapshot(cat(txt))
})

test_that("every workflow step that pipes into tee keeps the exit status of the command before it", {
  files <- list.files(here::here(".github", "workflows"), pattern = "\\.ya?ml$", full.names = TRUE)
  expect_gt(length(files), 0L)
  tee_steps <- 0L
  bad <- character()
  for (f in files) {
    jobs <- yaml::read_yaml(f)$jobs
    for (jn in names(jobs)) {
      for (s in jobs[[jn]]$steps) {
        run <- paste(s$run %||% "", collapse = "\n")
        if (!grepl("\\|\\s*tee\\b", gsub("\\\\\n\\s*", " ", run), perl = TRUE)) next
        tee_steps <- tee_steps + 1L
        ok <- identical(s$shell, "bash") ||
          grepl("set -o pipefail", run, fixed = TRUE) ||
          grepl("PIPESTATUS[", run, fixed = TRUE)
        if (!ok) bad <- c(bad, sprintf("%s / %s / %s", basename(f), jn, s$name %||% "(unnamed)"))
      }
    }
  }
  # The scan must have seen the steps it exists for (a scan that matches nothing is no check).
  expect_gte(tee_steps, 3L)
  expect_identical(bad, character(0))
})
