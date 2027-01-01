testthat::local_edition(3)

# .github/workflows/hl-dashboard.yml (#1099): the properties that keep it safe, read from the file itself.
# The jobs cannot be run here; these are the facts a wrong edit would break.

.wd_lines <- function() readLines(here::here(".github", "workflows", "hl-dashboard.yml"), warn = FALSE)
.wd <- function() yaml::read_yaml(here::here(".github", "workflows", "hl-dashboard.yml"))
.wd_on <- function(wf) wf[[intersect(c("on", "TRUE"), names(wf))[1L]]]   # yaml reads the key `on` as TRUE

test_that("every action is pinned by a full commit SHA", {
  uses <- grep("^\\s*-?\\s*uses:", .wd_lines(), value = TRUE)
  expect_gt(length(uses), 0L)
  expect_true(all(grepl("@[0-9a-f]{40}( #.*)?$", uses)), info = paste(uses, collapse = "\n"))
})

test_that("it is triggered by the exact name of the weekly workflow, which exists under that name", {
  weekly <- yaml::read_yaml(here::here(".github", "workflows", "hl-weekly.yml"))
  on <- .wd_on(.wd())
  expect_identical(unlist(on$workflow_run$workflows), weekly$name)
  expect_identical(unlist(on$workflow_run$types), "completed")
  expect_true("workflow_dispatch" %in% names(on))
  expect_true("weekly" %in% names(weekly$jobs))                            # the gate reads this job by name
})

test_that("HF_TOKEN reaches only the preflight comparison and the publish step", {
  steps <- .wd()$jobs$dashboard$steps
  has_token <- vapply(steps, function(s) any(grepl("secrets.HF_TOKEN", unlist(s$env), fixed = TRUE)), logical(1))
  names(has_token) <- vapply(steps, function(s) s$name %||% s$uses, "")
  expect_setequal(names(has_token)[has_token], c("Preflight, secrets configured", "Publish to Hugging Face (one commit)"))
  pre <- steps[[which(names(has_token) == "Preflight, secrets configured")]]
  expect_match(pre$env$HAS_HF_TOKEN, "!= ''", fixed = TRUE)
  expect_match(pre$run, "exit 3", fixed = TRUE)
  other <- paste(unlist(lapply(steps[!has_token], function(s) s$run)), collapse = " ")
  expect_false(grepl("hf_upload_commit", other))
  expect_false(grepl("HF_TOKEN", paste(unlist(.wd()$jobs$gate), collapse = " ")))
})

test_that("the gate reads the weekly job's conclusion with three outcomes, and a dispatch skips it on purpose", {
  gate <- .wd()$jobs$gate
  run <- paste(vapply(gate$steps, function(s) s$run %||% "", ""), collapse = "\n")
  expect_match(run, 'select(.name == "weekly")', fixed = TRUE)
  expect_match(run, "build=true", fixed = TRUE)
  expect_match(run, "build=false", fixed = TRUE)
  expect_match(run, "exit 3", fixed = TRUE)                               # an unreadable answer is not a skip
  expect_match(run, "workflow_dispatch", fixed = TRUE)
  expect_identical(.wd()$jobs$dashboard$needs, "gate")
  expect_match(.wd()$jobs$dashboard[["if"]], "needs.gate.outputs.build == 'true'", fixed = TRUE)
  expect_snapshot(print(c(jobs = names(.wd()$jobs), triggers = names(.wd_on(.wd())), on_types = unlist(.wd_on(.wd())$workflow_run$types))))
})

test_that("a run of a fork or a pull request cannot start the gate", {
  cond <- gsub("\\s+", " ", .wd()$jobs$gate[["if"]])
  expect_match(cond, "head_repository.full_name == github.repository", fixed = TRUE)
  expect_match(cond, "workflow_run.event == 'schedule'", fixed = TRUE)
  expect_false(grepl("pull_request", cond))
  # the triggering run's fields reach the script through env, never spliced into the shell text
  run <- paste(vapply(.wd()$jobs$gate$steps, function(s) s$run %||% "", ""), collapse = "\n")
  expect_false(grepl("\\$\\{\\{", run))
})

test_that("the steps run in order: build, check facts, publish, read back; nothing writes to the repository", {
  nm <- vapply(.wd()$jobs$dashboard$steps, function(s) s$name %||% s$uses, "")
  pos <- function(x) which(nm == x)
  expect_lt(pos("Build the files"), pos("Every data-fact of the page has a value"))
  expect_lt(pos("Every data-fact of the page has a value"), pos("Publish to Hugging Face (one commit)"))
  expect_lt(pos("Publish to Hugging Face (one commit)"), pos("Read back over the public URL"))
  expect_lt(pos("Pin the dataset revision"), pos("Download the tables"))
  wf <- .wd()
  expect_identical(wf$permissions$contents, "read")
  txt <- paste(.wd_lines(), collapse = "\n")
  expect_false(grepl("contents: write", txt, fixed = TRUE))
  expect_false(grepl("git push", txt, fixed = TRUE))
  expect_false(grepl("pull_request_target", txt, fixed = TRUE))
  expect_identical(wf$concurrency$`cancel-in-progress`, FALSE)
  expect_lt(wf$jobs$dashboard$`timeout-minutes`, 60)
  build <- paste(wf$jobs$dashboard$steps[[which(nm == "Build the files")]]$run, collapse = " ")
  expect_match(build, "RUNNER_TEMP", fixed = TRUE)                        # the store is outside the checkout
  expect_match(wf$jobs$dashboard$steps[[which(nm == "Download the tables")]]$run, "--revision", fixed = TRUE)
  expect_snapshot(print(nm))
})
