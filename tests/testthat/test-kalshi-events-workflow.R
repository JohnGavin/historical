testthat::local_edition(3)

# .github/workflows/kalshi-events.yml (#1215): the properties that keep it safe, read from the file
# itself. The job cannot be run here; these are the facts a wrong edit would break.

.wk_path <- function() here::here(".github", "workflows", "kalshi-events.yml")
.wk_lines <- function() readLines(.wk_path(), warn = FALSE)
.wk <- function() yaml::read_yaml(.wk_path())
.wk_steps <- function() .wk()$jobs$weekly$steps
.wk_runs <- function() vapply(.wk_steps(), function(s) paste(s$run %||% "", collapse = "\n"), "")

test_that("every action is pinned by a full commit SHA", {
  uses <- grep("^\\s*-?\\s*uses:", .wk_lines(), value = TRUE)
  expect_gt(length(uses), 0L)
  expect_true(all(grepl("@[0-9a-f]{40}( #.*)?$", uses)), info = paste(uses, collapse = "\n"))
})

test_that("it runs once a week at a minute off the hour, on a hosted runner, and can be dispatched", {
  cron <- sub("^\\s+- cron: '([^']+)'.*$", "\\1", grep("^\\s+- cron:", .wk_lines(), value = TRUE))
  expect_length(cron, 1L)
  fields <- strsplit(cron, " ", fixed = TRUE)[[1]]
  expect_false(fields[1] %in% c("0", "30"))
  expect_match(fields[5], "^[0-6]$")                                         # one weekday
  expect_identical(.wk()$jobs$weekly$`runs-on`, "ubuntu-latest")             # never the laptop
  expect_true(any(grepl("^\\s+workflow_dispatch:", .wk_lines())))
  # YAML 1.1 reads the key `on` as TRUE, so the dispatch input is checked on the text
  expect_true(any(grepl("^\\s+first_run:", .wk_lines())))
  expect_true(any(grepl("^\\s+type: boolean", .wk_lines())))
})

test_that("the kalshi source is gone from the data poll, which committed a snapshot into git", {
  poll <- readLines(here::here(".github", "workflows", "data-poll.yml"), warn = FALSE)
  expect_false(any(grepl("^\\s*- kalshi\\s*$", poll)))
  expect_false(any(grepl("ALL_SOURCES: '[^']*kalshi", poll)))
  expect_false(file.exists(here::here("scripts", "fetch_kalshi.R")))
})

test_that("HF_TOKEN reaches only the preflight comparison and the publish step", {
  steps <- .wk_steps()
  has_token <- vapply(steps, function(s) any(grepl("secrets.HF_TOKEN", unlist(s$env), fixed = TRUE)), logical(1))
  names(has_token) <- vapply(steps, function(s) s$name %||% s$uses, "")
  expect_setequal(names(has_token)[has_token],
                  c("Preflight, secrets configured", "Publish to Hugging Face (one commit)"))
  expect_false(any(grepl("hf_upload_commit", .wk_runs()[!has_token])))
})

test_that("the steps run in an order that makes the guard mean something: download, fetch, guard, upload", {
  runs <- .wk_runs()
  at <- function(pat) grep(pat, runs, fixed = TRUE)[1]
  expect_lt(at("kalshi_events.R download"), at("kalshi_events.R fetch"))
  expect_lt(at("kalshi_events.R fetch"), at("kalshi_events.R guard"))
  expect_lt(at("kalshi_events.R guard"), at("hf_upload_commit.sh"))
})

test_that("only a first-run dispatch may start without a published file", {
  steps <- .wk_steps()
  dl <- steps[[grep("kalshi_events.R download", .wk_runs(), fixed = TRUE)[1]]]
  expect_match(dl$env$FIRST_RUN, "github.event.inputs.first_run", fixed = TRUE)
  expect_equal(lengths(regmatches(dl$run, gregexpr("--allow-missing", dl$run, fixed = TRUE))), 1L)
  # the flag sits in the first_run branch, before the else
  expect_lt(regexpr("--allow-missing", dl$run, fixed = TRUE)[1], regexpr("else", dl$run, fixed = TRUE)[1])
  expect_match(dl$run, "\\$FIRST_RUN\" = \"true\"", fixed = FALSE)
})

test_that("the upload runs only when the guard passed, and publishes the one file", {
  steps <- .wk_steps()
  pub <- steps[[grep("hf_upload_commit.sh", .wk_runs(), fixed = TRUE)[1]]]
  expect_identical(pub$id, "upload")
  expect_match(pub$env$GUARD, "steps.guard.outputs.code", fixed = TRUE)
  expect_match(pub$run, "\"$GUARD\" != \"0\"", fixed = TRUE)
  expect_identical(pub$env$HD_HF_ALLOW_EXACT, "kalshi_events.parquet")
  expect_match(pub$run, "cp kalshi_new/kalshi_events.parquet hf_stage/kalshi_events.parquet", fixed = TRUE)
  expect_false(grepl("hf upload [^-]|huggingface-cli", paste(.wk_runs(), collapse = "\n")))
})

test_that("a failed fetch does not stop the guarding and publishing of the events that were built", {
  steps <- .wk_steps()
  runs <- .wk_runs()
  for (pat in c("kalshi_events.R fetch", "kalshi_events.R guard", "hf_upload_commit.sh")) {
    s <- steps[[grep(pat, runs, fixed = TRUE)[1]]]
    expect_match(s$run, "set +e", fixed = TRUE)
    expect_match(s$run, "echo \"code=$code\" >> \"$GITHUB_OUTPUT\"", fixed = TRUE)
    expect_match(s$run, "exit 0", fixed = TRUE)
    expect_false(grepl("exit [13]\\b", s$run))
  }
  i <- seq(grep("kalshi_events.R fetch", runs, fixed = TRUE)[1], grep("hf_upload_commit.sh", runs, fixed = TRUE)[1])
  expect_true(all(vapply(steps[i], function(s) is.null(s$`if`) || identical(s$`if`, "always()"), logical(1))))
})

test_that("the last step hands the three recorded codes to scripts/worst_exit_code.sh", {
  last <- .wk_steps()[[length(.wk_steps())]]
  expect_identical(last$name, "Verdict")
  expect_identical(last$`if`, "always()")
  expect_match(last$run, "bash scripts/worst_exit_code.sh kalshi-events FETCH GUARD UPLOAD", fixed = TRUE)
  expect_false(any(grepl("secrets", unlist(last$env))))
})
