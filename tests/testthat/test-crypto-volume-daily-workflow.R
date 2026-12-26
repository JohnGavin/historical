testthat::local_edition(3)

# .github/workflows/crypto-volume-daily.yml (#871): the properties that keep it safe, read from the
# file itself. The job cannot be run here; these are the facts a wrong edit would break.

.wfv_path <- function() here::here(".github", "workflows", "crypto-volume-daily.yml")
.wfv_lines <- function() readLines(.wfv_path(), warn = FALSE)
.wfv <- function() yaml::read_yaml(.wfv_path())
.wfv_steps <- function() .wfv()$jobs$daily$steps
.wfv_runs <- function() vapply(.wfv_steps(), function(s) paste(s$run %||% "", collapse = "\n"), "")
.wfv_pub <- function() .wfv_steps()[[grep("hf_upload_commit.sh", .wfv_runs(), fixed = TRUE)[1]]]

test_that("every action is pinned by the same full commit SHA as crypto-daily.yml", {
  uses <- grep("^\\s*-?\\s*uses:", .wfv_lines(), value = TRUE)
  expect_gt(length(uses), 0L)
  expect_true(all(grepl("@[0-9a-f]{40}( #.*)?$", uses)), info = paste(uses, collapse = "\n"))
  sibling <- grep("^\\s*-?\\s*uses:", readLines(here::here(".github", "workflows", "crypto-daily.yml"), warn = FALSE),
                  value = TRUE)
  norm <- function(x) sort(unique(trimws(sub("^\\s*-?\\s*uses:\\s*", "", x))))
  expect_setequal(norm(uses), norm(sibling))
})

test_that("it runs once a day at 06:41 UTC, on a free runner, can be dispatched, and has a boolean seed input", {
  cron <- sub("^\\s+- cron: '([^']+)'$", "\\1", grep("^\\s+- cron:", .wfv_lines(), value = TRUE))
  expect_identical(cron, "41 6 * * *")
  expect_true(any(grepl("^\\s+workflow_dispatch:", .wfv_lines())))
  expect_identical(.wfv()$jobs$daily$`runs-on`, "ubuntu-latest")
  trig <- .wfv()$on %||% .wfv()[["TRUE"]]                   # YAML 1.1 reads the key `on` as TRUE
  seed <- trig$workflow_dispatch$inputs$seed
  expect_identical(seed$type, "boolean")
  expect_identical(seed$default, FALSE)
})

test_that("HF_TOKEN reaches only the preflight comparison and the publish step", {
  steps <- .wfv_steps()
  has_token <- vapply(steps, function(s) any(grepl("secrets.HF_TOKEN", unlist(s$env), fixed = TRUE)), logical(1))
  names(has_token) <- vapply(steps, function(s) s$name %||% s$uses, "")
  expect_setequal(names(has_token)[has_token],
                  c("Preflight, secrets configured", "Publish to Hugging Face (one commit)"))
  expect_false(any(grepl("HF_TOKEN", unlist(.wfv()$jobs$daily$env), fixed = TRUE)))        # not at job level
  expect_false(any(grepl("hf_upload_commit", .wfv_runs()[!has_token])))
})

test_that("the steps run in an order that makes the guard mean something: download, fetch, guard, upload", {
  runs <- .wfv_runs()
  at <- function(pat) grep(pat, runs, fixed = TRUE)[1]
  expect_lt(at("crypto_volume_daily.R download"), at("crypto_volume_daily.R fetch"))
  expect_lt(at("crypto_volume_daily.R fetch"), at("crypto_volume_daily.R guard"))
  expect_lt(at("crypto_volume_daily.R guard"), at("hf_upload_commit.sh"))
})

test_that("the publish step depends on the GUARD code only, and publishes the one file", {
  pub <- .wfv_pub()
  expect_identical(pub$id, "upload")
  expect_identical(names(pub$env), c("HF_TOKEN", "HD_HF_ALLOW_EXACT", "GUARD"))
  expect_match(pub$env$GUARD, "steps.guard.outputs.code", fixed = TRUE)
  expect_match(pub$run, "\"$GUARD\" != \"0\"", fixed = TRUE)                        # a guard that is not 0 publishes nothing
  expect_false(grepl("FETCH|steps.fetch|fetch.outputs", paste(c(unlist(pub$env), pub$run), collapse = "\n")))
  expect_identical(pub$env$HD_HF_ALLOW_EXACT, "crypto_volume_daily.parquet")
  expect_match(pub$run, "cp cv_new/crypto_volume_daily.parquet hf_stage/crypto_volume_daily.parquet", fixed = TRUE)
  expect_false(grepl("hf upload [^-]|huggingface-cli", paste(.wfv_runs(), collapse = "\n")))
})

test_that("the fetch and guard steps record their code and exit 0; the fetch code reaches only the Verdict step", {
  steps <- .wfv_steps()
  runs <- .wfv_runs()
  g <- steps[[grep("crypto_volume_daily.R guard", runs, fixed = TRUE)[1]]]
  f <- steps[[grep("crypto_volume_daily.R fetch", runs, fixed = TRUE)[1]]]
  expect_identical(f$id, "fetch")
  expect_identical(g$id, "guard")
  expect_null(g$env)
  for (s in list(f, g, .wfv_pub())) {
    expect_match(s$run, "set +e", fixed = TRUE)
    expect_match(s$run, "echo \"code=$code\" >> \"$GITHUB_OUTPUT\"", fixed = TRUE)
    expect_match(s$run, "exit 0", fixed = TRUE)
  }
  uses_fetch <- vapply(steps, function(s) any(grepl("steps.fetch.outputs", unlist(s$env), fixed = TRUE)), logical(1))
  names(uses_fetch) <- vapply(steps, function(s) s$name %||% s$uses, "")
  expect_identical(names(uses_fetch)[uses_fetch], "Verdict")
  last <- steps[[length(steps)]]
  expect_identical(last$`if`, "always()")
  expect_match(last$run, "bash scripts/worst_exit_code.sh crypto-volume-daily FETCH GUARD UPLOAD", fixed = TRUE)
  i <- seq(grep("crypto_volume_daily.R fetch", runs, fixed = TRUE)[1], grep("hf_upload_commit.sh", runs, fixed = TRUE)[1])
  expect_true(all(vapply(steps[i], function(s) is.null(s$`if`) || identical(s$`if`, "always()"), logical(1))))
})

test_that("the seed flag is passed to download, fetch and guard only when the boolean input is true", {
  expect_identical(.wfv()$jobs$daily$env$SEED, "${{ inputs.seed == true }}")
  for (cmd in c("download", "fetch", "guard")) {
    s <- .wfv_steps()[[grep(paste0("crypto_volume_daily.R ", cmd), .wfv_runs(), fixed = TRUE)[1]]]
    expect_match(s$run, "if [ \"$SEED\" = \"true\" ]; then flag=\"--seed\"; fi", fixed = TRUE)
    expect_match(s$run, paste0("crypto_volume_daily.R ", cmd, " $flag"), fixed = TRUE)
  }
})

test_that("the job cannot overlap itself, has its own group, a 45 minute limit and keeps a recovery copy", {
  wf <- .wfv()
  expect_identical(wf$concurrency$group, "crypto-volume-daily")
  expect_identical(wf$concurrency$`cancel-in-progress`, FALSE)
  expect_identical(wf$jobs$daily$`timeout-minutes`, 45L)
  art <- Filter(function(s) grepl("upload-artifact", s$uses %||% ""), .wfv_steps())[[1]]
  expect_identical(art$`if`, "always()")
  expect_identical(wf$jobs$daily$env$HD_HF_REPO_VISIBILITY, "public")
})
