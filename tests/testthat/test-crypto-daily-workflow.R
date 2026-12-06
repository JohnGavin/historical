testthat::local_edition(3)

# .github/workflows/crypto-daily.yml (#877): the properties that keep it safe, read from the file
# itself. The job cannot be run here; these are the facts a wrong edit would break.

.wfc_path <- function() here::here(".github", "workflows", "crypto-daily.yml")
.wfc_lines <- function() readLines(.wfc_path(), warn = FALSE)
.wfc <- function() yaml::read_yaml(.wfc_path())
.wfc_steps <- function() .wfc()$jobs$daily$steps
.wfc_runs <- function() vapply(.wfc_steps(), function(s) paste(s$run %||% "", collapse = "\n"), "")

test_that("every action is pinned by a full commit SHA", {
  uses <- grep("^\\s*-?\\s*uses:", .wfc_lines(), value = TRUE)
  expect_gt(length(uses), 0L)
  expect_true(all(grepl("@[0-9a-f]{40}( #.*)?$", uses)), info = paste(uses, collapse = "\n"))
})

test_that("it runs once a day at a minute off the hour, on a free runner, and can be dispatched", {
  cron <- sub("^\\s+- cron: '([^']+)'$", "\\1", grep("^\\s+- cron:", .wfc_lines(), value = TRUE))
  expect_length(cron, 1L)
  fields <- strsplit(cron, " ", fixed = TRUE)[[1]]
  expect_false(fields[1] %in% c("0", "30"))                                 # not on the hour or half hour
  expect_match(fields[2], "^[0-9]+$")                                       # one hour a day
  expect_identical(fields[3:5], c("*", "*", "*"))                           # every day
  expect_true(any(grepl("^\\s+workflow_dispatch:", .wfc_lines())))
  expect_identical(.wfc()$jobs$daily$`runs-on`, "ubuntu-latest")            # a hosted runner, never the laptop
})

test_that("HF_TOKEN reaches only the preflight comparison and the publish step", {
  steps <- .wfc_steps()
  has_token <- vapply(steps, function(s) any(grepl("secrets.HF_TOKEN", unlist(s$env), fixed = TRUE)), logical(1))
  names(has_token) <- vapply(steps, function(s) s$name %||% s$uses, "")
  expect_setequal(names(has_token)[has_token],
                  c("Preflight, secrets configured", "Publish to Hugging Face (one commit)"))
  expect_false(any(grepl("hf_upload_commit", .wfc_runs()[!has_token])))
})

test_that("the steps run in an order that makes the guard mean something: download, fetch, guard, upload", {
  runs <- .wfc_runs()
  at <- function(pat) grep(pat, runs, fixed = TRUE)[1]
  expect_lt(at("crypto_daily.R download"), at("crypto_daily.R fetch"))
  expect_lt(at("crypto_daily.R fetch"), at("crypto_daily.R guard"))
  expect_lt(at("crypto_daily.R guard"), at("hf_upload_commit.sh"))
})

test_that("the upload runs only when the guard passed (code 0), and publishes the one file", {
  steps <- .wfc_steps()
  pub <- steps[[grep("hf_upload_commit.sh", .wfc_runs(), fixed = TRUE)[1]]]
  expect_identical(pub$id, "upload")
  expect_match(pub$env$GUARD, "steps.guard.outputs.code", fixed = TRUE)
  expect_match(pub$run, "\"$GUARD\" != \"0\"", fixed = TRUE)                # a guard that is not 0 publishes nothing
  expect_identical(pub$env$HD_HF_ALLOW_EXACT, "crypto_daily.parquet")
  expect_match(pub$run, "cp crypto_new/crypto_daily.parquet hf_stage/crypto_daily.parquet", fixed = TRUE)
  expect_false(grepl("hf upload [^-]|huggingface-cli", paste(.wfc_runs(), collapse = "\n")))   # only the checked helper uploads
})

test_that("the guard step reads no secret and its code is the guard script's own", {
  steps <- .wfc_steps()
  g <- steps[[grep("crypto_daily.R guard", .wfc_runs(), fixed = TRUE)[1]]]
  expect_identical(g$id, "guard")
  expect_null(g$env)
  expect_match(g$run, "guard --old=crypto_pub/crypto_daily.parquet --new=crypto_new/crypto_daily.parquet", fixed = TRUE)
  expect_match(g$run, "code=$?", fixed = TRUE)
})

test_that("a failed fetch does not stop the guarding and publishing of the tickers that succeeded", {
  steps <- .wfc_steps()
  runs <- .wfc_runs()
  fetch <- steps[[grep("crypto_daily.R fetch", runs, fixed = TRUE)[1]]]
  expect_identical(fetch$id, "fetch")
  for (s in list(fetch, steps[[grep("crypto_daily.R guard", runs, fixed = TRUE)[1]]],
                 steps[[grep("hf_upload_commit.sh", runs, fixed = TRUE)[1]]])) {   # each records its code and exits 0
    expect_match(s$run, "set +e", fixed = TRUE)
    expect_match(s$run, "echo \"code=$code\" >> \"$GITHUB_OUTPUT\"", fixed = TRUE)
    expect_match(s$run, "exit 0", fixed = TRUE)
    expect_false(grepl("exit [13]\\b", s$run))
  }
  # no step between the fetch and the upload can stop the job early
  i <- seq(grep("crypto_daily.R fetch", runs, fixed = TRUE)[1], grep("hf_upload_commit.sh", runs, fixed = TRUE)[1])
  expect_true(all(vapply(steps[i], function(s) is.null(s$`if`) || identical(s$`if`, "always()"), logical(1))))
})

test_that("the last step hands the three recorded codes to scripts/worst_exit_code.sh", {
  steps <- .wfc_steps()
  last <- steps[[length(steps)]]
  expect_identical(last$name, "Verdict")
  expect_identical(last$`if`, "always()")
  expect_match(last$env$FETCH, "steps.fetch.outputs.code", fixed = TRUE)
  expect_match(last$env$GUARD, "steps.guard.outputs.code", fixed = TRUE)
  expect_match(last$env$UPLOAD, "steps.upload.outputs.code", fixed = TRUE)
  expect_match(last$run, "bash scripts/worst_exit_code.sh crypto-daily FETCH GUARD UPLOAD", fixed = TRUE)
  expect_false(any(grepl("secrets", unlist(last$env))))
})

# The verdict logic itself, run for real with environment permutations.
.worst <- function(...) {
  vars <- list(...)                                    # FETCH, GUARD, UPLOAD; NA = unset
  withr::local_envvar(c(FETCH = NA, GUARD = NA, UPLOAD = NA, unlist(vars)))
  out <- suppressWarnings(system2("bash", c(shQuote(here::here("scripts", "worst_exit_code.sh")),
                                            "crypto-daily", "FETCH", "GUARD", "UPLOAD"),
                                  stdout = TRUE, stderr = TRUE))
  list(status = attr(out, "status") %||% 0L, out = paste(out, collapse = "\n"))
}

test_that("worst_exit_code.sh: all 0 passes; 1 outranks 3; anything else counts as 3, never 0", {
  expect_identical(.worst(FETCH = "0", GUARD = "0", UPLOAD = "0")$status, 0L)
  expect_identical(.worst(FETCH = "3", GUARD = "0", UPLOAD = "0")$status, 3L)
  expect_identical(.worst(FETCH = "0", GUARD = "1", UPLOAD = "0")$status, 1L)
  expect_identical(.worst(FETCH = "3", GUARD = "1", UPLOAD = "3")$status, 1L)       # 1 outranks 3, in any order
  expect_identical(.worst(FETCH = "1", GUARD = "3", UPLOAD = "0")$status, 1L)
  expect_identical(.worst(FETCH = "0", GUARD = "0", UPLOAD = "")$status, 3L)        # empty = unknown
  expect_identical(.worst(FETCH = "0", GUARD = "0")$status, 3L)                     # unset = unknown
  expect_identical(.worst()$status, 3L)                                             # nothing recorded
  expect_identical(.worst(FETCH = "2", GUARD = "0", UPLOAD = "0")$status, 3L)       # 2 is neither pass nor fail
  expect_identical(.worst(FETCH = "0", GUARD = "abc", UPLOAD = "0")$status, 3L)     # non-numeric
  expect_identical(.worst(FETCH = "0", GUARD = "0", UPLOAD = "01")$status, 3L)      # not exactly "0" or "1"
  r <- .worst(FETCH = "3", GUARD = "1", UPLOAD = "0")
  expect_match(r$out, "fetch=3 guard=1 upload=0", fixed = TRUE)
  expect_match(r$out, "worst exit code 1", fixed = TRUE)
  expect_match(.worst(FETCH = "0", GUARD = "0", UPLOAD = "0")$out, "fetch=0 guard=0 upload=0", fixed = TRUE)
})

test_that("the job cannot overlap itself, stays inside the limit and keeps a recovery copy", {
  wf <- .wfc()
  expect_identical(wf$concurrency$`cancel-in-progress`, FALSE)
  expect_lt(wf$jobs$daily$`timeout-minutes`, 360)
  art <- Filter(function(s) grepl("upload-artifact", s$uses %||% ""), .wfc_steps())[[1]]
  expect_identical(art$`if`, "always()")
})

test_that("the header states the invariant: one ticker never blocks the others, and the read-modify-write risk", {
  txt <- paste(.wfc_lines(), collapse = "\n")
  expect_match(txt, "One ticker must never block the others", fixed = TRUE)
  expect_match(txt, "Known risk, accepted and not fixed here (read-modify-write)", fixed = TRUE)
  expect_match(txt, "would be overwritten", fixed = TRUE)
})
