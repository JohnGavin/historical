testthat::local_edition(3)
source(here::here("scripts", "hl_trade_set.R"))

# .github/workflows/hl-1m.yml (#1103): the properties that keep it safe, read from the file itself.
# The job cannot be run here; these are the facts a wrong edit would break.

.wf1_lines <- function() readLines(here::here(".github", "workflows", "hl-1m.yml"), warn = FALSE)
.wf1 <- function() yaml::read_yaml(here::here(".github", "workflows", "hl-1m.yml"))
.wf1_steps <- function() .wf1()$jobs$`one-minute`$steps
.wf1_runs <- function() vapply(.wf1_steps(), function(s) paste(s$run %||% "", collapse = "\n"), "")

test_that("every action is pinned by a full commit SHA", {
  uses <- grep("^\\s*-?\\s*uses:", .wf1_lines(), value = TRUE)
  expect_gt(length(uses), 0L)
  expect_true(all(grepl("@[0-9a-f]{40}( #.*)?$", uses)), info = paste(uses, collapse = "\n"))
})

test_that("it runs three times a day, on a free runner, and can be dispatched", {
  cron <- sub("^\\s+- cron: '([^']+)'$", "\\1", grep("^\\s+- cron:", .wf1_lines(), value = TRUE))
  expect_length(cron, 1L)
  fields <- strsplit(cron, " ", fixed = TRUE)[[1]]
  expect_length(unique(strsplit(fields[2], ",", fixed = TRUE)[[1]]), 3L)  # three hours a day
  expect_identical(fields[3:5], c("*", "*", "*"))                          # every day
  expect_true(any(grepl("^\\s+workflow_dispatch:", .wf1_lines())))
  expect_identical(.wf1()$jobs$`one-minute`$`runs-on`, "ubuntu-latest")    # a hosted runner, never the laptop
})

test_that("a failed R setup is retried exactly once, and a second failure fails the job (#1103)", {
  steps <- .wf1_steps()
  setup <- which(vapply(steps, function(s) grepl("r-lib/actions/setup-r@", s$uses %||% "", fixed = TRUE), logical(1)))
  expect_length(setup, 2L)
  first <- steps[[setup[1]]]
  retry <- steps[[setup[2]]]
  expect_identical(first$id, "setup_r")
  expect_true(isTRUE(first$`continue-on-error`))
  expect_identical(retry$`if`, "steps.setup_r.outcome == 'failure'")   # outcome, not conclusion
  expect_null(retry$`continue-on-error`)                              # a second failure is a failure
  expect_identical(retry$uses, first$uses)
  expect_identical(retry$with, first$with)
})

test_that("HF_TOKEN reaches only the preflight comparison and the publish step", {
  steps <- .wf1_steps()
  has_token <- vapply(steps, function(s) any(grepl("secrets.HF_TOKEN", unlist(s$env), fixed = TRUE)), logical(1))
  names(has_token) <- vapply(steps, function(s) s$name %||% s$uses, "")
  expect_setequal(names(has_token)[has_token],
                  c("Preflight, secrets configured", "Publish to Hugging Face (one commit)"))
  pre <- steps[[which(names(has_token) == "Preflight, secrets configured")]]
  expect_match(pre$env$HAS_HF_TOKEN, "!= ''", fixed = TRUE)
  expect_match(pre$run, "exit 3", fixed = TRUE)
  expect_false(any(grepl("hf_upload_commit", .wf1_runs()[!has_token])))
})

test_that("the job cannot overlap itself, stays inside the 6 hour limit and keeps a recovery copy", {
  wf <- .wf1()
  expect_identical(wf$concurrency$`cancel-in-progress`, FALSE)
  expect_lt(wf$jobs$`one-minute`$`timeout-minutes`, 360)
  art <- Filter(function(s) grepl("upload-artifact", s$uses %||% ""), .wf1_steps())[[1]]
  expect_identical(art$`if`, "always()")
})

test_that("the fetcher's offline cap is lower than the job timeout, so an outage ends in the fetcher's exit 3 (roborev 16381)", {
  fetch <- .wf1_runs()[grep("fetch_hyperliquid.R", .wf1_runs())[1]]
  code <- grep("^\\s*#", strsplit(fetch, "\n")[[1]], value = TRUE, invert = TRUE)   # a comment is not a flag
  fetch <- paste(code, collapse = "\n")
  m <- regmatches(fetch, regexpr("--max-offline-min=[0-9]+", fetch))
  expect_length(m, 1L)
  cap <- as.numeric(sub("--max-offline-min=", "", m, fixed = TRUE))
  expect_lt(cap, .wf1()$jobs$`one-minute`$`timeout-minutes`)
})

test_that("the steps run in the order that makes the trade-set gate and the merge mean something", {
  runs <- .wf1_runs()
  at <- function(pat) grep(pat, runs)[1]
  expect_lt(at("hl_trade_set.R coins"), at("fetch_hyperliquid.R"))
  expect_lt(at("fetch_hyperliquid.R"), at("hl_day_partitions.R publish"))
  expect_lt(at("hl_day_partitions.R publish"), at("hf_upload_commit.sh"))
})

test_that("the gap check runs after the publish, reads no secret, and fails the job on FAIL or INDETERMINATE", {
  runs <- .wf1_runs()
  expect_gt(grep("hl_bar_gap_check.R", runs)[1], grep("hf_upload_commit.sh", runs)[1])
  step <- .wf1_steps()[[grep("hl_bar_gap_check.R", runs)[1]]]
  expect_null(step$env)
  expect_false(grepl("exit 0|\\|\\| true|set \\+e", step$run))        # its exit code is the step's
})

test_that("a failed fetch does not stop the staging and publishing of the markets that succeeded (#1121)", {
  steps <- .wf1_steps()
  runs <- .wf1_runs()
  nm <- vapply(steps, function(s) s$name %||% s$uses, "")
  fetch <- steps[[grep("fetch_hyperliquid.R", runs)[1]]]
  stage <- steps[[grep("hl_day_partitions.R publish", runs)[1]]]
  pub <- steps[[grep("hf_upload_commit.sh", runs)[1]]]
  for (s in list(fetch, stage, pub)) {                         # each records its code and exits 0
    expect_match(s$run, "set +e", fixed = TRUE)
    expect_match(s$run, "echo \"code=$code\" >> \"$GITHUB_OUTPUT\"", fixed = TRUE)
    expect_match(s$run, "exit 0", fixed = TRUE)
    expect_false(grepl("exit [13]\\b", s$run))
  }
  expect_identical(fetch$id, "fetch"); expect_identical(stage$id, "stage"); expect_identical(pub$id, "upload")
  # the publish step reads the merge step's code and publishes nothing when it did not pass
  expect_match(pub$env$STAGE, "steps.stage.outputs.code", fixed = TRUE)
  expect_match(pub$run, "\"$STAGE\" != \"0\"", fixed = TRUE)
  # no step between the fetch and the end can stop the job early
  i <- seq(grep("fetch_hyperliquid.R", runs)[1], grep("hf_upload_commit.sh", runs)[1])
  expect_true(all(vapply(steps[i], function(s) is.null(s$`if`) || identical(s$`if`, "always()"), logical(1))))
})

test_that("the last step fails the job with the worst of the recorded codes", {
  steps <- .wf1_steps()
  last <- steps[[length(steps)]]
  expect_identical(last$name, "Verdict")
  expect_identical(last$`if`, "always()")
  expect_match(last$env$FETCH, "steps.fetch.outputs.code", fixed = TRUE)
  expect_match(last$env$STAGE, "steps.stage.outputs.code", fixed = TRUE)
  expect_match(last$env$UPLOAD, "steps.upload.outputs.code", fixed = TRUE)
  expect_match(last$run, "exit \"$worst\"", fixed = TRUE)
  expect_match(last$run, "${FETCH:-3}", fixed = TRUE)           # an unknown code counts as 3
  expect_false(any(grepl("secrets", unlist(last$env))))
})

test_that("the market order is shuffled with the run id as the seed", {
  fetch <- .wf1_runs()[grep("fetch_hyperliquid.R", .wf1_runs())[1]]
  expect_match(fetch, "--seed=\"$GITHUB_RUN_ID\"", fixed = TRUE)
})

test_that("the header states the invariant: a skipped market never blocks the others", {
  txt <- paste(.wf1_lines(), collapse = "\n")
  expect_match(txt, "One market must never block the others", fixed = TRUE)
  expect_false(grepl("publishes nothing (exit 3); it never overwrites", txt, fixed = TRUE))
})

test_that("a missing or empty trade set stops the job with exit 3 (F6)", {
  step <- .wf1_runs()[grep("hl_trade_set.R coins", .wf1_runs())[1]]
  expect_match(step, "exit 3", fixed = TRUE)
  expect_match(step, "coins=\"$(Rscript scripts/hl_trade_set.R coins)\"", fixed = TRUE)   # bash -e: its exit code ends the step
  # ... and the script behind it really exits 3 for an absent or unreadable file
  expect_identical(suppressMessages(.ts_main(c("coins", "--file=/no/such/trade_set.json"))), 3L)
})

test_that("it fetches 1m bars for the trade set only, never spot, funding or the weekly set", {
  fetch <- .wf1_runs()[grep("fetch_hyperliquid.R", .wf1_runs())[1]]
  expect_match(fetch, "--intervals=1m", fixed = TRUE)
  expect_match(fetch, "--coins=\"$COINS\"", fixed = TRUE)
  expect_match(fetch, "--spot=false", fixed = TRUE)
  expect_match(fetch, "--funding=false", fixed = TRUE)
  step <- .wf1_steps()[[grep("fetch_hyperliquid.R", .wf1_runs())[1]]]
  expect_match(step$env$COINS, "steps.set.outputs.coins", fixed = TRUE)
})

test_that("it stages only the perp_1m day files: no table copy, no other table, no whole-table file", {
  txt <- paste(.wf1_lines(), collapse = "\n")
  expect_false(grepl("hl_dist|hl_old|cp .*\\.parquet|hf_stage/hyperliquid/[a-z_]+\\.parquet", txt))
  pub <- .wf1_runs()[grep("hl_day_partitions.R publish", .wf1_runs())[1]]
  expect_match(pub, "--table=perp_1m", fixed = TRUE)
  expect_false(any(grepl("perp_5m|perp_15m|perp_daily", .wf1_runs())))
})

test_that("the weight budget follows from the documented weights: about 1,550 a run, about 2 minutes", {
  per_market <- hl_weight("candleSnapshot", HL_CANDLE_PAGE_MAX)         # 20 + 1 per 60 bars
  expect_equal(per_market, 20 + floor(5000 / 60))
  run_weight <- HL_TS_CAP * per_market
  expect_equal(run_weight, 1545)
  paced_per_min <- HL_RATE_WEIGHT_PER_MIN * HL_PACE_FRACTION
  expect_lt(run_weight / paced_per_min, 2)                              # minutes of fetching at the pace
  expect_lt(run_weight, HL_RATE_WEIGHT_PER_MIN * 2)                     # and never over two minutes of the limit
  # 5,000 one-minute bars are about 83 hours: two missed runs of 12 hours still leave margin
  expect_gt(HL_CANDLE_PAGE_MAX * HL_INTERVALS[["1m"]] / 3600000, 83)
})
