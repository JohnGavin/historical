testthat::local_edition(3)

# .github/workflows/hl-weekly.yml (#1088): the properties that keep it safe, read from the
# file itself. The job cannot be run here; these are the facts a wrong edit would break.

.wf_lines <- function() readLines(here::here(".github", "workflows", "hl-weekly.yml"), warn = FALSE)
.wf <- function() yaml::read_yaml(here::here(".github", "workflows", "hl-weekly.yml"))

test_that("every action is pinned by a full commit SHA", {
  uses <- grep("^\\s*-?\\s*uses:", .wf_lines(), value = TRUE)
  expect_gt(length(uses), 0L)
  expect_true(all(grepl("@[0-9a-f]{40}( #.*)?$", uses)), info = paste(uses, collapse = "\n"))
})

test_that("HF_TOKEN reaches only the preflight comparison and the publish step", {
  steps <- .wf()$jobs$weekly$steps
  has_token <- vapply(steps, function(s) any(grepl("secrets.HF_TOKEN", unlist(s$env), fixed = TRUE)), logical(1))
  names(has_token) <- vapply(steps, function(s) s$name %||% s$uses, "")
  expect_setequal(names(has_token)[has_token],
                  c("Preflight, secrets configured", "Publish to Hugging Face (one commit)"))
  pre <- steps[[which(names(has_token) == "Preflight, secrets configured")]]
  expect_match(pre$env$HAS_HF_TOKEN, "!= ''", fixed = TRUE)          # presence only, never the value
  expect_match(pre$run, "exit 3", fixed = TRUE)                       # not configured is 3, not green
  expect_false(grepl("hf_upload_commit", paste(unlist(lapply(steps[!has_token], function(s) s$run)), collapse = " ")))
})

test_that("the job cannot overlap itself, stays inside the 6 hour limit and keeps a recovery copy", {
  wf <- .wf()
  expect_identical(wf$concurrency$`cancel-in-progress`, FALSE)
  expect_lt(wf$jobs$weekly$timeout_minutes %||% wf$jobs$weekly$`timeout-minutes`, 360)
  art <- Filter(function(s) grepl("upload-artifact", s$uses %||% ""), wf$jobs$weekly$steps)[[1]]
  expect_identical(art$`if`, "always()")
  expect_equal(art$with$`retention-days`, 60)
  # (YAML 1.1 reads the key `on` as TRUE, so the triggers are checked in the text)
  expect_true(any(grepl("^\\s+- cron: '[^']+'$", .wf_lines())))
  expect_true(any(grepl("^\\s+workflow_dispatch:", .wf_lines())))
})

test_that("the steps run in the order that makes the guard and the seed gate mean something", {
  runs <- vapply(.wf()$jobs$weekly$steps, function(s) paste(s$run %||% "", collapse = "\n"), "")
  at <- function(pat) grep(pat, runs)[1]
  expect_lt(at("hl_history_guard.R download"), at("fetch_hyperliquid.R"))
  expect_lt(at("fetch_hyperliquid.R"), at("hl_history_guard.R guard"))
  expect_lt(at("hl_history_guard.R guard"), at("hl_history_guard.R pack"))
  expect_lt(at("hl_history_guard.R pack"), at("hf_upload_commit.sh"))
  expect_match(runs[at("fetch_hyperliquid.R")], "--start=", fixed = TRUE)    # incremental, not from 2023
  expect_false(any(grepl("--resume", runs, fixed = TRUE)))                    # a fresh runner has no progress file
})

test_that("the 4h backfill is an opt-in dispatch input; the weekly fetch includes 4h (#1103)", {
  txt <- paste(.wf_lines(), collapse = "\n")
  expect_match(txt, "backfill_4h:\\s+description:[^\n]*\n\\s+type: boolean\n\\s+default: false")
  steps <- .wf()$jobs$weekly$steps
  runs <- vapply(steps, function(s) paste(s$run %||% "", collapse = "\n"), "")
  fetch <- runs[grep("fetch_hyperliquid.R", runs)[1]]
  expect_match(fetch, "--intervals=1d,1h,15m,4h --start=\"$start\"", fixed = TRUE)
  expect_match(fetch, "--intervals=4h --funding=false --start=2023-01-01", fixed = TRUE)
  expect_match(fetch, "\"$BACKFILL_4H\" = \"true\"", fixed = TRUE)
  step <- steps[[grep("fetch_hyperliquid.R", runs)[1]]]
  expect_match(step$env$BACKFILL_4H, "inputs.backfill_4h", fixed = TRUE)
  # the marker is updated before publishing
  expect_lt(grep("hl_history_guard.R mark", runs)[1], grep("hf_upload_commit.sh", runs)[1])
})

# ── 5-minute day files, backfill input, trade set (#1103) ────────────────────

.runs_of <- function(job) vapply(.wf()$jobs[[job]]$steps, function(s) paste(s$run %||% "", collapse = "\n"), "")
.token_steps <- function(job) {
  steps <- .wf()$jobs[[job]]$steps
  has <- vapply(steps, function(s) any(grepl("secrets.HF_TOKEN", unlist(s$env), fixed = TRUE)), logical(1))
  vapply(steps[has], function(s) s$name, "")
}

test_that("the weekly stage never takes perp_1m / perp_5m as whole-table files (F2)", {
  runs <- .runs_of("weekly")
  stage <- runs[grep("hf_stage/hyperliquid", runs)[1]]
  expect_match(stage, "hl_day_partitions.R stage-tables --from=hl_dist --to=hf_stage/hyperliquid", fixed = TRUE)
  expect_false(grepl("cp hl_dist/*.parquet", stage, fixed = TRUE))
  expect_false(any(grepl("perp_5m|perp_1m", runs)))        # the tables job never names them
})

test_that("the four dispatch inputs are booleans defaulting to false, and two at once fail (exit 2)", {
  txt <- paste(.wf_lines(), collapse = "\n")
  for (i in c("backfill_4h", "backfill_5m", "trade_set_only", "backfill_spot")) {
    expect_match(txt, sprintf("%s:\\s+description:[^\n]*\n\\s+type: boolean\n\\s+default: false", i))
  }
  expect_match(paste(.runs_of("inputs"), collapse = "\n"), "exit 2", fixed = TRUE)
  for (j in c("weekly", "five-minute", "trade-set")) {
    expect_match(paste(.wf()$jobs[[j]]$needs, collapse = " "), "inputs")
  }
})

test_that("the five-minute job fetches 5m for every perp and stages only perp_5m day files", {
  runs <- .runs_of("five-minute")
  fetch <- runs[grep("fetch_hyperliquid.R", runs)[1]]
  expect_match(fetch, "--intervals=5m", fixed = TRUE)
  expect_match(fetch, "--funding=false --spot=false", fixed = TRUE)
  expect_false(grepl("--coins", fetch, fixed = TRUE))                       # every perp, not the trade set
  expect_match(fetch, "--start=\"$start\"", fixed = TRUE)
  expect_match(runs[grep("start-date", runs)[1]], "start-date --table=perp_5m", fixed = TRUE)
  pub <- runs[grep("hl_day_partitions.R publish", runs)[1]]
  expect_match(pub, "--table=perp_5m", fixed = TRUE)
  expect_false(any(grepl("cp |hl_dist|perp_1m|perp_15m|hl_history_guard", runs)))
  expect_lt(grep("fetch_hyperliquid.R", runs)[1], grep("hl_day_partitions.R publish", runs)[1])
  expect_lt(grep("hl_day_partitions.R publish", runs)[1], grep("hf_upload_commit.sh", runs)[1])
  expect_lt(.wf()$jobs$`five-minute`$`timeout-minutes`, 360)
  expect_identical(.wf()$jobs$`five-minute`$`runs-on`, "ubuntu-latest")
})

test_that("each job's HF_TOKEN reaches only its preflight comparison and its publish step", {
  for (j in c("weekly", "five-minute", "trade-set")) {
    expect_setequal(.token_steps(j), c("Preflight, secrets configured", "Publish to Hugging Face (one commit)"))
  }
  expect_length(.token_steps("inputs"), 0L)
})

test_that("job conditions: backfill_5m runs only five-minute, trade_set_only only trade-set, backfill_4h only weekly", {
  jobs <- .wf()$jobs
  w <- jobs$weekly$`if`; f <- jobs$`five-minute`$`if`; t <- jobs$`trade-set`$`if`
  ev <- function(expr, b4, b5, ts, wres = "success", bs = "FALSE") {
    e <- gsub("^\\$\\{\\{ | \\}\\}$", "", expr)
    e <- gsub("!cancelled\\(\\)", "TRUE", e)
    e <- gsub("inputs\\.backfill_spot", bs, e)
    e <- gsub("inputs\\.backfill_4h", b4, e); e <- gsub("inputs\\.backfill_5m", b5, e)
    e <- gsub("inputs\\.trade_set_only", ts, e)
    e <- gsub("needs\\.weekly\\.result", sprintf("'%s'", wres), e)
    eval(parse(text = e))
  }
  Tr <- "TRUE"; Fa <- "FALSE"
  # scheduled run (all inputs empty = false)
  expect_true(ev(w, Fa, Fa, Fa)); expect_true(ev(f, Fa, Fa, Fa)); expect_true(ev(t, Fa, Fa, Fa))
  # backfill_4h
  expect_true(ev(w, Tr, Fa, Fa)); expect_false(ev(f, Tr, Fa, Fa)); expect_false(ev(t, Tr, Fa, Fa))
  # backfill_5m
  expect_false(ev(w, Fa, Tr, Fa)); expect_true(ev(f, Fa, Tr, Fa)); expect_false(ev(t, Fa, Tr, Fa, "skipped"))
  # trade_set_only: weekly skipped, trade-set runs
  expect_false(ev(w, Fa, Fa, Tr)); expect_false(ev(f, Fa, Fa, Tr)); expect_true(ev(t, Fa, Fa, Tr, "skipped"))
  # a failed weekly run does not write a trade set
  expect_false(ev(t, Fa, Fa, Fa, "failure"))
  # backfill_spot (#1099): only the weekly job runs, as for backfill_4h
  expect_true(ev(w, Fa, Fa, Fa, bs = Tr)); expect_false(ev(f, Fa, Fa, Fa, bs = Tr))
  expect_false(ev(t, Fa, Fa, Fa, bs = Tr))
})

# ── Quality gate (Refs #870, #1099) ──────────────────────────────────────────

.step <- function(job, pat) {
  steps <- .wf()$jobs[[job]]$steps
  steps[[grep(pat, .runs_of(job), fixed = TRUE)[1]]]
}

# Runs a step's shell script the way Actions does (bash -e), with a fake Rscript on PATH that
# exits `gate_rc` for `gate` and `withhold_rc` for `withhold`. Returns status and GITHUB_OUTPUT.
.run_gate_step <- function(gate_rc, withhold_rc = 0L) {
  d <- withr::local_tempdir(.local_envir = parent.frame())
  dir.create(file.path(d, "bin")); dir.create(file.path(d, "hf_stage", "hyperliquid"), recursive = TRUE)
  writeLines("x", file.path(d, "hf_stage", "hyperliquid", "perp_daily.parquet"))
  fake <- file.path(d, "bin", "Rscript")
  writeLines(c("#!/bin/sh", "echo \"$2\" >> calls", "echo \"$*\" >> args",
               sprintf("if [ \"$2\" = gate ]; then exit %d; fi", gate_rc),
               sprintf("exit %d", withhold_rc)), fake)
  Sys.chmod(fake, "755")
  writeLines(.step("weekly", "hl_quality_gate.R gate")$run, file.path(d, "step.sh"))
  out <- file.path(d, "output"); file.create(out)
  withr::local_envvar(PATH = paste(file.path(d, "bin"), Sys.getenv("PATH"), sep = ":"),
                      GITHUB_OUTPUT = out)
  status <- withr::with_dir(d, suppressWarnings(system2("bash", c("-e", "step.sh"), stdout = FALSE, stderr = FALSE)))
  list(status = status, output = readLines(out), calls = readLines(file.path(d, "calls")),
       args = readLines(file.path(d, "args")))
}

test_that("the gate runs after staging and before publishing, with a time limit and pointblank installed", {
  runs <- .runs_of("weekly")
  at <- function(pat) grep(pat, runs, fixed = TRUE)[1]
  expect_lt(at("hl_history_guard.R pack"), at("hl_quality_gate.R gate"))
  expect_lt(at("hl_quality_gate.R gate"), at("hl_quality_gate.R report"))
  expect_lt(at("hl_quality_gate.R report"), at("hf_upload_commit.sh"))
  gate <- .step("weekly", "hl_quality_gate.R gate")
  expect_identical(gate$id, "gate")
  expect_equal(gate$`timeout-minutes`, 30)
  expect_match(gate$run, "gate --dir=hf_stage/hyperliquid", fixed = TRUE)
  expect_match(gate$run, "withhold --dir=hf_stage/hyperliquid --old-marker=hl_old_marker.json", fixed = TRUE)
  rep <- .step("weekly", "hl_quality_gate.R report")
  expect_true(isTRUE(rep$`continue-on-error`))
  expect_equal(rep$`timeout-minutes`, 30)               # 7.5 minutes before the spot tables grew
  expect_match(.step("weekly", "install.packages")$run, "\"pointblank\"", fixed = TRUE)
})

test_that("the download step saves the old marker before the gate step needs it", {
  runs <- .runs_of("weekly")
  dl <- grep("hl_history_guard.R download", runs, fixed = TRUE)[1]
  expect_match(runs[dl], "--marker-out=hl_old_marker.json", fixed = TRUE)
  expect_lt(dl, grep("hl_quality_gate.R gate", runs, fixed = TRUE)[1])
})

test_that("the gate step: pass publishes bars; fail or undecided withholds them and keeps a full copy", {
  ok <- .run_gate_step(0L)
  expect_equal(ok$status, 0L); expect_identical(ok$output, "bars=ok")
  expect_identical(ok$calls, "gate")
  for (rc in c(1L, 3L)) {
    r <- .run_gate_step(rc)
    expect_equal(r$status, 0L, info = rc)          # the job goes on: other tables still publish
    expect_identical(r$output, "bars=withheld")
    expect_identical(r$calls, c("gate", "withhold"))
    expect_match(r$args[2], "--keep=hl_stage_full/hyperliquid", fixed = TRUE)
  }
})

test_that("if withhold itself fails, the gate step fails, so nothing is published", {
  r <- .run_gate_step(1L, withhold_rc = 3L)
  expect_false(r$status == 0L)
  expect_false("bars=ok" %in% r$output)
})

test_that("the artifact keeps the staged files and the full copy of a withheld week", {
  art <- Filter(function(s) grepl("upload-artifact", s$uses %||% ""), .wf()$jobs$weekly$steps)[[1]]
  expect_setequal(strsplit(trimws(art$with$path), "\n")[[1]], c("hf_stage", "hl_stage_full"))
})

test_that("bars-gate turns the run red when bars are withheld; trade-set does not depend on it", {
  wf <- .wf()
  expect_identical(wf$jobs$weekly$outputs$bars, "${{ steps.gate.outputs.bars }}")
  job <- wf$jobs$`bars-gate`
  expect_identical(job$needs, "weekly")
  expect_null(job$`if`)                                    # skipped when weekly is skipped
  step <- job$steps[[1]]
  expect_identical(step$env$BARS, "${{ needs.weekly.outputs.bars }}")
  run <- function(v) {
    f <- withr::local_tempfile()
    writeLines(step$run, f)
    withr::local_envvar(BARS = v)
    system2("bash", c("-e", f), stdout = FALSE, stderr = FALSE)
  }
  expect_equal(run("ok"), 0L)
  expect_equal(run("withheld"), 1L)
  expect_equal(run(""), 1L)
  msg <- grep("::error::", strsplit(step$run, "\n")[[1]], value = TRUE)
  expect_match(msg, "until a fix or a line in data/hl_quality_exceptions.tsv is merged", fixed = TRUE)
  expect_match(msg, "15-minute history starts to be lost after about six weekly runs", fixed = TRUE)
  expect_false("bars-gate" %in% unlist(wf$jobs$`trade-set`$needs))
})

test_that("the trade-set job writes from the published tables, after them, before publishing", {
  runs <- .runs_of("trade-set")
  expect_match(runs[grep("hl_trade_set.R write", runs)[1]], "hl_trade_set.R write --dir=hl_in --stage=hf_stage", fixed = TRUE)
  expect_lt(grep("hl_trade_set.R write", runs)[1], grep("hf_upload_commit.sh", runs)[1])
  expect_match(paste(.wf()$jobs$`trade-set`$needs, collapse = " "), "weekly")
})

# ── Spot backfill (#1099) ────────────────────────────────────────────────────

.fetch_step <- function() .step("weekly", "fetch_hyperliquid.R")

# Runs the fetch step's script with a fake Rscript that records its arguments; returns them.
.run_fetch_step <- function(spot = "false", b4 = "false") {
  d <- withr::local_tempdir(.local_envir = parent.frame())
  dir.create(file.path(d, "bin"))
  fake <- file.path(d, "bin", "Rscript")
  writeLines(c("#!/bin/sh", "echo \"$*\" >> args",
               "if [ \"$2\" = start-date ]; then echo 2026-11-14; fi", "exit 0"), fake)
  Sys.chmod(fake, "755")
  writeLines(.fetch_step()$run, file.path(d, "step.sh"))
  withr::local_envvar(PATH = paste(file.path(d, "bin"), Sys.getenv("PATH"), sep = ":"),
                      BACKFILL_SPOT = spot, BACKFILL_4H = b4)
  status <- withr::with_dir(d, suppressWarnings(system2("bash", c("-e", "step.sh"), stdout = FALSE, stderr = FALSE)))
  list(status = status, args = readLines(file.path(d, "args")))
}

test_that("backfill_spot: spot pairs only, every interval, from 2023-01-01, exactly these arguments", {
  r <- .run_fetch_step(spot = "true")
  expect_equal(r$status, 0L)
  expect_identical(r$args, paste("scripts/fetch_hyperliquid.R --out-dir=hl_dist --raw-dir=hl_raw",
                                 "--perp=false --funding=false --intervals=1d,1h,15m,4h --start=2023-01-01"))
  expect_equal(.step("weekly", "fetch_hyperliquid.R")$env$BACKFILL_SPOT, "${{ inputs.backfill_spot }}")
})

test_that("the weekly path is unchanged by backfill_spot: derived start, no --perp=false; the reference fetch is its own step", {
  r <- .run_fetch_step(spot = "false")
  expect_length(r$args, 2L)
  expect_match(r$args[1], "hl_history_guard.R start-date", fixed = TRUE)
  expect_match(r$args[2], "--intervals=1d,1h,15m,4h --start=2026-11-14", fixed = TRUE)
  expect_false(grepl("--perp", r$args[2], fixed = TRUE))
  expect_false(any(grepl("fetch_hl_market_reference.R", r$args, fixed = TRUE)))
})

# ── The market reference as its own continue-on-error step (#870 slice 2, #1111) ────────────

test_that("the reference script is its own continue-on-error step, after the fetch, before the guard", {
  steps <- .wf()$jobs$weekly$steps
  runs <- .runs_of("weekly")
  ref <- grep("fetch_hl_market_reference.R --out-dir=hl_dist --raw-dir=hl_raw", runs, fixed = TRUE)
  expect_length(ref, 1L)
  step <- steps[[ref]]
  expect_identical(step$id, "market_reference")
  expect_true(isTRUE(step$`continue-on-error`))
  expect_identical(trimws(step$run), "Rscript scripts/fetch_hl_market_reference.R --out-dir=hl_dist --raw-dir=hl_raw")
  # the same condition as the coverage step (skipped in the two backfill runs)
  expect_identical(step$`if`, .step("weekly", "--check-coverage")$`if`)
  expect_identical(step$`if`, "${{ !inputs.backfill_4h && !inputs.backfill_spot }}")
  # no longer inside the fetch step
  expect_false(grepl("fetch_hl_market_reference.R", .fetch_step()$run, fixed = TRUE))
  at <- function(pat) grep(pat, runs, fixed = TRUE)[1]
  expect_lt(at("fetch_hyperliquid.R --out-dir=hl_dist --raw-dir=hl_raw --intervals=1d"), ref)
  expect_lt(ref, at("--check-coverage"))
  expect_lt(ref, at("hl_history_guard.R guard"))
  # the step's outcome is a job output of weekly
  expect_identical(.wf()$jobs$weekly$outputs$market_reference,
                   "${{ steps.market_reference.outcome }}")
})

test_that("bars-gate has a third always() step that turns the run red when the reference step failed", {
  job <- .wf()$jobs$`bars-gate`
  expect_length(job$steps, 3L)
  step <- job$steps[[3]]
  expect_identical(step$name, "Fail if the market reference did not update")
  expect_identical(step$`if`, "always()")
  expect_identical(step$env$MARKET_REFERENCE, "${{ needs.weekly.outputs.market_reference }}")
  run <- function(v) {
    f <- withr::local_tempfile()
    writeLines(step$run, f)
    withr::local_envvar(MARKET_REFERENCE = v)
    system2("bash", c("-e", f), stdout = FALSE, stderr = FALSE)
  }
  expect_equal(run("success"), 0L)
  expect_equal(run("skipped"), 0L)          # a backfill run: the step did not run
  expect_equal(run("failure"), 1L)
  expect_equal(run(""), 1L)                 # could not decide
  expect_equal(run("cancelled"), 1L)
  # no failing step was added inside weekly: no weekly step reads the reference outcome, so the
  # weekly job (and with it the trade-set job) stays green when only the reference step failed
  wk <- .wf()$jobs$weekly$steps
  expect_false(any(vapply(wk, function(s) grepl("market_reference.outcome", paste(s$run %||% "", collapse = " "), fixed = TRUE), logical(1))))
})

test_that("backfill_spot is exclusive with the other inputs (the inputs job counts it, exit 2)", {
  step <- .wf()$jobs$inputs$steps[[1]]
  expect_identical(.wf()$jobs$inputs$env$BSP, "${{ inputs.backfill_spot }}")
  run <- function(...) {
    f <- withr::local_tempfile()
    writeLines(step$run, f)
    vars <- c(B4H = "", B5M = "", TSO = "", BSP = "")
    given <- c(...)
    vars[names(given)] <- given
    withr::with_envvar(vars, system2("bash", c("-e", f), stdout = FALSE, stderr = FALSE))
  }
  expect_equal(run(BSP = "true"), 0L)
  expect_equal(run(BSP = "true", B4H = "true"), 2L)
  expect_equal(run(BSP = "true", TSO = "true"), 2L)
})

test_that("backfill_spot still goes through the guard, the gate, packing and publishing; coverage is skipped", {
  runs <- .runs_of("weekly")
  at <- function(pat) grep(pat, runs, fixed = TRUE)[1]
  expect_lt(at("fetch_hyperliquid.R"), at("hl_history_guard.R guard"))
  expect_lt(at("hl_history_guard.R guard"), at("hl_quality_gate.R gate"))
  expect_lt(at("hl_quality_gate.R gate"), at("hf_upload_commit.sh"))
  cov <- .step("weekly", "--check-coverage")
  expect_match(cov$`if`, "!inputs.backfill_spot", fixed = TRUE)
  expect_match(cov$`if`, "!inputs.backfill_4h", fixed = TRUE)
})

# ── A skipped idle spot pair turns the run red after the publish (Refs #1099, #870) ──────────

test_that("the fetch step has id `fetch` and the weekly job exports its spot_idle_failed output", {
  expect_identical(.fetch_step()$id, "fetch")
  expect_identical(.wf()$jobs$weekly$outputs$spot_idle_failed, "${{ steps.fetch.outputs.spot_idle_failed }}")
  expect_identical(.wf()$jobs$weekly$outputs$bars, "${{ steps.gate.outputs.bars }}")   # the existing output stays
})

test_that("bars-gate has a second step that always runs, reads the count, and the job still has no `if`", {
  job <- .wf()$jobs$`bars-gate`
  expect_length(job$steps, 3L)                              # the third: the market reference
  expect_null(job$`if`)                                    # skipped when weekly is skipped, as before
  expect_identical(job$needs, "weekly")
  expect_null(job$steps[[1]]$`if`)                          # the first step is unchanged
  expect_identical(job$steps[[1]]$env$BARS, "${{ needs.weekly.outputs.bars }}")
  step <- job$steps[[2]]
  expect_identical(step$`if`, "always()")
  expect_identical(step$env$IDLE, "${{ needs.weekly.outputs.spot_idle_failed }}")
})

test_that("the idle-pair step is green for 0, red for a positive count, and red (could not decide) for empty or non-numeric", {
  step <- .wf()$jobs$`bars-gate`$steps[[2]]
  run <- function(v) {
    f <- withr::local_tempfile()
    writeLines(step$run, f)
    withr::local_envvar(IDLE = v)
    system2("bash", c("-e", f), stdout = FALSE, stderr = FALSE)
  }
  expect_equal(run("0"), 0L)
  expect_equal(run("2"), 1L)
  expect_equal(run("12"), 1L)
  expect_equal(run(""), 1L)
  expect_equal(run("abc"), 1L)
  expect_equal(run("-1"), 1L)
  expect_equal(run("1.5"), 1L)
  msg <- grep("::error::", strsplit(step$run, "\n")[[1]], value = TRUE)
  expect_length(msg, 2L)
  expect_true(any(grepl("could not decide", msg, fixed = TRUE)))
  expect_true(any(grepl("idle spot pair(s) failed and were left out", msg, fixed = TRUE)))
})

test_that("the fetch step's R script writes its count with the helper the workflow reads (names agree)", {
  src <- paste(readLines(here::here("scripts", "fetch_hyperliquid.R"), warn = FALSE), collapse = "\n")
  expect_match(src, "spot_idle_failed=%d", fixed = TRUE)
  expect_match(src, "hl_write_idle_output(res, Sys.getenv(\"GITHUB_OUTPUT\", \"\"))", fixed = TRUE)
})

# ── The quality results file in the weekly job (Refs #1099) ───────────────────────────────────

# Runs the report step's shell the way Actions does, with a fake Rscript that records its
# arguments. `full` = an hl_stage_full folder exists (a week the gate withheld the bars).
.run_report_step <- function(full) {
  d <- withr::local_tempdir(.local_envir = parent.frame())
  dir.create(file.path(d, "bin"))
  if (full) dir.create(file.path(d, "hl_stage_full", "hyperliquid"), recursive = TRUE)
  fake <- file.path(d, "bin", "Rscript")
  writeLines(c("#!/bin/sh", "echo \"$*\" >> args"), fake)
  Sys.chmod(fake, "755")
  writeLines(.step("weekly", "hl_quality_gate.R report")$run, file.path(d, "step.sh"))
  withr::local_envvar(PATH = paste(file.path(d, "bin"), Sys.getenv("PATH"), sep = ":"))
  status <- withr::with_dir(d, suppressWarnings(system2("bash", c("-e", "step.sh"), stdout = FALSE, stderr = FALSE)))
  list(status = status, args = readLines(file.path(d, "args")))
}

test_that("the report step reads the kept copy and says 'withheld' in a withheld week, else 'published'", {
  pub <- .run_report_step(FALSE)
  expect_equal(pub$status, 0L)
  expect_match(pub$args, "--bars=published", fixed = TRUE)
  expect_match(pub$args, "--dir=hf_stage/hyperliquid", fixed = TRUE)
  held <- .run_report_step(TRUE)
  expect_match(held$args, "--bars=withheld", fixed = TRUE)
  expect_match(held$args, "--dir=hl_stage_full/hyperliquid", fixed = TRUE)
})

test_that("the results file is written under the stage; the work folder and the gate rows are not", {
  args <- .run_report_step(FALSE)$args
  val <- function(name) sub(paste0("^.*--", name, "="), "", strsplit(args, " ", fixed = TRUE)[[1]][grepl(paste0("^--", name, "="), strsplit(args, " ", fixed = TRUE)[[1]])])
  expect_match(val("out"), "^hf_stage/hyperliquid/quality_results[.]parquet$")
  expect_false(grepl("^hf_stage", val("tmp-dir")))
  expect_false(grepl("^hf_stage", val("gate-rows")))
  gate <- .step("weekly", "hl_quality_gate.R gate")$run
  expect_match(gate, "--rows-out=hl_work/hl_gate_rows.rds", fixed = TRUE)
  expect_match(gate, "mkdir -p hl_work", fixed = TRUE)
  expect_false(grepl("hf_stage", sub(".*--rows-out=([^ ]+).*", "\\1", gate)))
  art <- Filter(function(s) grepl("upload-artifact", s$uses %||% ""), .wf()$jobs$weekly$steps)[[1]]
  expect_false(grepl("hl_work", art$with$path, fixed = TRUE))
})

test_that("the weekly job installs no duckplyr: the results file is written and read with arrow", {
  expect_false(grepl("duckplyr", .step("weekly", "install.packages")$run, fixed = TRUE))
})
