testthat::local_edition(3)

# .github/workflows/data-poll.yml and the targets plan after #1246, read from the
# files themselves. The workflow cannot be run here; these are the facts a wrong edit
# would break.

.dp_path <- function() here::here(".github", "workflows", "data-poll.yml")
.dp_lines <- function() readLines(.dp_path(), warn = FALSE)
.dp <- function() yaml::read_yaml(.dp_path())

test_that("the dispatch form has an accept_revision text input", {
  l <- .dp_lines()
  i <- grep("^      accept_revision:\\s*$", l)
  expect_length(i, 1L)
  block <- l[i:min(i + 5L, length(l))]
  expect_true(any(grepl("type: string", block, fixed = TRUE)))
  expect_true(any(grepl("default: ''", block, fixed = TRUE)))
})

test_that("accept_revision reaches the fetch as an environment variable, never in a command line", {
  steps <- .dp()$jobs$poll$steps
  fetch <- steps[[which(vapply(steps, function(s) identical(s$name, "Run fetch script"), logical(1)))]]
  expect_identical(fetch$env$ACCEPT_REVISION, "${{ github.event.inputs.accept_revision }}")
  runs <- vapply(.dp()$jobs, function(j) paste(unlist(lapply(j$steps, `[[`, "run")), collapse = "\n"), "")
  expect_false(any(grepl("inputs.accept_revision", runs, fixed = TRUE)))
})

test_that("the red-signal job reads this run's report after the poll, whatever the poll's result", {
  j <- .dp()$jobs[["commodities-refresh-verdict"]]
  expect_false(is.null(j))
  expect_identical(unlist(j$needs), c("plan", "poll"))
  expect_identical(j$`if`, "always() && contains(needs.plan.outputs.sources, '\"commodities\"')")
  expect_identical(j$steps[[1]]$with$ref, "${{ github.ref_name }}")
  runs <- vapply(j$steps, function(s) s$run %||% "", "")
  pull <- grep("git pull --ff-only origin ${{ github.ref_name }}", runs, fixed = TRUE)
  check <- grep("scripts/check_commodities_refresh.R", runs, fixed = TRUE)
  expect_length(pull, 1L)
  expect_length(check, 1L)
  expect_lt(pull, check)
  expect_match(runs[check], "--report=data/raw/commodities_refresh.csv", fixed = TRUE)
  expect_match(runs[check], "--run-id=${{ github.run_id }}", fixed = TRUE)
  expect_false(any(grepl("secrets", unlist(j))))
})

test_that("the plan job emits sources as a JSON array of quoted names, the form the job's if tests", {
  bash <- Sys.which("bash")
  jq <- Sys.which("jq")
  if (!nzchar(bash) || !nzchar(jq)) {
    skip("bash or jq is not on the PATH, so the plan step's json_array() cannot be run")
  }
  # the plan step's own shell function, cut from the workflow text: from its
  # `json_array() {` line to the first line that is only `}`
  sel <- strsplit(.dp()$jobs$plan$steps[[1]]$run, "\n", fixed = TRUE)[[1]]
  from <- grep("^\\s*json_array\\(\\)\\s*\\{\\s*$", sel)
  expect_length(from, 1L)
  to <- from + which(grepl("^\\s*\\}\\s*$", sel[-seq_len(from)]))[1]
  expect_false(is.na(to))
  script <- withr::local_tempfile(fileext = ".sh")
  writeLines(c(sel[from:to], 'json_array "$1"'), script)
  run <- function(sources) {
    system2(bash, c(script, shQuote(sources)), stdout = TRUE, stderr = TRUE)
  }
  listed <- run("ecb guardian commodities cboe_vol")
  expect_identical(listed, "[\"ecb\",\"guardian\",\"commodities\",\"cboe_vol\"]")
  expect_true(grepl("\"commodities\"", listed, fixed = TRUE))
  expect_false(grepl("\"commodities\"", run("ecb guardian"), fixed = TRUE))
})

test_that("the poll leg commits the pending revisions and the ledger: both live under data/raw/, which it adds", {
  steps <- .dp()$jobs$poll$steps
  commit <- steps[[which(vapply(steps, function(s) identical(s$name, "Commit if data changed"), logical(1)))]]
  expect_match(commit$run, "git add -f data/raw/", fixed = TRUE)
  local({
    source(here::here("scripts", "fetch_commodities.R"), local = TRUE)
    p <- fc_paths(here::here())
    raw <- normalizePath(here::here("data", "raw"), mustWork = FALSE)
    expect_identical(normalizePath(dirname(c(p$pending, p$ledger)), mustWork = FALSE), rep(raw, 2))
  })
})

test_that("the minimum days stated in docs/DATA_SOURCES.md is FM_CONFIRM_MIN_DAYS", {
  source(here::here("R", "frozen_merge.R"), local = TRUE)
  doc <- paste(readLines(here::here("docs", "DATA_SOURCES.md"), warn = FALSE), collapse = "\n")
  hits <- regmatches(doc, gregexpr("at least [0-9]+ days \\(`FM_CONFIRM_MIN_DAYS`", doc))[[1]]
  expect_length(hits, 1L)
  expect_identical(as.integer(gsub("[^0-9]", "", hits)), FM_CONFIRM_MIN_DAYS)
})

test_that("the commodity file, the tolerance file and the refresh check are targets", {
  source(here::here("R", "plan_commodities_momentum.R"), local = TRUE)
  tl <- plan_commodities_momentum()
  names(tl) <- vapply(tl, function(t) t$settings$name, "")
  expect_identical(tl$commodities_file$settings$format, "file")
  expect_identical(tl$data_tolerance_file$settings$format, "file")
  expect_true("commodities_file" %in% all.names(tl$commodities_raw$command$expr))
  expect_false(any(grepl("commodities.parquet", deparse(tl$commodities_raw$command$expr), fixed = TRUE)))
  qa <- tl$qa_commodities_refresh
  expect_identical(qa$cue$mode, "always")
  expect_true(all(c("data_tolerance_file", "fm_refresh_check", "fm_refresh_check_warn") %in%
                    all.names(qa$command$expr)))
})
