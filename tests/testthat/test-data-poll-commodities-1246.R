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
  sel <- .dp()$jobs$plan$steps[[1]]$run
  expect_match(sel, "jq -R . | jq -sc .", fixed = TRUE)
  json_array <- function(x) {
    paste0("[", paste0("\"", strsplit(trimws(x), " +")[[1]], "\"", collapse = ","), "]")
  }
  expect_true(grepl("\"commodities\"", json_array("ecb guardian commodities cboe_vol"), fixed = TRUE))
  expect_false(grepl("\"commodities\"", json_array("ecb guardian"), fixed = TRUE))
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
