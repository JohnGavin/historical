testthat::local_edition(3)

# The drain workflow runs the 7-day coverage check AFTER publication. A coverage FAIL (exit 1, a
# day below 99% of slots full) is REPORTED (a warning and the step summary) but does not turn the
# job red (owner decision 2026-12-19, #1113). A check that could not decide (exit 3, exit 2, no
# exit code, or one or more undecided days) stays red: an unreadable check is not a pass. The
# Verdict step's script is EXECUTED here under bash with each combination of codes, so the
# table below is the behaviour, not a reading of the text.

wf <- readLines(here::here(".github", "workflows", "hl-ctx-drain.yml"), warn = FALSE)
.at <- function(pattern) grep(pattern, wf)[1]

# The `run: |` script of the step named `name`, dedented.
.step_run <- function(lines, name) {
  start <- grep(paste0("- name: ", name), lines, fixed = TRUE)[1]
  run <- start + which(grepl("^\\s+run: \\|\\s*$", lines[(start + 1L):length(lines)]))[1L]
  indent <- nchar(sub("^(\\s*).*$", "\\1", lines[run])) + 2L
  body <- character()
  for (l in lines[(run + 1L):length(lines)]) {
    if (nzchar(trimws(l)) && nchar(sub("^(\\s*).*$", "\\1", l)) < indent) break
    body <- c(body, substr(l, indent + 1L, nchar(l)))
  }
  body
}

# Run a Verdict script with exactly these variables set (others unset); returns its exit status.
.verdict_exit <- function(script, drain = "0", upload = "0", gap = "0", coverage = NULL, undecided = NULL) {
  f <- withr::local_tempfile(fileext = ".sh")
  writeLines(script, f)
  vars <- c(DRAIN = drain, UPLOAD = upload, GAP = gap, COVERAGE = coverage, UNDECIDED = undecided)
  out <- suppressWarnings(system2("env", c("-i", paste0(names(vars), "=", vars), Sys.which("bash"), f),
                                  stdout = TRUE, stderr = TRUE))
  status <- attr(out, "status")
  if (is.null(status)) 0L else as.integer(status)
}

# The table: (drain, upload, gap, coverage, undecided) -> expected exit of the Verdict step.
.table <- list(
  list(c("0", "0", "0", "1", "0"), 0L),        # coverage FAIL, nothing undecided: reported, not red
  list(c("0", "0", "0", "3", "0"), 3L),        # coverage could not decide: red
  list(c("0", "0", "0", NA, NA), 3L),          # coverage step left no code: red
  list(c("0", "0", "0", "2", "0"), 3L),        # coverage usage error: red
  list(c("0", "0", "0", "1", "1"), 3L),        # FAIL hiding an undecided day: red
  list(c("0", "0", "0", "1", NA), 3L),         # FAIL, the undecided line missing: red
  list(c("1", "0", "0", "1", "0"), 1L),        # drain FAIL stays FAIL
  list(c("0", "0", "3", "1", "0"), 3L),        # gap report undecided stays red
  list(c("0", "0", "0", "0", "0"), 0L),        # all clear
  list(c("0", "0", "0", "0", NA), 3L)          # PASS but the undecided line missing: red
)
.run_table <- function(script) {
  vapply(.table, function(row) {
    v <- row[[1]]
    .verdict_exit(script, v[1], v[2], v[3], if (is.na(v[4])) NULL else v[4], if (is.na(v[5])) NULL else v[5])
  }, integer(1))
}
.expected <- vapply(.table, function(row) row[[2]], integer(1))

test_that("the coverage step runs after the publish step and before the verdict", {
  expect_false(is.na(.at("check_hl_ctx_coverage\\.R")))
  expect_lt(.at("name: Publish the staged days"), .at("name: Coverage check"))
  expect_lt(.at("name: Coverage check"), .at("name: Verdict"))
})

test_that("the coverage step records its code and the undecided count, keeps the table in the log, and exits 0", {
  block <- .step_run(wf, "Coverage check")
  expect_true(any(grepl("check_hl_ctx_coverage\\.R --days=7", block)))
  expect_true(any(grepl("\\| tee ", block)))
  expect_true(any(grepl("PIPESTATUS\\[0\\]", block)))
  expect_true(any(grepl('echo "code=\\$code" >> "\\$GITHUB_OUTPUT"', block)))
  expect_true(any(grepl('echo "undecided=.*>> "\\$GITHUB_OUTPUT"', block)))
  expect_true(any(grepl("COVERAGE_UNDECIDED_DAYS=", block)))
  expect_true(any(grepl("GITHUB_STEP_SUMMARY", block)))
  expect_true(any(grepl("^::warning::|echo \"::warning::", block)))
  expect_true(any(grepl("^exit 0$", block)))
  expect_true(any(grepl("steps\\.coverage", wf)))
})

test_that("the verdict reads the coverage code and the undecided count", {
  expect_true(any(grepl("COVERAGE: \\$\\{\\{ steps\\.coverage\\.outputs\\.code \\}\\}", wf)))
  expect_true(any(grepl("UNDECIDED: \\$\\{\\{ steps\\.coverage\\.outputs\\.undecided \\}\\}", wf)))
})

test_that("executed: the Verdict step's exit for each combination of codes", {
  skip_if(Sys.which("bash") == "", "no bash")
  verdict <- .step_run(wf, "Verdict")
  expect_gt(length(verdict), 5L)
  expect_equal(.run_table(verdict), .expected)
})

# Falsification kept in the suite: the Verdict script as it was before #1113 was relaxed (coverage
# feeds the worst-code loop directly). The same table must be RED against it, on the FAIL row.
.old_verdict <- c(
  'echo "drain=${DRAIN:-unknown} upload=${UPLOAD:-unknown} gap=${GAP:-unknown} coverage=${COVERAGE:-unknown}"',
  "worst=0",
  'for c in "${DRAIN:-3}" "${UPLOAD:-3}" "${GAP:-3}" "${COVERAGE:-3}"; do',
  '  if [ "$c" = "1" ]; then worst=1; fi',
  '  if [ "$c" != "0" ] && [ "$c" != "1" ] && [ "$worst" -eq 0 ]; then worst=3; fi',
  "done",
  'if [ "$worst" -ne 0 ]; then',
  '  echo "::error::did not pass"',
  "fi",
  'exit "$worst"'
)

test_that("the table can go red: against the old Verdict script the coverage-FAIL row fails", {
  skip_if(Sys.which("bash") == "", "no bash")
  got <- .run_table(.old_verdict)
  expect_equal(got[1], 1L)               # (0,0,0,1,u=0) was red before
  expect_false(identical(got, .expected))
})
