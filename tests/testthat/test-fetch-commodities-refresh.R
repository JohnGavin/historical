testthat::local_edition(3)

# scripts/fetch_commodities.R (#1246): the merge-and-write path, with the fetched
# frames injected (no network), and scripts/check_commodities_refresh.R.

source(here::here("scripts", "fetch_commodities.R"))
source(here::here("scripts", "check_commodities_refresh.R"))

.fcr_mk <- function(id, n, start = 100, source = "yahoo", from = "2026-01-01") {
  data.frame(date = seq(as.Date(from), by = "day", length.out = n), value = start + seq_len(n),
             series_id = id, source = source, stringsAsFactors = FALSE)
}

# A scratch folder laid out like the repo, with a test tolerance (not the real one).
.fcr_setup <- function(tol, stored = NULL, env = parent.frame()) {
  root <- withr::local_tempdir(.local_envir = env)
  dir.create(file.path(root, "data", "raw"), recursive = TRUE)
  p <- fc_paths(root)
  writeLines(c("dataset\trel_tolerance\treason", sprintf("commodities\t%s\ttest value", tol)),
             p$tolerance)
  if (!is.null(stored)) arrow::write_parquet(stored, p$stored)
  p
}
.fcr_read <- function(path) {
  d <- as.data.frame(arrow::read_parquet(path))
  d <- d[order(d$source, d$series_id, d$date, method = "radix"), ]
  rownames(d) <- NULL
  d
}
# Runs expr with its console output and messages silenced; returns its value.
.fcr_quiet <- function(expr) suppressMessages(withr::with_output_sink(nullfile(), expr))

test_that("a first run writes every series; an identical refetch reads back the same rows", {
  fresh <- rbind(.fcr_mk("GC=F", 20), .fcr_mk("POILBREUSDM", 5, 70, "fred_imf"))
  p <- .fcr_setup(0.01)
  st <- .fcr_quiet(fc_main(fetch_fn = function() fresh, paths = p, accept = character(), run_id = "7"))
  expect_identical(st, 0L)
  first <- .fcr_read(p$stored)
  expect_identical(nrow(first), 25L)
  rep1 <- utils::read.csv(p$report, colClasses = "character")
  expect_setequal(rep1$rule, "new")
  expect_identical(unique(rep1$run_id), "7")
  expect_identical(unique(rep1$rel_tolerance), "0.01")

  st <- .fcr_quiet(fc_main(fetch_fn = function() fresh, paths = p, accept = character(), run_id = "8"))
  expect_identical(st, 0L)
  expect_identical(.fcr_read(p$stored), first)
  expect_setequal(utils::read.csv(p$report, colClasses = "character")$rule, "C")
})

test_that("the tolerance is read from its file: changing the file changes the verdict", {
  stored <- .fcr_mk("GC=F", 20)
  fresh <- stored
  # every other value moves by 5e-3 (not a constant ratio, so not a re-basing)
  fresh$value <- fresh$value * (1 + 5e-3 * (seq_len(nrow(fresh)) %% 2))
  loose <- .fcr_setup(1e-2, stored)
  tight <- .fcr_setup(1e-3, stored)
  .fcr_quiet(fc_main(function() fresh, paths = loose, accept = character()))
  .fcr_quiet(fc_main(function() fresh, paths = tight, accept = character()))
  expect_identical(utils::read.csv(loose$report)$verdict, "PASS")
  expect_identical(utils::read.csv(tight$report)$verdict, "FAIL")
  expect_identical(.fcr_read(tight$stored), .fcr_read(loose$stored))   # both kept stored
})

test_that("a stored series with no reply is held as INDETERMINATE; the rest is written and the run exits 0 (rule A)", {
  stored <- rbind(.fcr_mk("GC=F", 20), .fcr_mk("SI=F", 20, 20))
  p <- .fcr_setup(0.01, stored)
  writeLines("old report", p$report)
  fresh <- rbind(stored[stored$series_id == "GC=F", ], .fcr_mk("GC=F", 1, 500, from = "2026-02-01"))
  st <- .fcr_quiet(fc_main(function() fresh, paths = p, accept = character(), run_id = "11"))
  expect_identical(st, 0L)
  out <- .fcr_read(p$stored)
  expect_identical(out$value[out$series_id == "SI=F"], stored$value[stored$series_id == "SI=F"])
  expect_identical(sum(out$series_id == "GC=F"), 21L)          # the other series merged
  rep <- utils::read.csv(p$report, colClasses = "character", na.strings = "")
  expect_identical(unique(rep$run_id), "11")
  expect_identical(rep$verdict[rep$series_id == "SI=F"], "INDETERMINATE")
  expect_identical(rep$rule[rep$series_id == "SI=F"], "A")
  expect_identical(rep$verdict[rep$series_id == "GC=F"], "PASS")
  # the red signal: the check script reads that report as INDETERMINATE (exit 3)
  expect_identical(ccr_main(c(paste0("--report=", p$report), "--run-id=11"), out = function(...) NULL), 3L)
})

test_that("nothing fetched, or an error, exits 3 and writes nothing", {
  stored <- .fcr_mk("GC=F", 20)
  p <- .fcr_setup(0.01, stored)
  before <- tools::md5sum(p$stored)
  st <- .fcr_quiet(fc_main(function() stored[0, ], paths = p, accept = character()))
  expect_identical(st, 3L)
  st <- .fcr_quiet(fc_main(function() cli::cli_abort("vendor down"), paths = p, accept = character()))
  expect_identical(st, 3L)
  expect_identical(tools::md5sum(p$stored), before)
  expect_false(file.exists(p$report))
})

test_that("an error mid-write leaves the old file and the old report, and no temporary file", {
  stored <- .fcr_mk("GC=F", 20)
  p <- .fcr_setup(0.01, stored)
  writeLines("old report", p$report)
  before <- tools::md5sum(c(p$stored, p$report))
  failing <- function(x, sink, ...) {
    writeLines("partial", sink)
    cli::cli_abort("disk full")
  }
  st <- .fcr_quiet(fc_main(function() rbind(stored, .fcr_mk("GC=F", 1, 500, from = "2026-02-01")),
                           paths = p, accept = character(), write_parquet = failing))
  expect_identical(st, 3L)
  expect_identical(tools::md5sum(c(p$stored, p$report)), before)
  expect_identical(sort(list.files(dirname(p$stored), all.files = TRUE, no.. = TRUE)),
                   sort(basename(c(p$stored, p$report))))
})

test_that("the accept input replaces one held series only", {
  stored <- rbind(.fcr_mk("GC=F", 20), .fcr_mk("SI=F", 20, 20))
  fresh <- stored
  fresh$value[fresh$series_id == "GC=F"][3] <- 999
  fresh$value[fresh$series_id == "SI=F"][3] <- 999
  p <- .fcr_setup(0.01, stored)
  .fcr_quiet(fc_main(function() fresh, paths = p, accept = fc_parse_accept("GC=F")))
  out <- .fcr_read(p$stored)
  expect_identical(out$value[out$series_id == "GC=F"][3], 999)
  expect_identical(out$value[out$series_id == "SI=F"], stored$value[stored$series_id == "SI=F"])
  rep <- utils::read.csv(p$report, colClasses = "character", na.strings = "")
  expect_identical(rep$label[rep$series_id == "GC=F"], "accepted")
  expect_identical(rep$verdict[rep$series_id == "SI=F"], "FAIL")
})

test_that("ACCEPT_REVISION is split on commas and spaces", {
  expect_identical(fc_parse_accept("GC=F, SI=F  CL=F,"), c("GC=F", "SI=F", "CL=F"))
  expect_identical(fc_parse_accept(""), character())
})

test_that("the check script: 0 all PASS (a re-basing noted), 1 held, 3 missing or another run, 2 usage", {
  stored <- rbind(.fcr_mk("GC=F", 20), .fcr_mk("PDBC", 20, 10))
  fresh <- stored
  fresh$value[fresh$series_id == "PDBC"] <- fresh$value[fresh$series_id == "PDBC"] * 0.75
  p <- .fcr_setup(0.01, stored)
  .fcr_quiet(fc_main(function() fresh, paths = p, accept = character(), run_id = "99"))
  lines <- character()
  out <- function(...) lines <<- c(lines, paste0(...))
  expect_identical(ccr_main(c(paste0("--report=", p$report), "--run-id=99"), out = out), 0L)
  expect_true(any(grepl("^::notice::PDBC was re-based", lines)))
  expect_identical(ccr_main(c(paste0("--report=", p$report), "--run-id=100"), out = out), 3L)
  expect_identical(ccr_main(c(paste0("--report=", p$report), paste0("--tolerance=", p$tolerance)),
                            out = out), 0L)
  expect_identical(ccr_main(paste0("--report=", tempfile()), out = out), 3L)
  expect_identical(ccr_main("--bogus=1", out = out), 2L)

  fresh2 <- fresh
  fresh2$value[fresh2$series_id == "GC=F"][2] <- 1
  .fcr_quiet(fc_main(function() fresh2, paths = p, accept = character(), run_id = "100"))
  lines <- character()
  expect_identical(ccr_main(c(paste0("--report=", p$report), "--run-id=100"), out = out), 1L)
  expect_true(any(grepl("^::error::FAIL: 1 series held \\(GC=F\\)", lines)))
})

.ccr_report <- function(rows) {
  d <- data.frame(run_started_at = "2026-12-24T00:00:00Z", run_id = "7", dataset = "commodities",
                  rel_tolerance = "0.01", stringsAsFactors = FALSE)
  d <- d[rep(1L, nrow(rows)), , drop = FALSE]
  d <- cbind(d, rows)
  for (nm in setdiff(FM_REPORT_COLS, names(d))) d[[nm]] <- NA_character_
  path <- tempfile(fileext = ".csv")
  utils::write.csv(d[FM_REPORT_COLS], path, row.names = FALSE, na = "")
  path
}

test_that("the FAIL hint is per series: accept_revision only for a revised hold", {
  p <- .ccr_report(data.frame(
    series_id = c("REV", "COL", "BAD"), source = "yahoo",
    rule = c("E", "B", "invalid"), verdict = "FAIL",
    label = c("revised", "collapse", "invalid value"), accept = "FALSE",
    stringsAsFactors = FALSE))
  lines <- character()
  out <- function(...) lines <<- c(lines, paste0(...))
  expect_identical(ccr_main(paste0("--report=", p), out = out), 1L)
  msg <- grep("^::error::FAIL", lines, value = TRUE)
  expect_match(msg, "REV: held as revised.*accept_revision=<series id>")
  expect_match(msg, "COL \\(collapse\\), BAD \\(invalid value\\): this hold cannot be accepted")
  expect_false(grepl("COL[^.]*accept_revision", msg))
  expect_equal(lengths(regmatches(msg, gregexpr("accept_revision", msg))), 1L)
})

test_that("the re-based notice states how many stored dates the reply lacked", {
  for (n in c(0L, 3L)) {
    p <- .ccr_report(data.frame(
      series_id = "PDBC", source = "yahoo", rule = "D", verdict = "PASS", label = "re-based",
      accept = "FALSE", ratio = "0.75", break_date = "2026-01-02",
      rows_not_returned = as.character(n), stringsAsFactors = FALSE))
    lines <- character()
    out <- function(...) lines <<- c(lines, paste0(...))
    expect_identical(ccr_main(paste0("--report=", p), out = out), 0L)
    note <- grep("^::notice::", lines, value = TRUE)
    expect_match(note, "replaced from the vendor's reply", fixed = FALSE)
    expect_match(note, sprintf("%d stored date\\(s\\) the reply lacks were kept", n))
    expect_false(grepl("replaced whole", note))
  }
})
