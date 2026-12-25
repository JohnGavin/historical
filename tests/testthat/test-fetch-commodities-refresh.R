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
  # held as a revision waiting for its repeat (rule E, first sight)
  expect_identical(utils::read.csv(tight$report)$verdict, "PENDING")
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
  expect_identical(rep$verdict[rep$series_id == "SI=F"], "PENDING")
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
  fresh2$value[fresh2$series_id == "GC=F"][2] <- 0   # invalid value: held (FAIL)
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
  expect_match(msg, "REV: held because the vendor's revision.*accepted automatically.*Override only.*accept_revision=<series id>")
  expect_match(msg, sprintf("at least %d days on", FM_CONFIRM_MIN_DAYS), fixed = TRUE)
  expect_match(msg, "COL \\(collapse\\), BAD \\(invalid value\\): this hold cannot be accepted")
  expect_false(grepl("COL[^.]*accept_revision", msg))
  expect_equal(lengths(regmatches(msg, gregexpr("accept_revision", msg))), 1L)
})

# Row-binds report rows that name different columns (missing ones NA).
rbind_fill <- function(...) {
  l <- list(...)
  cols <- unique(unlist(lapply(l, names)))
  do.call(rbind, lapply(l, function(d) {
    for (nm in setdiff(cols, names(d))) d[[nm]] <- NA_character_
    d[cols]
  }))
}

test_that("the check script: PENDING only exits 0 with a warning line; with rule A 3; with a FAIL 1", {
  lines <- character()
  out <- function(...) lines <<- c(lines, paste0(...))
  pend <- data.frame(series_id = "GC=F", source = "yahoo", rule = "E", verdict = "PENDING",
                     label = "revision pending", confirm_from = "2026-09-25",
                     first_revised_date = "2020-05-29", last_revised_date = "2026-09-10",
                     stringsAsFactors = FALSE)
  ok <- data.frame(series_id = "SI=F", source = "yahoo", rule = "C", verdict = "PASS",
                   label = "merged", stringsAsFactors = FALSE)
  expect_identical(ccr_main(paste0("--report=", .ccr_report(rbind_fill(pend, ok))), out = out), 0L)
  warn <- grep("^::warning::", lines, value = TRUE)
  expect_length(warn, 1L)
  expect_match(warn, "^::warning::GC=F \\(yahoo\\) holds a vendor revision.*on or after 2026-09-25")
  expect_false(any(grepl("^::error::", lines)))

  lines <- character()
  noreply <- data.frame(series_id = "SI=F", source = "yahoo", rule = "A", verdict = "INDETERMINATE",
                        label = "no reply", stringsAsFactors = FALSE)
  expect_identical(ccr_main(paste0("--report=", .ccr_report(rbind_fill(pend, noreply))), out = out), 3L)
  expect_true(any(grepl("^::error::INDETERMINATE: 1 series undecided: SI=F \\(no reply\\)", lines)))
  expect_length(grep("^::warning::GC=F", lines), 1L)

  lines <- character()
  held <- data.frame(series_id = "CC=F", source = "yahoo", rule = "B", verdict = "FAIL",
                     label = "collapse", stringsAsFactors = FALSE)
  expect_identical(ccr_main(paste0("--report=", .ccr_report(rbind_fill(pend, held))), out = out), 1L)
  expect_true(any(grepl("^::error::FAIL: 1 series held \\(CC=F\\)", lines)))
})

# ── the weekly fetch with pending revisions (fm_confirm) ───────────

.fcr_day <- function(d) as.POSIXct(paste(d, "06:00:00"), tz = "UTC")
.fcr_run <- function(fresh, p, day, run_id = "1", accept = character()) {
  .fcr_quiet(fc_main(function() fresh, paths = p, accept = accept, run_id = run_id,
                     now = .fcr_day(day)))
}
.fcr_ledger <- function(p) utils::read.csv(p$ledger, colClasses = "character", na.strings = "")

test_that("a revision is pending, survives a same-weekend retry, and is auto-accepted by the next week's repeat", {
  stored <- rbind(.fcr_mk("GC=F", 20), .fcr_mk("SI=F", 20, 20))
  p <- .fcr_setup(0.01, stored)
  fresh <- stored
  fresh$value[fresh$series_id == "GC=F"][3] <- 999
  day0 <- as.Date("2026-09-19")

  expect_identical(.fcr_run(fresh, p, day0, "1"), 0L)
  out <- .fcr_read(p$stored)
  expect_identical(out$value[out$series_id == "GC=F"], stored$value[stored$series_id == "GC=F"])
  pend <- as.data.frame(arrow::read_parquet(p$pending))
  expect_identical(names(pend), FM_PENDING_COLS)
  expect_true(all(pend$first_seen == day0))
  expect_false(file.exists(p$ledger))
  rep <- utils::read.csv(p$report, colClasses = "character", na.strings = "")
  expect_identical(rep$verdict[rep$series_id == "GC=F"], "PENDING")
  expect_identical(ccr_main(c(paste0("--report=", p$report), "--run-id=1"), out = function(...) NULL), 0L)

  # a retry cron the same weekend: still pending, nothing accepted
  expect_identical(.fcr_run(fresh, p, day0 + 1L, "2"), 0L)
  expect_identical(as.data.frame(arrow::read_parquet(p$pending)), pend)
  expect_false(file.exists(p$ledger))

  # the next week repeats the revision: accepted, pending file kept with zero rows
  expect_identical(.fcr_run(fresh, p, day0 + 7L, "3"), 0L)
  out <- .fcr_read(p$stored)
  expect_identical(out$value[out$series_id == "GC=F"][3], 999)
  expect_identical(out$value[out$series_id == "SI=F"], stored$value[stored$series_id == "SI=F"])
  pend <- as.data.frame(arrow::read_parquet(p$pending))
  expect_identical(nrow(pend), 0L)
  expect_identical(names(pend), FM_PENDING_COLS)
  led <- .fcr_ledger(p)
  expect_identical(names(led), FM_LEDGER_COLS)
  expect_identical(unlist(led[c("accepted_at", "run_id", "series_id", "how", "first_seen")],
                          use.names = FALSE),
                   c("2026-09-26", "3", "GC=F", "auto", "2026-09-19"))
  rep <- utils::read.csv(p$report, colClasses = "character", na.strings = "")
  expect_identical(c(rep$label[rep$series_id == "GC=F"], rep$accept[rep$series_id == "GC=F"]),
                   c("auto-accepted", "auto"))

  # a second acceptance later (by hand) appends; the first row is left as it was
  first_lines <- readLines(p$ledger)
  fresh2 <- .fcr_read(p$stored)
  fresh2$value[fresh2$series_id == "SI=F"][4] <- 555
  expect_identical(.fcr_run(fresh2, p, day0 + 14L, "4", accept = "SI=F"), 0L)
  now_lines <- readLines(p$ledger)
  expect_identical(now_lines[seq_along(first_lines)], first_lines)
  expect_identical(length(now_lines), length(first_lines) + 1L)
  expect_identical(.fcr_ledger(p)$how, c("auto", "manual"))
})

test_that("an absent pending file is no pending revision, and none is created when nothing is pending", {
  stored <- .fcr_mk("GC=F", 20)
  p <- .fcr_setup(0.01, stored)
  expect_identical(.fcr_run(stored, p, as.Date("2026-09-19")), 0L)
  expect_false(file.exists(p$pending))
  expect_false(file.exists(p$ledger))
})

test_that("a malformed pending file or ledger exits 3 and writes nothing", {
  stored <- .fcr_mk("GC=F", 20)
  fresh <- rbind(stored, .fcr_mk("GC=F", 1, 500, from = "2026-02-01"))
  bad_pending <- list(
    no_first_seen = function(p) arrow::write_parquet(stored, p$pending),
    not_parquet = function(p) writeLines("not a parquet file", p$pending),
    na_first_seen = function(p) arrow::write_parquet(
      data.frame(stored, first_seen = as.Date(NA)), p$pending),
    bad_ledger = function(p) writeLines("a,b\n1,2", p$ledger)
  )
  for (nm in names(bad_pending)) {
    p <- .fcr_setup(0.01, stored)
    bad_pending[[nm]](p)
    before <- tools::md5sum(c(p$stored, if (file.exists(p$pending)) p$pending,
                              if (file.exists(p$ledger)) p$ledger))
    expect_identical(.fcr_run(fresh, p, as.Date("2026-09-19")), 3L, label = nm)
    after <- tools::md5sum(c(p$stored, if (file.exists(p$pending)) p$pending,
                             if (file.exists(p$ledger)) p$ledger))
    expect_identical(after, before, label = nm)
    expect_false(file.exists(p$report), label = nm)
  }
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
