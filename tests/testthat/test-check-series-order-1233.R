testthat::local_edition(3)
source(here::here("scripts", "check_series_order.R"))

# Refs #1233. Regression tests for scripts/check_series_order.R, the date-order
# tripwire over every stored series. Each scenario builds a REAL throwaway
# targets store in a tempdir (never docs/_targets), runs the gate's .cso_main()
# against it, and checks the exit status and the printed lines. The script
# defines its logic as .cso_* functions and only RUNS when it is the Rscript
# entry point, so source()-ing it here does not touch the real store.

# Build a scratch store from target definitions. `targets_code` is a character
# vector of tar_target(...) calls (no trailing comma on the last).
make_store <- function(targets_code, dir = withr::local_tempdir(.local_envir = parent.frame())) {
  script <- file.path(dir, "_targets.R")
  store <- file.path(dir, "_targets")
  writeLines(c(
    'targets::tar_option_set(error = "stop")',
    "list(", paste(targets_code, collapse = ",\n"), ")"
  ), script)
  targets::tar_make(script = script, store = store,
                    callr_function = NULL, reporter = "silent")
  store
}

run_gate <- function(store, allow = NULL) {
  lines <- character()
  status <- NULL
  lines <- utils::capture.output(status <- .cso_main(store, allow))
  list(status = status, out = lines, text = paste(lines, collapse = "\n"))
}

d0 <- as.Date("2024-01-01")

test_that("one sorted series passes", {
  st <- make_store(c(
    'targets::tar_target(s, data.frame(date = as.Date("2024-01-01") + 0:9, x = 1:10))'
  ))
  r <- run_gate(st)
  expect_identical(r$status, 0L)
  expect_match(r$text, "COUNTS: PASS=1 FAIL=0 INDETERMINATE=0 N/A=0 ALLOW-LISTED=0")
  expect_match(r$text, "RESULT: PASS")
})

test_that("one swapped pair fails and names target, path, key and first bad row", {
  st <- make_store(c(
    'targets::tar_target(swapped, {
       d <- data.frame(date = as.Date("2024-01-01") + 0:9, x = 1:10)
       d[c(5, 4), ] <- d[c(4, 5), ]
       d
     })'
  ))
  r <- run_gate(st)
  expect_identical(r$status, 1L)
  expect_match(r$text, "\\[FAIL\\] target=swapped path=swapped key=none")
  expect_match(r$text, "first bad row 5")
  expect_match(r$text, "COUNTS: PASS=0 FAIL=1")
})

test_that("a multi-series panel sorted within each series passes, interleaved or blocked", {
  st <- make_store(c(
    'targets::tar_target(blocked, {
       data.frame(ticker = rep(c("A", "B"), each = 5),
                  date = rep(as.Date("2024-01-01") + 0:4, 2), x = 1)
     })',
    'targets::tar_target(interleaved, {
       d <- data.frame(ticker = rep(c("A", "B"), 5),
                       date = rep(as.Date("2024-01-01") + 0:4, each = 2), x = 1)
       d
     })'
  ))
  r <- run_gate(st)
  expect_identical(r$status, 0L)
  expect_match(r$text, "COUNTS: PASS=2 FAIL=0")
})

test_that("a panel with one group reversed fails and names the key value", {
  st <- make_store(c(
    'targets::tar_target(panel, {
       d <- data.frame(ticker = rep(c("A", "B", "C"), each = 5),
                       date = rep(as.Date("2024-01-01") + 0:4, 3), x = 1)
       d$date[d$ticker == "B"] <- rev(d$date[d$ticker == "B"])
       d
     })'
  ))
  r <- run_gate(st)
  expect_identical(r$status, 1L)
  expect_match(r$text, "\\[FAIL\\] target=panel path=panel key=ticker")
  expect_match(r$text, "ticker = B")
  expect_match(r$text, "1 of 3 groups going backwards")
})

test_that("a two-column key is inferred when one column is not enough", {
  st <- make_store(c(
    'targets::tar_target(two_key, {
       g <- expand.grid(strategy = c("s1", "s2"), sizing = c("full", "half"),
                        stringsAsFactors = FALSE)
       d <- do.call(rbind, lapply(seq_len(nrow(g)), function(i)
         data.frame(g[i, ], date = as.Date("2024-01-01") + 0:3, row.names = NULL)))
       d
     })'
  ))
  r <- run_gate(st)
  expect_identical(r$status, 0L)
  expect_match(r$text, "COUNTS: PASS=1")
})

test_that("a failure one list level down is reported with its element path", {
  st <- make_store(c(
    'targets::tar_target(res, list(
       good = data.frame(date = as.Date("2024-01-01") + 0:3),
       bad  = data.frame(date = as.Date("2024-01-01") + c(0, 2, 1, 3)),
       note = "text"))'
  ))
  r <- run_gate(st)
  expect_identical(r$status, 1L)
  expect_match(r$text, "\\[FAIL\\] target=res path=res\\$bad")
  expect_match(r$text, "COUNTS: PASS=1 FAIL=1")
})

H <- "target\tpath\tindex\tkey\treason"

test_that("an allow-listed failure is counted and does not fail the gate", {
  st <- make_store(c(
    'targets::tar_target(swapped, data.frame(date = as.Date("2024-01-01") + c(1, 0, 2)))',
    'targets::tar_target(ok, data.frame(date = as.Date("2024-01-01") + 0:2))'
  ))
  allow <- withr::local_tempfile(fileext = ".tsv")
  writeLines(c(H,
               "swapped\tswapped\t\t\ttest-input: deliberately reverse-chronological input"), allow)
  r <- run_gate(st, allow)
  expect_identical(r$status, 0L)
  expect_match(r$text, "COUNTS: PASS=1 FAIL=0 INDETERMINATE=0 N/A=0 ALLOW-LISTED=1")
  expect_match(r$text, "ALLOW-LIST ROWS: 1")
  expect_match(r$text, "ALLOW-LISTED BY REASON: test-input=1")

  # The same store without the allow-list row fails: the allow-list is what
  # turned it green, not the check being blind.
  expect_identical(run_gate(st)$status, 1L)
})

test_that("an allow row without a reason is a usage error (exit 2)", {
  st <- make_store(c(
    'targets::tar_target(ok, data.frame(date = as.Date("2024-01-01") + 0:2))'
  ))
  allow <- withr::local_tempfile(fileext = ".tsv")
  writeLines(c(H, "ok\tok\t\t\t"), allow)
  r <- run_gate(st, allow)
  expect_identical(r$status, 2L)
  expect_match(r$text, "without a reason")
})

test_that("an allow row with an index names its column and the table is CHECKED", {
  code <- c(
    'targets::tar_target(two, data.frame(
       as_of_date = as.Date("2024-01-01") + 0:5,
       exec_date = as.Date("2024-02-01") + 0:5, x = 1))',
    'targets::tar_target(two_swapped, {
       d <- data.frame(as_of_date = as.Date("2024-01-01") + 0:5,
                       exec_date = as.Date("2024-02-01") + 0:5, x = 1)
       d[c(3, 2), ] <- d[c(2, 3), ]
       d
     })')
  st <- make_store(code)
  # Without rows both tables are undecidable (several date columns, none `date`).
  expect_identical(run_gate(st)$status, 3L)
  allow <- withr::local_tempfile(fileext = ".tsv")
  writeLines(c(H,
    "two\ttwo\tas_of_date\t\tseries: advances on as_of_date",
    "two_swapped\ttwo_swapped\tas_of_date\t\tseries: advances on as_of_date"), allow)
  r <- run_gate(st, allow)
  expect_identical(r$status, 1L)
  expect_match(r$text, "\\[FAIL\\] target=two_swapped")
  expect_match(r$text, "COUNTS: PASS=1 FAIL=1 INDETERMINATE=0 N/A=0 ALLOW-LISTED=0")
  expect_match(r$text, "CHECKED VIA ALLOW-LIST INDEX: 2")
  # An index row is not an exemption: the swapped table cannot be hidden by it.
  expect_false(grepl("ALLOW-LISTED BY REASON", r$text, fixed = TRUE))
})

test_that("an allow row with an index and key checks a panel", {
  st <- make_store(c(
    'targets::tar_target(panel, {
       d <- data.frame(g = rep(c("A", "B"), each = 3),
                       n = rep(c(1, 1), each = 3),
                       d1 = rep(as.Date("2024-01-01") + 0:2, 2),
                       d2 = rep(as.Date("2025-01-01") + 0:2, 2))
       d$d1[4:6] <- rev(d$d1[4:6])
       d
     })'
  ))
  allow <- withr::local_tempfile(fileext = ".tsv")
  writeLines(c(H, "panel\tpanel\td1\tg,n\tpanel: key g and n"), allow)
  r <- run_gate(st, allow)
  expect_identical(r$status, 1L)
  expect_match(r$text, "\\[FAIL\\] target=panel path=panel key=g\\+n")
})

test_that("an allow row with an empty index exempts a table whose dates cannot be decided", {
  st <- make_store(c(
    'targets::tar_target(win, data.frame(window_start = as.Date("2024-01-01") + c(5, 0),
                                         window_end = as.Date("2024-03-01") + c(0, 5)))'
  ))
  expect_identical(run_gate(st)$status, 3L)
  allow <- withr::local_tempfile(fileext = ".tsv")
  writeLines(c(H, "win\twin\t\t\twindow-metrics: window summary, not a series"), allow)
  r <- run_gate(st, allow)
  expect_identical(r$status, 0L)
  expect_match(r$text, "COUNTS: PASS=0 FAIL=0 INDETERMINATE=0 N/A=0 ALLOW-LISTED=1")
  expect_match(r$text, "ALLOW-LISTED BY REASON: window-metrics=1")
})

test_that("a stale allow row (target not in the store) is INDETERMINATE and names the row", {
  st <- make_store(c(
    'targets::tar_target(ok, data.frame(date = as.Date("2024-01-01") + 0:2))'
  ))
  for (row in c("gone\tgone\t\t\tstale: exempt row",
                "gone\tgone\tdate\t\tstale: index row")) {
    allow <- withr::local_tempfile(fileext = ".tsv")
    writeLines(c(H, row), allow)
    r <- run_gate(st, allow)
    expect_identical(r$status, 3L)
    expect_match(r$text, "\\[INDETERMINATE\\] target=gone path=gone")
    expect_match(r$text, "stale row")
  }
})

test_that("an index row whose index or key column is missing is INDETERMINATE", {
  st <- make_store(c(
    'targets::tar_target(t, data.frame(a = as.Date("2024-01-01") + 0:2,
                                       b = as.Date("2024-02-01") + 0:2, g = "x"))'
  ))
  allow <- withr::local_tempfile(fileext = ".tsv")
  writeLines(c(H, "t\tt\tnope\t\tseries: wrong column"), allow)
  r <- run_gate(st, allow)
  expect_identical(r$status, 3L)
  expect_match(r$text, "index column 'nope' is not in the table")

  writeLines(c(H, "t\tt\ta\tmissing_key\tseries: wrong key"), allow)
  r <- run_gate(st, allow)
  expect_identical(r$status, 3L)
  expect_match(r$text, "key column\\(s\\) not in the table: missing_key")

  # The same row with real columns passes: the INDETERMINATE came from the row.
  writeLines(c(H, "t\tt\ta\tg\tseries: right columns"), allow)
  expect_identical(run_gate(st, allow)$status, 0L)
})

test_that("an allow row that matches a unit that passes is printed as unused", {
  st <- make_store(c(
    'targets::tar_target(ok, data.frame(date = as.Date("2024-01-01") + 0:2))'
  ))
  allow <- withr::local_tempfile(fileext = ".tsv")
  writeLines(c(H, "ok\tok\t\t\tnot-needed: exempt row for a table that passes"), allow)
  r <- run_gate(st, allow)
  expect_identical(r$status, 0L)
  expect_match(r$text, "\\[UNUSED-ALLOW\\] target=ok")
})

test_that("an unclassifiable panel is INDETERMINATE (exit 3), not a pass", {
  # Repeated dates and only numeric columns: nothing can name a series.
  st <- make_store(c(
    'targets::tar_target(nokey, data.frame(date = rep(as.Date("2024-01-01") + 0:2, each = 2),
                                           v = c(1, 2, 3, 4, 5, 6)))'
  ))
  r <- run_gate(st)
  expect_identical(r$status, 3L)
  expect_match(r$text, "\\[INDETERMINATE\\] target=nokey")
})

test_that("a key that is unique per row is refused instead of passing vacuously", {
  st <- make_store(c(
    'targets::tar_target(rowid, data.frame(id = letters[1:6],
                                           date = as.Date("2024-01-01") + c(1, 0, 3, 2, 5, 4)))',
    'targets::tar_target(dup, data.frame(id = letters[1:6],
                                         date = as.Date("2024-01-01") + c(1, 1, 0, 0, 2, 2)))'
  ))
  r <- run_gate(st)
  # `rowid` has unique dates -> one series -> FAIL on the real order.
  # `dup` has repeated dates and a per-row-unique id -> no usable key.
  expect_identical(r$status, 1L)
  expect_match(r$text, "\\[FAIL\\] target=rowid")
  expect_match(r$text, "\\[INDETERMINATE\\] target=dup")
})

test_that("file-format targets and non-tables are N/A and counted", {
  f <- withr::local_tempfile(fileext = ".txt")
  writeLines("x", f)
  st <- make_store(c(
    sprintf('targets::tar_target(a_file, "%s", format = "file")', f),
    'targets::tar_target(a_number, 42)',
    'targets::tar_target(a_null, NULL)',
    'targets::tar_target(no_date, data.frame(x = 1:3))',
    'targets::tar_target(ok, data.frame(date = as.Date("2024-01-01") + 0:2))'
  ))
  r <- run_gate(st)
  expect_identical(r$status, 0L)
  expect_match(r$text, "COUNTS: PASS=1 FAIL=0 INDETERMINATE=0 N/A=4 ALLOW-LISTED=0")
})

test_that("an unreadable stored object is INDETERMINATE", {
  st <- make_store(c(
    'targets::tar_target(ok, data.frame(date = as.Date("2024-01-01") + 0:2))',
    'targets::tar_target(lost, data.frame(date = as.Date("2024-01-01") + 0:2))'
  ))
  file.remove(file.path(st, "objects", "lost"))
  r <- run_gate(st)
  expect_identical(r$status, 3L)
  expect_match(r$text, "\\[INDETERMINATE\\] target=lost")
})

test_that("an exempt allow row never excuses an unreadable or corrupt object (exit 3)", {
  st <- make_store(c(
    'targets::tar_target(win, data.frame(window_start = as.Date("2024-01-01") + c(5, 0),
                                         window_end = as.Date("2024-03-01") + c(0, 5)))',
    'targets::tar_target(ok, data.frame(date = as.Date("2024-01-01") + 0:2))'
  ))
  allow <- withr::local_tempfile(fileext = ".tsv")
  writeLines(c(H, "win\twin\t\t\twindow-metrics: window summary, not a series"), allow)
  # Control: the readable exempt table is ALLOW-LISTED and the gate passes.
  expect_identical(run_gate(st, allow)$status, 0L)
  # Missing object file.
  file.remove(file.path(st, "objects", "win"))
  r <- run_gate(st, allow)
  expect_identical(r$status, 3L)
  expect_match(r$text, "\\[INDETERMINATE\\] target=win path=win .*object unreadable")
  # Corrupt object file.
  writeLines("not an rds file", file.path(st, "objects", "win"))
  r <- run_gate(st, allow)
  expect_identical(r$status, 3L)
  expect_match(r$text, "\\[INDETERMINATE\\] target=win")
  expect_match(r$text, "ALLOW-LISTED=0")
  expect_match(r$text, "\\[UNUSED-ALLOW\\] target=win")
})

test_that("an allow-list key that yields one row per group is INDETERMINATE and names the row", {
  st <- make_store(c(
    'targets::tar_target(t, data.frame(id = letters[1:6],
                                       date = as.Date("2024-01-01") + c(1, 0, 3, 2, 5, 4)))'
  ))
  allow <- withr::local_tempfile(fileext = ".tsv")
  writeLines(c(H, "t\tt\tdate\tid\tseries: per-row key"), allow)
  r <- run_gate(st, allow)
  expect_identical(r$status, 3L)
  expect_match(r$text, "allow-list row t / t: key 'id' yields one row per group")
  # A real grouping key on a scrambled table still FAILs (the key is not refused).
  st2 <- make_store(c(
    'targets::tar_target(p, data.frame(g = rep(c("a", "b"), each = 3),
                                       date = as.Date("2024-01-01") + c(2, 1, 0, 0, 1, 2)))'
  ))
  writeLines(c(H, "p\tp\tdate\tg\tseries: panel"), allow)
  expect_identical(run_gate(st2, allow)$status, 1L)
})

# scripts/build.sh cannot run here (nix, a real store, main checkout only), so
# its status logic is exercised by extracting the blocks and running them in
# bash with stub status variables. Refs #1233.
build_lines <- readLines(here::here("scripts", "build.sh"))
run_build_block <- function(first, last, vars) {
  i <- which(grepl(first, build_lines))[[1L]]
  j <- if (is.null(last)) length(build_lines) else
    i + which(grepl(last, build_lines[-seq_len(i)]))[[1L]]
  f <- withr::local_tempfile(fileext = ".sh", .local_envir = parent.frame())
  writeLines(c("nix() { echo STUB-NIX-RAN; return 0; }", "RENDER=false",
               "RENDER_RAN=false", "RENDER_STATUS=0", "PKGSTALE_EXAMINED=5",
               sprintf("%s=%s", names(vars), unlist(vars)),
               build_lines[i:j]), f)
  out <- suppressWarnings(system2("bash", f, stdout = TRUE, stderr = TRUE))
  list(status = attr(out, "status") %||% 0L, text = paste(out, collapse = "\n"))
}
clean <- list(TAR_MAKE_STATUS = 0, CHECK_STATUS = 0, CROSSCHECK_STATUS = 0,
              PKGSTALE_STATUS = 0, SERIESORDER_STATUS = 0, SNAPSHOT_STATUS = 0,
              DASHBOARD_STATUS = 0, REPO_ROOT = "/nonexistent")
with_vars <- function(...) utils::modifyList(clean, list(...))

test_that("build.sh: a series-order FAIL exits 1 and never prints PASS", {
  r <- run_build_block("^echo \"=== scripts/build.sh: summary ===\"", NULL,
                       with_vars(SERIESORDER_STATUS = 1))
  expect_identical(r$status, 1L)
  expect_match(r$text, "scripts/build.sh: FAIL")
  expect_false(grepl("scripts/build.sh: PASS", r$text, fixed = TRUE))
  # Control: all-clean statuses reach PASS (exit 0).
  ok <- run_build_block("^echo \"=== scripts/build.sh: summary ===\"", NULL, clean)
  expect_identical(ok$status, 0L)
  expect_match(ok$text, "scripts/build.sh: PASS")
})

test_that("build.sh: undecided gate exits 2 only on an otherwise clean build", {
  first <- "^echo \"=== scripts/build.sh: summary ===\""
  r <- run_build_block(first, NULL, with_vars(SERIESORDER_STATUS = 3))
  expect_identical(r$status, 2L)
  expect_match(r$text, "BUILD DID NOT RUN")
  for (bad in c("TAR_MAKE_STATUS", "CHECK_STATUS", "CROSSCHECK_STATUS")) {
    v <- with_vars(SERIESORDER_STATUS = 3)
    v[[bad]] <- 1
    r <- run_build_block(first, NULL, v)
    expect_identical(r$status, 1L, info = bad)
    expect_match(r$text, "scripts/build.sh: FAIL", info = bad)
    expect_match(r$text, "could not decide", info = bad)
  }
})

test_that("build.sh: undecided gate does not mask a failed dashboard check", {
  first <- "^echo \"=== scripts/build.sh: summary ===\""
  # Definite dashboard failure + undecided gate: exit 1, both problems named.
  for (so in c(2, 3)) {
    r <- run_build_block(first, NULL, with_vars(SERIESORDER_STATUS = so, DASHBOARD_STATUS = 1))
    expect_identical(r$status, 1L, info = as.character(so))
    expect_match(r$text, "scripts/build.sh: FAIL", info = as.character(so))
    expect_match(r$text, "could not decide", info = as.character(so))
    expect_match(r$text, "Dashboard freshness found a problem", info = as.character(so))
    expect_false(grepl("BUILD DID NOT RUN", r$text, fixed = TRUE), info = as.character(so))
  }
  # Undecided dashboard check + undecided gate: still exit 2.
  r <- run_build_block(first, NULL, with_vars(SERIESORDER_STATUS = 3, DASHBOARD_STATUS = 2))
  expect_identical(r$status, 2L)
  expect_match(r$text, "BUILD DID NOT RUN")
  # Clean dashboard + undecided gate: exit 2.
  r <- run_build_block(first, NULL, with_vars(SERIESORDER_STATUS = 3, DASHBOARD_STATUS = 0))
  expect_identical(r$status, 2L)
})

test_that("build.sh: Step 2.5 snapshot is written only when the series-order gate is clean", {
  first <- "^SNAPSHOT_STATUS=0$"
  ok <- run_build_block(first, "^fi$", clean)
  expect_match(ok$text, "STUB-NIX-RAN")
  for (so in c(1, 2, 3)) {
    r <- run_build_block(first, "^fi$", with_vars(SERIESORDER_STATUS = so))
    expect_false(grepl("STUB-NIX-RAN", r$text, fixed = TRUE), info = so)
    expect_match(r$text, "skipping metadata snapshot write")
    expect_match(r$text, sprintf("series-order status %d", so), info = so)
  }
})

test_that("a store with nothing to examine is INDETERMINATE, not a pass", {
  st <- make_store(c('targets::tar_target(a_number, 42)'))
  r <- run_gate(st)
  expect_identical(r$status, 3L)
  expect_match(r$text, "no table was examined")
})

test_that("a missing store directory is a usage error (exit 2)", {
  r <- run_gate(file.path(withr::local_tempdir(), "no_such_store"))
  expect_identical(r$status, 2L)
})

test_that("FAIL wins over INDETERMINATE", {
  st <- make_store(c(
    'targets::tar_target(swapped, data.frame(date = as.Date("2024-01-01") + c(1, 0, 2)))',
    'targets::tar_target(nokey, data.frame(date = rep(as.Date("2024-01-01") + 0:2, each = 2), v = 1:6))'
  ))
  expect_identical(run_gate(st)$status, 1L)
})

test_that("POSIXct date columns are checked too", {
  st <- make_store(c(
    'targets::tar_target(ts_ok, data.frame(date = as.POSIXct("2024-01-01", tz = "UTC") + 3600 * 0:3))',
    'targets::tar_target(ts_bad, data.frame(date = as.POSIXct("2024-01-01", tz = "UTC") + 3600 * c(0, 2, 1, 3)))'
  ))
  r <- run_gate(st)
  expect_identical(r$status, 1L)
  expect_match(r$text, "\\[FAIL\\] target=ts_bad")
  expect_match(r$text, "PASS=1 FAIL=1")
})

test_that("the checked-in allow-list parses and every row has a reason", {
  al <- .cso_read_allow(here::here("data", "series_order_allow.tsv"))
  expect_identical(names(al), c("target", "path", "index", "key", "reason"))
  expect_true(all(nzchar(trimws(al$reason))))
  expect_true(all(nzchar(al$target)) && all(nzchar(al$path)))
  expect_false(anyDuplicated(paste(al$target, al$path)) > 0L)
})

test_that("the date column may have any name: a swapped POSIXct `ts` column fails", {
  st <- make_store(c(
    'targets::tar_target(ts_ok, data.frame(ts = as.POSIXct("2024-01-01", tz = "UTC") + 3600 * 0:3, x = 1:4))',
    'targets::tar_target(ts_bad, data.frame(ts = as.POSIXct("2024-01-01", tz = "UTC") + 3600 * c(0, 2, 1, 3), x = 1:4))'
  ))
  r <- run_gate(st)
  expect_identical(r$status, 1L)
  expect_match(r$text, "\\[FAIL\\] target=ts_bad")
  expect_match(r$text, "PASS=1 FAIL=1")
})

test_that("several date columns: `date` is the index, else INDETERMINATE, one row N/A", {
  st <- make_store(c(
    # `date` named: used even though date_min is also a date column
    'targets::tar_target(named, data.frame(date = as.Date("2024-01-01") + 0:2,
                                           date_min = as.Date("2023-01-01")))',
    'targets::tar_target(named_bad, data.frame(date = as.Date("2024-01-01") + c(1, 0, 2),
                                               date_min = as.Date("2023-01-01")))',
    # none named `date`, several rows: the gate does not guess
    'targets::tar_target(ambiguous, data.frame(start = as.Date("2024-01-01") + 0:2,
                                               end = as.Date("2024-02-01") + 0:2))',
    # none named `date`, one row: nothing to order
    'targets::tar_target(summary_row, data.frame(date_min = as.Date("2024-01-01"),
                                                 date_max = as.Date("2024-02-01")))'
  ))
  r <- run_gate(st)
  expect_identical(r$status, 1L)
  expect_match(r$text, "\\[FAIL\\] target=named_bad")
  expect_match(r$text, "\\[INDETERMINATE\\] target=ambiguous .*several date columns, none named date")
  expect_match(r$text, "COUNTS: PASS=1 FAIL=1 INDETERMINATE=1 N/A=1")
})

test_that("default store and allow-list resolve from the script, not the working directory", {
  script <- here::here("scripts", "check_series_order.R")
  repo <- normalizePath(here::here(), mustWork = TRUE)
  elsewhere <- withr::local_tempdir()
  st <- make_store('targets::tar_target(ok, data.frame(date = as.Date("2024-01-01") + 0:2))')
  rscript <- file.path(R.home("bin"), "Rscript")
  run_from_elsewhere <- function(args) {
    withr::with_dir(elsewhere, suppressWarnings(system2(
      rscript, c("--vanilla", shQuote(script), args), stdout = TRUE, stderr = TRUE)))
  }

  # Default allow-list: explicit scratch store, no --allow, cwd with no data/.
  txt <- paste(run_from_elsewhere(shQuote(st)), collapse = "\n")
  expect_match(txt, paste0("allow-list: ", file.path(repo, "data", "series_order_allow.tsv")),
               fixed = TRUE)
  # The default allow-list names tables a scratch store does not hold, so its
  # rows are stale there: INDETERMINATE, which also shows the file was loaded.
  expect_match(txt, "stale row")
  expect_match(txt, "RESULT: INDETERMINATE")

  # Default store: no arguments at all.
  txt2 <- paste(run_from_elsewhere(character()), collapse = "\n")
  expect_false(grepl(elsewhere, txt2, fixed = TRUE))
  expect_match(txt2, file.path(repo, "docs", "_targets"), fixed = TRUE)
})
