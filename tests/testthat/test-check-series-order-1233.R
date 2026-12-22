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

test_that("an allow-listed failure is counted and does not fail the gate", {
  st <- make_store(c(
    'targets::tar_target(swapped, data.frame(date = as.Date("2024-01-01") + c(1, 0, 2)))',
    'targets::tar_target(ok, data.frame(date = as.Date("2024-01-01") + 0:2))'
  ))
  allow <- withr::local_tempfile(fileext = ".tsv")
  writeLines(c("target\tpath\treason",
               "swapped\tswapped\tdeliberately reverse-chronological input"), allow)
  r <- run_gate(st, allow)
  expect_identical(r$status, 0L)
  expect_match(r$text, "COUNTS: PASS=1 FAIL=0 INDETERMINATE=0 N/A=0 ALLOW-LISTED=1")
  expect_match(r$text, "ALLOW-LIST ROWS: 1")
  expect_match(r$text, "\\[ALLOW-LISTED\\] target=swapped")

  # The same store without the allow-list row fails: the allow-list is what
  # turned it green, not the check being blind.
  expect_identical(run_gate(st)$status, 1L)
})

test_that("an allow row without a reason is a usage error (exit 2)", {
  st <- make_store(c(
    'targets::tar_target(ok, data.frame(date = as.Date("2024-01-01") + 0:2))'
  ))
  allow <- withr::local_tempfile(fileext = ".tsv")
  writeLines(c("target\tpath\treason", "ok\tok\t"), allow)
  r <- run_gate(st, allow)
  expect_identical(r$status, 2L)
  expect_match(r$text, "without a reason")
})

test_that("an allow row that matches nothing is printed as unused", {
  st <- make_store(c(
    'targets::tar_target(ok, data.frame(date = as.Date("2024-01-01") + 0:2))'
  ))
  allow <- withr::local_tempfile(fileext = ".tsv")
  writeLines(c("target\tpath\treason", "gone\tgone\tstale row"), allow)
  r <- run_gate(st, allow)
  expect_identical(r$status, 0L)
  expect_match(r$text, "\\[UNUSED-ALLOW\\] target=gone")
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
  expect_identical(names(al), c("target", "path", "reason"))
  expect_true(all(nzchar(trimws(al$reason))))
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
  expect_match(txt, "RESULT: PASS")

  # Default store: no arguments at all.
  txt2 <- paste(run_from_elsewhere(character()), collapse = "\n")
  expect_false(grepl(elsewhere, txt2, fixed = TRUE))
  expect_match(txt2, file.path(repo, "docs", "_targets"), fixed = TRUE)
})
