testthat::local_edition(3)
source(here::here("scripts", "kalshi_events.R"))

# scripts/kalshi_events.R (#1215): the weekly refresh of the published kalshi_events.parquet.
# Synthetic rows only, no network: the event list and the row builder are fakes.

.ke_row <- function(event, series = "KXCPI", day = "2026-01-10", s = 0.2, usable = TRUE) {
  data.frame(
    series = series, type = c(KXFED = "fed", KXCPI = "cpi", KXU3 = "unemployment", KXGDP = "gdp")[[series]],
    event_ticker = event,
    release_time = as.POSIXct(paste(day, "13:30:00"), tz = "UTC"), release_date = as.Date(day),
    mean = 0.3, s = s, s_5_95 = NA_real_, usable = usable, settled_value = 0.3,
    snapshot_time = as.POSIXct(paste(day, "13:30:00"), tz = "UTC") - 3600,
    n_markets = 7L, stringsAsFactors = FALSE)
}
.ke_rows <- function(...) do.call(rbind, list(...))
.ke_put <- function(df, name = "pub.parquet", dir = withr::local_tempdir(.local_envir = parent.frame())) {
  path <- file.path(dir, name)
  arrow::write_parquet(df, path)
  path
}

# A fake API: `listed` is a named list series -> event tickers; `fail` events always abort.
.ke_fake <- function(listed, fail = character(), day = "2026-02-01") {
  env <- new.env()
  env$built <- character()
  events_fn <- function(series) {
    tk <- listed[[series]] %||% character()
    tibble::tibble(series = rep(series, length(tk)), event_ticker = tk)
  }
  build_fn <- function(series, event_ticker) {
    env$built <- c(env$built, event_ticker)
    if (event_ticker %in% fail) stop("boom ", event_ticker)
    .ke_row(event_ticker, series = series, day = day, s = nchar(event_ticker) / 10)
  }
  list(events_fn = events_fn, build_fn = build_fn, env = env)
}

test_that("merge is append-only: a published event is never replaced", {
  pub <- .ke_rows(.ke_row("CPI-1", s = 0.5), .ke_row("CPI-2", day = "2026-02-10"))
  new <- .ke_rows(.ke_row("CPI-2", day = "2026-02-10", s = 9), .ke_row("CPI-3", day = "2026-03-10"))
  m <- ke_merge(pub, new)
  expect_equal(m$n_new, 1L)
  expect_equal(m$table$event_ticker, c("CPI-1", "CPI-2", "CPI-3"))
  expect_equal(m$table$s[m$table$event_ticker == "CPI-2"], 0.2)    # the published value stays
  expect_equal(ke_merge(pub, pub)$n_new, 0L)
})

test_that("merge casts new rows to the published types and aborts on a column mismatch", {
  pub <- .ke_rows(.ke_row("CPI-1"))
  pub$n_markets <- as.numeric(pub$n_markets)
  m <- ke_merge(pub, .ke_row("CPI-2", day = "2026-02-10"))
  expect_type(m$table$n_markets, "double")
  bad <- .ke_row("CPI-3")
  bad$extra <- 1
  expect_error(ke_merge(pub, bad), class = "ke_bad_table")
})

test_that("guard passes growth and refuses lost events, fewer rows, changed values", {
  old <- .ke_rows(.ke_row("CPI-1"), .ke_row("FED-1", series = "KXFED", day = "2026-01-28"))
  grown <- .ke_rows(old, .ke_row("CPI-2", day = "2026-02-10"))
  expect_equal(ke_guard(old, grown)$status, 0L)

  expect_equal(ke_guard(old, old[1, ])$status, 1L)
  expect_match(ke_guard(old, old[1, ])$why, "1 event\\(s\\) lost: FED-1")
  # same row count but an event swapped: one is lost
  swapped <- .ke_rows(old[1, ], .ke_row("CPI-9", day = "2026-02-10"))
  expect_match(ke_guard(old, swapped)$why, "FED-1")
  # a new event arrives and nothing is lost
  shifted <- .ke_rows(old[old$series == "KXFED", ], .ke_row("FED-1b", series = "KXFED", day = "2026-03-18"),
                      .ke_row("CPI-1", day = "2026-01-10"))
  expect_equal(ke_guard(old, shifted)$status, 0L)
  moved <- grown
  moved$s[moved$event_ticker == "CPI-1"] <- 0.9
  expect_equal(ke_guard(old, moved)$status, 1L)
  expect_match(ke_guard(old, moved)$why, "1 published row\\(s\\) changed in s")
  flipped <- grown
  flipped$usable[1] <- FALSE
  expect_match(ke_guard(old, flipped)$why, "changed in usable")
  dup <- .ke_rows(grown, grown[3, ])
  expect_match(ke_guard(old, dup)$why, "duplicate event")
  # NA equals NA, and NA against a value is a change
  na_old <- old; na_old$s_5_95[1] <- NA
  expect_equal(ke_guard(na_old, grown)$status, 0L)
  expect_equal(ke_guard(.ke_row("CPI-1")[0, ], grown)$status, 3L)     # nothing to compare: INDETERMINATE
})

test_that("guard_files adds the columns-and-types check and reports unreadable files as 3", {
  old <- .ke_put(.ke_rows(.ke_row("CPI-1")))
  grown <- .ke_put(.ke_rows(.ke_row("CPI-1"), .ke_row("CPI-2", day = "2026-02-10")), "new.parquet")
  expect_equal(ke_guard_files(old, grown)$status, 0L)
  retyped <- .ke_rows(.ke_row("CPI-1"), .ke_row("CPI-2", day = "2026-02-10"))
  retyped$n_markets <- as.numeric(retyped$n_markets)
  r <- ke_guard_files(old, .ke_put(retyped, "retyped.parquet"))
  expect_equal(r$status, 1L)
  expect_match(r$why, "columns or types changed")
  expect_equal(ke_guard_files(file.path(tempdir(), "nope.parquet"), grown)$status, 3L)
  not_ours <- .ke_put(data.frame(a = 1), "other.parquet")
  expect_equal(ke_guard_files(not_ours, grown)$status, 3L)
})

test_that("a first run builds every listed event and writes the file", {
  api <- .ke_fake(list(KXFED = c("KXFED-26JAN", "FED-25DEC"), KXCPI = "KXCPI-26JAN", KXU3 = character(), KXGDP = "GDP-24OCT30"))
  out <- file.path(withr::local_tempdir(), "out.parquet")
  r <- ke_run("none", out, api$events_fn, api$build_fn, sleep_fn = function(s) NULL, progress = FALSE)
  expect_equal(r$status, 0L)
  expect_equal(r$n_new, 4L)
  expect_true(r$wrote)
  expect_equal(as.integer(r$n_listed), c(2L, 1L, 0L, 1L))
  expect_equal(nrow(arrow::read_parquet(out)), 4L)
})

test_that("a weekly run fetches only events that are not published yet", {
  pub <- .ke_put(.ke_rows(.ke_row("KXCPI-26JAN"), .ke_row("KXCPI-26FEB", day = "2026-03-10")))
  api <- .ke_fake(list(KXFED = character(), KXCPI = c("KXCPI-26JAN", "KXCPI-26FEB", "KXCPI-26MAR"),
                       KXU3 = character(), KXGDP = character()), day = "2026-04-10")
  out <- file.path(withr::local_tempdir(), "out.parquet")
  r <- ke_run(pub, out, api$events_fn, api$build_fn, sleep_fn = function(s) NULL, progress = FALSE)
  expect_equal(api$env$built, "KXCPI-26MAR")
  expect_equal(r$n_new, 1L)
  expect_equal(nrow(arrow::read_parquet(out)), 3L)
  expect_equal(ke_guard_files(pub, out)$status, 0L)
})

test_that("nothing new writes no file and says so", {
  pub <- .ke_put(.ke_rows(.ke_row("KXCPI-26JAN")))
  api <- .ke_fake(list(KXFED = character(), KXCPI = "KXCPI-26JAN", KXU3 = character(), KXGDP = character()))
  out <- file.path(withr::local_tempdir(), "out.parquet")
  r <- ke_run(pub, out, api$events_fn, api$build_fn, progress = FALSE)
  expect_equal(r$status, 0L)
  expect_false(r$wrote)
  expect_false(file.exists(out))
  expect_match(r$why, "nothing new")
  expect_length(api$env$built, 0L)
})

test_that("an event that fails is retried, then skipped and named, and the others are still written", {
  api <- .ke_fake(list(KXFED = character(), KXCPI = c("KXCPI-26JAN", "KXCPI-26FEB"), KXU3 = character(), KXGDP = character()),
                  fail = "KXCPI-26FEB")
  out <- file.path(withr::local_tempdir(), "out.parquet")
  slept <- numeric()
  r <- ke_run("none", out, api$events_fn, api$build_fn, sleep_fn = function(s) slept <<- c(slept, s), progress = FALSE)
  expect_equal(r$status, 3L)
  expect_equal(r$failed, "KXCPI-26FEB")
  expect_match(r$why, "SKIPPED 1 event\\(s\\): KXCPI-26FEB")
  expect_equal(sum(api$env$built == "KXCPI-26FEB"), KE_MAX_ATTEMPTS)
  expect_equal(slept, c(10, 20))                       # backs off between tries, not after the last
  expect_true(r$wrote)
  expect_equal(arrow::read_parquet(out)$event_ticker, "KXCPI-26JAN")
})

test_that("when nothing can be built the run is INDETERMINATE and writes nothing", {
  api <- .ke_fake(list(KXFED = character(), KXCPI = "KXCPI-26JAN", KXU3 = character(), KXGDP = character()), fail = "KXCPI-26JAN")
  out <- file.path(withr::local_tempdir(), "out.parquet")
  r <- ke_run("none", out, api$events_fn, api$build_fn, sleep_fn = function(s) NULL, progress = FALSE)
  expect_equal(r$status, 3L)
  expect_false(file.exists(out))
  expect_match(r$why, "no event could be built")
})

test_that("an unknown ticker in the event list stops the run before anything is written", {
  events_fn <- function(series) {
    if (series == "KXU3") cli::cli_abort(c("x" = "event_ticker {.val U4-26JAN} is outside the allowed prefixes"), class = "hd_kalshi_bad_ticker")
    tibble::tibble(series = series, event_ticker = paste0(series, "-26JAN"))
  }
  out <- file.path(withr::local_tempdir(), "out.parquet")
  built <- character()
  r <- ke_run("none", out, events_fn, function(series, event_ticker) { built <<- c(built, event_ticker); .ke_row(event_ticker) },
              progress = FALSE)
  expect_equal(r$status, 3L)
  expect_match(r$why, "nothing written")
  expect_length(built, 0L)
  expect_false(file.exists(out))
})

test_that("--max-events caps one run and the next run continues where it stopped", {
  listed <- list(KXFED = character(), KXCPI = paste0("KXCPI-", 1:5), KXU3 = character(), KXGDP = character())
  api <- .ke_fake(listed)
  d <- withr::local_tempdir()
  r1 <- ke_run("none", file.path(d, "a.parquet"), api$events_fn, api$build_fn, max_events = 2, progress = FALSE)
  expect_equal(r1$n_new, 2L)
  r2 <- ke_run(file.path(d, "a.parquet"), file.path(d, "b.parquet"), api$events_fn, api$build_fn, max_events = 10, progress = FALSE)
  expect_equal(r2$n_new, 3L)
  expect_equal(nrow(arrow::read_parquet(file.path(d, "b.parquet"))), 5L)
})

test_that("an unreadable published file is INDETERMINATE", {
  api <- .ke_fake(list(KXFED = character(), KXCPI = "KXCPI-1", KXU3 = character(), KXGDP = character()))
  r <- ke_run(file.path(tempdir(), "missing.parquet"), file.path(tempdir(), "o.parquet"), api$events_fn, api$build_fn, progress = FALSE)
  expect_equal(r$status, 3L)
})

# ── Command line ────────────────────────────────────────────────────

test_that("the command line rejects bad usage with exit 2", {
  quiet <- function(args) suppressMessages(ke_main(args))
  expect_equal(quiet(character()), 2L)
  expect_equal(quiet("bogus"), 2L)
  expect_equal(quiet(c("guard", "--old=a")), 2L)                       # missing --new
  expect_equal(quiet(c("guard", "--old=a", "--new=b", "--extra=1")), 2L)
  expect_equal(quiet(c("fetch", "--published=none", "--out=x", "--max-events=0")), 2L)
  expect_equal(quiet(c("download", "--out=x", "--allow-missing=yes")), 2L)
})

test_that("main runs fetch and guard end to end on fakes, and exits 3 when an event was skipped", {
  api <- .ke_fake(list(KXFED = character(), KXCPI = c("KXCPI-1", "KXCPI-2"), KXU3 = character(), KXGDP = character()), fail = "KXCPI-2")
  d <- withr::local_tempdir()
  expect_equal(suppressMessages(ke_main(c("fetch", "--published=none", paste0("--out=", d, "/a.parquet")),
                                        api$events_fn, api$build_fn, sleep_fn = function(s) NULL)), 3L)
  pub <- file.path(d, "a.parquet")
  expect_true(file.exists(pub))
  api2 <- .ke_fake(list(KXFED = character(), KXCPI = c("KXCPI-1", "KXCPI-2"), KXU3 = character(), KXGDP = character()), day = "2026-05-01")
  expect_equal(suppressMessages(ke_main(c("fetch", paste0("--published=", pub), paste0("--out=", d, "/b.parquet")),
                                        api2$events_fn, api2$build_fn)), 0L)
  expect_equal(suppressMessages(ke_main(c("guard", paste0("--old=", pub), paste0("--new=", d, "/b.parquet")))), 0L)
  # the guard in the other direction (new has lost an event) fails
  expect_equal(suppressMessages(ke_main(c("guard", paste0("--old=", d, "/b.parquet"), paste0("--new=", pub)))), 1L)
})

test_that("run without --upload prints that nothing left the machine and never calls the uploader", {
  api <- .ke_fake(list(KXFED = character(), KXCPI = "KXCPI-1", KXU3 = character(), KXGDP = character()))
  d <- withr::local_tempdir()
  out <- capture.output(code <- suppressMessages(
    ke_main(c("run", "--published=none", paste0("--out=", d, "/a.parquet")), api$events_fn, api$build_fn,
            report_fn = function(df) invisible(NULL), upload_fn = function(path) stop("uploader called"))))
  expect_equal(code, 0L)
  expect_match(paste(out, collapse = "\n"), "upload skipped")
})

test_that("run with --upload calls the uploader only after a clean fetch", {
  listed <- list(KXFED = character(), KXCPI = c("KXCPI-1", "KXCPI-2"), KXU3 = character(), KXGDP = character())
  d <- withr::local_tempdir()
  called <- 0L
  up <- function(path) { called <<- called + 1L; 0L }
  rep <- function(df) invisible(NULL)
  ok <- .ke_fake(listed)
  capture.output(code <- suppressMessages(
    ke_main(c("run", "--published=none", paste0("--out=", d, "/a.parquet"), "--upload"),
            ok$events_fn, ok$build_fn, report_fn = rep, upload_fn = up)))
  expect_equal(code, 0L)
  expect_equal(called, 1L)
  # a skipped event: the file is written but nothing is uploaded
  bad <- .ke_fake(listed, fail = "KXCPI-2")
  capture.output(code2 <- suppressMessages(
    ke_main(c("run", "--published=none", paste0("--out=", d, "/b.parquet"), "--upload"),
            bad$events_fn, bad$build_fn, sleep_fn = function(s) NULL, report_fn = rep, upload_fn = up)))
  expect_equal(code2, 3L)
  expect_equal(called, 1L)
  # an upload that fails is FAIL
  capture.output(code3 <- suppressMessages(
    ke_main(c("run", "--published=none", paste0("--out=", d, "/c.parquet"), "--upload"),
            ok$events_fn, ok$build_fn, report_fn = rep, upload_fn = function(path) 1L)))
  expect_equal(code3, 1L)
})

test_that("the downloader treats 404 as missing only when asked, and any other failure as 3", {
  skip_if_not_installed("httr2")
  d <- withr::local_tempdir()
  httr2::local_mocked_responses(function(req) httr2::response(status_code = 404L))
  expect_equal(ke_download(file.path(d, "x.parquet"))$status, 3L)                       # a miss is not a first run
  expect_match(ke_download(file.path(d, "x.parquet"))$why, "pass --allow-missing")
  expect_equal(ke_download(file.path(d, "x.parquet"), allow_missing = TRUE)$status, 0L)
  expect_false(file.exists(file.path(d, "x.parquet")))
  httr2::local_mocked_responses(function(req) httr2::response(status_code = 403L))
  expect_equal(ke_download(file.path(d, "x.parquet"), allow_missing = TRUE)$status, 3L) # --allow-missing never covers 403
  expect_match(ke_download(file.path(d, "x.parquet"))$why, "HTTP 403")
})
