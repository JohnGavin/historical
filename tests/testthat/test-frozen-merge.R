testthat::local_edition(3)

# R/frozen_merge.R (#1246): the per-series merge rules A to E, the tolerance reader
# and the refresh check. Synthetic data only; the replay on committed history is in
# test-frozen-merge-replay.R.

source(here::here("R", "frozen_merge.R"))

# A test tolerance, deliberately far from the committed one (data/data_tolerance.tsv
# is the only home of the real value).
TOL <- 1e-3

.fm_mk <- function(id, dates, values, source = "yahoo") {
  data.frame(date = as.Date(dates), value = values, series_id = id, source = source,
             stringsAsFactors = FALSE)
}
.fm_days <- function(n, from = "2026-01-01") seq(as.Date(from), by = "day", length.out = n)
.fm_rows <- function(m, id) {
  d <- m$data[m$data$series_id == id, , drop = FALSE]
  d <- d[order(d$date), , drop = FALSE]
  rownames(d) <- NULL
  d
}
.fm_rep <- function(m, id) m$report[m$report$series_id == id, , drop = FALSE]

test_that("an identical refetch returns the stored rows unchanged (rule C)", {
  s <- .fm_mk("GC=F", .fm_days(10), 100 + 0:9)
  m <- fm_merge(s, s, TOL)
  expect_identical(.fm_rows(m, "GC=F"), s)
  r <- .fm_rep(m, "GC=F")
  expect_identical(c(r$rule, r$verdict), c("C", "PASS"))
  expect_identical(c(r$rows_added, r$rows_revised, r$rows_not_returned), c(0L, 0L, 0L))
})

test_that("noise inside the tolerance keeps the stored values; the latest date is replaced; new dates append", {
  d <- .fm_days(10)
  s <- .fm_mk("GC=F", d, 100 + 0:9)
  f <- .fm_mk("GC=F", c(as.Date("2025-12-31"), d, as.Date("2026-01-11")),
              c(99, (100 + 0:8) * (1 + TOL / 2), 500, 110))
  m <- fm_merge(s, f, TOL)
  out <- .fm_rows(m, "GC=F")
  expect_identical(out$value[out$date %in% d[1:9]], s$value[1:9])       # stored kept
  expect_identical(out$value[out$date == d[10]], 500)                   # latest replaced
  expect_true(all(as.Date(c("2025-12-31", "2026-01-11")) %in% out$date)) # back-fill + new
  r <- .fm_rep(m, "GC=F")
  expect_identical(c(r$rule, r$verdict, r$label), c("C", "PASS", "merged"))
  expect_identical(c(r$rows_added, r$rows_revised, r$rows_within_tol), c(2L, 0L, 9L))
})

test_that("a stored date the vendor no longer returns is kept and counted", {
  d <- .fm_days(10)
  s <- .fm_mk("GC=F", d, 100 + 0:9)
  f <- s[-3, ]
  m <- fm_merge(s, f, TOL)
  expect_true(d[3] %in% .fm_rows(m, "GC=F")$date)
  r <- .fm_rep(m, "GC=F")
  expect_identical(c(r$rule, r$verdict), c("C", "PASS"))
  expect_identical(r$rows_not_returned, 1L)
})

test_that("a prefix re-basing replaces the series whole and reports the ratio and break (rule D)", {
  d <- .fm_days(10)
  s <- .fm_mk("PDBC", d, 10 + 0:9)
  v <- s$value
  v[1:5] <- v[1:5] * 0.75
  f <- .fm_mk("PDBC", c(d, as.Date("2026-01-11")), c(v, 20))
  m <- fm_merge(s, f, TOL)
  expect_identical(.fm_rows(m, "PDBC"), f)
  r <- .fm_rep(m, "PDBC")
  expect_identical(c(r$rule, r$verdict, r$label), c("D", "PASS", "re-based"))
  expect_equal(r$ratio, 0.75)
  expect_identical(r$break_date, format(d[6]))
  expect_identical(r$rows_added, 1L)
})

test_that("a break after the last shared date (every shared date re-based) is still rule D", {
  d <- .fm_days(10)
  s <- .fm_mk("PDBC", d, 10 + 0:9)
  f <- .fm_mk("PDBC", d, s$value * 0.75)
  m <- fm_merge(s, f, TOL)
  r <- .fm_rep(m, "PDBC")
  expect_identical(r$rule, "D")
  expect_true(is.na(r$break_date))
  expect_identical(.fm_rows(m, "PDBC"), f)
})

test_that("any other revision holds the series: nothing appended or replaced (rule E)", {
  d <- .fm_days(10)
  s <- .fm_mk("GC=F", d, 100 + 0:9)
  v <- s$value
  v[2] <- v[2] * 1.1
  v[10] <- 999
  f <- .fm_mk("GC=F", c(d, as.Date("2026-01-11")), c(v, 120))
  m <- fm_merge(s, f, TOL)
  expect_identical(.fm_rows(m, "GC=F"), s)
  r <- .fm_rep(m, "GC=F")
  expect_identical(c(r$rule, r$verdict, r$label), c("E", "FAIL", "revised"))
  expect_identical(c(r$rows_revised, r$rows_added), c(1L, 0L))
  expect_identical(c(r$first_revised_date, r$last_revised_date), rep(format(d[2]), 2))
  expect_equal(r$max_rel_change, 0.1)
})

test_that("two different ratios are not a re-basing (rule E)", {
  d <- .fm_days(10)
  s <- .fm_mk("GC=F", d, 100 + 0:9)
  v <- s$value
  v[1:3] <- v[1:3] * 0.75
  v[4:5] <- v[4:5] * 0.80
  m <- fm_merge(s, .fm_mk("GC=F", d, v), TOL)
  expect_identical(.fm_rep(m, "GC=F")$rule, "E")
})

test_that("a reply with fewer than half the stored rows is held (rule B)", {
  d <- .fm_days(10)
  s <- .fm_mk("CC=F", d, 100 + 0:9)
  f <- .fm_mk("CC=F", d[9:10], c(108, 109))
  m <- fm_merge(s, f, TOL)
  expect_identical(.fm_rows(m, "CC=F"), s)
  r <- .fm_rep(m, "CC=F")
  expect_identical(c(r$rule, r$verdict, r$label), c("B", "FAIL", "collapse"))
})

test_that("a stored series with no reply is held as INDETERMINATE; the others merge (rule A)", {
  d <- .fm_days(10)
  s <- rbind(.fm_mk("GC=F", d, 100 + 0:9), .fm_mk("SI=F", d, 20 + 0:9))
  f <- rbind(s[s$series_id == "GC=F", ], .fm_mk("GC=F", "2026-01-11", 110))
  m <- fm_merge(s, f, TOL)
  r <- .fm_rep(m, "SI=F")
  expect_identical(c(r$rule, r$verdict, r$label), c("A", "INDETERMINATE", "no reply"))
  expect_equal(.fm_rows(m, "SI=F"), .fm_rows(list(data = s), "SI=F"))   # held
  expect_identical(r$rows_written, 10L)
  expect_identical(.fm_rows(m, "GC=F"), .fm_rows(list(data = f), "GC=F"))   # merged
  expect_identical(.fm_rep(m, "GC=F")$rule, "C")
})

test_that("a re-based reply that omits the earliest stored dates keeps them on the reply's basis (rule D)", {
  d <- .fm_days(12)
  s <- .fm_mk("PDBC", d, 10 * cumprod(c(1, 1 + 0.01 * sin(seq_len(11)))))
  k <- 0.75
  v <- s$value
  v[1:7] <- v[1:7] * k                       # re-based before the break (date 8)
  f <- .fm_mk("PDBC", d[-(1:3)], v[-(1:3)])  # the reply has lost the three earliest dates
  m <- fm_merge(s, f, TOL)
  r <- .fm_rep(m, "PDBC")
  expect_identical(c(r$rule, r$verdict), c("D", "PASS"))
  expect_identical(r$break_date, format(d[8]))
  expect_identical(r$rows_not_returned, 3L)
  out <- .fm_rows(m, "PDBC")
  expect_identical(out$date, d)                                   # nothing deleted
  expect_equal(out$value[1:3], s$value[1:3] * r$ratio)            # kept, rescaled
  expect_identical(out$value[4:12], f$value)                      # replaced from the reply
  # every day-on-day ratio, across the kept and replaced dates, is the stored one,
  # except at the break itself (where the vendor's adjustment lands)
  same <- setdiff(2:12, 8)
  expect_equal(out$value[same] / out$value[same - 1L], s$value[same] / s$value[same - 1L],
               tolerance = TOL)

  # every shared date re-based (no break): every kept date is rescaled
  f2 <- .fm_mk("PDBC", d[-(1:3)], s$value[-(1:3)] * k)
  m2 <- fm_merge(s, f2, TOL)
  expect_identical(.fm_rep(m2, "PDBC")$rule, "D")
  out2 <- .fm_rows(m2, "PDBC")
  expect_identical(out2$date, d)
  expect_equal(out2$value[2:12] / out2$value[1:11], s$value[2:12] / s$value[1:11], tolerance = TOL)

  # a stored date not returned on or after the break is kept as stored
  f3 <- f[f$date != d[10], ]
  m3 <- fm_merge(s, f3, TOL)
  out3 <- .fm_rows(m3, "PDBC")
  expect_identical(out3$value[out3$date == d[10]], s$value[10])
})

test_that("rule D needs a positive ratio on enough re-based dates; otherwise rule E", {
  d <- .fm_days(10)
  s <- .fm_mk("PDBC", d, 10 + 0:9)
  one <- s
  one$value[1] <- one$value[1] * 0.75        # only the earliest date revised
  m <- fm_merge(s, one, TOL)
  expect_identical(.fm_rep(m, "PDBC")$rule, "E")
  expect_identical(.fm_rows(m, "PDBC"), s)
  expect_identical(FM_REBASE_MIN_DATES, 2L)
  flip <- s
  flip$value[1:5] <- -flip$value[1:5]        # a sign-flipped prefix: ratio -1
  expect_identical(.fm_rep(fm_merge(s, flip, TOL), "PDBC")$rule, "E")
  two <- s
  two$value[1:2] <- two$value[1:2] * 0.75    # the minimum: two re-based dates
  expect_identical(.fm_rep(fm_merge(s, two, TOL), "PDBC")$rule, "D")
})

test_that("a reply with a new 0, NaN or infinite value holds only that series; later merges go on", {
  d <- .fm_days(10)
  s <- rbind(.fm_mk("GC=F", d, 100 + 0:9), .fm_mk("SI=F", d, 20 + 0:9))
  for (bad in c(0, NaN, Inf)) {
    f <- rbind(s, .fm_mk(c("GC=F", "SI=F"), "2026-01-11", c(bad, 30)))
    m <- fm_merge(s, f, TOL)
    r <- .fm_rep(m, "GC=F")
    expect_identical(c(r$rule, r$verdict, r$label), c("invalid", "FAIL", "invalid value"))
    expect_equal(.fm_rows(m, "GC=F"), .fm_rows(list(data = s), "GC=F"))   # nothing written
    expect_identical(.fm_rep(m, "SI=F")$rule, "C")
    expect_identical(nrow(.fm_rows(m, "SI=F")), 11L)
    # two more weekly merges with the same bad reply: no abort, SI=F keeps refreshing
    f2 <- rbind(f, .fm_mk(c("GC=F", "SI=F"), "2026-01-12", c(111, 31)))
    m2 <- fm_merge(m$data, f2, TOL)
    f3 <- rbind(f2, .fm_mk(c("GC=F", "SI=F"), "2026-01-13", c(112, 32)))
    m3 <- fm_merge(m2$data, f3, TOL)
    expect_identical(.fm_rep(m3, "GC=F")$verdict, "FAIL")
    expect_identical(nrow(.fm_rows(m3, "SI=F")), 13L)
    expect_false(any(m3$data$value == 0 | !is.finite(m3$data$value)))
  }
  # a series new to the table with an invalid value is not added
  n <- fm_merge(s, rbind(s, .fm_mk("HG=F", d[1:2], c(4, 0))), TOL)
  expect_identical(.fm_rep(n, "HG=F")$rule, "invalid")
  expect_false("HG=F" %in% n$data$series_id)
  # a missing value (NA) is still malformed input
  na <- s
  na$value[1] <- NA_real_
  expect_error(fm_merge(s, na, TOL), class = "fm_bad_input")
})

test_that("a series new to the stored table is added whole", {
  d <- .fm_days(10)
  s <- .fm_mk("GC=F", d, 100 + 0:9)
  f <- rbind(s, .fm_mk("POILBREUSDM", d, 70 + 0:9, source = "fred_imf"))
  m <- fm_merge(s, f, TOL)
  expect_identical(nrow(.fm_rows(m, "POILBREUSDM")), 10L)
  expect_identical(.fm_rep(m, "POILBREUSDM")$rule, "new")
  # a stored series with one row whose reply has full history is rule C (its history
  # returns as new dates), which is how cocoa futures are restored after a collapse
  one <- s[10, ]
  m2 <- fm_merge(one, s, TOL)
  expect_identical(.fm_rep(m2, "GC=F")$rule, "C")
  expect_identical(nrow(m2$data), 10L)
})

test_that("an accepted revision replaces that series only; a collapse cannot be accepted", {
  d <- .fm_days(10)
  s <- rbind(.fm_mk("GC=F", d, 100 + 0:9), .fm_mk("SI=F", d, 20 + 0:9),
             .fm_mk("CC=F", d, 30 + 0:9), .fm_mk("HG=F", d, 4 + 0:9))
  f <- s
  f$value[f$series_id == "GC=F"][2] <- 150
  f$value[f$series_id == "SI=F"][2] <- 50
  f <- f[!(f$series_id == "CC=F" & f$date < d[8]), ]
  m <- fm_merge(s, f, TOL, accept = c("GC=F", "CC=F", "HG=F", "ZZ=F"))
  expect_identical(.fm_rows(m, "GC=F"), .fm_rows(list(data = f), "GC=F"))
  expect_identical(.fm_rows(m, "SI=F"), .fm_rows(list(data = s), "SI=F"))
  expect_identical(.fm_rows(m, "CC=F"), .fm_rows(list(data = s), "CC=F"))
  expect_identical(unlist(.fm_rep(m, "GC=F")[c("rule", "verdict", "label", "accept")],
                          use.names = FALSE),
                   c("E", "PASS", "accepted", "applied"))
  expect_identical(.fm_rep(m, "SI=F")$verdict, "FAIL")
  expect_true(is.na(.fm_rep(m, "SI=F")$accept))
  expect_identical(.fm_rep(m, "CC=F")$accept, "refused")
  expect_identical(.fm_rep(m, "HG=F")$accept, "not needed")
  expect_identical(m$accept_unknown, "ZZ=F")
})

test_that("relative difference uses the absolute stored value; a stored 0 equals only a 0", {
  d <- .fm_days(4)
  s <- .fm_mk("CL=F", d, c(18, -37.63, 10, 11))
  f <- s
  f$value[2] <- -37.63 * (1 + TOL / 2)
  expect_identical(.fm_rep(fm_merge(s, f, TOL), "CL=F")$rule, "C")
  f$value[2] <- -37.63 * (1 + TOL * 2)
  expect_identical(.fm_rep(fm_merge(s, f, TOL), "CL=F")$rule, "E")
  z <- s
  z$value[2] <- 0
  m <- fm_merge(z, z, TOL)                       # a stored 0, replied as exactly 0
  expect_identical(.fm_rep(m, "CL=F")$rule, "C")
  expect_identical(.fm_rows(m, "CL=F"), z)
  e <- fm_merge(z, s, TOL)                       # a stored 0, replied as -37.63
  expect_identical(c(.fm_rep(e, "CL=F")$rule, .fm_rep(e, "CL=F")$verdict), c("E", "FAIL"))
  expect_identical(.fm_rows(e, "CL=F"), z)
  # a stored 0 inside a re-based prefix does not enter the ratio, and its non-zero
  # reply holds the series
  d8 <- .fm_days(8)
  z8 <- .fm_mk("PDBC", d8, c(10, 0, 12, 13, 14, 15, 16, 17))
  r8 <- z8
  r8$value[1:4] <- r8$value[1:4] * 0.75
  expect_identical(.fm_rep(fm_merge(z8, r8, TOL), "PDBC")$rule, "D")
  r8$value[2] <- 1
  expect_identical(.fm_rep(fm_merge(z8, r8, TOL), "PDBC")$rule, "E")
})

test_that("malformed input aborts with a class", {
  s <- .fm_mk("GC=F", .fm_days(3), c(1, 2, 3))
  expect_error(fm_merge(rbind(s, s[1, ]), s, TOL), class = "fm_bad_input")
  na_key <- s
  na_key$series_id[1] <- NA
  expect_error(fm_merge(na_key, s, TOL), class = "fm_bad_input")
  txt <- s
  txt$value <- as.character(txt$value)
  expect_error(fm_merge(s, txt, TOL), class = "fm_bad_input")
  chr_date <- s
  chr_date$date <- as.character(chr_date$date)
  expect_error(fm_merge(chr_date, s, TOL), class = "fm_bad_input")
  expect_error(fm_merge(s[c("date", "value")], s, TOL), class = "fm_bad_input")
  na_val <- s
  na_val$value[2] <- NA
  expect_error(fm_merge(s, na_val, TOL), class = "fm_bad_input")
  expect_error(fm_merge(s, s, 0), class = "fm_bad_input")
  expect_error(fm_merge(s, s, c(TOL, TOL)), class = "fm_bad_input")
})

test_that("the committed tolerance file has one positive tolerance for commodities", {
  tol <- fm_read_tolerance(here::here("data", "data_tolerance.tsv"), "commodities")
  expect_true(is.numeric(tol) && length(tol) == 1L && is.finite(tol) && tol > 0)
})

test_that("a malformed tolerance file aborts with fm_tolerance_malformed", {
  w <- function(lines) {
    p <- withr::local_tempfile(fileext = ".tsv", .local_envir = parent.frame())
    writeLines(lines, p)
    p
  }
  hdr <- "dataset\trel_tolerance\treason"
  expect_error(fm_read_tolerance(tempfile(), "commodities"), class = "fm_tolerance_malformed")
  expect_error(fm_read_tolerance(w(c("dataset\treason", "commodities\tx")), "commodities"),
               class = "fm_tolerance_malformed")
  expect_error(fm_read_tolerance(w(c(hdr, "other\t0.5\tr")), "commodities"),
               class = "fm_tolerance_malformed")
  expect_error(fm_read_tolerance(w(c(hdr, "commodities\t0.5\tr", "commodities\t0.5\tr")),
                                 "commodities"), class = "fm_tolerance_malformed")
  expect_error(fm_read_tolerance(w(c(hdr, "commodities\tabc\tr")), "commodities"),
               class = "fm_tolerance_malformed")
  expect_error(fm_read_tolerance(w(c(hdr, "commodities\t0\tr")), "commodities"),
               class = "fm_tolerance_malformed")
  expect_error(fm_read_tolerance(w(c(hdr, "commodities\t0.5\t")), "commodities"),
               class = "fm_tolerance_malformed")
  expect_identical(fm_read_tolerance(w(c(hdr, "commodities\t0.5\tr")), "commodities"), 0.5)
})

# ── the refresh check ──────────────────────────────────────────────

.fm_write_report <- function(m, rel_tol = TOL, run_id = "42", env = parent.frame()) {
  p <- withr::local_tempfile(fileext = ".csv", .local_envir = env)
  utils::write.csv(fm_report_table(m$report, "commodities", rel_tol, run_id, "2026-12-26T06:00:00Z"),
                   p, row.names = FALSE, na = "")
  p
}

test_that("the refresh check: PASS, FAIL, INDETERMINATE and a tolerance mismatch", {
  d <- .fm_days(10)
  s <- rbind(.fm_mk("GC=F", d, 100 + 0:9), .fm_mk("PDBC", d, 10 + 0:9))
  f <- s
  f$value[f$series_id == "PDBC"] <- f$value[f$series_id == "PDBC"] * 0.75
  ok <- .fm_write_report(fm_merge(s, f, TOL))
  chk <- fm_refresh_check(ok, rel_tol = TOL, run_id = "42")
  expect_identical(chk$status, "PASS")
  expect_identical(chk$rebased, "PDBC")
  expect_false(any(vapply(chk$series, inherits, logical(1), what = c("Date", "POSIXct"))))

  f$value[f$series_id == "GC=F"][3] <- 500
  bad <- .fm_write_report(fm_merge(s, f, TOL))
  chk <- fm_refresh_check(bad, rel_tol = TOL)
  expect_identical(chk$status, "FAIL")
  expect_identical(chk$failed, "GC=F")

  # the file was merged under a different tolerance than the file now says
  expect_identical(fm_refresh_check(ok, rel_tol = TOL * 10)$status, "FAIL")
  expect_match(fm_refresh_check(ok, rel_tol = TOL * 10)$reason, "merged under tolerance")
  # not from this run
  expect_identical(fm_refresh_check(ok, run_id = "43")$status, "INDETERMINATE")
  # missing, unreadable
  expect_identical(fm_refresh_check(tempfile())$status, "INDETERMINATE")
  junk <- withr::local_tempfile(fileext = ".csv")
  writeLines(c("a,b", "1,2"), junk)
  expect_identical(fm_refresh_check(junk)$status, "INDETERMINATE")
  expect_identical(vapply(c("PASS", "FAIL", "INDETERMINATE"), fm_status_code, 1L),
                   c(PASS = 0L, FAIL = 1L, INDETERMINATE = 3L))
})

test_that("the check warns on a non-PASS and is silent on a PASS", {
  expect_warning(fm_refresh_check_warn(list(status = "FAIL", reason = "x {y}")), "FAIL")
  expect_no_warning(fm_refresh_check_warn(list(status = "PASS", reason = "ok")))
})
