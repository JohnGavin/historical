testthat::local_edition(3)
source(here::here("scripts", "crypto_daily.R"))

# scripts/crypto_daily.R (#877): the daily refresh of the published crypto_daily.parquet.
# Synthetic fixtures only, no network: the fetch is a fake that returns closed-form bars, the
# published file is a small parquet written here with the published columns.

.cd_day0 <- as.Date("2026-01-01")
.cd_base <- c(BTC = 100, ETH = 50, SOL = 10)
.cd_px <- function(tk, day) .cd_base[[tk]] + as.numeric(day - .cd_day0)

.cd_bars <- function(tk, days) {
  px <- .cd_px(tk, days)
  data.frame(date = days, open = px - 1, high = px + 1, low = px - 2, close = px, volume = 1000)
}

# The published table: `days` x `tickers`, with the published columns and a Date or POSIXct date.
.cd_pub <- function(days = seq(as.Date("2026-04-01"), as.Date("2026-04-12"), by = "day"),
                    tickers = c("BTC", "ETH", "SOL"), date_type = c("posix", "date")) {
  date_type <- match.arg(date_type)
  out <- do.call(rbind, lapply(tickers, function(tk) {
    b <- .cd_bars(tk, days)
    data.frame(
      date = if (date_type == "posix") as.POSIXct(format(b$date), tz = "UTC") else b$date,
      open = b$open, high = b$high, low = b$low, close = b$close, volume = b$volume,
      ticker = tk, source = "yahoo", asset_class = "crypto",
      updated_at = as.POSIXct("2026-04-12 06:00:00", tz = "UTC"), stringsAsFactors = FALSE)
  }))
  out
}
.cd_put <- function(df, name = "pub.parquet", dir = withr::local_tempdir(.local_envir = parent.frame())) {
  path <- file.path(dir, name)
  arrow::write_parquet(df, path)
  path
}

# A fake Yahoo: bars for every day in [from, to] (capped at `last`); `fail` tickers always abort.
.cd_fake <- function(fail = character(), last = NULL, tweak = NULL) {
  env <- new.env()
  env$calls <- list()
  fn <- function(symbol, from, to) {
    tk <- sub("-USD$", "", symbol)
    env$calls[[length(env$calls) + 1L]] <- list(symbol = symbol, from = from, to = to)
    if (tk %in% fail) cli::cli_abort(c("x" = "HTTP 429 for {symbol}"), class = "crypto_bad_reply")
    end <- if (is.null(last)) to else min(to, last)
    b <- .cd_bars(tk, seq(from, end, by = "day"))
    if (!is.null(tweak)) b <- tweak(tk, b)
    b
  }
  list(fn = fn, env = env)
}

.cd_now <- as.POSIXct("2026-04-15 06:00:00", tz = "UTC")
.cd_today <- as.Date("2026-04-15")
.cd_run <- function(pub_path, fake, out = file.path(withr::local_tempdir(.local_envir = parent.frame()), "new.parquet"),
                    now = .cd_now, today = .cd_today) {
  res <- suppressMessages(crypto_run(pub_path, out, fetch_fn = fake$fn, sleep_fn = function(s) invisible(NULL),
                                     pace = 0, now = now, today = today))
  list(res = res, out = out)
}
.cd_read <- function(path) as.data.frame(arrow::read_parquet(path))
.cd_ord <- function(df) { df <- df[order(df$ticker, .cd_day(df$date)), , drop = FALSE]; rownames(df) <- NULL; df }

# ── incremental merge ───────────────────────────────────────────────
test_that("incremental: one request per ticker from newest-7d, overlap de-duplicated, today's open bar not published", {
  pub <- .cd_pub()
  p <- .cd_put(pub)
  fake <- .cd_fake()
  r <- .cd_run(p, fake)

  expect_identical(r$res$status, 0L)
  expect_true(r$res$wrote)
  expect_identical(r$res$n_new, 6L)                 # 04-13 and 04-14 for each of 3 tickers
  expect_identical(r$res$n_restated, 0L)
  # one request per ticker, from the newest published day less 7 days, not from 2014
  expect_length(fake$env$calls, 3L)
  expect_true(all(vapply(fake$env$calls, function(x) x$from == as.Date("2026-04-05"), logical(1))))
  expect_setequal(vapply(fake$env$calls, `[[`, "", "symbol"), c("BTC-USD", "ETH-USD", "SOL-USD"))

  got <- .cd_read(r$out)
  expect_false(anyDuplicated(paste(got$ticker, format(.cd_day(got$date)))) > 0L)
  expect_equal(nrow(got), 3L * 14L)
  expect_equal(max(.cd_day(got$date)), as.Date("2026-04-14"))     # 04-15 is the open day: not published
  # every published row is untouched, updated_at included (an unchanged overlap bar keeps its row)
  old <- got[.cd_day(got$date) <= as.Date("2026-04-12"), , drop = FALSE]
  expect_equal(.cd_ord(old), .cd_ord(pub), ignore_attr = TRUE)
  # new rows: Yahoo values, stamped with the run time
  nw <- got[.cd_day(got$date) > as.Date("2026-04-12"), , drop = FALSE]
  expect_true(all(nw$updated_at == .cd_now))
  expect_true(all(nw$source == "yahoo" & nw$asset_class == "crypto"))
  expect_equal(nw$close[nw$ticker == "ETH" & .cd_day(nw$date) == as.Date("2026-04-14")],
               .cd_px("ETH", as.Date("2026-04-14")))
})

test_that("the written file has exactly the published columns and types", {
  for (type in c("posix", "date")) {
    pub <- .cd_pub(date_type = type)
    p <- .cd_put(pub)
    r <- .cd_run(p, .cd_fake())
    expect_true(r$res$wrote)
    a <- arrow::read_parquet(p, as_data_frame = FALSE)$schema
    b <- arrow::read_parquet(r$out, as_data_frame = FALSE)$schema
    expect_identical(.cd_schema_sig(b), .cd_schema_sig(a), info = type)
    expect_identical(class(.cd_read(r$out)$date)[1], class(pub$date)[1], info = type)
  }
})

test_that("a restated overlap bar replaces the old row; an unchanged one keeps it", {
  p <- .cd_put(.cd_pub())
  fake <- .cd_fake(tweak = function(tk, b) {
    if (tk == "BTC") b$close[b$date == as.Date("2026-04-10")] <- 999
    b
  })
  r <- .cd_run(p, fake)
  expect_identical(r$res$n_restated, 1L)
  got <- .cd_read(r$out)
  row <- got[got$ticker == "BTC" & .cd_day(got$date) == as.Date("2026-04-10"), ]
  expect_equal(nrow(row), 1L)
  expect_equal(row$close, 999)
  expect_true(row$updated_at == .cd_now)
  same <- got[got$ticker == "BTC" & .cd_day(got$date) == as.Date("2026-04-09"), ]
  expect_true(same$updated_at == as.POSIXct("2026-04-12 06:00:00", tz = "UTC"))
})

test_that("a null inside a Yahoo price array stays in place; a bar with no close is dropped", {
  body <- list(chart = list(result = list(list(
    timestamp = list(1764979200, 1765065600, 1765152000),
    indicators = list(quote = list(list(
      open = list(1, NULL, 3), high = list(2, 3, 4), low = list(0, 1, 2),
      close = list(1.5, 2.5, NULL), volume = list(10, 20, 30))))))))
  got <- crypto_parse_chart(body)
  expect_equal(nrow(got), 2L)                                           # the null-close bar is gone
  expect_equal(got$date, as.Date(c("2025-12-06", "2025-12-07")))
  expect_equal(got$open, c(1, NA))                                      # the NA stays on ITS day
  expect_equal(got$close, c(1.5, 2.5))
  expect_error(crypto_parse_chart(list(chart = list(result = NULL, error = list(description = "No data found")))),
               class = "crypto_bad_reply")
  body$chart$result[[1]]$indicators$quote[[1]]$open <- list(1, 2)       # a short array
  expect_error(crypto_parse_chart(body), class = "crypto_bad_reply")
  none <- list(chart = list(result = list(list(meta = list()))))
  expect_equal(nrow(crypto_parse_chart(none)), 0L)
})

test_that("a restated bar with a missing value, or a zero volume over a positive one, never replaces the old row", {
  pub <- .cd_pub()
  p <- .cd_put(pub)
  fake <- .cd_fake(tweak = function(tk, b) {
    if (tk == "BTC") b$open[b$date == as.Date("2026-04-10")] <- NA        # NA open
    if (tk == "ETH") b$volume[b$date == as.Date("2026-04-10")] <- NA      # NA volume
    if (tk == "SOL") { i <- b$date == as.Date("2026-04-10"); b$volume[i] <- 0; b$close[i] <- 777 }   # restated, volume 0
    b
  })
  r <- .cd_run(p, fake)
  expect_identical(r$res$n_restated, 0L)
  expect_identical(r$res$n_rejected, 3L)
  expect_match(r$res$why, "kept 3 published row(s)", fixed = TRUE)
  got <- .cd_read(r$out)
  for (tk in c("BTC", "ETH", "SOL")) {
    row <- got[got$ticker == tk & .cd_day(got$date) == as.Date("2026-04-10"), ]
    old <- pub[pub$ticker == tk & .cd_day(pub$date) == as.Date("2026-04-10"), ]
    expect_equal(nrow(row), 1L, info = tk)
    expect_equal(row[names(old)], old, ignore_attr = TRUE, info = tk)       # the old row, updated_at included
  }
  expect_identical(crypto_guard_files(p, r$out)$status, 0L)
})

test_that("guard: an old date whose value became NA is refused (exit 1) for each value column", {
  pub <- .cd_pub()
  old <- .cd_put(pub, "old.parquet")
  for (v in c("open", "high", "low", "close", "volume")) {
    holed <- pub
    holed[[v]][which(holed$ticker == "ETH")[3]] <- NA
    g <- crypto_guard_files(old, .cd_put(holed, paste0("holed_", v, ".parquet")))
    expect_identical(g$status, 1L, info = v)
    expect_match(g$why, v, fixed = TRUE, info = v)
  }
})

test_that("a published timestamp that is not 00:00:00 UTC is exit 3 everywhere it is read, never a guessed shift", {
  shifted <- .cd_pub()
  shifted$date <- shifted$date - 3600                       # 23:00 UTC on the previous day
  p <- .cd_put(shifted, "shifted.parquet")
  good <- .cd_put(.cd_pub(), "good.parquet")
  fake <- .cd_fake()
  expect_identical(.cd_run(p, fake)$res$status, 3L)
  expect_match(.cd_run(p, fake)$res$why, "00:00:00 UTC", fixed = TRUE)
  expect_length(fake$env$calls, 0L)                          # nothing was requested
  expect_identical(crypto_guard_files(p, good)$status, 3L)
  expect_identical(crypto_guard_files(good, p)$status, 3L)
  dl <- list(hf_download = function(path, dest) { file.copy(p, dest); invisible(TRUE) })
  out <- file.path(withr::local_tempdir(), "crypto_daily.parquet")
  msg <- character()
  s <- withCallingHandlers(.cd_main(c("download", paste0("--out=", out)), client = dl),
                           message = function(m) { msg <<- c(msg, conditionMessage(m)); invokeRestart("muffleMessage") })
  expect_identical(s, 3L)
  expect_match(paste(msg, collapse = ""), "00:00:00 UTC", fixed = TRUE)
  # a Date column and midnight timestamps stay fine
  dd <- .cd_put(.cd_pub(date_type = "date"), "d.parquet")
  expect_identical(crypto_guard_files(dd, dd)$status, 0L)
  expect_identical(crypto_guard_files(good, good)$status, 0L)
})

test_that("guard: a duplicate (ticker, day) key that the old table did not have is refused (exit 1)", {
  pub <- .cd_pub()
  old <- .cd_put(pub, "old.parquet")
  dup <- .cd_put(rbind(pub, pub[5, ]), "dup.parquet")
  g <- crypto_guard_files(old, dup)
  expect_identical(g$status, 1L)
  expect_match(g$why, "duplicate", fixed = TRUE)
  # duplicates the old table already had are not new
  expect_identical(crypto_guard_files(dup, dup)$status, 0L)
})

# ── one ticker failing ──────────────────────────────────────────────
test_that("one of three tickers failing: the others are published, its old rows are kept, exit 3 names it", {
  pub <- .cd_pub()
  p <- .cd_put(pub)
  fake <- .cd_fake(fail = "ETH")
  r <- .cd_run(p, fake)

  expect_identical(r$res$status, 3L)
  expect_identical(r$res$failed, "ETH")
  expect_match(r$res$why, "SKIPPED 1 ticker(s): ETH", fixed = TRUE)
  expect_true(r$res$wrote)
  # tried the documented number of times, never more; the others once
  tries <- table(vapply(fake$env$calls, `[[`, "", "symbol"))
  expect_identical(as.integer(tries[["ETH-USD"]]), CRYPTO_MAX_ATTEMPTS)
  expect_identical(as.integer(tries[["BTC-USD"]]), 1L)

  got <- .cd_read(r$out)
  eth <- got[got$ticker == "ETH", ]
  expect_equal(.cd_ord(eth), .cd_ord(pub[pub$ticker == "ETH", ]), ignore_attr = TRUE)   # unchanged
  expect_equal(sum(got$ticker == "BTC"), 14L)
  expect_equal(sum(got$ticker == "SOL"), 14L)
  # and the guard accepts that file: a skipped ticker is not a loss
  expect_identical(crypto_guard_files(p, r$out)$status, 0L)
})

test_that("a value that cannot be cast to the published type is exit 3 naming the column, not a crash", {
  tbl <- arrow::arrow_table(.cd_pub())
  tbl$volume <- tbl$volume$cast(arrow::int64())                  # the published volume is int64
  d <- withr::local_tempdir()
  p <- file.path(d, "pub_int.parquet")
  arrow::write_parquet(tbl, p)
  fake <- .cd_fake(tweak = function(tk, b) { b$volume <- 1000.5; b })
  r <- .cd_run(p, fake)
  expect_identical(r$res$status, 3L)
  expect_match(r$res$why, "volume", fixed = TRUE)
  expect_false(r$res$wrote)
  expect_false(file.exists(r$out))
  # whole-number volumes still cast and publish
  ok <- .cd_run(p, .cd_fake())
  expect_identical(ok$res$status, 0L)
  expect_true(ok$res$wrote)
})

test_that("a write that fails is exit 3 with a message, not a crash", {
  p <- .cd_put(.cd_pub())
  blocker <- file.path(withr::local_tempdir(), "afile")
  writeLines("x", blocker)
  r <- .cd_run(p, .cd_fake(), out = file.path(blocker, "sub", "new.parquet"))   # the parent is a file
  expect_identical(r$res$status, 3L)
  expect_false(r$res$wrote)
  expect_match(r$res$why, "cannot write", fixed = TRUE)
})

test_that("a ticker whose newest bar is stale is exit 3 naming it, although the others are published", {
  p <- .cd_put(.cd_pub())
  fake <- .cd_fake(tweak = function(tk, b) if (tk == "SOL") b[0, ] else b)   # SOL: an empty reply
  r <- .cd_run(p, fake)
  expect_identical(r$res$status, 3L)
  expect_true(r$res$stale)
  expect_identical(r$res$stale_tickers, "SOL")
  expect_match(r$res$why, "SOL", fixed = TRUE)
  expect_false(grepl("BTC|ETH", r$res$why))
  expect_true(r$res$wrote)                                   # BTC and ETH were still published
  got <- .cd_read(r$out)
  expect_equal(max(.cd_day(got$date[got$ticker == "BTC"])), as.Date("2026-04-14"))
  expect_equal(max(.cd_day(got$date[got$ticker == "SOL"])), as.Date("2026-04-12"))
})

test_that("every ticker failing: nothing is written, exit 3", {
  p <- .cd_put(.cd_pub())
  r <- .cd_run(p, .cd_fake(fail = c("BTC", "ETH", "SOL")))
  expect_identical(r$res$status, 3L)
  expect_false(r$res$wrote)
  expect_false(file.exists(r$out))
  expect_setequal(r$res$failed, c("BTC", "ETH", "SOL"))
})

test_that("a fetch that fails twice and then answers is not a failure; three failures are", {
  n <- 0L
  flaky <- function(symbol, from, to) {
    n <<- n + 1L
    if (n <= 2L) stop("HTTP 503")
    .cd_bars("BTC", seq(from, to, by = "day"))
  }
  slept <- numeric()
  got <- crypto_fetch_retry(flaky, "BTC-USD", as.Date("2026-04-05"), as.Date("2026-04-14"),
                            sleep_fn = function(s) slept <<- c(slept, s))
  expect_true(got$ok)
  expect_length(slept, 2L)
  bad <- crypto_fetch_retry(function(...) stop("HTTP 503"), "BTC-USD", as.Date("2026-04-05"), as.Date("2026-04-14"),
                            sleep_fn = function(s) invisible(NULL))
  expect_false(bad$ok)
  expect_match(bad$error, "HTTP 503")
})

test_that("nothing new is exit 0 with no file; a frozen feed is exit 3", {
  p <- .cd_put(.cd_pub())
  r <- .cd_run(p, .cd_fake(last = as.Date("2026-04-12")), now = as.POSIXct("2026-04-13 06:00:00", tz = "UTC"),
               today = as.Date("2026-04-13"))
  expect_identical(r$res$status, 0L)
  expect_false(r$res$wrote)
  expect_false(file.exists(r$out))
  # the same answer a week later is not "nothing new": the newest bar is 8 days old
  r2 <- .cd_run(p, .cd_fake(last = as.Date("2026-04-12")), now = as.POSIXct("2026-04-20 06:00:00", tz = "UTC"),
                today = as.Date("2026-04-20"))
  expect_identical(r2$res$status, 3L)
  expect_true(r2$res$stale)
  expect_match(r2$res$why, "looks frozen")
})

test_that("a missing, unreadable or empty published file is exit 3, never a build from nothing", {
  d <- withr::local_tempdir()
  fake <- .cd_fake()
  r1 <- .cd_run(file.path(d, "absent.parquet"), fake)
  expect_identical(r1$res$status, 3L)
  junk <- file.path(d, "junk.parquet")
  writeLines("not a parquet file", junk)
  expect_identical(.cd_run(junk, fake)$res$status, 3L)
  empty <- .cd_put(.cd_pub()[0, ])
  expect_identical(.cd_run(empty, fake)$res$status, 3L)
  expect_length(fake$env$calls, 0L)                  # no request was made for any of them
})

# ── history guard ───────────────────────────────────────────────────
test_that("guard: shrink is refused (exit 1), equal and growth pass, a lost ticker is refused", {
  pub <- .cd_pub()
  old <- .cd_put(pub, "old.parquet")
  same <- .cd_put(pub, "same.parquet")
  expect_identical(crypto_guard_files(old, same)$status, 0L)

  grown <- .cd_put(rbind(pub, .cd_pub(days = as.Date("2026-04-13"))), "grown.parquet")
  expect_identical(crypto_guard_files(old, grown)$status, 0L)

  xrp <- .cd_pub(tickers = "BTC")
  xrp$ticker <- "XRP"
  newtk <- .cd_put(rbind(pub, xrp), "newtk.parquet")
  expect_identical(crypto_guard_files(old, newtk)$status, 0L)                       # a new ticker is growth

  fewer <- .cd_put(pub[-which(pub$ticker == "BTC")[1:2], ], "fewer.parquet")        # BTC's two earliest days gone
  g <- crypto_guard_files(old, fewer)
  expect_identical(g$status, 1L)
  expect_match(g$tbl$why[g$tbl$ticker == "BTC"], "rows fell from 12 to 10", fixed = TRUE)
  expect_match(g$tbl$why[g$tbl$ticker == "BTC"], "earliest date moved", fixed = TRUE)

  lost <- .cd_put(pub[pub$ticker != "SOL", ], "lost.parquet")
  g2 <- crypto_guard_files(old, lost)
  expect_identical(g2$status, 1L)
  expect_match(g2$tbl$why[g2$tbl$ticker == "SOL"], "the ticker is lost", fixed = TRUE)
})

test_that("guard: an earlier newest date is refused even when the row count is the same", {
  pub <- .cd_pub()
  old <- .cd_put(pub, "old.parquet")
  moved <- pub
  i <- which(moved$ticker == "BTC" & .cd_day(moved$date) == as.Date("2026-04-12"))
  moved$date[i] <- as.POSIXct("2026-03-31", tz = "UTC")       # same rows, newest day now 04-11
  g <- crypto_guard_files(old, .cd_put(moved, "moved.parquet"))
  expect_identical(g$status, 1L)
  expect_match(g$tbl$why[g$tbl$ticker == "BTC"], "newest date moved from 2026-04-12 to 2026-04-11", fixed = TRUE)
})

test_that("guard: a changed column type is refused; an unreadable or empty file is exit 3", {
  pub <- .cd_pub()
  old <- .cd_put(pub, "old.parquet")
  typed <- pub
  typed$volume <- as.integer(typed$volume)
  g <- crypto_guard_files(old, .cd_put(typed, "typed.parquet"))
  expect_identical(g$status, 1L)
  expect_match(g$why, "columns or types changed", fixed = TRUE)

  d <- withr::local_tempdir()
  junk <- file.path(d, "junk.parquet")
  writeLines("not a parquet file", junk)
  expect_identical(crypto_guard_files(junk, old)$status, 3L)
  expect_identical(crypto_guard_files(old, junk)$status, 3L)
  expect_identical(crypto_guard_files(old, file.path(d, "absent.parquet"))$status, 3L)
  expect_identical(crypto_guard_files(.cd_put(pub[0, ], "none.parquet"), old)$status, 3L)   # nothing to compare
})

# ── command line ────────────────────────────────────────────────────
test_that("the command line maps to the documented exit codes", {
  pub <- .cd_pub()
  old <- .cd_put(pub, "old.parquet")
  shrunk <- .cd_put(pub[-1, ], "shrunk.parquet")
  expect_identical(suppressMessages(.cd_main(character())), 2L)
  expect_identical(suppressMessages(.cd_main(c("guard", "--old=x"))), 2L)
  expect_identical(suppressMessages(.cd_main(c("guard", "--old=x", "--new=y", "--oops=1"))), 2L)
  utils::capture.output(s <- suppressMessages(.cd_main(c("guard", paste0("--old=", old), paste0("--new=", old)))))
  expect_identical(s, 0L)
  utils::capture.output(s2 <- suppressMessages(.cd_main(c("guard", paste0("--old=", old), paste0("--new=", shrunk)))))
  expect_identical(s2, 1L)

  # download: a client that writes the file, one that fails, one that writes garbage
  good <- list(hf_download = function(path, dest) { file.copy(old, dest); invisible(TRUE) })
  out <- file.path(withr::local_tempdir(), "dl", "crypto_daily.parquet")
  dir.create(dirname(out))
  utils::capture.output(s3 <- .cd_main(c("download", paste0("--out=", out)), client = good))
  expect_identical(s3, 0L)
  expect_true(file.exists(out))
  bad <- list(hf_download = function(path, dest) stop("HTTP 404"))
  expect_identical(suppressMessages(.cd_main(c("download", paste0("--out=", out)), client = bad)), 3L)
  junk <- list(hf_download = function(path, dest) { writeLines("junk", dest); invisible(TRUE) })
  expect_identical(suppressMessages(.cd_main(c("download", paste0("--out=", out)), client = junk)), 3L)

  # fetch: the fake's failure surfaces as exit 3
  fake <- .cd_fake(fail = "SOL")
  o2 <- file.path(withr::local_tempdir(), "new.parquet")
  utils::capture.output(s4 <- suppressMessages(
    .cd_main(c("fetch", paste0("--published=", old), paste0("--out=", o2)), fetch_fn = fake$fn,
             sleep_fn = function(s) invisible(NULL), pace = 0)))
  expect_identical(s4, 3L)
  expect_true(file.exists(o2))                       # the other tickers were still written
})

# ── naive timestamps (the real published file) ──────────────────────
# The published `date` and `updated_at` are timestamp[us] with NO time zone. arrow reads such a
# column as POSIXct with an empty tzone, which R then shows in the session's local zone.
.cd_naive_put <- function(df, name = "naive.parquet", dir = withr::local_tempdir(.local_envir = parent.frame())) {
  at <- arrow::arrow_table(df)
  for (col in intersect(c("date", "updated_at"), names(df))) {
    secs <- as.numeric(as.POSIXct(df[[col]])) * 1e6
    at[[col]] <- arrow::Array$create(secs)$cast(arrow::int64())$cast(arrow::timestamp("us"))
  }
  path <- file.path(dir, name)
  arrow::write_parquet(at, path)
  path
}

test_that("naive timestamp[us] columns run through fetch and guard unchanged, under UTC and a non-UTC zone", {
  for (tz in c("UTC", "Europe/London", "America/New_York", "Asia/Tokyo")) {
    withr::local_timezone(tz)
    p <- .cd_naive_put(.cd_pub())
    pub_sig <- .cd_schema_sig(arrow::read_parquet(p, as_data_frame = FALSE)$schema)
    expect_match(pub_sig, "date:timestamp[us]", fixed = TRUE, info = tz)       # the fixture is really naive
    expect_false(grepl("UTC", pub_sig, fixed = TRUE), info = tz)
    r <- .cd_run(p, .cd_fake())
    expect_identical(r$res$status, 0L, info = paste(tz, r$res$why))
    expect_true(r$res$wrote, info = tz)
    expect_identical(r$res$n_new, 6L, info = tz)
    got_schema <- arrow::read_parquet(r$out, as_data_frame = FALSE)$schema
    expect_identical(.cd_schema_sig(got_schema), pub_sig, info = tz)           # naive timestamp[us], no zone
    # the stored instants are whole UTC days
    raw_new <- as.numeric(arrow::read_parquet(r$out, as_data_frame = FALSE)$date$cast(arrow::int64())$as_vector())
    expect_true(all(raw_new %% (86400 * 1e6) == 0), info = tz)
    got <- .cd_read(r$out)
    expect_false(anyDuplicated(paste(got$ticker, format(.cd_day(got$date)))) > 0L, info = tz)
    expect_equal(nrow(got), 3L * 14L, info = tz)
    expect_equal(sort(unique(.cd_day(got$date))), seq(as.Date("2026-04-01"), as.Date("2026-04-14"), by = "day"), info = tz)
    expect_identical(crypto_guard_files(p, r$out)$status, 0L, info = tz)
  }
})

# ── a refused restatement is visible ────────────────────────────────
test_that("fetch prints a GitHub Actions warning naming the tickers and dates kept, and still exits 0", {
  p <- .cd_put(.cd_pub())
  fake <- .cd_fake(tweak = function(tk, b) {
    if (tk == "BTC") b$open[b$date == as.Date("2026-04-10")] <- NA
    if (tk == "SOL") { i <- b$date %in% as.Date(c("2026-04-09", "2026-04-10")); b$volume[i] <- 0 }
    b
  })
  o <- file.path(withr::local_tempdir(), "new.parquet")
  out <- utils::capture.output(s <- suppressMessages(
    .cd_main(c("fetch", paste0("--published=", p), paste0("--out=", o)), fetch_fn = fake$fn,
             sleep_fn = function(s) invisible(NULL), pace = 0)))
  expect_identical(s, 0L)
  w <- grep("^::warning::", out, value = TRUE)
  expect_length(w, 1L)
  expect_match(w, "BTC 2026-04-10", fixed = TRUE)
  expect_match(w, "SOL 2026-04-09,2026-04-10", fixed = TRUE)
  expect_false(grepl("ETH", w, fixed = TRUE))
  # a run that refuses nothing prints no warning
  out2 <- utils::capture.output(suppressMessages(
    .cd_main(c("fetch", paste0("--published=", p), paste0("--out=", o)), fetch_fn = .cd_fake()$fn,
             sleep_fn = function(s) invisible(NULL), pace = 0)))
  expect_length(grep("^::warning::", out2), 0L)
})
