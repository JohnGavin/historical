testthat::local_edition(3)
source(here::here("scripts", "crypto_volume_daily.R"))

# scripts/crypto_volume_daily.R (#871): daily traded volume of the Solana ecosystem tokens.
# Fixtures only, no network: the fetch is a fake that returns closed-form points, the published
# file is a small parquet written here with the published columns.

.cv_today <- as.Date("2026-04-15")
.cv_now <- as.POSIXct("2026-04-15 06:41:00", tz = "UTC")
.cv_d0 <- as.Date("2026-01-01")

# Volume as a function of the coin id and the STORED day (the day the 24 h belongs to).
.cv_vol <- function(id, day) 1000 + 10 * nchar(id) + as.numeric(day - .cv_d0)
.cv_tk <- function(tickers) data.frame(ticker = tickers, coingecko_id = paste0(tolower(tickers), "-coin"),
                                       stringsAsFactors = FALSE)
.cv_http_err <- function(status) {
  cli::cli_abort(c("x" = "HTTP {status}"), class = "cv_http_error", status = status)
}

# A fake CoinGecko: `days` midnight points ending `lag(id) - 1` days before today (lag 1 = the normal
# newest stored day, yesterday), plus a live point when lag is 1. lag(id) NA = an empty 200 reply.
# behave(id, days, n) returns NULL (answer) or an HTTP status (abort); n = calls so far for the id.
.cv_fake <- function(vol = .cv_vol, behave = function(id, days, n) NULL, live = TRUE,
                     lag = function(id) 1L) {
  env <- new.env()
  env$calls <- list()
  env$n <- list()
  fn <- function(id, days) {
    env$calls[[length(env$calls) + 1L]] <- list(id = id, days = days)
    env$n[[id]] <- (env$n[[id]] %||% 0L) + 1L
    st <- behave(id, days, env$n[[id]])
    if (!is.null(st)) .cv_http_err(st)
    lg <- lag(id)
    if (is.na(lg)) return(data.frame(ts = as.POSIXct(character(), tz = "UTC"), volume = numeric()))
    stamps <- .cv_today - (lg - 1L) - seq(days - 1L, 0L)
    pts <- data.frame(ts = as.POSIXct(format(stamps), tz = "UTC"),
                      volume = vapply(stamps, function(s) vol(id, s - 1L), numeric(1)))
    if (live && lg == 1L) pts <- rbind(pts, data.frame(ts = as.POSIXct("2026-04-15 06:30:00", tz = "UTC"), volume = 9999))
    pts
  }
  list(fn = fn, env = env)
}

# The stored table of `tickers` over [from, to].
.cv_pub <- function(tickers = c("AAA", "BBB", "CCC"), from = as.Date("2026-04-01"), to = as.Date("2026-04-14"),
                    vol = .cv_vol) {
  do.call(rbind, lapply(tickers, function(tk) {
    d <- seq(from, to, by = "day")
    data.frame(date = d, ticker = tk, volume_usd = vapply(d, function(x) vol(paste0(tolower(tk), "-coin"), x), numeric(1)),
               volume_type = "aggregated", source = "coingecko",
               updated_at = as.POSIXct("2026-04-14 06:41:00", tz = "UTC"), stringsAsFactors = FALSE)
  }))
}
.cv_put <- function(df, name = "pub.parquet", dir = withr::local_tempdir(.local_envir = parent.frame())) {
  path <- file.path(dir, name)
  arrow::write_parquet(arrow::arrow_table(df)$cast(CV_SCHEMA), path)
  path
}
.cv_read <- function(path) as.data.frame(arrow::read_parquet(path))

.cv_run <- function(pub_path, tokens, fake, seed = FALSE,
                    out = file.path(withr::local_tempdir(.local_envir = parent.frame()), "new.parquet")) {
  sleeps <- numeric()
  res <- suppressMessages(cv_run(pub_path, out, tokens, seed = seed, fetch_fn = fake$fn,
                                 sleep_fn = function(s) sleeps <<- c(sleeps, s), pace = 0, now = .cv_now))
  list(res = res, out = out, sleeps = sleeps)
}

# ── the rows: date shift, live point, null ──────────────────────────
test_that("a point at 00:00 UTC on day D is stored as day D-1; the live point and a null are dropped", {
  pts <- data.frame(ts = as.POSIXct(c("2026-04-13 00:00:00", "2026-04-14 00:00:00", "2026-04-15 00:00:00",
                                      "2026-04-15 00:07:30"), tz = "UTC"),
                    volume = c(10, NA, 30, 33130155))
  r <- cv_rows(pts, .cv_today)
  expect_identical(r$date, as.Date(c("2026-04-12", "2026-04-14")))   # D-1; the null day is missing
  expect_identical(r$volume_usd, c(10, 30))
  expect_false(33130155 %in% r$volume_usd)                            # the live point never enters
})

test_that("a JSON null in total_volumes is a missing value kept in place, a missing array aborts", {
  body <- list(total_volumes = list(list(1776211200000, 5), list(1776297600000, NULL), list(1776384000000, 7)))
  p <- cv_parse_volumes(body)
  expect_identical(p$volume, c(5, NA, 7))
  expect_identical(as.numeric(p$ts), c(1776211200, 1776297600, 1776384000))
  expect_error(cv_parse_volumes(list(prices = list())), class = "cv_bad_reply")
})

# ── the window and the request order ────────────────────────────────
test_that("the window is per token: days since its newest stored day plus 7; no rows asks for 365", {
  pub <- .cv_pub(c("AAA", "BBB"), to = as.Date("2026-04-12"))          # newest stored 04-12 = 3 days before today
  p <- .cv_put(pub)
  fake <- .cv_fake()
  r <- .cv_run(p, .cv_tk(c("AAA", "BBB", "CCC")), fake)
  want <- c("aaa-coin" = 3 + 7, "bbb-coin" = 3 + 7, "ccc-coin" = 365)
  got <- vapply(fake$env$calls, `[[`, 0, "days")
  names(got) <- vapply(fake$env$calls, `[[`, "", "id")
  expect_identical(got[names(want)], want)
  expect_identical(r$res$status, 0L)
})

test_that("the window never exceeds 365 days", {
  pub <- .cv_pub("AAA", from = as.Date("2024-01-01"), to = as.Date("2024-01-10"))
  fake <- .cv_fake()
  .cv_run(.cv_put(pub), .cv_tk("AAA"), fake)
  expect_identical(fake$env$calls[[1]]$days, 365L)
})

test_that("stalest first: tokens with no rows, then the oldest newest-stored day; ties keep list order", {
  pub <- rbind(.cv_pub("AAA", to = as.Date("2026-04-14")), .cv_pub("BBB", to = as.Date("2026-04-10")),
               .cv_pub("DDD", to = as.Date("2026-04-14")))
  expect_identical(cv_order(.cv_tk(c("AAA", "BBB", "CCC", "DDD", "EEE")), pub), c("CCC", "EEE", "BBB", "AAA", "DDD"))
  fake <- .cv_fake()
  .cv_run(.cv_put(pub), .cv_tk(c("AAA", "BBB", "CCC", "DDD", "EEE")), fake)
  expect_identical(vapply(fake$env$calls, `[[`, "", "id"),
                   c("ccc-coin", "eee-coin", "bbb-coin", "aaa-coin", "ddd-coin"))
})

# ── incremental merge ───────────────────────────────────────────────
test_that("new days are added with updated_at = now, an unchanged overlap row keeps its old updated_at; the newest stored day is yesterday", {
  pub <- .cv_pub(to = as.Date("2026-04-12"))
  r <- .cv_run(.cv_put(pub), .cv_tk(c("AAA", "BBB", "CCC")), .cv_fake())
  got <- .cv_read(r$out)
  expect_identical(max(as.Date(got$date)), as.Date("2026-04-14"))
  expect_identical(r$res$n_new, 6L)                  # 04-13 and 04-14 for 3 tokens
  expect_false(9999 %in% got$volume_usd)             # the live point
  old <- got[as.Date(got$date) <= as.Date("2026-04-12"), ]
  expect_true(all(old$updated_at == as.POSIXct("2026-04-14 06:41:00", tz = "UTC")))   # unchanged rows keep theirs
  new <- got[as.Date(got$date) > as.Date("2026-04-12"), ]
  expect_true(all(new$updated_at == .cv_now))
  expect_identical(names(got), CV_COLS)
  expect_identical(unique(got$volume_type), "aggregated")
  expect_identical(unique(got$source), "coingecko")
})

test_that("a restated value replaces the stored one; a zero never replaces a positive one", {
  pub <- .cv_pub("AAA")
  tweak <- function(id, day) {
    if (day == as.Date("2026-04-13")) return(555)             # restated
    if (day == as.Date("2026-04-12")) return(0)               # zero over a positive
    .cv_vol(id, day)
  }
  r <- .cv_run(.cv_put(pub), .cv_tk("AAA"), .cv_fake(vol = tweak))
  got <- .cv_read(r$out)
  got$date <- as.Date(got$date)
  expect_identical(got$volume_usd[got$date == as.Date("2026-04-13")], 555)
  expect_identical(got$volume_usd[got$date == as.Date("2026-04-12")], .cv_vol("aaa-coin", as.Date("2026-04-12")))
  expect_identical(r$res$n_restated, 1L)
  expect_identical(r$res$n_kept, 1L)
  expect_false(anyDuplicated(got$date) > 0L)
})

test_that("a positive value does replace a stored zero", {
  pub <- .cv_pub("AAA", vol = function(id, d) if (d == as.Date("2026-04-13")) 0 else .cv_vol(id, d))
  r <- .cv_run(.cv_put(pub), .cv_tk("AAA"), .cv_fake())
  got <- .cv_read(r$out)
  expect_gt(got$volume_usd[as.Date(got$date) == as.Date("2026-04-13")], 0)
})

test_that("nothing new: no file written, exit 0", {
  pub <- .cv_pub(to = as.Date("2026-04-14"))
  r <- .cv_run(.cv_put(pub), .cv_tk(c("AAA", "BBB", "CCC")), .cv_fake())
  expect_identical(r$res$status, 0L)
  expect_false(r$res$wrote)
  expect_false(file.exists(r$out))
})

test_that("a null point is a missing day: nothing is stored for it and no gate fires", {
  pub <- .cv_pub("AAA", to = as.Date("2026-04-14"))
  pub <- pub[pub$date != as.Date("2026-04-13"), ]                       # the stored table has a hole on 04-13
  nul <- function(id, day) if (day == as.Date("2026-04-13")) NA_real_ else .cv_vol(id, day)
  r <- .cv_run(.cv_put(pub), .cv_tk("AAA"), .cv_fake(vol = nul))        # newest fetched day is 04-14: not frozen
  expect_identical(r$res$status, 0L)
  expect_false(r$res$wrote)
  expect_identical(r$res$n_new, 0L)                                     # the null day is not filled
})

# ── the zero gate ───────────────────────────────────────────────────
.zeros_from <- function(day0) function(id, day) if (id == "bbb-coin" && day >= day0) 0 else .cv_vol(id, day)

test_that("7 days of exact zeros withhold that token only: exit 1, the others are written", {
  pub <- .cv_pub(to = as.Date("2026-04-07"))
  r <- .cv_run(.cv_put(pub), .cv_tk(c("AAA", "BBB", "CCC")), .cv_fake(vol = .zeros_from(as.Date("2026-04-08"))))
  expect_identical(r$res$status, 1L)
  expect_identical(r$res$withheld, "BBB")
  got <- .cv_read(r$out)
  got$date <- as.Date(got$date)
  expect_identical(max(got$date[got$ticker == "BBB"]), as.Date("2026-04-07"))   # BBB: stored rows only
  expect_identical(max(got$date[got$ticker == "AAA"]), as.Date("2026-04-14"))
  expect_identical(max(got$date[got$ticker == "CCC"]), as.Date("2026-04-14"))
})

test_that("6 days of zeros do not withhold", {
  pub <- .cv_pub(to = as.Date("2026-04-08"))
  r <- .cv_run(.cv_put(pub), .cv_tk(c("AAA", "BBB", "CCC")), .cv_fake(vol = .zeros_from(as.Date("2026-04-09"))))
  expect_identical(r$res$status, 0L)
  expect_identical(r$res$withheld, character())
})

test_that("stored zeros plus fetched zeros count together", {
  zero_tail <- function(id, d) if (id == "bbb-coin" && d >= as.Date("2026-04-08")) 0 else .cv_vol(id, d)
  pub <- .cv_pub(to = as.Date("2026-04-10"), vol = zero_tail)                    # 3 stored zero days
  r <- .cv_run(.cv_put(pub), .cv_tk(c("AAA", "BBB", "CCC")), .cv_fake(vol = zero_tail))   # 4 more zero days fetched
  expect_identical(r$res$withheld, "BBB")
  expect_identical(r$res$status, 1L)
})

test_that("the gate releases by itself: 9 zero days then a positive day writes all of them", {
  pub <- .cv_pub(to = as.Date("2026-04-02"))
  vol <- function(id, d) if (id == "bbb-coin" && d >= as.Date("2026-04-03") && d <= as.Date("2026-04-11")) 0 else .cv_vol(id, d)
  r <- .cv_run(.cv_put(pub), .cv_tk(c("AAA", "BBB", "CCC")), .cv_fake(vol = vol))
  expect_identical(r$res$status, 0L)
  expect_identical(r$res$withheld, character())
  got <- .cv_read(r$out)
  got$date <- as.Date(got$date)
  b <- got[got$ticker == "BBB", ]
  expect_identical(sum(b$volume_usd == 0), 9L)                        # the zero days are written too
  expect_identical(max(b$date), as.Date("2026-04-14"))
})

test_that("an old zero run in a seed history does not withhold, and the coverage print names it", {
  vol <- function(id, d) if (id == "bbb-coin" && d >= as.Date("2026-04-01") && d <= as.Date("2026-04-09")) 0 else .cv_vol(id, d)
  r <- .cv_run(NULL, .cv_tk(c("AAA", "BBB")), .cv_fake(vol = vol), seed = TRUE)
  expect_identical(r$res$status, 0L)
  expect_identical(r$res$withheld, character())
  expect_true(any(grepl("^BBB: .*zero run: 2026-04-01 to 2026-04-09 \\(9 days\\)", r$res$coverage)))
})

test_that("7 missing days do not trigger the gate", {
  pub <- .cv_pub("BBB", to = as.Date("2026-04-07"), vol = function(id, d) 0)   # stored: 7 zero days up to 04-07
  nul <- function(id, day) if (day == as.Date("2026-04-14")) 0 else NA_real_   # 04-08..04-13 null, 04-14 zero
  r <- .cv_run(.cv_put(pub), .cv_tk("BBB"), .cv_fake(vol = nul))
  expect_identical(r$res$withheld, character())
  expect_identical(r$res$status, 0L)
})

# ── a feed that stopped advancing ───────────────────────────────────
.cv_lag_bbb <- function(n) function(id) if (id == "bbb-coin") n else 1L
.cv_frozen_run <- function(lag, env = parent.frame()) {            # the output folder lives as long as the test
  pub <- .cv_pub(to = as.Date("2026-04-12"))
  .cv_run(.cv_put(pub), .cv_tk(c("AAA", "BBB", "CCC")), .cv_fake(lag = lag),
          out = file.path(withr::local_tempdir(.local_envir = env), "new.parquet"))
}

test_that("an empty 200 reply is frozen: named, exit 3, the other tokens are still written", {
  r <- .cv_frozen_run(.cv_lag_bbb(NA_integer_))
  expect_identical(r$res$status, 3L)
  expect_identical(r$res$frozen, "BBB")
  expect_identical(r$res$failed, character())
  expect_match(r$res$why, "FROZEN 1 token(s)", fixed = TRUE)
  expect_match(r$res$why, "BBB (no points fetched)", fixed = TRUE)
  expect_true(any(grepl("^BBB: frozen, no points fetched", r$res$coverage)))
  got <- .cv_read(r$out)
  got$date <- as.Date(got$date)
  expect_identical(max(got$date[got$ticker == "AAA"]), as.Date("2026-04-14"))
  expect_identical(max(got$date[got$ticker == "CCC"]), as.Date("2026-04-14"))
  expect_identical(max(got$date[got$ticker == "BBB"]), as.Date("2026-04-12"))   # kept as stored
})

test_that("a reply whose newest day is 5 days old is frozen and names that day", {
  r <- .cv_frozen_run(.cv_lag_bbb(5L))                                  # newest fetched 04-10
  expect_identical(r$res$status, 3L)
  expect_identical(r$res$frozen, "BBB")
  expect_match(r$res$why, "BBB (newest 2026-04-10)", fixed = TRUE)
  expect_true(any(grepl("^BBB: frozen, newest fetched day 2026-04-10", r$res$coverage)))
  expect_true(r$res$wrote)
  got <- .cv_read(r$out)
  expect_identical(max(as.Date(got$date[got$ticker == "AAA"])), as.Date("2026-04-14"))
})

test_that("3 days behind is frozen (more than 2 days before today)", {
  r <- .cv_frozen_run(.cv_lag_bbb(4L))                                  # newest fetched 04-11 = today - 4
  expect_identical(r$res$frozen, "BBB")
  expect_identical(r$res$status, 3L)
  r <- .cv_frozen_run(.cv_lag_bbb(3L))                                  # newest fetched 04-12 = today - 3
  expect_identical(r$res$frozen, "BBB")
})

test_that("a normal reply ending yesterday is not frozen", {
  r <- .cv_frozen_run(function(id) 1L)
  expect_identical(r$res$status, 0L)
  expect_identical(r$res$frozen, character())
  expect_false(any(grepl("frozen", r$res$coverage)))
  expect_false(grepl("FROZEN", r$res$why))
})

test_that("a reply whose newest day is 2 days before today is not frozen", {
  r <- .cv_frozen_run(.cv_lag_bbb(2L))                                  # newest fetched 04-13 = today - 2
  expect_identical(r$res$status, 0L)
  expect_identical(r$res$frozen, character())
})

test_that("a withheld zero-week token is not also called frozen, and a withhold outranks a frozen token (exit 1)", {
  pub <- .cv_pub(to = as.Date("2026-04-07"))
  lag <- function(id) if (id == "ccc-coin") 5L else 1L
  r <- .cv_run(.cv_put(pub), .cv_tk(c("AAA", "BBB", "CCC")),
               .cv_fake(vol = .zeros_from(as.Date("2026-04-08")), lag = lag))
  expect_identical(r$res$withheld, "BBB")
  expect_identical(r$res$frozen, "CCC")
  expect_identical(r$res$status, 1L)
})

# ── failures ────────────────────────────────────────────────────────
test_that("one failing token does not block the others: it is named, its rows are kept, exit 3", {
  pub <- .cv_pub(to = as.Date("2026-04-12"))
  fake <- .cv_fake(behave = function(id, days, n) if (id == "bbb-coin") 500L else NULL)
  r <- .cv_run(.cv_put(pub), .cv_tk(c("AAA", "BBB", "CCC")), fake)
  expect_identical(r$res$status, 3L)
  expect_identical(r$res$failed, "BBB")
  expect_match(r$res$why, "SKIPPED 1 token(s): BBB", fixed = TRUE)
  got <- .cv_read(r$out)
  got$date <- as.Date(got$date)
  expect_identical(max(got$date[got$ticker == "AAA"]), as.Date("2026-04-14"))
  expect_identical(max(got$date[got$ticker == "BBB"]), as.Date("2026-04-12"))
  expect_identical(sum(got$ticker == "BBB"), 12L)                      # kept
  expect_identical(sum(vapply(fake$env$calls, function(x) x$id == "bbb-coin", NA)), 3L)   # 3 tries
  expect_identical(r$sleeps, c(10, 20))                                # a 500 waits the short times
})

test_that("a 429 then success: the second try is made after 60 s and the token is fetched", {
  pub <- .cv_pub("AAA", to = as.Date("2026-04-12"))
  fake <- .cv_fake(behave = function(id, days, n) if (n == 1L) 429L else NULL)
  r <- .cv_run(.cv_put(pub), .cv_tk("AAA"), fake)
  expect_identical(r$res$status, 0L)
  expect_identical(r$res$failed, character())
  expect_length(fake$env$calls, 2L)
  expect_identical(r$sleeps, 60)
  expect_identical(r$res$n_new, 2L)
})

test_that("two 429s then success wait 60 s then 120 s", {
  fake <- .cv_fake(behave = function(id, days, n) if (n <= 2L) 429L else NULL)
  r <- .cv_run(NULL, .cv_tk("AAA"), fake, seed = TRUE)
  expect_identical(r$sleeps, c(60, 120))
  expect_identical(r$res$status, 0L)
})

test_that("3 consecutive tokens ending in 429 stop the run: the fetched tokens are written, exit 3, the rest named", {
  toks <- .cv_tk(c("AAA", "BBB", "CCC", "DDD", "EEE", "FFF"))
  fake <- .cv_fake(behave = function(id, days, n) if (id %in% c("ccc-coin", "ddd-coin", "eee-coin")) 429L else NULL)
  r <- .cv_run(NULL, toks, fake, seed = TRUE)
  expect_identical(r$res$status, 3L)
  expect_identical(r$res$failed, c("CCC", "DDD", "EEE"))
  expect_identical(r$res$untried, "FFF")
  expect_false("fff-coin" %in% vapply(fake$env$calls, `[[`, "", "id"))
  got <- .cv_read(r$out)
  expect_setequal(unique(got$ticker), c("AAA", "BBB"))
  expect_match(r$res$why, "not tried after repeated HTTP 429: FFF", fixed = TRUE)
})

test_that("a success between 429s resets the count", {
  toks <- .cv_tk(c("AAA", "BBB", "CCC", "DDD", "EEE", "FFF"))
  fake <- .cv_fake(behave = function(id, days, n) if (id %in% c("aaa-coin", "bbb-coin", "ddd-coin", "eee-coin")) 429L else NULL)
  r <- .cv_run(NULL, toks, fake, seed = TRUE)
  expect_identical(r$res$untried, character())
  expect_true("fff-coin" %in% vapply(fake$env$calls, `[[`, "", "id"))
})

test_that("nothing fetched at all is exit 3 and writes nothing", {
  r <- .cv_run(NULL, .cv_tk("AAA"), .cv_fake(behave = function(id, days, n) 500L), seed = TRUE)
  expect_identical(r$res$status, 3L)
  expect_false(file.exists(r$out))
})

test_that("a token skipped at seeding is backfilled by the next ordinary run (365 days)", {
  toks <- .cv_tk(c("AAA", "BBB"))
  fake1 <- .cv_fake(behave = function(id, days, n) if (id == "bbb-coin") 500L else NULL)
  r1 <- .cv_run(NULL, toks, fake1, seed = TRUE)
  expect_identical(r1$res$status, 3L)
  fake2 <- .cv_fake()
  r2 <- .cv_run(r1$out, toks, fake2)
  expect_identical(r2$res$status, 0L)
  expect_identical(fake2$env$calls[[1]]$id, "bbb-coin")                # no rows: first
  expect_identical(fake2$env$calls[[1]]$days, 365L)
  got <- .cv_read(r2$out)
  expect_identical(sum(got$ticker == "BBB"), 365L)
})

# ── seed and published file ─────────────────────────────────────────
test_that("fetch without a published file and without --seed is exit 3; with --seed it proceeds", {
  tokf <- file.path(withr::local_tempdir(), "tokens.csv")
  utils::write.csv(.cv_tk("AAA"), tokf, row.names = FALSE)
  out <- file.path(withr::local_tempdir(), "new.parquet")
  none <- file.path(withr::local_tempdir(), "none.parquet")
  fake <- .cv_fake()
  s0 <- NULL
  utils::capture.output(s0 <- suppressMessages(.cv_main(c("fetch", paste0("--out=", out), paste0("--tokens=", tokf)),
                                                         fetch_fn = fake$fn, sleep_fn = function(s) NULL, pace = 0, now = .cv_now)))
  expect_identical(s0, 3L)                                                  # no --published at all
  utils::capture.output(s1 <- suppressMessages(.cv_main(c("fetch", paste0("--published=", none), paste0("--out=", out),
                                                           paste0("--tokens=", tokf)), fetch_fn = fake$fn,
                                                         sleep_fn = function(s) NULL, pace = 0, now = .cv_now)))
  expect_identical(s1, 3L)                                                  # a path with no file
  expect_length(fake$env$calls, 0L)
  utils::capture.output(s2 <- suppressMessages(.cv_main(c("fetch", "--seed", paste0("--published=", none), paste0("--out=", out),
                                                           paste0("--tokens=", tokf)), fetch_fn = fake$fn,
                                                         sleep_fn = function(s) NULL, pace = 0, now = .cv_now)))
  expect_identical(s2, 0L)
  expect_true(file.exists(out))
  expect_identical(nrow(.cv_read(out)), 365L)
})

test_that("fetch --seed against an existing published file is refused (exit 2) and fetches nothing", {
  p <- .cv_put(.cv_pub())
  fake <- .cv_fake()
  r <- .cv_run(p, .cv_tk("AAA"), fake, seed = TRUE)
  expect_identical(r$res$status, 2L)
  expect_length(fake$env$calls, 0L)
  expect_false(file.exists(r$out))
})

.cv_hf404 <- function() list(hf_download = function(path, dest) {
  cli::cli_abort(c("x" = "HF download failed (HTTP 404)"), class = "hl_drain_http_error", status = 404L)
})
.cv_hf500 <- function() list(hf_download = function(path, dest) {
  cli::cli_abort(c("x" = "HF download failed (HTTP 500)"), class = "hl_drain_http_error", status = 500L)
})

test_that("download: a 404 is exit 3 without --seed and exit 0 (nothing written) with it; a 500 is exit 3 either way", {
  out <- file.path(withr::local_tempdir(), "pub", "crypto_volume_daily.parquet")
  expect_identical(suppressMessages(.cv_main(c("download", paste0("--out=", out)), client = .cv_hf404())), 3L)
  utils::capture.output(s <- .cv_main(c("download", "--seed", paste0("--out=", out)), client = .cv_hf404()))
  expect_identical(s, 0L)
  expect_false(file.exists(out))
  out_txt <- utils::capture.output(.cv_main(c("download", "--seed", paste0("--out=", out)), client = .cv_hf404()))
  expect_true(any(grepl("seeding", out_txt, fixed = TRUE)))
  expect_identical(suppressMessages(.cv_main(c("download", "--seed", paste0("--out=", out)), client = .cv_hf500())), 3L)
  expect_identical(suppressMessages(.cv_main(c("download", paste0("--out=", out)), client = .cv_hf500())), 3L)
  plain <- list(hf_download = function(path, dest) stop("connection reset"))     # no HTTP status at all
  expect_identical(suppressMessages(.cv_main(c("download", "--seed", paste0("--out=", out)), client = plain)), 3L)
})

test_that("download: --seed with a file already published is exit 2; without --seed the file is read back (exit 0)", {
  p <- .cv_put(.cv_pub())
  ok <- list(hf_download = function(path, dest) { file.copy(p, dest); invisible(TRUE) })
  out <- file.path(withr::local_tempdir(), "pub.parquet")
  expect_identical(suppressMessages(.cv_main(c("download", "--seed", paste0("--out=", out)), client = ok)), 2L)
  out2 <- file.path(withr::local_tempdir(), "pub.parquet")
  utils::capture.output(s <- .cv_main(c("download", paste0("--out=", out2)), client = ok))
  expect_identical(s, 0L)
  junk <- list(hf_download = function(path, dest) { writeLines("junk", dest); invisible(TRUE) })
  expect_identical(suppressMessages(.cv_main(c("download", paste0("--out=", out2)), client = junk)), 3L)
})

# ── guard ───────────────────────────────────────────────────────────
.cv_guard <- function(old_df, new_df, seed = FALSE, old_given = TRUE) {
  d <- withr::local_tempdir(.local_envir = parent.frame())
  newp <- .cv_put(new_df, "new.parquet", d)
  oldp <- if (old_given && !is.null(old_df)) .cv_put(old_df, "old.parquet", d) else file.path(d, "none.parquet")
  cv_guard_files(oldp, newp, seed = seed)
}

test_that("guard passes a table that only grows", {
  old <- .cv_pub()
  new <- .cv_pub(to = as.Date("2026-04-15"))
  expect_identical(.cv_guard(old, new)$status, 0L)
})

test_that("guard rejects a lost key, a lost ticker, a duplicate, a negative or NA volume", {
  old <- .cv_pub()
  lost_key <- old[!(old$ticker == "AAA" & old$date == as.Date("2026-04-05")), ]
  g <- .cv_guard(old, lost_key)
  expect_identical(g$status, 1L)
  expect_match(g$why, "1 stored (ticker, date) key(s) lost", fixed = TRUE)
  g <- .cv_guard(old, old[old$ticker != "CCC", ])
  expect_identical(g$status, 1L)
  expect_match(g$why, "ticker(s) lost: CCC", fixed = TRUE)
  g <- .cv_guard(old, rbind(old, old[1, ]))
  expect_identical(g$status, 1L)
  expect_match(g$why, "duplicate", fixed = TRUE)
  neg <- old
  neg$volume_usd[3] <- -1
  expect_match(.cv_guard(old, neg)$why, "negative", fixed = TRUE)
  na <- old
  na$volume_usd[3] <- NA_real_
  expect_match(.cv_guard(old, na)$why, "missing volume", fixed = TRUE)
})

test_that("guard rejects changed columns or types", {
  old <- .cv_pub()
  d <- withr::local_tempdir()
  newp <- file.path(d, "new.parquet")
  wide <- old
  wide$extra <- 1
  arrow::write_parquet(wide, newp)
  oldp <- .cv_put(old, "old.parquet", d)
  g <- cv_guard_files(oldp, newp)
  expect_identical(g$status, 1L)
  expect_match(g$why, "columns or types changed", fixed = TRUE)
})

test_that("guard with no old file: exit 3 without --seed, the new table's own rules with it", {
  new <- .cv_pub()
  expect_identical(.cv_guard(NULL, new, old_given = FALSE)$status, 3L)
  expect_identical(.cv_guard(NULL, new, seed = TRUE, old_given = FALSE)$status, 0L)
  dup <- rbind(new, new[1, ])
  expect_identical(.cv_guard(NULL, dup, seed = TRUE, old_given = FALSE)$status, 1L)
})

test_that("guard: --seed with an old file is exit 2; an unreadable file is exit 3", {
  old <- .cv_pub()
  expect_identical(.cv_guard(old, old, seed = TRUE)$status, 2L)
  d <- withr::local_tempdir()
  writeLines("junk", file.path(d, "old.parquet"))
  newp <- .cv_put(old, "new.parquet", d)
  expect_identical(cv_guard_files(file.path(d, "old.parquet"), newp)$status, 3L)
})

test_that("what fetch writes passes the guard against what it read", {
  pub <- .cv_pub(to = as.Date("2026-04-12"))
  p <- .cv_put(pub)
  r <- .cv_run(p, .cv_tk(c("AAA", "BBB", "CCC")), .cv_fake())
  expect_identical(cv_guard_files(p, r$out)$status, 0L)
  seeded <- .cv_run(NULL, .cv_tk("AAA"), .cv_fake(), seed = TRUE)
  expect_identical(cv_guard_files(NULL, seeded$out, seed = TRUE)$status, 0L)
})

# ── the command line ────────────────────────────────────────────────
test_that("the command line: unknown command or argument is exit 2; guard end to end", {
  expect_identical(suppressMessages(.cv_main(character())), 2L)
  expect_identical(suppressMessages(.cv_main(c("nope"))), 2L)
  expect_identical(suppressMessages(.cv_main(c("fetch", "--bogus=1", "--out=x"))), 2L)
  expect_identical(suppressMessages(.cv_main(c("guard", "--old=x"))), 2L)             # --new is required
  d <- withr::local_tempdir()
  old <- .cv_put(.cv_pub(), "old.parquet", d)
  new <- .cv_put(.cv_pub(to = as.Date("2026-04-15")), "new.parquet", d)
  utils::capture.output(s <- .cv_main(c("guard", paste0("--old=", old), paste0("--new=", new))))
  expect_identical(s, 0L)
  bad <- .cv_put(.cv_pub()[-1, ], "bad.parquet", d)
  expect_identical(suppressMessages(.cv_main(c("guard", paste0("--old=", old), paste0("--new=", bad)))), 1L)
})

# ── coverage ────────────────────────────────────────────────────────
test_that("coverage names a token with fewer than 365 days, a gap, and no rows; a full token is silent", {
  full <- .cv_pub("AAA", from = as.Date("2025-04-15"), to = as.Date("2026-04-14"))
  expect_identical(nrow(full), 365L)
  gap <- .cv_pub("BBB")
  gap <- gap[!(gap$date >= as.Date("2026-04-05") & gap$date <= as.Date("2026-04-07")), ]
  tbl <- rbind(full, gap)
  cov <- cv_coverage(tbl, c("AAA", "BBB", "CCC"))
  expect_false(any(grepl("^AAA", cov)))
  expect_true(any(grepl("^BBB: 11 stored days \\(2026-04-01 to 2026-04-14\\); gap: 2026-04-05 to 2026-04-07", cov)))
  expect_true("CCC: no stored rows" %in% cov)
})

test_that("the printed run names the coverage lines on the command line", {
  tokf <- file.path(withr::local_tempdir(), "tokens.csv")
  utils::write.csv(.cv_tk("AAA"), tokf, row.names = FALSE)
  out <- file.path(withr::local_tempdir(), "new.parquet")
  fake <- .cv_fake()
  txt <- utils::capture.output(suppressMessages(.cv_main(c("fetch", "--seed", paste0("--out=", out), paste0("--tokens=", tokf)),
                                                         fetch_fn = fake$fn, sleep_fn = function(s) NULL, pace = 0, now = .cv_now)))
  expect_match(txt[1], "new rows: 365, restated rows: 0, file written: TRUE", fixed = TRUE)
})

# ── the token list ──────────────────────────────────────────────────
test_that("the committed token list has the 16 tokens, no duplicate and no empty value", {
  tk <- cv_read_tokens(here::here("data", "solana_volume_tokens.csv"))
  expect_identical(nrow(tk), 16L)
  expect_identical(tk$coingecko_id[tk$ticker == "JUP"], "jupiter-exchange-solana")
  expect_identical(tk$coingecko_id[tk$ticker == "KMNO"], "kamino")
  expect_false(anyDuplicated(tk$ticker) > 0L)
})

test_that("a bad token list aborts with class cv_bad_tokens", {
  f <- file.path(withr::local_tempdir(), "t.csv")
  writeLines(c("ticker,coingecko_id", "A,a", "A,b"), f)
  expect_error(cv_read_tokens(f), class = "cv_bad_tokens")
  writeLines(c("ticker,id", "A,a"), f)
  expect_error(cv_read_tokens(f), class = "cv_bad_tokens")
  expect_error(cv_read_tokens(file.path(dirname(f), "absent.csv")), class = "cv_bad_tokens")
})
