testthat::local_edition(3)
source(here::here("scripts", "fetch_hyperliquid.R"))
source(here::here("scripts", "hl_day_partitions.R"))

# One market's HTTP 429 must not block the other markets' 1-minute bars (#1121 item 3).
# Synthetic fixtures only, no network: the fetch runs through the REAL hl_make_post (so the three
# back-offs really happen, with a no-op sleep) against a fake post, and the publish runs through
# the REAL listing/download client against a local HTTP server (helper-hl-fake-hf-server.R).

.px <- function(name) {
  jsonlite::read_json(here::here("tests", "testthat", "fixtures", "hyperliquid", name), simplifyVector = FALSE)
}
.px_apm <- .px("allperpmetas.json")
.px_spot_meta <- .px("spotmeta.json")
.px_spot_ctx <- .px("spotmetaandassetctxs.json")
.px_dexs <- .px("perpdexs.json")
.px_core <- .px("meta_core.json")
.px_xyz <- .px("meta_xyz.json")

.px_coins <- c("BTC", "SOL", "xyz:TSLA")
.px_day <- "2026-11-30"
.px_end <- as.POSIXct("2026-11-30 12:00:00", tz = "UTC")
.px_start <- as.Date("2026-11-27")

# 3 closed one-minute bars of a market at 10:00 UTC, close = `px`.
.px_candles <- function(coin, px = 200) {
  t0 <- as.numeric(as.POSIXct("2026-11-30 10:00:00", tz = "UTC")) * 1000
  lapply(0:2, function(i) {
    t <- t0 + i * 60000
    list(t = t, T = t + 59999, s = coin, i = "1m", o = "1", h = "2", l = "0.5", c = as.character(px),
         v = "3", n = 4)
  })
}

# The wire: every type the run asks for. `limited` markets answer HTTP 429 on EVERY candle request.
.px_net <- function(limited = character()) {
  env <- new.env()
  env$tries <- list()
  fn <- function(body, ..., on_response = NULL) {
    switch(body$type,
      allPerpMetas = .px_apm,
      perpDexs = .px_dexs,
      spotMeta = .px_spot_meta,
      spotMetaAndAssetCtxs = .px_spot_ctx,
      metaAndAssetCtxs = if (is.null(body$dex)) .px_core else {
        list(.px_xyz, lapply(.px_xyz$universe, function(u) list(openInterest = "10.5", markPx = "100.25")))
      },
      candleSnapshot = {
        coin <- body$req$coin
        env$tries[[coin]] <- (env$tries[[coin]] %||% 0L) + 1L
        if (coin %in% limited) {
          cli::cli_abort(c("x" = "Hyperliquid rate limit (HTTP 429)"),
                         class = c("hl_rate_limited", "hl_source_unavailable"))
        }
        .px_candles(coin)
      },
      stop("unmocked type: ", body$type)
    )
  }
  list(fn = fn, env = env)
}

.px_run <- function(limited, out, seed = NULL) {
  net <- .px_net(limited)
  post <- hl_make_post(withr::local_tempdir(.local_envir = parent.frame()), pace = 1,
                       sleep_fn = function(s) invisible(NULL), post = net$fn)
  res <- suppressMessages(hl_run(post, out_dir = out, start = .px_start, end = .px_end,
                                 intervals = "1m", spot = FALSE, funding = FALSE,
                                 coins = .px_coins, seed = seed))
  list(res = res, tries = net$env$tries)
}

# The day file already on the hub: 5 older bars per market, close 50.
.px_old <- function() {
  tm <- as.POSIXct("2026-11-30 00:00:00", tz = "UTC") + (0:4) * 60
  do.call(rbind, lapply(.px_coins, function(cn) {
    data.frame(time = tm, dex = if (grepl(":", cn)) sub(":.*$", "", cn) else "", coin = cn,
               open = 50, high = 51, low = 49, close = 50, volume_base = 1, n_trades = 3,
               stringsAsFactors = FALSE)
  }))
}
.px_routes <- function(df) {
  rel_dir <- sprintf("hyperliquid/perp_1m/date=%s", .px_day)
  stats::setNames(
    list(list(list(status = 200L, body = .srv_list_json(file.path(rel_dir, "part.parquet")))),
         list(list(status = 200L, body = .parquet_raw(df)))),
    c(.srv_list_path(rel_dir), .srv_file_path(file.path(rel_dir, "part.parquet"))))
}
.px_publish <- function(out, old) {
  srv <- .fake_hf_server(.px_routes(old))
  st <- withr::local_tempdir(.local_envir = parent.frame())
  new <- as.data.frame(arrow::read_parquet(file.path(out, "perp_1m.parquet")))
  cl <- hl_drain_hf_client(hf_base = srv$base, backoff = function(i) 0)
  r <- hl_part_publish(cl, new, "perp_1m", st, work_dir = withr::local_tempdir(.local_envir = parent.frame()))
  list(r = r, stage = st, new = new)
}
.px_rows <- function(df, coin, cols) {
  x <- df[df$coin == coin, , drop = FALSE]
  x <- x[order(x$time), cols, drop = FALSE]
  lapply(x, as.vector)
}

test_that("one market limited on every try: the other two are staged, the limited one's day rows are untouched, exit 3 names it", {
  out <- withr::local_tempdir()
  run <- .px_run("SOL", out)
  res <- run$res

  # the market was tried the documented number of times, never more, and then skipped
  expect_identical(run$tries[["SOL"]], HL_429_MAX_ATTEMPTS)
  expect_identical(run$tries[["BTC"]], 1L)
  expect_identical(res$status, 3L)
  expect_identical(res$skipped, ":SOL")                       # the run's key is "<dex>:<coin>"
  expect_identical(res$n_done, 2L)

  # only the two good markets were written
  fetched <- arrow::read_parquet(file.path(out, "perp_1m.parquet"))
  expect_setequal(unique(fetched$coin), c("BTC", "xyz:TSLA"))

  # the exit code is 3 and the market is named
  expect_message(code <- hl_exit_report(res), "SKIPPED")
  expect_identical(code, 3L)
  expect_message(hl_exit_report(res), "SOL")

  # publish: the day file keeps every old SOL row byte for byte; the others gain the new bars
  old <- .px_old()
  p <- .px_publish(out, old)
  expect_identical(p$r$status, 0L)
  f <- file.path(p$stage, hl_part_path("perp_1m", .px_day))
  expect_true(file.exists(f))
  got <- as.data.frame(arrow::read_parquet(f))
  expect_identical(.px_rows(got, "SOL", names(old)), .px_rows(old, "SOL", names(old)))
  expect_equal(sum(got$coin == "SOL"), 5L)
  expect_equal(sum(got$coin == "BTC"), 5L + 3L)
  expect_equal(sum(got$coin == "xyz:TSLA"), 5L + 3L)
  expect_true(all(got$close[got$coin == "BTC" & got$time >= as.POSIXct("2026-11-30 10:00:00", tz = "UTC")] == 200))
})

test_that("all three markets succeed: exit 0, nothing skipped", {
  out <- withr::local_tempdir()
  run <- .px_run(character(), out)
  expect_identical(run$res$status, 0L)
  expect_length(run$res$skipped, 0L)
  expect_identical(run$res$n_done, 3L)
  fetched <- arrow::read_parquet(file.path(out, "perp_1m.parquet"))
  expect_setequal(unique(fetched$coin), .px_coins)
  expect_identical(suppressMessages(hl_exit_report(run$res)), 0L)
})

test_that("a stop after repeated limits names the markets that were never tried", {
  out <- withr::local_tempdir()
  net <- .px_net(.px_coins)                                   # every market limited
  post <- hl_make_post(withr::local_tempdir(), pace = 1, sleep_fn = function(s) invisible(NULL), post = net$fn)
  res <- suppressMessages(hl_run(post, out_dir = out, start = .px_start, end = .px_end, intervals = "1m",
                                 spot = FALSE, funding = FALSE, coins = .px_coins, max_rate_limited = 2L))
  expect_identical(res$status, 3L)
  expect_setequal(res$skipped, c(":BTC", ":SOL", "xyz:xyz:TSLA"))   # two failed, one never tried
})

test_that("the market order is shuffled by the seed: reproducible, different across seeds, state restored", {
  m <- data.frame(coin = paste0("M", 1:8), stringsAsFactors = FALSE)
  expect_identical(hl_shuffle_markets(m, NULL), m)
  expect_identical(hl_shuffle_markets(m, 123), hl_shuffle_markets(m, 123))
  orders <- vapply(1:20, function(s) paste(hl_shuffle_markets(m, s)$coin, collapse = ","), "")
  expect_gt(length(unique(orders)), 10L)
  expect_gt(length(unique(vapply(1:20, function(s) tail(hl_shuffle_markets(m, s)$coin, 1L), ""))), 3L)  # the last one changes
  expect_setequal(hl_shuffle_markets(m, 5)$coin, m$coin)                                             # nothing lost
  set.seed(42); a <- runif(1)
  set.seed(42); invisible(hl_shuffle_markets(m, 9)); b <- runif(1)
  expect_identical(a, b)                                                                              # global RNG untouched
  expect_error(hl_shuffle_markets(m, -1), class = "hl_bad_arg")
  expect_error(hl_shuffle_markets(m, 1.5), class = "hl_bad_arg")
  expect_error(hl_shuffle_markets(m, NA_real_), class = "hl_bad_arg")
  # a run id of CI size (about 1e10) is accepted
  expect_no_error(hl_shuffle_markets(m, 12345678901))
})
