testthat::local_edition(3)
source(here::here("scripts", "fetch_hyperliquid.R"))

# scripts/fetch_hyperliquid.R (#870, #1072). NO network (except the opt-in
# HD_TEST_LIVE=1 block): every call is mocked from trimmed REAL responses in
# tests/testthat/fixtures/hyperliquid/. Hyperliquid markets are PERPETUAL
# FUTURES and spot pairs, not tokenised shares.

.fx <- function(name) {
  jsonlite::read_json(
    here::here("tests", "testthat", "fixtures", "hyperliquid", name),
    simplifyVector = FALSE
  )
}
.candles <- .fx("candles_sol.json")
.funding <- .fx("funding_sol.json")
.meta_xyz <- .fx("meta_xyz.json")
.mac_core <- .fx("meta_core.json")  # real metaAndAssetCtxs payload: [meta, ctxs]
.meta_core <- .mac_core[[1]]
.dexs <- .fx("perpdexs.json")
.apm <- .fx("allperpmetas.json")            # BTC SOL MATIC(delisted) xyz:* flx:TSLA(delisted)
.spot_meta <- .fx("spotmeta.json")
.spot_ctx <- .fx("spotmetaandassetctxs.json")  # + 2 unlisted @N, 2 outcome #N
# What the mock serves for spotMeta: the fixture, with @3 pointed at tokens that the trimmed
# token list does resolve (3 = LICK, 0 = USDC). @3 is now fetched like every listed pair, and
# its real tokens (index 4) are not in the trimmed list: that would warn on every hl_run test.
.spot_meta_run <- .spot_meta
.spot_meta_run$universe[[3]]$tokens <- list(3L, 0L)
.h1 <- .fx("candles_btc_1h_inprogress.json")    # last bar is IN PROGRESS
.matic_1d <- .fx("candles_matic_1d.json")
.matic_1h <- .fx("candles_matic_1h.json")
.empty <- .fx("candles_empty.json")             # real `[]` reply
.f_offset <- .fx("funding_btc_offset.json")     # 2023-05-23T08:23:53Z row
.f_switch <- .fx("funding_btc_switch.json")     # 8h -> 1h switch

# A fetch time inside the last (in-progress) hourly bar.
.fetch_ms <- as.numeric(.h1[[length(.h1)]]$t) + 1
.end <- as.POSIXct(.fetch_ms / 1000, origin = "1970-01-01", tz = "UTC")

# Mock endpoint. Core metaAndAssetCtxs is the real fixture; the builder-dex
# ctxs are SYNTHETIC (no real fixture) and only exercise the parser shape.
.mock_post <- function(overrides = list()) {
  function(body) {
    if (!is.null(overrides[[body$type]])) return(overrides[[body$type]](body))
    switch(body$type,
      allPerpMetas = .apm,
      perpDexs = .dexs,
      spotMeta = .spot_meta_run,
      spotMetaAndAssetCtxs = .spot_ctx,
      metaAndAssetCtxs = if (is.null(body$dex)) .mac_core else {
        list(.meta_xyz, lapply(.meta_xyz$universe, function(u)
          list(openInterest = "10.5", markPx = "100.25")))
      },
      candleSnapshot = {
        src <- if (body$req$interval == "1h") .h1 else .candles
        Filter(function(r) r$t >= body$req$startTime, src)
      },
      fundingHistory = Filter(function(r) r$time >= body$startTime, .funding),
      stop("unmocked type: ", body$type)
    )
  }
}
.no_sleep <- function(s) invisible(NULL)
.run <- function(post, out, ...) {
  suppressMessages(hl_run(post, out_dir = out, end = .end, ...))
}

# ── existing behaviour (#870) ──────────────────────────────────────

test_that("dex list: null entry is core, wallet fields are not required", {
  expect_equal(hl_parse_dexs(.dexs)[1], "")
  expect_true("xyz" %in% hl_parse_dexs(.dexs))
})

test_that("universe parse keeps listed coin and strips dex prefix", {
  m <- hl_parse_universe(.meta_xyz, "xyz")
  expect_true("xyz:TSLA" %in% m$coin)
  expect_equal(m$symbol[m$coin == "xyz:TSLA"], "TSLA")
  core <- hl_parse_universe(.meta_core, "")
  expect_true("BTC" %in% core$symbol)
  expect_equal(core$symbol, core$coin)
})

test_that("empty market list fails (falsifiable negative)", {
  expect_error(hl_parse_universe(list(universe = list()), "xyz"),
               class = "hl_empty_markets")
  expect_error(hl_parse_universe(list(), ""), class = "hl_empty_markets")
})

test_that("candles parse to a typed daily frame", {
  d <- hl_parse_candles(.candles, "", "SOL")
  expect_equal(nrow(d), length(.candles))
  expect_s3_class(d$date, "Date")
  expect_equal(d$date[1], as.Date("2025-11-01"))  # t = 1761955200000
  expect_true(all(d$instrument_type == "perp"))
  expect_true(all(d$source == "hyperliquid"))
  expect_type(d$close, "double")
  expect_equal(d$close[1], 186.31)
})

test_that("a candle missing a required field errors (no c)", {
  bad <- lapply(.candles, function(r) { r$c <- NULL; r })
  expect_error(hl_parse_candles(bad, "", "SOL"), "missing required field")
})

test_that("non-numeric candle value errors rather than becoming NA", {
  bad <- .candles
  bad[[1]]$o <- "not-a-number"
  expect_error(hl_parse_candles(bad, "", "SOL"), "Non-numeric")
})

test_that("volume_base is the raw base volume, not quote volume", {
  d <- hl_parse_candles(.candles, "", "SOL")
  expect_equal(d$volume_base, as.numeric(vapply(.candles, `[[`, "", "v")))
  expect_false(any(c("volume_quote", "volume", "notional") %in% names(d)))
  # Falsification: if volume were mistaken for notional (v * close) it differs.
  expect_false(isTRUE(all.equal(d$volume_base, d$volume_base * d$close)))
})

test_that("funding aggregates hourly rows per UTC date with hour counts", {
  f <- hl_parse_funding_daily(.funding, "", "SOL")
  expect_equal(sum(f$n_hours), length(.funding))
  expect_equal(sum(f$funding_sum),
               sum(as.numeric(vapply(.funding, `[[`, "", "fundingRate"))))
  expect_true(all(f$n_hours <= 24L))
  expect_equal(f$date[1], as.Date("2025-11-01"))
})

test_that("funding record missing fundingRate errors", {
  bad <- lapply(.funding, function(r) { r$fundingRate <- NULL; r })
  expect_error(hl_parse_funding_daily(bad, "", "SOL"), "missing required field")
})

test_that("OI snapshot carries fetched_at and rejects length mismatch", {
  post <- .mock_post()
  mac <- post(list(type = "metaAndAssetCtxs", dex = "xyz"))
  s <- hl_parse_oi_snapshot(mac, "xyz", "2026-11-01 00:00:00 UTC")
  expect_true(all(s$fetched_at == "2026-11-01 00:00:00 UTC"))
  expect_equal(nrow(s), length(.meta_xyz$universe))
  mac[[2]] <- mac[[2]][-1]
  expect_error(hl_parse_oi_snapshot(mac, "xyz", "t"), "differ")
})

test_that("funding paging stops on a non-advancing page (no infinite loop)", {
  stuck <- function(body) .funding[1:3]  # always returns the same full page
  expect_error(
    hl_fetch_funding("SOL", 0, 4e12, stuck, page_max = 3L),
    class = "hl_paging_stalled"
  )
})

test_that("funding paging advances across pages and collects every record", {
  post <- function(body) Filter(function(r) r$time >= body$startTime, .funding)
  out <- hl_fetch_funding("SOL", 0, 4e12, post, page_max = 2L)
  expect_equal(length(unique(vapply(out, function(r) r$time, numeric(1)))),
               length(.funding))
})

test_that("upsert twice gives no duplicate rows and new values win", {
  p <- withr::local_tempfile(fileext = ".parquet")
  d <- hl_parse_candles(.candles, "", "SOL")
  hl_upsert(d, p, c("dex", "coin", "date"))
  d2 <- d; d2$close[1] <- 999
  hl_upsert(d2, p, c("dex", "coin", "date"))
  got <- arrow::read_parquet(p)
  expect_equal(nrow(got), nrow(d))
  expect_false(anyDuplicated(got[c("dex", "coin", "date")]) > 0)
  expect_equal(got$close[got$date == d$date[1]], 999)
})

test_that("hl_run happy path writes every table, status 0", {
  out <- withr::local_tempdir()
  res <- .run(.mock_post(), out)
  expect_equal(res$status, 0L)
  daily <- arrow::read_parquet(file.path(out, "perp_daily.parquet"))
  expect_true(all(c("", "xyz") %in% daily$dex))
  for (f in c("perp_hourly", "spot_daily", "spot_hourly", "perp_funding_daily",
              "perp_funding", "perp_oi_snapshot")) {
    expect_true(file.exists(file.path(out, paste0(f, ".parquet"))), info = f)
  }
  # idempotent re-run
  res2 <- .run(.mock_post(), out)
  expect_equal(nrow(arrow::read_parquet(file.path(out, "perp_daily.parquet"))),
               nrow(daily))
})

test_that("source unreachable is INDETERMINATE (3), writes nothing", {
  out <- withr::local_tempdir()
  down <- function(body) hl_unavailable("connection refused")
  res <- suppressMessages(hl_run(down, out_dir = out))
  expect_equal(res$status, 3L)
  expect_length(list.files(out), 0L)
})

test_that("empty market list is INDETERMINATE (3), not 'no data'", {
  out <- withr::local_tempdir()
  post <- .mock_post(list(allPerpMetas = function(body) list()))
  res <- suppressMessages(hl_run(post, out_dir = out))
  expect_equal(res$status, 3L)
  expect_length(list.files(out), 0L)
})

test_that("every market failing as unavailable after listing is status 3", {
  out <- withr::local_tempdir()
  post <- .mock_post(list(
    candleSnapshot = function(body) hl_unavailable("HTTP 429"),
    metaAndAssetCtxs = function(body) hl_unavailable("HTTP 429")
  ))
  res <- suppressMessages(hl_run(post, out_dir = out))
  expect_equal(res$status, 3L)
})

test_that("per-market failure is isolated: others written, status 1", {
  out <- withr::local_tempdir()
  base <- .mock_post()
  post <- function(body) {
    if (body$type == "candleSnapshot" && body$req$coin == "xyz:TSLA") {
      cli::cli_abort("boom")
    }
    base(body)
  }
  res <- .run(post, out)
  expect_equal(res$status, 1L)
  expect_equal(res$failed$item, "xyz:xyz:TSLA")
  daily <- arrow::read_parquet(file.path(out, "perp_daily.parquet"))
  expect_false("xyz:TSLA" %in% daily$coin)
  expect_true("BTC" %in% daily$coin)
})

# ── Phase 1 (#1072): interval ──────────────────────────────────────

test_that("an unknown interval aborts (snapshot)", {
  expect_snapshot(error = TRUE, hl_fetch_candles("BTC", 0, 1e12, interval = "8h"))
  expect_snapshot(error = TRUE, hl_parse_candles(.candles, "", "SOL", interval = "3m"))
  expect_error(hl_fetch_candles("BTC", 0, 1e12, interval = "8h"),
               class = "hl_bad_interval")
  # Red/green: the allowed intervals do not abort.
  post <- function(body) list()
  expect_no_error(hl_fetch_candles("BTC", 0, 1e12, post, interval = "15m"))
  expect_no_error(hl_fetch_candles("BTC", 0, 1e12, post, interval = "1h"))
  expect_no_error(hl_fetch_candles("BTC", 0, 1e12, post, interval = "1d"))
})

test_that("candles are ONE request per market per interval, start = end - 5000 bars", {
  seen <- list()
  post <- function(body) { seen[[length(seen) + 1L]] <<- body; list() }
  end_ms <- 1.8e12
  hl_fetch_candles("BTC", 0, end_ms, post, interval = "1h")
  expect_length(seen, 1L)
  expect_equal(seen[[1]]$req$startTime, end_ms - HL_CANDLE_PAGE_MAX * 3600000)
  expect_equal(seen[[1]]$req$interval, "1h")
  # a start later than the retained window wins; a delisted market is not clamped
  hl_fetch_candles("BTC", end_ms - 1000, end_ms, post, interval = "1h")
  expect_equal(seen[[2]]$req$startTime, end_ms - 1000)
  hl_fetch_candles("MATIC", 5, end_ms, post, interval = "1h", clamp = FALSE)
  expect_equal(seen[[3]]$req$startTime, 5)
})

test_that("hourly bars key on UTC `time`; daily on `date`", {
  h <- hl_parse_candles(.h1, "", "BTC", "1h")
  expect_s3_class(h$time, "POSIXct")
  expect_false("date" %in% names(h))
  expect_equal(attr(h$time, "tzone"), "UTC")
  expect_equal(as.numeric(h$time[1]) * 1000, as.numeric(.h1[[1]]$t))
  expect_true("date" %in% names(hl_parse_candles(.candles, "", "SOL", "1d")))
})

test_that("an unknown instrument type aborts (snapshot)", {
  expect_snapshot(error = TRUE,
                  hl_parse_candles(.candles, "", "SOL", instrument_type = "future"))
  expect_equal(unique(hl_parse_candles(.candles, "", "@1", instrument_type = "spot")$instrument_type),
               "spot")
})

# ── bar fields ─────────────────────────────────────────────────────

test_that("n and T are parsed; traded = n > 0; pre-launch bars are kept", {
  bars <- .candles
  bars[[1]]$n <- 0; bars[[1]]$v <- "0.0"   # pre-launch shape
  d <- hl_parse_candles(bars, "", "SOL")
  expect_equal(nrow(d), length(bars))           # kept, not dropped
  expect_false(d$traded[1])
  expect_true(all(d$traded[-1]))
  expect_equal(d$n_trades[2], 122993)
  expect_equal(as.numeric(d$close_time[1]) * 1000, 1762041599999)
  # Red: a bar missing `n` is an error, not an assumed trade count
  nob <- lapply(.candles, function(r) { r$n <- NULL; r })
  expect_error(hl_parse_candles(nob, "", "SOL"), "missing required field")
})

test_that("the in-progress bar is dropped and counted", {
  dp <- hl_drop_in_progress(.h1, .fetch_ms)
  expect_equal(dp$n_dropped, 1L)
  expect_equal(length(dp$kept), length(.h1) - 1L)
  expect_true(all(vapply(dp$kept, function(r) as.numeric(r$T), 1) <= .fetch_ms))
  # Red: a fetch time after every close drops nothing (the guard can go red)
  expect_equal(hl_drop_in_progress(.h1, 4e12)$n_dropped, 0L)
})

test_that("hl_run reports dropped in-progress bars and stores none of them", {
  out <- withr::local_tempdir()
  res <- .run(.mock_post(), out)
  expect_gt(res$n_in_progress_dropped, 0L)
  h <- arrow::read_parquet(file.path(out, "perp_hourly.parquet"))
  expect_true(all(as.numeric(h$close_time) * 1000 <= .fetch_ms))
})

# ── empty reply / null reply ───────────────────────────────────────

test_that("the real `[]` reply parses to zero rows", {
  expect_length(.empty, 0L)
  expect_equal(nrow(hl_parse_candles(.empty, "", "BTC", "1h")), 0L)
})

test_that("`[]` for a listed live market is INDETERMINATE, never a silent success", {
  out <- withr::local_tempdir()
  base <- .mock_post()
  post <- function(body) {
    if (body$type == "candleSnapshot" && body$req$coin == "BTC") return(.empty)
    base(body)
  }
  res <- .run(post, out)
  expect_equal(res$status, 3L)
  expect_true(":BTC" %in% res$failed$item)
  expect_match(res$failed$reason[res$failed$item == ":BTC"], "empty candle reply")
  # others were still written
  expect_true("SOL" %in% arrow::read_parquet(file.path(out, "perp_daily.parquet"))$coin)
  expect_snapshot(error = TRUE, hl_empty_reply("candle", "BTC"))
})

test_that("`[]` for a DELISTED market is not flagged (its window is outside retention)", {
  out <- withr::local_tempdir()
  base <- .mock_post()
  post <- function(body) {
    if (body$type %in% c("candleSnapshot", "fundingHistory") &&
        (body$req$coin %||% body$coin) == "MATIC") return(.empty)
    base(body)
  }
  res <- .run(post, out)
  expect_equal(res$status, 0L)
})

test_that("a delisted market is fetched with its own start, a live one is clamped", {
  starts <- list()
  base <- .mock_post()
  post <- function(body) {
    if (body$type == "candleSnapshot" && body$req$interval == "1h") {
      starts[[body$req$coin]] <<- body$req$startTime
    }
    base(body)
  }
  .run(post, withr::local_tempdir())
  start_ms <- as.numeric(as.POSIXct(as.Date("2023-01-01"), tz = "UTC")) * 1000
  expect_equal(starts[["MATIC"]], start_ms)
  expect_gt(starts[["BTC"]], start_ms)
})

# ── delisted funding cap (owner decision on #1075) ─────────────────

# Records every fundingHistory request body, keyed by coin.
.funding_spy <- function(base = .mock_post(), candle_override = NULL) {
  env <- new.env()
  env$bodies <- list()
  post <- function(body) {
    if (body$type == "fundingHistory") {
      env$bodies[[body$coin]] <- c(env$bodies[[body$coin]], list(body))
    }
    if (body$type == "candleSnapshot" && !is.null(candle_override)) {
      r <- candle_override(body)
      if (!is.null(r)) return(r)
    }
    base(body)
  }
  list(post = post, env = env)
}

test_that("last traded close is the close time of the last bar with n > 0", {
  d <- hl_parse_candles(.candles, "", "SOL")
  expect_equal(hl_last_traded_close_ms(d), as.numeric(.candles[[length(.candles)]]$T))
  d$traded[nrow(d)] <- FALSE   # a trailing zero-trade bar is not the last traded one
  expect_equal(hl_last_traded_close_ms(d), as.numeric(.candles[[length(.candles) - 1L]]$T))
  d$traded <- FALSE
  expect_true(is.na(hl_last_traded_close_ms(d)))
  expect_true(is.na(hl_last_traded_close_ms(hl_empty_daily())))
})

test_that("a delisted market's funding endTime is its last traded bar close; a live one's is now", {
  spy <- .funding_spy()
  res <- .run(spy$post, withr::local_tempdir())
  daily <- hl_parse_candles(.candles, "", "MATIC")
  daily <- daily[as.numeric(daily$close_time) * 1000 <= .fetch_ms, ]
  expected <- hl_last_traded_close_ms(daily)
  expect_false(is.na(expected))
  expect_lt(expected, floor(as.numeric(.end) * 1000))   # the cap is below "now"
  for (cn in c("MATIC", "flx:TSLA")) {
    b <- spy$env$bodies[[cn]]
    expect_length(b, 1L)
    expect_equal(b[[1]]$endTime, expected, info = cn)
  }
  # live markets are unchanged: endTime = the run's end time
  for (cn in c("BTC", "SOL", "xyz:TSLA")) {
    expect_equal(spy$env$bodies[[cn]][[1]]$endTime, floor(as.numeric(.end) * 1000),
                 info = cn)
  }
  expect_equal(res$n_funding_capped, 2L)
  expect_equal(res$n_funding_no_traded_bar, 0L)
  expect_setequal(res$funding_cap$item[res$funding_cap$cap == "capped"],
                  c(":MATIC", "flx:flx:TSLA"))
})

test_that("daily bars are requested before funding for a delisted market", {
  order_seen <- character()
  base <- .mock_post()
  post <- function(body) {
    who <- body$coin %||% body$req$coin
    if (identical(who, "MATIC")) order_seen <<- c(order_seen, body$req$interval %||% body$type)
    base(body)
  }
  .run(post, withr::local_tempdir())
  expect_equal(order_seen, c("1d", "1h", "fundingHistory"))
})

test_that("a delisted market with no traded bar gets no funding request and is reported", {
  zero <- lapply(.candles, function(r) { r$n <- 0; r$v <- "0.0"; r })
  spy <- .funding_spy(candle_override = function(body) {
    if (body$req$coin == "MATIC" && body$req$interval == "1d") zero else NULL
  })
  out <- withr::local_tempdir()
  expect_message(res <- hl_run(spy$post, out_dir = out, end = .end),
                 "1 delisted market with no traded bar")
  expect_null(spy$env$bodies[["MATIC"]])            # no funding request at all
  expect_length(spy$env$bodies[["flx:TSLA"]], 1L)    # the other delisted one still capped
  expect_equal(res$n_funding_no_traded_bar, 1L)
  expect_equal(res$n_funding_capped, 1L)
  expect_equal(res$status, 0L)                       # not a failure, not INDETERMINATE
  expect_equal(res$funding_cap$cap[res$funding_cap$item == ":MATIC"], "no_traded_bar")
  fr <- arrow::read_parquet(file.path(out, "perp_funding.parquet"))
  expect_false("MATIC" %in% fr$coin)
})

test_that("snapshot: funding cap table (capped delisted markets)", {
  res <- .run(.mock_post(), withr::local_tempdir())
  expect_snapshot(print(res$funding_cap, row.names = FALSE))
  expect_snapshot(print(res[c("n_funding_capped", "n_funding_no_traded_bar")]))
})

test_that("snapshot: funding cap table (delisted market with no traded bar)", {
  zero <- lapply(.candles, function(r) { r$n <- 0; r$v <- "0.0"; r })
  spy <- .funding_spy(candle_override = function(body) {
    if (body$req$coin == "MATIC" && body$req$interval == "1d") zero else NULL
  })
  res <- .run(spy$post, withr::local_tempdir())
  expect_snapshot(print(res$funding_cap, row.names = FALSE))
})

test_that("a delisted market's cap still works when 1d is not among the stored intervals", {
  spy <- .funding_spy()
  .run(spy$post, withr::local_tempdir(), intervals = "1h")
  daily <- hl_parse_candles(.candles, "", "MATIC")
  daily <- daily[as.numeric(daily$close_time) * 1000 <= .fetch_ms, ]
  expect_equal(spy$env$bodies[["MATIC"]][[1]]$endTime, hl_last_traded_close_ms(daily))
})

test_that("a `null` reply (unknown coin) is an error, not an empty window (snapshot)", {
  expect_snapshot(error = TRUE, hl_fetch_candles("NOSUCH", 0, 1e12, function(b) NULL))
  expect_error(hl_fetch_candles("NOSUCH", 0, 1e12, function(b) NULL),
               class = "hl_null_reply")
  expect_error(hl_fetch_funding("NOSUCH", 0, 1e12, function(b) NULL),
               class = "hl_null_reply")
})

# ── market classes ─────────────────────────────────────────────────

test_that("coins are classified by prefix AND universe membership", {
  un <- c("PURR/USDC", "@1")
  got <- hl_classify_coin(c("BTC", "xyz:TSLA", "PURR/USDC", "@1", "@999", "#363660"), un)
  expect_equal(got, c("main_perp", "builder_perp", "spot_pair", "spot_pair",
                      "spot_unlisted", "outcome"))
  expect_true(all(got %in% HL_MARKET_CLASSES))
  # Red: the same `@1` is unlisted once it leaves the universe
  expect_equal(hl_classify_coin("@1", "PURR/USDC"), "spot_unlisted")
})

test_that("an unrecognised market form aborts (snapshot)", {
  expect_snapshot(error = TRUE, hl_classify_coin("weird thing!"))
  expect_snapshot(error = TRUE, hl_classify_coin("PURR/USDC", character()))
  expect_error(hl_classify_coin("#abc"), class = "hl_unknown_market_class")
})

test_that("allPerpMetas parses to perps with the delisted flag and exchange", {
  p <- hl_parse_perp_markets(.apm)
  expect_equal(p$market_class[p$coin == "BTC"], "main_perp")
  expect_equal(p$market_class[p$coin == "xyz:TSLA"], "builder_perp")
  expect_equal(p$dex[p$coin == "xyz:TSLA"], "xyz")
  expect_equal(p$dex[p$coin == "BTC"], "")
  expect_true(p$is_delisted[p$coin == "MATIC"])
  expect_true(p$is_delisted[p$coin == "flx:TSLA"])
  expect_false(p$is_delisted[p$coin == "BTC"])
  expect_true(all(p$instrument_type == "perp"))
})

test_that("allPerpMetas guards abort on empty or non-perp input (snapshot)", {
  expect_snapshot(error = TRUE, hl_parse_perp_markets(list()))
  expect_snapshot(error = TRUE, hl_parse_perp_markets(list(list(universe = list()))))
  expect_snapshot(error = TRUE,
                  hl_parse_perp_markets(list(list(universe = list(list(name = "@1"))))))
})

test_that("spot markets: universe pairs, 24h volume, out-of-scope counted", {
  s <- hl_parse_spot_markets(.spot_meta, .spot_ctx)
  expect_setequal(s$markets$coin, c("PURR/USDC", "@1", "@3"))
  expect_true(all(s$markets$instrument_type == "spot"))
  expect_true(s$markets$traded_24h[s$markets$coin == "@1"])
  expect_false(s$markets$traded_24h[s$markets$coin == "@3"])
  oos <- stats::setNames(s$out_of_scope$n, s$out_of_scope$market_class)
  expect_equal(oos[["spot_unlisted"]], 2L)
  expect_equal(oos[["outcome"]], 2L)
})

test_that("spot contexts are joined by coin, never by position", {
  base <- hl_parse_spot_markets(.spot_meta, .spot_ctx)$markets
  rev_ctx <- list(.spot_ctx[[1]], rev(.spot_ctx[[2]]))   # contexts in reverse order
  shuf <- hl_parse_spot_markets(.spot_meta, rev_ctx)$markets
  expect_false(identical(vapply(rev_ctx[[2]], `[[`, "", "coin")[1:3],
                         vapply(.spot_ctx[[2]], `[[`, "", "coin")[1:3]))
  expect_equal(shuf$day_ntl_vlm[match(base$coin, shuf$coin)], base$day_ntl_vlm)
  expect_equal(base$day_ntl_vlm[base$coin == "@1"], 112097.170272)
  # Red: a positional join of the reversed contexts would give @1 another volume
  pos <- hl_num(lapply(rev_ctx[[2]], `[[`, "dayNtlVlm"), "x")[seq_len(nrow(base))]
  expect_false(isTRUE(all.equal(pos, base$day_ntl_vlm)))
})

test_that("spot guards abort on empty universe or bad payload (snapshot)", {
  expect_snapshot(error = TRUE, hl_parse_spot_markets(list(universe = list()), .spot_ctx))
  expect_snapshot(error = TRUE, hl_parse_spot_markets(.spot_meta, list(1, 2, 3)))
})

test_that("hl_run writes spot bars as instrument_type spot, for EVERY listed pair (#1099)", {
  out <- withr::local_tempdir()
  res <- .run(.mock_post(), out)
  sp <- arrow::read_parquet(file.path(out, "spot_daily.parquet"))
  expect_true(all(sp$instrument_type == "spot"))
  expect_setequal(unique(sp$coin), c("PURR/USDC", "@1", "@3"))   # @3 has zero 24h volume: still fetched
  expect_equal(res$out_of_scope$n[res$out_of_scope$market_class == "outcome"], 2L)
  pd <- arrow::read_parquet(file.path(out, "perp_daily.parquet"))
  expect_true(all(pd$instrument_type == "perp"))
})

test_that("delisted markets are fetched but flagged", {
  out <- withr::local_tempdir()
  .run(.mock_post(), out)
  pd <- arrow::read_parquet(file.path(out, "perp_daily.parquet"))
  expect_true(all(pd$is_delisted[pd$coin == "MATIC"]))
  expect_true(all(pd$is_delisted[pd$coin == "flx:TSLA"]))
  expect_false(any(pd$is_delisted[pd$coin == "BTC"]))
  expect_equal(unique(pd$market_class[pd$coin == "xyz:TSLA"]), "builder_perp")
})

# ── raw funding ────────────────────────────────────────────────────

test_that("raw funding keeps every row and reads 8h -> 1h from the gaps", {
  f <- hl_parse_funding_raw(.f_switch, "", "BTC")
  expect_equal(nrow(f), length(.f_switch))
  expect_setequal(f$interval_hours, c(8, 1))
  switch_time <- as.POSIXct("2023-06-08 00:00:30", tz = "UTC")
  expect_true(all(f$interval_hours[f$time < switch_time] == 8))
  expect_true(all(f$interval_hours[f$time > switch_time] == 1))
  expect_equal(f$rate_per_hour, f$funding_rate / f$interval_hours)
  expect_true(all(is.finite(f$premium)))
  expect_false(anyDuplicated(f[c("coin", "time_ms")]) > 0)
})

test_that("a funding offset past the hour above the threshold is FLAGGED, not floored", {
  f <- hl_parse_funding_raw(.f_offset, "", "BTC")
  expect_equal(nrow(f), 3L)                    # not dropped
  expect_equal(f$offset_outlier, c(FALSE, TRUE, FALSE))
  expect_equal(f$offset_min[2], 23.9, tolerance = 0.01)   # 08:23:53 -> not floored
  expect_equal(f$time_ms[2], 1684830233040)
  expect_equal(f$interval_hours, c(8, 8, 8))   # a 24 min offset does not change it
  # Red: the switch slice (rows ms past the hour) flags nothing
  expect_false(any(hl_parse_funding_raw(.f_switch, "", "BTC")$offset_outlier))
})

test_that("a single funding row has no gap: interval and rate_per_hour are NA", {
  f <- hl_parse_funding_raw(.f_offset[2], "", "BTC")
  expect_true(is.na(f$interval_hours))
  expect_true(is.na(f$rate_per_hour))
})

test_that("duplicate (coin, time) funding rows abort (snapshot)", {
  expect_snapshot(error = TRUE,
                  hl_parse_funding_raw(c(.f_offset, .f_offset[2]), "", "BTC"))
  expect_error(hl_parse_funding_raw(c(.f_offset, .f_offset[2]), "", "BTC"),
               class = "hl_duplicate_keys")
})

test_that("paging that repeats a boundary row aborts (snapshot)", {
  k <- 0L
  post <- function(body) {
    k <<- k + 1L
    switch(k, .funding[1:2], .funding[2:3], list())  # row 2 repeats
  }
  expect_snapshot(error = TRUE,
                  hl_fetch_funding("SOL", 0, 4e12, post, page_max = 2L))
  # Green: a clean pager (start = last time + 1) yields no duplicates
  clean <- function(body) Filter(function(r) r$time >= body$startTime, .funding)
  out <- hl_fetch_funding("SOL", 0, 4e12, clean, page_max = 2L)
  expect_false(anyDuplicated(vapply(out, function(r) r$time, 1)) > 0)
})

# ── "NaN" premium (#1072): the API sends the literal string "NaN" ───
# Only `premium`, only the exact spelling "NaN" (the 34 raw occurrences are all
# `"premium":"NaN"`); every other bad value still aborts.
.nan_prem <- function(value) {
  x <- .f_switch[1:3]
  x[[2]]$premium <- value
  x
}

test_that("a \"NaN\" premium parses to NA and the row is kept", {
  f <- hl_parse_funding_raw(.nan_prem("NaN"), "", "BTC")
  expect_equal(nrow(f), 3L)
  expect_equal(is.na(f$premium), c(FALSE, TRUE, FALSE))
  expect_true(all(is.finite(f$funding_rate)))
  # the daily sums do not read premium and are unaffected
  d <- hl_parse_funding_daily(.nan_prem("NaN"), "", "BTC")
  expect_true(all(is.finite(d$funding_sum)))
})

test_that("any other non-numeric premium still aborts (falsifiable)", {
  for (bad in c("abc", "nan ", "nan", "NAN", "", "Inf")) {
    expect_error(hl_parse_funding_raw(.nan_prem(bad), "", "BTC"),
                 "Non-numeric value in", info = sprintf("[%s]", bad))
  }
})

test_that("\"NaN\" is accepted ONLY for premium, not fundingRate or candles", {
  x <- .f_switch[1:3]
  x[[2]]$fundingRate <- "NaN"
  expect_error(hl_parse_funding_raw(x, "", "BTC"), "Non-numeric value in")
  expect_error(hl_parse_funding_daily(x, "", "BTC"), "Non-numeric value in")
  expect_error(hl_num("NaN", "x"), "Non-numeric value in")
  expect_equal(hl_num(c("1.5", "NaN"), "x", nan_ok = TRUE), c(1.5, NA))
})

test_that("hl_run counts NaN-premium rows and stores them as NA", {
  base <- .mock_post()
  post <- function(body) {
    if (body$type == "fundingHistory") {
      r <- base(body)
      r[[2]]$premium <- "NaN"
      return(r)
    }
    base(body)
  }
  out <- withr::local_tempdir()
  res <- .run(post, out)
  expect_equal(res$status, 0L)
  raw <- arrow::read_parquet(file.path(out, "perp_funding.parquet"))
  expect_gt(res$n_premium_nan, 0L)
  expect_equal(res$n_premium_nan, sum(is.na(raw$premium)))
  # clean data: the count is exactly zero (red reachable both ways)
  clean <- .run(.mock_post(), withr::local_tempdir())
  expect_equal(clean$n_premium_nan, 0L)
})

test_that("hl_run writes the raw funding table beside the daily sums", {
  out <- withr::local_tempdir()
  .run(.mock_post(), out)
  raw <- arrow::read_parquet(file.path(out, "perp_funding.parquet"))
  expect_gt(nrow(raw), 0L)
  expect_false(anyDuplicated(raw[c("dex", "coin", "time_ms")]) > 0)
  expect_true(all(c("interval_hours", "rate_per_hour", "offset_outlier") %in% names(raw)))
})

# ── raw JSON, append-only ──────────────────────────────────────────

test_that("raw responses are dated, tagged, and never overwritten", {
  d <- withr::local_tempdir()
  body <- list(type = "candleSnapshot", req = list(coin = "xyz:TSLA", interval = "1h"))
  t0 <- as.POSIXct("2026-11-15 10:00:00", tz = "UTC")
  p1 <- hl_save_raw(body, "[1]", d, t0)
  p2 <- hl_save_raw(body, "[2]", d, t0)
  p3 <- hl_save_raw(body, "[3]", d, t0)
  expect_equal(basename(dirname(p1)), "2026-11-15")
  expect_equal(basename(p1), "candleSnapshot_xyz_TSLA_1h.json")
  expect_length(unique(c(p1, p2, p3)), 3L)
  .read_raw <- function(p) rawToChar(readBin(p, "raw", file.size(p)))
  expect_equal(.read_raw(p1), "[1]")   # first file untouched
  expect_equal(.read_raw(p2), "[2]")
  expect_equal(.read_raw(p3), "[3]")
})

test_that("coin tags are filesystem safe", {
  expect_equal(hl_file_tag("@107"), "at107")
  expect_equal(hl_file_tag("PURR/USDC"), "PURR_USDC")
  expect_equal(hl_file_tag("#363660"), "hash363660")
})

test_that("hl_make_post records the raw text of every real response", {
  d <- withr::local_tempdir()
  post <- hl_make_post(d, sleep_fn = .no_sleep)
  got <- httr2::with_mocked_responses(
    function(req) httr2::response(status_code = 200,
                                  headers = list(`Content-Type` = "application/json"),
                                  body = charToRaw('{"a":1}')),
    post(list(type = "spotMeta"))
  )
  expect_equal(got$a, 1)
  f <- list.files(d, recursive = TRUE, full.names = TRUE)
  expect_length(f, 1L)
  expect_match(basename(f), "^spotMeta_all_na\\.json$")
  expect_equal(rawToChar(readBin(f, "raw", file.size(f))), '{"a":1}')
})

test_that("data/raw/ is gitignored (raw data is never committed)", {
  gi <- readLines(here::here(".gitignore"))
  expect_true("data/raw/" %in% gi)
})

# ── opt-in live test ───────────────────────────────────────────────

test_that("LIVE: hourly BTC candles come back and the in-progress bar is detectable", {
  skip_if_not(identical(Sys.getenv("HD_TEST_LIVE"), "1"), "HD_TEST_LIVE != 1")
  now_ms <- floor(as.numeric(Sys.time()) * 1000)
  x <- hl_fetch_candles("BTC", 0, now_ms, hl_post, interval = "1h")
  expect_gt(length(x), 100L)
  expect_gte(hl_drop_in_progress(x, now_ms)$n_dropped, 1L)
})

# ── output-shape snapshots (parsers on real fixtures) ───────────────
# These pin the exact parsed shape so an accidental schema or value drift is
# a visible diff, not a silent change.

test_that("snapshot: perp market table from allPerpMetas", {
  .nm <- c("pair_name", "base_token", "quote_token")   # G1 columns: own tests below
  expect_snapshot(print(hl_parse_perp_markets(.apm)[setdiff(names(hl_parse_perp_markets(.apm)), .nm)]))
})

test_that("snapshot: spot market table and out-of-scope counts", {
  s <- hl_parse_spot_markets(.spot_meta, .spot_ctx)
  expect_snapshot(print(s$markets[setdiff(names(s$markets),
                                          c("pair_name", "base_token", "quote_token"))]))
  expect_snapshot(print(s$out_of_scope))
})

test_that("snapshot: hourly bars incl. n_trades, traded and close_time", {
  h <- hl_parse_candles(.h1, "", "BTC", "1h")
  expect_snapshot(print(h[c("time", "coin", "open", "close", "n_trades", "traded", "close_time")]))
})

test_that("snapshot: delisted MATIC daily and hourly bars", {
  expect_snapshot(print(hl_parse_candles(.matic_1d, "", "MATIC")[c("date", "close", "n_trades", "traded")]))
  expect_snapshot(print(hl_parse_candles(.matic_1h, "", "MATIC", "1h")[c("time", "close", "traded")]))
})

test_that("snapshot: funding offset slice keeps and flags the 24-minute row", {
  f <- hl_parse_funding_raw(.f_offset, "", "BTC")
  expect_snapshot(print(f[c("time", "funding_rate", "interval_hours", "offset_min", "offset_outlier")]))
})

test_that("snapshot: funding 8h -> 1h switch read from the gaps", {
  f <- hl_parse_funding_raw(.f_switch, "", "BTC")
  r <- rle(f$interval_hours)
  expect_snapshot(print(data.frame(interval_hours = r$values, n_rows = r$lengths)))
  expect_snapshot(print(f[f$time >= as.POSIXct("2023-06-07 23:00:00", tz = "UTC") &
                            f$time <= as.POSIXct("2023-06-08 02:00:00", tz = "UTC"),
                          c("time", "interval_hours", "rate_per_hour")]))
})

test_that("snapshot: hl_run summary (happy path, and the `[]` live-market case)", {
  ok <- .run(.mock_post(), withr::local_tempdir())
  expect_snapshot(print(ok[c("status", "n_markets", "n_in_progress_dropped")]))
  expect_snapshot(print(ok$out_of_scope))
  base <- .mock_post()
  post <- function(body) {
    if (body$type == "candleSnapshot" && body$req$coin == "BTC") return(.empty)
    base(body)
  }
  bad <- .run(post, withr::local_tempdir())
  expect_snapshot(print(bad$failed, row.names = FALSE))
})

test_that("snapshot: output files written by hl_run", {
  out <- withr::local_tempdir()
  .run(.mock_post(), out)
  expect_snapshot(print(sort(list.files(out))))
  expect_snapshot(print(names(arrow::read_parquet(file.path(out, "perp_hourly.parquet")))))
  expect_snapshot(print(names(arrow::read_parquet(file.path(out, "perp_funding.parquet")))))
})

test_that("snapshot: raw store layout (dated dir, never overwritten)", {
  d <- withr::local_tempdir()
  t0 <- as.POSIXct("2026-11-15 10:00:00", tz = "UTC")
  body <- list(type = "fundingHistory", coin = "@107", startTime = 0)
  hl_save_raw(body, "[]", d, t0)
  hl_save_raw(body, "[]", d, t0)
  hl_save_raw(list(type = "allPerpMetas"), "[]", d, t0)
  expect_snapshot(print(sort(list.files(d, recursive = TRUE))))
})

# ── 15-minute bars and the exchange filter (#1080) ────────────────

# Three 15-minute bars (fixture-free: same shape as the real reply).
.m15 <- lapply(0:2, function(i) {
  t0 <- 1763000100000 + i * 900000   # 15-minute aligned
  list(t = t0, T = t0 + 899999, s = "xyz:NVDA", i = "15m",
       o = "100.0", h = "101.0", l = "99.5", c = "100.5", v = "12.5", n = 40 + i)
})

test_that("15m candles parse to UTC `time` keys 15 minutes apart", {
  b <- hl_parse_candles(.m15, "xyz", "xyz:NVDA", "15m")
  expect_s3_class(b$time, "POSIXct")
  expect_false("date" %in% names(b))
  expect_equal(as.numeric(diff(b$time), units = "mins"), c(15, 15))
  expect_equal(as.numeric(b$close_time - b$time, units = "mins"), rep(15, 3),
               tolerance = 1e-4)
  expect_equal(b$n_trades, c(40, 41, 42))
  # Falsifiable: an unlisted interval still aborts
  expect_error(hl_parse_candles(.m15, "xyz", "xyz:NVDA", "3m"), class = "hl_bad_interval")
})

test_that("15m bars get their own file; daily and hourly names are unchanged", {
  expect_equal(basename(hl_bars_path("o", "perp", "15m")), "perp_15m.parquet")
  expect_equal(basename(hl_bars_path("o", "spot", "15m")), "spot_15m.parquet")
  expect_equal(basename(hl_bars_path("o", "perp", "1h")), "perp_hourly.parquet")
  expect_equal(basename(hl_bars_path("o", "perp", "1d")), "perp_daily.parquet")
  expect_error(hl_bars_path("o", "perp", "3m"), class = "hl_bad_interval")
})

test_that("15m is ONE request starting 5000 bars back; plain runs stay 1d,1h", {
  seen <- list()
  post <- function(body) { seen[[length(seen) + 1L]] <<- body; list() }
  end_ms <- 1.8e12
  hl_fetch_candles("xyz:NVDA", 0, end_ms, post, interval = "15m")
  expect_length(seen, 1L)
  expect_equal(seen[[1]]$req$startTime, end_ms - HL_CANDLE_PAGE_MAX * 900000)
  expect_equal(HL_DEFAULT_INTERVALS, c("1d", "1h"))
})

test_that("hl_run writes perp_15m.parquet keyed (dex, coin, time) and is idempotent", {
  out <- withr::local_tempdir()
  post <- .mock_post(list(candleSnapshot = function(body) {
    if (body$req$interval == "15m") .m15 else .candles
  }))
  end <- as.POSIXct(1763100000, tz = "UTC")
  run <- function() suppressMessages(
    hl_run(post, out_dir = out, end = end, intervals = c("1d", "15m"),
           spot = FALSE, funding = FALSE, dexes = "xyz", max_markets = 2L))
  expect_equal(run()$status, 0L)
  f <- file.path(out, "perp_15m.parquet")
  expect_true(file.exists(f))
  x <- arrow::read_parquet(f)
  expect_true(all(c("time", "dex", "coin") %in% names(x)))
  expect_equal(nrow(x), 3L * 2L)               # 3 bars x 2 markets
  expect_false(file.exists(file.path(out, "perp_hourly.parquet")))
  run()
  expect_equal(nrow(arrow::read_parquet(f)), 6L)  # no duplicates
})

test_that("--dexes selects only that exchange's markets; NULL keeps all", {
  mk <- hl_parse_perp_markets(.apm)
  only <- hl_filter_dexes(mk, "xyz")
  expect_gt(nrow(only), 0L)
  expect_true(all(only$dex == "xyz"))
  expect_true(all(startsWith(only$coin, "xyz:")))
  expect_equal(nrow(hl_filter_dexes(mk, NULL)), nrow(mk))   # unchanged when absent
  expect_lt(nrow(only), nrow(mk))                           # red: the filter does drop rows
  expect_error(hl_filter_dexes(mk, character()), class = "hl_bad_arg")
})

test_that("a dex run requests no core or spot candles; an unknown dex is INDETERMINATE", {
  out <- withr::local_tempdir()
  coins <- character()
  base <- .mock_post()
  post <- function(body) {
    if (body$type == "candleSnapshot") coins <<- c(coins, body$req$coin)
    base(body)
  }
  suppressMessages(hl_run(post, out_dir = out, end = .end, intervals = "1d",
                          funding = FALSE, dexes = "xyz"))
  expect_gt(length(coins), 0L)
  expect_true(all(startsWith(coins, "xyz:")))
  res <- suppressMessages(hl_run(base, out_dir = withr::local_tempdir(), end = .end,
                                 dexes = "nosuchdex"))
  expect_equal(res$status, 3L)
})

# ── exchange reference table (#1084) ───────────────────────────────

test_that("perpDexs parses to dex / full_name / fetched_at; core has no name", {
  t0 <- as.POSIXct("2026-11-22 12:00:00", tz = "UTC")
  d <- hl_parse_perp_dexs(.dexs, t0)
  expect_equal(names(d), c("dex", "full_name", "fetched_at"))
  expect_equal(d$dex[1:3], c("", "xyz", "flx"))
  expect_equal(d$full_name[2:3], c("XYZ", "Felix Exchange"))
  expect_true(is.na(d$full_name[1]))              # the null entry gives no name: NA
  expect_equal(nrow(d), 11L)
  expect_equal(unique(d$fetched_at), t0)
  # wallet / deployer / fee-recipient / OI-cap fields are never read or stored
  expect_false(any(grepl("deployer|wallet|fee|cap|oi", names(d), ignore.case = TRUE)))
})

test_that("perpDexs guards: empty payload, nameless entry, duplicate exchange", {
  t0 <- Sys.time()
  expect_error(hl_parse_perp_dexs(list(), t0), "empty")
  expect_error(hl_parse_perp_dexs(list(NULL, list(fullName = "X")), t0), "no")
  expect_error(hl_parse_perp_dexs(list(NULL, list(name = "a"), list(name = "a")), t0),
               class = "hl_duplicate_keys")
  # a missing or empty fullName is NA, not an error
  d <- hl_parse_perp_dexs(list(NULL, list(name = "a"), list(name = "b", fullName = "")), t0)
  expect_true(all(is.na(d$full_name[2:3])))
})

test_that("hl_run writes perp_dexs.parquet, idempotently, and reports a failed request", {
  out <- withr::local_tempdir()
  expect_equal(.run(.mock_post(), out)$status, 0L)
  f <- file.path(out, "perp_dexs.parquet")
  x <- arrow::read_parquet(f)
  expect_equal(nrow(x), 11L)
  expect_equal(x$full_name[x$dex == "flx"], "Felix Exchange")
  .run(.mock_post(), out)
  expect_equal(nrow(arrow::read_parquet(f)), 11L)          # upsert on dex: no duplicates
  # Red: a failing perpDexs request is reported (status 1), never silently skipped
  out2 <- withr::local_tempdir()
  post <- .mock_post(list(perpDexs = function(body) cli::cli_abort("boom")))
  res <- .run(post, out2)
  expect_equal(res$status, 1L)
  expect_true("perpDexs" %in% res$failed$item)
  expect_false(file.exists(file.path(out2, "perp_dexs.parquet")))
  expect_true(file.exists(file.path(out2, "perp_daily.parquet")))   # the rest is written
})

# ── perpDexs funding parameters (#1105) ────────────────────────────
# A trimmed copy of the real reply's shape: each funding field is a list of
# [coin, value] pairs. The core entry is null; one exchange has no such field.

.dexs_fund <- jsonlite::read_json(
  here::here("tests", "testthat", "fixtures", "hl_cob", "perpdexs_funding.json"),
  simplifyVector = FALSE
)

test_that("perpDexs funding fields parse to long dex / coin / field / value rows", {
  t0 <- as.POSIXct("2026-11-30 12:00:00", tz = "UTC")
  p <- hl_parse_perp_dex_params(.dexs_fund, t0)
  expect_equal(names(p), c("dex", "coin", "field", "value", "fetched_at"))
  expect_equal(nrow(p), 5L)
  m <- p[p$field == "assetToFundingMultiplier", ]
  expect_equal(m$value[m$coin == "xyz:GOLD"], "0.5")        # published text kept as is
  expect_equal(m$value[m$coin == "flx:GOLD"], "0.0")        # a zero multiplier is a value, not NA
  i <- p[p$field == "assetToFundingInterestRate", ]
  expect_equal(i$coin, "xyz:EUR")
  expect_equal(unique(p$dex), c("xyz", "flx"))              # core (null) and no-field exchanges: no rows
  expect_equal(unique(p$fetched_at), t0)
  # deployer / wallet / fee-recipient / OI-cap fields are never read or stored
  expect_false(any(grepl("deployer|wallet|recipient|oicap", c(names(p), p$field), ignore.case = TRUE)))
})

test_that("perpDexs funding parser: a reply with no funding fields is zero rows, bad shapes abort", {
  t0 <- Sys.time()
  none <- hl_parse_perp_dex_params(.dexs, t0)               # the real fixture without these fields
  expect_equal(nrow(none), 0L)
  expect_equal(names(none), c("dex", "coin", "field", "value", "fetched_at"))
  expect_error(hl_parse_perp_dex_params(list(), t0), "empty")
  expect_error(hl_parse_perp_dex_params(list(list(fullName = "X")), t0), "no")
  bad <- list(list(name = "a", assetToFundingMultiplier = list(list("a:X"))))
  expect_error(hl_parse_perp_dex_params(bad, t0), "malformed")
  twice <- list(list(name = "a", assetToFundingMultiplier = list(list("a:X", "1"), list("a:X", "2"))))
  expect_error(hl_parse_perp_dex_params(twice, t0), class = "hl_duplicate_keys")
})

test_that("hl_run writes perp_dex_params.parquet from the same reply; a changed value is a new row", {
  out <- withr::local_tempdir()
  post <- .mock_post(list(perpDexs = function(body) .dexs_fund))
  expect_equal(.run(post, out)$status, 0L)
  f <- file.path(out, "perp_dex_params.parquet")
  x <- arrow::read_parquet(f)
  expect_equal(nrow(x), 5L)
  expect_equal(nrow(arrow::read_parquet(file.path(out, "perp_dexs.parquet"))), 4L)  # one request, both tables
  # a later fetch with a changed multiplier appends rows (history), never overwrites
  changed <- .dexs_fund
  changed[[2]]$assetToFundingMultiplier[[1]][[2]] <- "1.0"
  Sys.sleep(1.1)
  .run(.mock_post(list(perpDexs = function(body) changed)), out)
  y <- arrow::read_parquet(f)
  gold <- y[y$coin == "xyz:GOLD" & y$field == "assetToFundingMultiplier", ]
  expect_equal(sort(gold$value), c("0.5", "1.0"))
  # the real fixture has none of these fields: no file is written (not an empty one)
  out2 <- withr::local_tempdir()
  .run(.mock_post(), out2)
  expect_false(file.exists(file.path(out2, "perp_dex_params.parquet")))
})

test_that("a malformed funding field is reported as a failure, and perp_dexs is still written", {
  out <- withr::local_tempdir()
  bad <- .dexs_fund
  bad[[2]]$assetToFundingMultiplier <- list(list("xyz:GOLD"))
  res <- .run(.mock_post(list(perpDexs = function(body) bad)), out)
  expect_equal(res$status, 1L)
  expect_true("perpDexParams" %in% res$failed$item)
  expect_true(file.exists(file.path(out, "perp_dexs.parquet")))
  expect_false(file.exists(file.path(out, "perp_dex_params.parquet")))
})

# ── Offline waiting and resume (#1088) ─────────────────────────────
# A laptop sleeps and loses the network. A request with NO HTTP response is
# "offline": wait and retry the same request. Nothing here touches the network:
# the request performer (`post`), the sleep and the wall clock are all injected.

.fake_net <- function(jump_on_first_wait = 0) {
  e <- new.env()
  e$t <- 1.7e9; e$sleeps <- numeric(); e$jumped <- FALSE
  e$sleep_fn <- function(s) {
    e$sleeps <- c(e$sleeps, s)
    extra <- if (s >= 15 && !e$jumped) jump_on_first_wait else 0
    if (extra > 0) e$jumped <- TRUE
    e$t <- e$t + s + extra
    invisible(NULL)
  }
  e$wall <- function() e$t
  e
}
# Offline waits only (the 15 / 30 / 60 / 300 s waits; pace sleeps are ~1 s).
.offline_waits <- function(net) net$sleeps[net$sleeps >= 15]
.transport_down <- function() hl_transport_failure("Could not resolve host")

.flaky_post <- function(n_fail, reply = list(a = 1)) {
  e <- new.env(); e$calls <- 0L
  fn <- function(body, ..., on_response = NULL) {
    e$calls <- e$calls + 1L
    if (e$calls <= n_fail) .transport_down()
    reply
  }
  list(fn = fn, state = e)
}

test_that("transport errors then success: the same request returns, nothing fails", {
  net <- .fake_net(); fl <- .flaky_post(4)
  post <- hl_make_post(withr::local_tempdir(), post = fl$fn, sleep_fn = net$sleep_fn,
                       wall = net$wall, max_offline_min = 180)
  msgs <- testthat::capture_messages(got <- post(list(type = "spotMeta")))
  expect_equal(got, list(a = 1))
  expect_equal(fl$state$calls, 5L)                       # 4 failures + the success
  expect_equal(.offline_waits(net), c(15, 30, 60, 300))  # growing waits
  expect_equal(sum(grepl("network down since .*waiting; next try in", msgs)), 4L)
})

test_that("an outage past the cap stops with hl_offline_exhausted", {
  net <- .fake_net(); fl <- .flaky_post(Inf)
  post <- hl_make_post(withr::local_tempdir(), post = fl$fn, sleep_fn = net$sleep_fn,
                       wall = net$wall, max_offline_min = 1)
  expect_error(suppressMessages(post(list(type = "spotMeta"))),
               class = "hl_offline_exhausted")
  expect_equal(.offline_waits(net), c(15, 30, 60))  # 105 s awake >= 60 s cap
})

test_that("an outage past the cap in hl_run: exit-3 path, progress kept, none failed, resume continues", {
  out <- withr::local_tempdir()
  base <- .mock_post(); net <- .fake_net(); calls <- 0L
  down_after <- 5L  # candle requests served before the network goes away
  flaky <- function(body, ..., on_response = NULL) {
    if (body$type == "candleSnapshot") {
      calls <<- calls + 1L
      if (calls > down_after) .transport_down()
    }
    base(body)
  }
  post <- hl_make_post(withr::local_tempdir(), post = flaky, sleep_fn = net$sleep_fn,
                       wall = net$wall, max_offline_min = 1)
  res <- suppressMessages(hl_run(post, out_dir = out, end = .end, batch = 1))
  expect_equal(res$status, 3L)
  expect_equal(res$n_failed, 0L)                 # the rest are NOT marked failed
  expect_equal(nrow(res$failed), 0L)
  expect_gt(res$n_not_attempted, 0L)
  expect_gt(res$n_done, 0L)
  prog <- readLines(file.path(out, "hl_progress.txt"))
  expect_equal(length(prog) - 1L, res$n_done)    # progress written for what finished
  # --resume with a healthy network fetches only the rest and finishes clean
  res2 <- .run(.mock_post(), out, resume = TRUE)
  expect_equal(res2$status, 0L)
  expect_equal(res2$n_skipped, res$n_done)
  expect_false(file.exists(file.path(out, "hl_progress.txt")))
})

test_that("suspended time (a clock jump) is not counted toward the cap", {
  # awake waiting is 15 + 30 = 45 s < the 60 s cap; the jump is 1 h.
  net <- .fake_net(jump_on_first_wait = 3600); fl <- .flaky_post(2)
  post <- hl_make_post(withr::local_tempdir(), post = fl$fn, sleep_fn = net$sleep_fn,
                       wall = net$wall, max_offline_min = 1)
  msgs <- testthat::capture_messages(got <- post(list(type = "spotMeta")))
  expect_equal(got, list(a = 1))
  expect_true(any(grepl("clock jumped 60 min: the machine was asleep", msgs)))
})

test_that("an HTTP 404 still fails the request at once: no offline wait", {
  net <- .fake_net()
  not_found <- function(body, ..., on_response = NULL) hl_unavailable("HTTP 404")
  post <- hl_make_post(withr::local_tempdir(), post = not_found, sleep_fn = net$sleep_fn,
                       wall = net$wall, max_offline_min = 180)
  err <- tryCatch(post(list(type = "spotMeta")), error = function(e) e)
  expect_s3_class(err, "hl_source_unavailable")
  expect_false(inherits(err, "hl_transport_error"))
  expect_length(.offline_waits(net), 0L)
  # and in hl_run the market is failed (status 1), the run goes on
  out <- withr::local_tempdir(); base <- .mock_post()
  p2 <- function(body) {
    if (body$type == "candleSnapshot" && body$req$coin == "xyz:TSLA") hl_unavailable("HTTP 404")
    base(body)
  }
  res <- .run(p2, out)
  expect_equal(res$status, 1L)
  expect_equal(res$failed$item, "xyz:xyz:TSLA")
})

test_that("hl_post: no HTTP response is a transport error; an HTTP 404 is not", {
  err <- tryCatch(
    httr2::with_mocked_responses(function(req) stop("Could not resolve host"),
                                 hl_post(list(type = "spotMeta"))),
    error = function(e) e)
  expect_s3_class(err, "hl_transport_error")
  expect_s3_class(err, "hl_source_unavailable")
  err404 <- tryCatch(
    httr2::with_mocked_responses(function(req) httr2::response(status_code = 404),
                                 hl_post(list(type = "spotMeta"))),
    error = function(e) e)
  expect_s3_class(err404, "hl_source_unavailable")
  expect_false(inherits(err404, "hl_transport_error"))
})

test_that("with max_offline_min = 0 (the default) a transport error is not waited out", {
  net <- .fake_net(); fl <- .flaky_post(Inf)
  post <- hl_make_post(withr::local_tempdir(), post = fl$fn, sleep_fn = net$sleep_fn)
  expect_error(post(list(type = "spotMeta")), class = "hl_transport_error")
  expect_equal(fl$state$calls, 1L)
  expect_error(hl_make_post(tempdir(), max_offline_min = -1), class = "hl_bad_arg")
})

test_that("progress never lists a market whose rows are not yet on disk", {
  out <- withr::local_tempdir(); base <- .mock_post(); bad <- character()
  on_disk_keys <- function() {
    keys <- character()
    for (f in c("perp_daily", "spot_daily")) {
      p <- file.path(out, paste0(f, ".parquet"))
      if (file.exists(p)) {
        d <- arrow::read_parquet(p); keys <- c(keys, paste0(d$dex, ":", d$coin))
      }
    }
    keys
  }
  # Look at the progress file at the instant of every write: a kill there is the
  # worst case. It may only list markets that are already on disk.
  orig_upsert <- hl_upsert; n_checks <- 0L
  assign("hl_upsert", function(new, path, keys) {
    pf <- file.path(out, "hl_progress.txt")
    if (file.exists(pf)) bad <<- c(bad, setdiff(readLines(pf)[-1], on_disk_keys()))
    n_checks <<- n_checks + 1L
    orig_upsert(new, path, keys)
  }, envir = globalenv())
  withr::defer(assign("hl_upsert", orig_upsert, envir = globalenv()))
  res <- .run(base, out, batch = 2)
  expect_equal(res$status, 0L)
  expect_gt(n_checks, 4L)
  expect_length(bad, 0L)
})

test_that("a kill mid-run then --resume: no market skipped unfinished, none written twice", {
  base <- .mock_post()
  ref_out <- withr::local_tempdir(); .run(base, ref_out)   # a clean full run
  ref <- arrow::read_parquet(file.path(ref_out, "perp_daily.parquet"))
  out <- withr::local_tempdir(); n <- 0L
  killer <- function(body) {
    if (body$type == "candleSnapshot") {
      n <<- n + 1L
      # a signal that no per-market handler catches (as a real kill is not caught)
      if (n == 7L) stop(structure(class = c("test_kill", "condition"),
                                  list(message = "killed", call = NULL)))
    }
    base(body)
  }
  killed <- tryCatch({ .run(killer, out, batch = 2); FALSE },
                     test_kill = function(c) TRUE)
  expect_true(killed)
  done <- readLines(file.path(out, "hl_progress.txt"))[-1]
  expect_gt(length(done), 0L)
  res <- .run(base, out, resume = TRUE)
  expect_equal(res$status, 0L)
  expect_equal(res$n_skipped, length(done))
  got <- arrow::read_parquet(file.path(out, "perp_daily.parquet"))
  expect_equal(nrow(got), nrow(ref))                              # nothing missing
  expect_false(anyDuplicated(got[c("dex", "coin", "date")]) > 0)  # nothing doubled
  expect_equal(sort(unique(paste0(got$dex, ":", got$coin))),
               sort(unique(paste0(ref$dex, ":", ref$coin))))
})

test_that("a market that failed in a previous run is retried by --resume", {
  out <- withr::local_tempdir(); base <- .mock_post()
  p1 <- function(body) {
    if (body$type == "candleSnapshot" && body$req$coin == "xyz:TSLA") hl_unavailable("HTTP 404")
    base(body)
  }
  res1 <- .run(p1, out)
  expect_equal(res1$status, 1L)
  expect_false("xyz:xyz:TSLA" %in% readLines(file.path(out, "hl_progress.txt")))
  asked <- character()
  p2 <- function(body) {
    if (body$type == "candleSnapshot") asked <<- c(asked, body$req$coin)
    base(body)
  }
  res2 <- .run(p2, out, resume = TRUE)
  expect_equal(res2$status, 0L)
  expect_equal(unique(asked), "xyz:TSLA")   # only the failed market is requested again
  expect_true("xyz:TSLA" %in% arrow::read_parquet(file.path(out, "perp_daily.parquet"))$coin)
})

# ── 4-hour bars (#1103) ───────────────────────────────────────────

# Three 4-hour bars (same shape as the real reply).
.m4h <- lapply(0:2, function(i) {
  t0 <- 1763000000000 - (1763000000000 %% 14400000) + i * 14400000   # 4-hour aligned
  list(t = t0, T = t0 + 14399999, s = "xyz:NVDA", i = "4h",
       o = "100.0", h = "101.0", l = "99.5", c = "100.5", v = "12.5", n = 40 + i)
})

test_that("4h is an allowed interval with a 4-hour bar length; plain runs stay 1d,1h", {
  expect_equal(HL_INTERVALS[["4h"]], 4 * 3600 * 1000)
  expect_no_error(hl_check_interval("4h"))
  expect_equal(HL_DEFAULT_INTERVALS, c("1d", "1h"))     # 4h is opt-in
  expect_error(hl_check_interval("8h"), class = "hl_bad_interval")
})

test_that("4h candles parse to UTC `time` keys 4 hours apart", {
  b <- hl_parse_candles(.m4h, "xyz", "xyz:NVDA", "4h")
  expect_false("date" %in% names(b))
  expect_equal(as.numeric(diff(b$time), units = "hours"), c(4, 4))
  expect_equal(as.numeric(b$close_time - b$time, units = "hours"), rep(4, 3),
               tolerance = 1e-4)
})

test_that("4h bars get perp_4h / spot_4h files; the other names are unchanged", {
  expect_equal(basename(hl_bars_path("o", "perp", "4h")), "perp_4h.parquet")
  expect_equal(basename(hl_bars_path("o", "spot", "4h")), "spot_4h.parquet")
  expect_equal(basename(hl_bars_path("o", "perp", "1h")), "perp_hourly.parquet")
  expect_equal(basename(hl_bars_path("o", "perp", "15m")), "perp_15m.parquet")
})

test_that("4h is ONE request starting 5000 four-hour bars back", {
  seen <- list()
  post <- function(body) { seen[[length(seen) + 1L]] <<- body; list() }
  end_ms <- 1.8e12
  hl_fetch_candles("xyz:NVDA", 0, end_ms, post, interval = "4h")
  expect_length(seen, 1L)
  expect_equal(seen[[1]]$req$startTime, end_ms - HL_CANDLE_PAGE_MAX * 14400000)
})

test_that("hl_run --intervals=4h --funding=false writes only perp_4h, keyed (dex, coin, time), idempotently", {
  out <- withr::local_tempdir()
  asked <- character()
  post <- .mock_post(list(candleSnapshot = function(body) {
    asked <<- c(asked, body$req$interval)
    if (body$req$interval == "4h") .m4h else stop("only 4h may be requested")
  }))
  end <- as.POSIXct(1763100000, tz = "UTC")
  run <- function() suppressMessages(
    hl_run(post, out_dir = out, end = end, intervals = "4h",
           spot = FALSE, funding = FALSE, dexes = "xyz", max_markets = 2L))
  expect_equal(run()$status, 0L)
  expect_true(all(asked == "4h"))
  f <- file.path(out, "perp_4h.parquet")
  x <- arrow::read_parquet(f)
  expect_true(all(c("time", "dex", "coin") %in% names(x)))
  expect_equal(nrow(x), 3L * 2L)               # 3 bars x 2 markets
  expect_false(file.exists(file.path(out, "perp_daily.parquet")))
  expect_false(file.exists(file.path(out, "perp_hourly.parquet")))
  run()
  expect_equal(nrow(arrow::read_parquet(f)), 6L)  # no duplicates
})

# ── 5-minute and 1-minute bars, --coins (#1103) ───────────────────────────

test_that("1m and 5m are allowed intervals (opt-in) with their own bar lengths and files", {
  expect_equal(HL_INTERVALS[["5m"]], 5 * 60 * 1000)
  expect_equal(HL_INTERVALS[["1m"]], 60 * 1000)
  expect_no_error(hl_check_interval("5m"))
  expect_no_error(hl_check_interval("1m"))
  expect_equal(HL_DEFAULT_INTERVALS, c("1d", "1h"))
  expect_equal(basename(hl_bars_path("o", "perp", "5m")), "perp_5m.parquet")
  expect_equal(basename(hl_bars_path("o", "perp", "1m")), "perp_1m.parquet")
})

test_that("1m is ONE request starting 5000 one-minute bars back (about 83 hours)", {
  seen <- list()
  post <- function(body) { seen[[length(seen) + 1L]] <<- body; list() }
  end_ms <- 1.8e12
  hl_fetch_candles("xyz:GOLD", 0, end_ms, post, interval = "1m")
  expect_length(seen, 1L)
  expect_equal(seen[[1]]$req$startTime, end_ms - HL_CANDLE_PAGE_MAX * 60000)
})

.m1 <- lapply(0:2, function(i) {
  t0 <- 1763000000000 - (1763000000000 %% 60000) + i * 60000
  list(t = t0, T = t0 + 59999, s = "xyz:NVDA", i = "1m",
       o = "100.0", h = "101.0", l = "99.5", c = "100.5", v = "12.5", n = 4 + i)
})

test_that("1m candles parse to UTC `time` keys one minute apart", {
  b <- hl_parse_candles(.m1, "xyz", "xyz:NVDA", "1m")
  expect_false("date" %in% names(b))
  expect_equal(as.numeric(diff(b$time), units = "mins"), c(1, 1))
  expect_equal(as.numeric(b$close_time - b$time, units = "secs"), rep(60, 3), tolerance = 1e-3)
})

test_that("--coins keeps exactly the named markets; an unlisted name is INDETERMINATE, never skipped", {
  out <- withr::local_tempdir()
  asked <- character()
  post <- .mock_post(list(candleSnapshot = function(body) {
    asked <<- c(asked, body$req$coin)
    .m1
  }))
  end <- as.POSIXct(1763100000, tz = "UTC")
  run <- function(coins) suppressMessages(
    hl_run(post, out_dir = out, end = end, intervals = "1m", spot = FALSE, funding = FALSE, coins = coins))
  res <- run(c("xyz:TSLA", "BTC"))
  expect_equal(res$status, 0L)
  expect_setequal(asked, c("xyz:TSLA", "BTC"))
  x <- arrow::read_parquet(file.path(out, "perp_1m.parquet"))
  expect_setequal(unique(x$coin), c("xyz:TSLA", "BTC"))
  asked <- character()
  res2 <- run(c("BTC", "xyz:NOSUCH"))
  expect_equal(res2$status, 3L)
  expect_match(res2$reason, "xyz:NOSUCH")
  expect_length(asked, 0L)                                  # nothing was fetched
  expect_error(hl_filter_coins(data.frame(coin = "BTC"), c("BTC", NA)), class = "hl_bad_arg")
  expect_identical(hl_filter_coins(data.frame(coin = "BTC"), NULL), data.frame(coin = "BTC"))
})

# ── G1 (#1099): spot pair names from spotMeta ──────────────────────

test_that("G1: each @NNN resolves to base and quote token names from spotMeta", {
  n <- suppressWarnings(hl_spot_names(.spot_meta))
  expect_equal(n$coin, c("PURR/USDC", "@1", "@3"))
  expect_equal(n$base_token[1:2], c("PURR", "HFUN"))
  expect_equal(n$quote_token[1:2], c("USDC", "USDC"))
  expect_equal(n$pair_name[1:2], c("PURR/USDC", "HFUN/USDC"))
})

test_that("G1: the real fixture's @3 names token index 4, absent from the trimmed token list: NA and a warning, no guess", {
  expect_warning(n <- hl_spot_names(.spot_meta), class = "hl_unknown_spot_token")
  expect_true(is.na(n$base_token[n$coin == "@3"]))
  expect_true(is.na(n$pair_name[n$coin == "@3"]))
  expect_equal(n$quote_token[n$coin == "@3"], "USDC")   # the resolvable half is kept
  # Red: a resolver that fell back to the position in the list would name token 4
  # something; NA here is the check.
})

test_that("G1: tokens are matched by their `index` field, not by list position", {
  shuffled <- .spot_meta
  shuffled$tokens <- rev(.spot_meta$tokens)   # position no longer equals index
  n <- suppressWarnings(hl_spot_names(shuffled))
  expect_equal(n$pair_name[1:2], c("PURR/USDC", "HFUN/USDC"))
  # Red: reading by position from the reversed list would name @1 (tokens 2, 0)
  # after entries 3 and 1 of the reversed list: PURR/LICK, not HFUN/USDC
  pos <- vapply(shuffled$tokens, `[[`, "", "name")
  expect_false(identical(paste0(pos[2 + 1], "/", pos[0 + 1]), "HFUN/USDC"))
})

test_that("G1: a malformed `tokens` entry (not two indices) is NA with a warning", {
  bad <- .spot_meta
  bad$universe[[2]]$tokens <- list(2)
  expect_warning(n <- hl_spot_names(bad), class = "hl_unknown_spot_token")
  expect_true(is.na(n$pair_name[n$coin == "@1"]))
  expect_equal(n$pair_name[n$coin == "PURR/USDC"], "PURR/USDC")
})

test_that("G1: a fully resolvable spotMeta raises no warning (the warning is not constant noise)", {
  ok <- .spot_meta
  ok$universe <- ok$universe[1:2]              # drop @3 (unresolvable in the trimmed fixture)
  expect_no_warning(hl_spot_names(ok))
})

test_that("G1: market table carries the names; perps carry NA", {
  s <- hl_parse_spot_markets(.spot_meta, .spot_ctx)$markets
  expect_equal(s$base_token[s$coin == "@1"], "HFUN")
  expect_equal(s$coin, c("PURR/USDC", "@1", "@3"))           # @NNN stays the key
  p <- hl_parse_perp_markets(.apm)
  expect_true(all(is.na(p$pair_name) & is.na(p$base_token) & is.na(p$quote_token)))
})

test_that("G1 end to end: hl_run writes the names into the spot bar files (fixtures, temp dir, no network)", {
  out <- withr::local_tempdir()
  res <- .run(.mock_post(), out)
  expect_equal(res$status, 0L)
  for (f in c("spot_daily", "spot_hourly")) {
    sp <- arrow::read_parquet(file.path(out, paste0(f, ".parquet")))
    expect_setequal(unique(sp$coin), c("PURR/USDC", "@1", "@3"))
    expect_equal(unique(sp$pair_name[sp$coin == "@1"]), "HFUN/USDC")
    expect_equal(unique(sp$base_token[sp$coin == "@1"]), "HFUN")
    expect_equal(unique(sp$quote_token[sp$coin == "@1"]), "USDC")
    expect_false(anyNA(sp$pair_name))
  }
  pd <- arrow::read_parquet(file.path(out, "perp_daily.parquet"))
  expect_true(all(c("pair_name", "base_token", "quote_token") %in% names(pd)))
  expect_true(all(is.na(pd$pair_name)))
  # a second run is idempotent on the key (names did not change the key)
  .run(.mock_post(), out)
  sp2 <- arrow::read_parquet(file.path(out, "spot_daily.parquet"))
  expect_false(anyDuplicated(sp2[c("dex", "coin", "date")]) > 0)
})

test_that("G1 end to end: an unresolvable token leaves NA in the file and warns; the key stays", {
  bad <- .spot_meta
  bad$universe[[2]]$tokens <- list(99, 0)    # @1
  out <- withr::local_tempdir()
  expect_warning(.run(.mock_post(list(spotMeta = function(body) bad)), out),
                 class = "hl_unknown_spot_token")
  sp <- arrow::read_parquet(file.path(out, "spot_daily.parquet"))
  expect_true("@1" %in% sp$coin)
  expect_true(all(is.na(sp$pair_name[sp$coin == "@1"])))
  expect_equal(unique(sp$pair_name[sp$coin == "PURR/USDC"]), "PURR/USDC")
})

# ── Complete spot history (#1099) ──────────────────────────────────
# Every listed spot pair is fetched (no 24 h filter); a spot pair starts at the earlier of the
# run's start and its own last stored bar, or at the spot floor when the table lacks it; an empty
# reply from an idle pair is "no bars in window"; --perp=false fetches spot pairs only.

.spot_floor_ms <- as.numeric(as.POSIXct(as.Date("2023-01-01"), tz = "UTC")) * 1000
.ms_of <- function(x) as.numeric(as.POSIXct(x, tz = "UTC")) * 1000

# A post_fn that records every request (type, coin, interval, start) and then answers like the mock.
.spy_post <- function(overrides = list()) {
  env <- new.env()
  env$req <- data.frame(type = character(), coin = character(), interval = character(),
                        start = numeric(), stringsAsFactors = FALSE)
  base <- .mock_post(overrides)
  env$post <- function(body) {
    env$req[nrow(env$req) + 1L, ] <- list(
      body$type, body$req$coin %||% body$coin %||% NA_character_,
      body$req$interval %||% NA_character_, body$req$startTime %||% body$startTime %||% NA_real_)
    base(body)
  }
  env
}
.start_of <- function(spy, coin, itv) {
  r <- spy$req[spy$req$type == "candleSnapshot" & spy$req$coin == coin & spy$req$interval == itv, ]
  stopifnot(nrow(r) == 1L)
  r$start
}
# A stored spot table holding only a coin and its bar key.
.write_stored <- function(out, itv, coin, last) {
  key <- if (itv == "1d") data.frame(date = as.Date(last)) else data.frame(time = as.POSIXct(last, tz = "UTC"))
  arrow::write_parquet(cbind(key, data.frame(dex = "", coin = coin, stringsAsFactors = FALSE)),
                       hl_bars_path(out, "spot", itv))
}
.late_start <- as.Date("2026-11-14")
# Bars for any request, whatever its start: these tests look at the REQUEST, not at the rows.
.any_bars <- function(body) if (body$req$interval == "1h") .h1 else .candles

test_that("an idle spot pair (zero 24 h volume) is fetched and stored", {
  spy <- .spy_post()
  out <- withr::local_tempdir()
  res <- .run(spy$post, out, coins = c("@3", "BTC"))
  expect_equal(res$status, 0L)
  expect_true("@3" %in% spy$req$coin[spy$req$type == "candleSnapshot"])
  expect_true("@3" %in% arrow::read_parquet(file.path(out, "spot_daily.parquet"))$coin)
})

test_that("a lagging spot pair starts at its last stored bar, whatever the run's start", {
  out <- withr::local_tempdir()
  .write_stored(out, "1d", "@1", "2026-11-10")
  .write_stored(out, "1h", "@1", "2026-11-12 05:00:00")
  spy <- .spy_post(list(candleSnapshot = .any_bars))
  .run(spy$post, out, start = .late_start, intervals = c("1d", "1h"), coins = c("@1", "BTC"))
  expect_equal(.start_of(spy, "@1", "1d"), .ms_of("2026-11-10"))
  expect_equal(.start_of(spy, "@1", "1h"), .ms_of("2026-11-12 05:00:00"))
})

test_that("a spot pair stored beyond the run's start still starts at the run's start (min of the two)", {
  out <- withr::local_tempdir()
  .write_stored(out, "1d", "@1", "2026-11-15")
  spy <- .spy_post()
  .run(spy$post, out, start = .late_start, intervals = "1d", coins = "@1")
  expect_equal(.start_of(spy, "@1", "1d"), .ms_of(.late_start))
})

test_that("a pair absent from one interval's table starts at the spot floor; so does a missing table", {
  out <- withr::local_tempdir()
  .write_stored(out, "1d", "PURR/USDC", "2026-11-10")            # @1 is not in the daily table
  spy <- .spy_post()
  .run(spy$post, out, start = .late_start, intervals = "1d", coins = c("@1", "PURR/USDC"))
  expect_equal(.start_of(spy, "@1", "1d"), .spot_floor_ms)
  expect_equal(.start_of(spy, "PURR/USDC", "1d"), .ms_of("2026-11-10"))
  spy2 <- .spy_post()                                            # no table at all
  .run(spy2$post, withr::local_tempdir(), start = .late_start, intervals = "1d", coins = "@1")
  expect_equal(.start_of(spy2, "@1", "1d"), .spot_floor_ms)
})

test_that("a perp keeps the run's start; the stored spot tables do not move it", {
  out <- withr::local_tempdir()
  .write_stored(out, "1d", "@1", "2026-11-10")
  spy <- .spy_post()
  .run(spy$post, out, start = .late_start, intervals = "1d", coins = c("BTC", "@1"))
  expect_equal(.start_of(spy, "BTC", "1d"), .ms_of(.late_start))
})

test_that("an empty reply: a zero-volume spot pair is 'no bars in window' and counted; a traded spot pair or a perp stays INDETERMINATE", {
  empty_for <- function(coin) .spy_post(list(candleSnapshot = function(body) {
    if (body$req$coin == coin) .empty else .any_bars(body)
  }))
  res <- .run(empty_for("@3")$post, withr::local_tempdir(), coins = c("@3", "BTC"))
  expect_equal(res$status, 0L)
  expect_equal(res$n_spot_no_bars, 1L)
  expect_equal(nrow(res$failed), 0L)
  for (coin in c("@1", "BTC")) {
    r <- .run(empty_for(coin)$post, withr::local_tempdir(), coins = c("@1", "BTC", "@3"))
    expect_equal(r$status, 3L, info = coin)
    expect_true(paste0(":", coin) %in% r$failed$item, info = coin)
    expect_match(r$failed$reason[r$failed$item == paste0(":", coin)], "empty candle reply")
  }
  # a `null` reply is an error, not "no bars": for a zero-volume pair it is a counted skip
  # (below the cap), for a traded pair it is a failure
  nul <- function(coin) .spy_post(list(candleSnapshot = function(body) {
    if (body$req$coin == coin) NULL else .any_bars(body)
  }))
  r <- .run(nul("@3")$post, withr::local_tempdir(), coins = c("@3", "BTC"))
  expect_equal(r$n_spot_idle_failed, 1L)
  expect_equal(nrow(r$failed), 0L)
  expect_equal(r$n_spot_no_bars, 0L)
  r1 <- .run(nul("@1")$post, withr::local_tempdir(), coins = c("@1", "BTC"))
  expect_true(":@1" %in% r1$failed$item)
  expect_equal(r1$n_spot_no_bars, 0L)
})

test_that("--perp=false fetches spot pairs only: no perp candles, no funding, no open interest, no perp files", {
  spy <- .spy_post()
  out <- withr::local_tempdir()
  res <- .run(spy$post, out, perp = FALSE)
  expect_equal(res$status, 0L)
  cs <- spy$req[spy$req$type == "candleSnapshot", ]
  expect_setequal(unique(cs$coin), c("PURR/USDC", "@1", "@3"))
  expect_false(any(c("fundingHistory", "metaAndAssetCtxs", "perpDexs") %in% spy$req$type))
  expect_true(file.exists(file.path(out, "spot_daily.parquet")))
  expect_length(list.files(out, pattern = "^perp_"), 0L)
})

test_that("--perp=false with --spot=false is a usage error", {
  expect_error(hl_run(.mock_post(), out_dir = withr::local_tempdir(), end = .end, spot = FALSE, perp = FALSE),
               class = "hl_bad_arg")
  rs <- file.path(R.home("bin"), "Rscript")
  status <- suppressWarnings(system2(rs, c(here::here("scripts", "fetch_hyperliquid.R"),
                                           "--spot=false", "--perp=false"), stdout = FALSE, stderr = FALSE))
  expect_equal(status, 2L)
})

test_that("a rerun over the stored tables changes no stored value (idempotent)", {
  out <- withr::local_tempdir()
  .run(.mock_post(), out, intervals = c("1d", "1h"))
  first <- lapply(c("spot_daily", "spot_hourly", "perp_daily"), function(f)
    as.data.frame(arrow::read_parquet(file.path(out, paste0(f, ".parquet")))))
  .run(.mock_post(), out, intervals = c("1d", "1h"))
  second <- lapply(c("spot_daily", "spot_hourly", "perp_daily"), function(f)
    as.data.frame(arrow::read_parquet(file.path(out, paste0(f, ".parquet")))))
  expect_equal(second, first)
})

# ── A failed idle spot pair is a counted skip, up to a cap (Refs #1099, #870) ───
# An idle pair (no 24 h volume) whose fetch fails for a determinate reason must not stop the
# whole weekly publish. Perps, traded spot pairs and rate limiting keep their old behaviour.

# The mock plus `idle` extra zero-volume spot pairs ("@101", "@102", ...) listed in spotMeta and
# in the spot contexts. `fail` names the coins whose candle request raises `err()`; every other
# candle request is answered like the plain mock. A `spy` environment records the coins asked.
.idle_coins <- function(n) if (n == 0L) character() else paste0("@", 100L + seq_len(n))
.idle_post <- function(idle = 0L, fail = character(), err = function() hl_unavailable("HTTP 404"),
                       asked = NULL) {
  coins <- .idle_coins(idle)
  meta <- .spot_meta_run
  meta$universe <- c(meta$universe, lapply(seq_len(idle), function(k) {
    list(tokens = list(3L, 0L), name = coins[k], index = 100L + k, isCanonical = FALSE)
  }))
  ctx <- .spot_ctx
  ctx[[2]] <- c(ctx[[2]], lapply(coins, function(cn) {
    list(coin = cn, dayNtlVlm = "0.0", markPx = "1.0", midPx = NULL, dayBaseVlm = "0.0")
  }))
  base <- .mock_post(list(
    spotMeta = function(body) meta,
    spotMetaAndAssetCtxs = function(body) ctx,
    candleSnapshot = function(body) {
      if (!is.null(asked)) asked$coins <- c(asked$coins, body$req$coin)
      if (body$req$coin %in% fail) err()
      .candles                                   # whatever the start: these tests look at status, not rows
    }
  ))
  base
}
.idle_run <- function(post, out, coins, ...) {
  .run(post, out, coins = coins, intervals = "1d", funding = FALSE, ...)
}
.rate_limited <- function() cli::cli_abort("HTTP 429", class = c("hl_rate_limited", "hl_source_unavailable"))

test_that("an idle spot pair that fails is a counted skip: status 0, stored rows unchanged, others written", {
  withr::local_envvar(GITHUB_ACTIONS = NA, GITHUB_OUTPUT = NA)
  out <- withr::local_tempdir()
  .write_stored(out, "1d", "@3", "2026-11-10")
  before <- as.data.frame(arrow::read_parquet(hl_bars_path(out, "spot", "1d")))
  res <- .idle_run(.idle_post(fail = "@3"), out, c("BTC", "@1", "@3"), start = .late_start)
  expect_equal(res$status, 0L)
  expect_equal(res$n_spot_idle_failed, 1L)
  expect_equal(res$spot_idle_failed$item, ":@3")
  expect_match(res$spot_idle_failed$reason, "HTTP 404", fixed = TRUE)
  expect_equal(nrow(res$failed), 0L)
  expect_equal(res$n_failed, 0L)
  expect_equal(res$n_not_attempted, 0L)
  expect_true(":@3" %in% res$skipped)
  expect_equal(res$n_done, 2L)
  spot <- as.data.frame(arrow::read_parquet(hl_bars_path(out, "spot", "1d")))
  expect_equal(spot[spot$coin == "@3", c("dex", "coin", "date")], before[before$coin == "@3", c("dex", "coin", "date")],
               ignore_attr = TRUE)
  expect_true("@1" %in% spot$coin)
  expect_true("BTC" %in% arrow::read_parquet(hl_bars_path(out, "perp", "1d"))$coin)
})

test_that("with the cap at 0 the same failure is status 1 (the cap, not the skip, decides)", {
  withr::local_envvar(GITHUB_ACTIONS = NA, GITHUB_OUTPUT = NA)
  res <- .idle_run(.idle_post(fail = "@3"), withr::local_tempdir(), c("BTC", "@1", "@3"),
                   max_idle_spot_failed = 0L)
  expect_equal(res$status, 1L)
  expect_equal(res$failed$item, ":@3")
  expect_equal(res$n_spot_idle_failed, 0L)
  expect_equal(res$n_not_attempted, 0L)
})

test_that("the same error on a TRADED spot pair is still status 1", {
  withr::local_envvar(GITHUB_ACTIONS = NA, GITHUB_OUTPUT = NA)
  res <- .idle_run(.idle_post(fail = "@1"), withr::local_tempdir(), c("BTC", "@1", "@3"))
  expect_equal(res$status, 1L)
  expect_equal(res$failed$item, ":@1")
  expect_equal(res$n_spot_idle_failed, 0L)
})

test_that("the same error on a perp is still status 1", {
  withr::local_envvar(GITHUB_ACTIONS = NA, GITHUB_OUTPUT = NA)
  res <- .idle_run(.idle_post(fail = "BTC"), withr::local_tempdir(), c("BTC", "@1", "@3"))
  expect_equal(res$status, 1L)
  expect_equal(res$failed$item, ":BTC")
  expect_equal(res$n_spot_idle_failed, 0L)
})

test_that("an idle spot pair that is rate limited stays INDETERMINATE (3) and feeds the streak", {
  withr::local_envvar(GITHUB_ACTIONS = NA, GITHUB_OUTPUT = NA)
  idle <- c("@3", .idle_coins(2L))
  res <- .idle_run(.idle_post(idle = 2L, fail = idle, err = .rate_limited), withr::local_tempdir(),
                   idle, max_rate_limited = 2L)
  expect_equal(res$status, 3L)
  expect_equal(nrow(res$failed), 2L)              # two rate-limited failures ...
  expect_equal(res$n_not_attempted, 1L)           # ... stopped the run before the third pair
  expect_true(all(res$failed$item %in% paste0(":", idle)))
})

test_that("six idle failures with the cap at 5 are all failures: status 1, all six listed", {
  withr::local_envvar(GITHUB_ACTIONS = NA, GITHUB_OUTPUT = NA)
  idle <- .idle_coins(6L)
  res <- .idle_run(.idle_post(idle = 6L, fail = idle), withr::local_tempdir(), c("BTC", idle))
  expect_equal(res$status, 1L)
  expect_setequal(res$failed$item, paste0(":", idle))
  expect_equal(res$n_spot_idle_failed, 0L)
  expect_equal(res$n_not_attempted, 0L)
})

test_that("exactly 5 idle failures with the cap at 5 are skips: status 0, count 5", {
  withr::local_envvar(GITHUB_ACTIONS = NA, GITHUB_OUTPUT = NA)
  idle <- .idle_coins(5L)
  res <- .idle_run(.idle_post(idle = 5L, fail = idle), withr::local_tempdir(), c("BTC", idle))
  expect_equal(res$status, 0L)
  expect_equal(res$n_spot_idle_failed, 5L)
  expect_equal(nrow(res$failed), 0L)
  expect_equal(res$n_not_attempted, 0L)
})

test_that("when nothing succeeds, idle failures are failures: the all-unavailable INDETERMINATE result is unchanged", {
  withr::local_envvar(GITHUB_ACTIONS = NA, GITHUB_OUTPUT = NA)
  idle <- c("@3", .idle_coins(2L))                # between 1 and 5 idle pairs and no other market
  res <- .idle_run(.idle_post(idle = 2L, fail = idle), withr::local_tempdir(), idle)
  expect_equal(res$status, 3L)
  expect_match(res$reason, "every request failed: source unavailable", fixed = TRUE)
  expect_setequal(res$failed$item, paste0(":", idle))
})

test_that("an idle pair with no context row (traded_24h NA) counts as idle", {
  withr::local_envvar(GITHUB_ACTIONS = NA, GITHUB_OUTPUT = NA)
  post <- .idle_post(idle = 1L, fail = "@101")
  no_ctx <- function(body) {
    r <- post(body)
    if (body$type == "spotMetaAndAssetCtxs") {
      r[[2]] <- Filter(function(x) x$coin != "@101", r[[2]])
    }
    r
  }
  res <- .idle_run(no_ctx, withr::local_tempdir(), c("BTC", "@1", "@101"))
  expect_equal(res$status, 0L)
  expect_equal(res$n_spot_idle_failed, 1L)
})

test_that("a skipped idle pair is refetched next run from its own last stored bar (no hole)", {
  withr::local_envvar(GITHUB_ACTIONS = NA, GITHUB_OUTPUT = NA)
  out <- withr::local_tempdir()
  .write_stored(out, "1d", "@3", "2026-11-10")
  r1 <- .idle_run(.idle_post(fail = "@3"), out, c("BTC", "@1", "@3"), start = .late_start)
  expect_equal(r1$n_spot_idle_failed, 1L)
  spy <- .spy_post(list(candleSnapshot = .any_bars))
  r2 <- .idle_run(spy$post, out, c("BTC", "@1", "@3"), start = .late_start)
  expect_equal(r2$status, 0L)
  expect_equal(.start_of(spy, "@3", "1d"), .ms_of("2026-11-10"))
})

test_that("--resume after a run that ended non-zero requests the skipped idle pair again", {
  withr::local_envvar(GITHUB_ACTIONS = NA, GITHUB_OUTPUT = NA)
  out <- withr::local_tempdir()
  # run 1: the idle pair is skipped, and a perp fails, so the status is 1 and the progress file stays
  r1 <- .idle_run(.idle_post(fail = c("@3", "BTC")), out, c("BTC", "@1", "@3"))
  expect_equal(r1$status, 1L)
  expect_equal(r1$n_spot_idle_failed, 1L)
  expect_false(":@3" %in% readLines(file.path(out, "hl_progress.txt")))
  asked <- new.env(); asked$coins <- character()
  r2 <- .idle_run(.idle_post(asked = asked), out, c("BTC", "@1", "@3"), resume = TRUE)
  expect_equal(r2$status, 0L)
  expect_setequal(unique(asked$coins), c("BTC", "@3"))     # @1 was done; the skipped pair is not
})

test_that("on GitHub Actions a skip emits one ::warning:: line naming the count and the pair; elsewhere none", {
  out_file <- withr::local_tempfile()
  withr::local_envvar(GITHUB_ACTIONS = "true", GITHUB_OUTPUT = out_file)
  printed <- capture.output(res <- .idle_run(.idle_post(fail = "@3"), withr::local_tempdir(), c("BTC", "@1", "@3")))
  expect_equal(res$n_spot_idle_failed, 1L)
  warn <- grep("^::warning::", printed, value = TRUE)
  expect_length(warn, 1L)
  expect_match(warn, "1 idle spot pair(s) failed", fixed = TRUE)
  expect_match(warn, ":@3", fixed = TRUE)
  withr::local_envvar(GITHUB_ACTIONS = NA)
  printed2 <- capture.output(.idle_run(.idle_post(fail = "@3"), withr::local_tempdir(), c("BTC", "@1", "@3")))
  expect_length(grep("^::warning::", printed2), 0L)
  withr::local_envvar(GITHUB_ACTIONS = "true")
  printed3 <- capture.output(.idle_run(.idle_post(), withr::local_tempdir(), c("BTC", "@1", "@3")))
  expect_length(grep("^::warning::", printed3), 0L)         # a clean run is quiet
})

test_that("hl_write_idle_output writes spot_idle_failed=<N> (0 on a clean run) and is a no-op without a path or a count", {
  withr::local_envvar(GITHUB_ACTIONS = NA, GITHUB_OUTPUT = NA)
  f <- withr::local_tempfile()
  skipped_run <- .idle_run(.idle_post(fail = "@3"), withr::local_tempdir(), c("BTC", "@1", "@3"))
  expect_true(hl_write_idle_output(skipped_run, f))
  expect_identical(readLines(f), "spot_idle_failed=1")
  g <- withr::local_tempfile()
  clean_run <- .idle_run(.idle_post(), withr::local_tempdir(), c("BTC", "@1", "@3"))
  expect_true(hl_write_idle_output(clean_run, g))
  expect_identical(readLines(g), "spot_idle_failed=0")
  hl_write_idle_output(skipped_run, g)                         # appends, never overwrites
  expect_identical(readLines(g), c("spot_idle_failed=0", "spot_idle_failed=1"))
  h <- withr::local_tempfile()
  expect_false(hl_write_idle_output(skipped_run, ""))
  expect_false(hl_write_idle_output(list(status = 3L), h))     # an early INDETERMINATE return has no count
  expect_false(file.exists(h))
})

# ── What the exchange itself answered: exchange_last_bar.parquet (#1239) ─────────────────────
# No network: the mock post above. The record is one row per LISTED market and interval of the
# four quality-checked grains, whatever the run fetched.

.rec <- function(res, coin, itv, type = NULL) {
  r <- res$exchange_last
  r <- r[r$coin == coin & r$interval == itv & (if (is.null(type)) TRUE else r$instrument_type == type), ]
  stopifnot(nrow(r) == 1L)
  r
}
.fail_for <- function(coin, itvs = c("1d", "1h")) {
  .mock_post(list(candleSnapshot = function(body) {
    if (body$req$coin == coin && body$req$interval %in% itvs) hl_unavailable("HTTP 404") else .any_bars(body)
  }))
}

test_that("the record has a row per listed market and interval of the four grains, whatever the run fetched", {
  res <- .run(.mock_post(), withr::local_tempdir(), intervals = "1d", coins = c("@3", "BTC"), funding = FALSE)
  rec <- res$exchange_last
  expect_equal(names(rec), c("instrument_type", "dex", "coin", "interval", "is_delisted", "outcome",
                             "exchange_last", "window_start", "asked_at", "reason"))
  listed <- nrow(hl_enumerate_markets(.mock_post())$markets)
  expect_equal(nrow(rec), listed * length(HL_EXCHANGE_LAST_INTERVALS))
  expect_setequal(rec$interval, HL_EXCHANGE_LAST_INTERVALS)
  expect_s3_class(rec$exchange_last, "POSIXct")
  expect_false(anyDuplicated(rec[c("instrument_type", "coin", "interval")]) > 0L)
  # asked: only the named markets at 1d; every other cell is not_asked, with its reason
  asked <- rec[rec$outcome != "not_asked", ]
  expect_setequal(paste(asked$coin, asked$interval), c("BTC 1d", "@3 1d"))
  na <- rec[rec$outcome == "not_asked", ]
  expect_match(na$reason[na$coin == "SOL" & na$interval == "1d"], "outside this run's selection")
  expect_match(na$reason[na$coin == "BTC" & na$interval == "4h"], "interval not requested")
  expect_true(all(is.na(na$exchange_last)))
})

test_that("a pair that failed is `failed`, never `empty`; a market's other interval is failed with it", {
  res <- .run(.fail_for("@1", "1d"), withr::local_tempdir(), coins = c("@1", "BTC"), funding = FALSE)
  expect_equal(res$status, 1L)
  for (itv in c("1d", "1h")) {
    r <- .rec(res, "@1", itv, "spot")
    expect_equal(r$outcome, "failed", info = itv)
    expect_match(r$reason, "HTTP 404", info = itv)
    expect_true(is.na(r$exchange_last), info = itv)
  }
  expect_equal(.rec(res, "BTC", "1d")$outcome, "answered")
  # the failure came at 1d: 1h was never fetched, yet its bars are not stored either
  late <- .run(.fail_for("@1", "1h"), withr::local_tempdir(), coins = c("@1", "BTC"), funding = FALSE)
  expect_equal(.rec(late, "@1", "1d", "spot")$outcome, "failed")
  expect_equal(.rec(late, "@1", "1h", "spot")$outcome, "failed")
  expect_false("empty" %in% late$exchange_last$outcome)
})

test_that("an empty reply of a zero-volume spot pair is `empty`; a listed answer carries the newest kept bar", {
  empty_for <- function(coin) .mock_post(list(candleSnapshot = function(body) {
    if (body$req$coin == coin) .empty else .any_bars(body)
  }))
  res <- .run(empty_for("@3"), withr::local_tempdir(), coins = c("@3", "BTC"), funding = FALSE)
  expect_equal(.rec(res, "@3", "1d", "spot")$outcome, "empty")
  expect_equal(.rec(res, "@3", "1h", "spot")$outcome, "empty")
  d <- .rec(res, "BTC", "1d")
  expect_equal(d$outcome, "answered")
  kept <- Filter(function(r) r$T <= .fetch_ms, .candles)       # the in-progress bar is dropped
  newest <- max(vapply(kept, function(r) r$t, numeric(1))) / 1000
  expect_equal(as.numeric(d$exchange_last), newest)
  expect_true(!is.na(d$asked_at) && !is.na(d$window_start))
})

test_that("an in-progress bar is not the exchange's last bar; a reply of only in-progress bars is answered with none", {
  res <- .run(.mock_post(), withr::local_tempdir(), intervals = "1h", coins = "BTC", funding = FALSE)
  starts <- vapply(.h1, function(r) r$t, numeric(1)) / 1000
  h <- .rec(res, "BTC", "1h")
  expect_equal(as.numeric(h$exchange_last), sort(starts)[length(starts) - 1L])
  expect_lt(as.numeric(h$exchange_last), max(starts))
  only_open <- list(.h1[[length(.h1)]])
  one <- .run(.mock_post(list(candleSnapshot = function(body) only_open)), withr::local_tempdir(),
              intervals = "1h", coins = "BTC", funding = FALSE)
  r <- .rec(one, "BTC", "1h")
  expect_equal(r$outcome, "answered")
  expect_true(is.na(r$exchange_last))
})

test_that("hl_build_exchange_last: a market done in an earlier run is `skipped ... (resume)`, one not reached is `not attempted`", {
  mk <- data.frame(instrument_type = "perp", dex = "", coin = c("DONE", "NEXT", "OUT", "ASKED"),
                   is_delisted = FALSE, stringsAsFactors = FALSE)
  keys <- paste0(mk$dex, ":", mk$coin)
  asks <- list(":ASKED" = list("1d" = hl_ask("answered", exchange_last = 86400, asked_at = 90000),
                               "1h" = hl_ask("answered", exchange_last = 86400, asked_at = 90000)))
  cell <- function(rec, coin, itv) rec[rec$coin == coin & rec$interval == itv, ]
  # DONE and NEXT are selected; DONE was finished earlier (--resume); NEXT was never reached (a stop)
  rec <- hl_build_exchange_last(mk, asks, c("1d", "1h"), selected = keys[c(1, 2, 4)], done = keys[1])
  for (itv in HL_EXCHANGE_LAST_INTERVALS) {
    expect_equal(cell(rec, "DONE", itv)$outcome, "not_asked", info = itv)
    expect_equal(cell(rec, "NEXT", itv)$outcome, "not_asked", info = itv)
  }
  expect_equal(cell(rec, "DONE", "1d")$reason, "skipped: already done in an earlier run (resume)")
  expect_equal(cell(rec, "NEXT", "1d")$reason, "not attempted in this run")
  expect_equal(cell(rec, "OUT", "1d")$reason, "market outside this run's selection")
  expect_equal(cell(rec, "ASKED", "1d")$outcome, "answered")
  expect_equal(cell(rec, "DONE", "1h")$reason, "skipped: already done in an earlier run (resume)")
  # an interval the run did not request outranks "not attempted"
  rec2 <- hl_build_exchange_last(mk, asks, "1d", selected = keys[c(1, 2, 4)], done = keys[1])
  expect_equal(cell(rec2, "NEXT", "1h")$reason, "interval not requested in this run")
  expect_equal(cell(rec2, "NEXT", "1d")$reason, "not attempted in this run")
  # without the done-keys the resumed market is merely "not attempted": the reason follows the keys
  rec3 <- hl_build_exchange_last(mk, asks, c("1d", "1h"), selected = keys[c(1, 2, 4)], done = character())
  expect_equal(cell(rec3, "DONE", "1d")$reason, "not attempted in this run")
})

test_that("the writer writes the record, replaces an older one, and leaves no temporary file", {
  out <- withr::local_tempdir()
  res <- .run(.mock_post(), out, intervals = "1d", coins = "BTC", funding = FALSE)
  expect_true(hl_write_exchange_last(res, out))
  path <- file.path(out, HL_EXCHANGE_LAST_FILE)
  back <- as.data.frame(arrow::read_parquet(path))
  expect_equal(nrow(back), nrow(res$exchange_last))
  expect_equal(back$outcome, res$exchange_last$outcome)
  expect_false(any(grepl("[.]tmp$", list.files(out))))
  # a later run describes only itself: it replaces the file, it does not merge
  second <- res
  second$exchange_last <- res$exchange_last[res$exchange_last$coin == "SOL", ]
  hl_write_exchange_last(second, out)
  expect_equal(nrow(as.data.frame(arrow::read_parquet(path))), nrow(second$exchange_last))
})

test_that("the writer is a no-op on an early INDETERMINATE return, and a failed move removes its temporary file", {
  out <- withr::local_tempdir()
  expect_false(hl_write_exchange_last(list(status = 3L), out))
  expect_equal(list.files(out, all.files = TRUE, no.. = TRUE), character())
  res <- .run(.mock_post(), withr::local_tempdir(), intervals = "1d", coins = "BTC", funding = FALSE)
  # planted fault: the target is a folder, so the rename cannot work
  dir.create(file.path(out, HL_EXCHANGE_LAST_FILE))
  expect_error(suppressWarnings(hl_write_exchange_last(res, out)), class = "hl_exchange_record_not_written")
  expect_equal(list.files(out, all.files = TRUE, no.. = TRUE), HL_EXCHANGE_LAST_FILE)
  # the temporary name never matches the *.parquet pattern the weekly staging step copies
  expect_false(grepl("[.]parquet$", paste0(HL_EXCHANGE_LAST_FILE, ".tmp")))
})

test_that("the main function calls the writer; the fetcher's words and grains are the quality code's", {
  body <- paste(deparse(body(.fetch_hyperliquid_main)), collapse = "\n")
  expect_match(body, "hl_write_exchange_last\\(res, opt\\(\"out-dir\"", fixed = FALSE)
  env <- new.env()
  sys.source(here::here("R", "hl_quality.R"), envir = env)
  sys.source(here::here("R", "hl_quality_report.R"), envir = env)
  # every outcome word the fetcher can write: the literal first argument of each hl_ask() call
  words <- character()
  walk <- function(e) {
    if (is.call(e)) {
      if (identical(e[[1]], quote(hl_ask)) && length(e) >= 2L) {
        expect_true(is.character(e[[2]]), info = deparse(e))      # never a computed word
        words <<- c(words, e[[2]])
      }
      for (a in as.list(e)) if (!missing(a)) walk(a)
    }
  }
  for (e in parse(here::here("scripts", "fetch_hyperliquid.R"), keep.source = FALSE)) walk(e)
  expect_setequal(unique(words), env$HLQ_ASK_OUTCOMES)
  expect_setequal(HL_EXCHANGE_LAST_INTERVALS, unique(env$HL_GATE_BARS$grain))
})

test_that("snapshot: the record of a small run, by market, interval and outcome", {
  res <- .run(.mock_post(), withr::local_tempdir(), intervals = "1d", coins = c("@3", "BTC"), funding = FALSE)
  rec <- res$exchange_last
  rec <- rec[rec$coin %in% c("@3", "BTC", "MATIC"), c("instrument_type", "coin", "interval", "is_delisted",
                                                       "outcome", "exchange_last", "reason")]
  expect_snapshot(print(rec, row.names = FALSE))
})
