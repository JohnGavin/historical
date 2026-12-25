testthat::local_edition(3)
# docs/hyperliquid.qmd renders in its own session: its setup chunk sources a fixed list of R/ files.
# The pipeline and the other test files source more into the global environment, so a constant the
# page needs but never sources passes everywhere else and fails only at render time (#1105, #1166).
# These tests source ONLY what the page's setup chunk sources, into a private environment.

page_sources <- function() {
  lines <- readLines(here::here("docs/hyperliquid.qmd"), warn = FALSE)
  starts <- grep("^```\\{r\\}", lines)
  setup_start <- starts[vapply(starts, function(s) any(lines[s + 1L] == "#| label: setup"), logical(1))]
  if (length(setup_start) != 1L) return(character())
  ends <- grep("^```$", lines)
  setup_end <- min(ends[ends > setup_start])
  chunk <- lines[setup_start:setup_end]
  # Only files that a live `source(<var>)` call loads count: a path assigned to <var> but never
  # sourced must not satisfy the test.
  vars <- sub("^source\\((\\w+)\\)\\s*$", "\\1", grep("^source\\(\\w+\\)\\s*$", chunk, value = TRUE))
  files <- character()
  for (v in vars) {
    i <- grep(paste0("^", v, " <- "), chunk)
    if (length(i) != 1L) next
    txt <- paste(chunk[i:(i + 1L)], collapse = " ")
    m <- regmatches(txt, gregexpr("\"R/[A-Za-z0-9_]+\\.R\"", txt))[[1]]
    files <- c(files, gsub("\"", "", m))
  }
  unique(files)
}

page_env <- function() {
  pe <- new.env(parent = baseenv())
  for (f in page_sources()) sys.source(here::here(f), envir = pe)
  pe
}

test_that("the page's setup chunk sources are found (the parse is not silently empty)", {
  src <- page_sources()
  expect_gt(length(src), 0L)
  expect_true("R/hl_cob_table.R" %in% src)
})

test_that("every .HL_ / .hl_ constant the page's functions use is defined by what the page sources", {
  pe <- page_env()
  fns <- Filter(is.function, mget(ls(pe, all.names = TRUE), envir = pe))
  expect_gt(length(fns), 0L)
  globals <- unique(unlist(lapply(fns, codetools::findGlobals, merge = TRUE)))
  wanted <- grep("^\\.(HL|hl)_", globals, value = TRUE)
  expect_true(".HL_COB_DEPTH_SIZES_USD" %in% wanted)   # the guard sees the constant at all
  missing <- wanted[!vapply(wanted, exists, logical(1), envir = pe, inherits = FALSE)]
  expect_identical(missing, character())
})

test_that("hl_cob_page_table() runs in the page's own environment", {
  # Fixture built in a separate, complete environment: the page env need not have the builders.
  fe <- new.env(parent = baseenv())
  sys.source(here::here("R/hl_cob_inputs.R"), envir = fe)
  sys.source(here::here("R/hl_cob_table.R"), envir = fe)
  t <- local({
    cfg <- fe$hl_cob_read_config(fe$hl_cob_config_paths(here::here("data/hl_cob")))
    day <- as.Date("2026-11-29")
    set <- tibble::tibble(dex = c("", "xyz"), coin = c("BTC", "xyz:GOLD"), rank = 1:2,
                          selection = c("top N", "strategy leg"), traded_value_median_usd = c(1e9, 5e8))
    params <- tibble::tibble(dex = c("", "xyz"), coin = c("BTC", "xyz:GOLD"), sz_decimals = c(5, 4),
                             growth_mode = c(FALSE, FALSE), deployer_fee_scale = c(NA_real_, 1),
                             slot = Sys.time())
    vol <- tibble::tibble(dex = c("", "xyz"), coin = c("BTC", "xyz:GOLD"), vol_365 = c(0.5, 0.2),
                          vol_252_weekday = c(0.5, 0.2), last_close = c(50000, 4000), n_bars = 400L)
    fa <- tibble::tibble(dex = c("", "xyz"), coin = c("BTC", "xyz:GOLD"), window = "since_listing",
                         start = day - 100, end = day, n_hours = 2400L, n_days = 100L,
                         mean = c(0.10, 0.05), mean_lo = c(0.08, 0.02), mean_hi = c(0.12, 0.08),
                         median = c(0.10, 0.05), median_lo = c(0.08, 0.02), median_hi = c(0.12, 0.08),
                         status = "ranked")
    spread <- tibble::tibble(dex = c("", "xyz"), coin = c("BTC", "xyz:GOLD"),
                             spread_weekday_bps = c(1, 3), spread_weekday_days = 25L,
                             spread_weekend_bps = c(2, 6), spread_weekend_days = 8L, n_dropped = 0L,
                             spread_status = "ok")
    etf <- tibble::tibble(coin = "xyz:GOLD", etf = "GLD", etf_kind = "spot", expense_ratio = 0.004,
                          distribution_yield = 0, rf = 0.04, etf_reason = NA_character_)
    dp <- tibble::tibble(coin = "xyz:GOLD", multiplier = 0.5, interest_per_8h = NA_real_,
                         params_fetched_at = Sys.time())
    b <- list(bid_px = c(99, 98, 97), bid_sz = c(5, 5, 5), ask_px = c(100, 101, 102), ask_sz = c(5, 5, 5))
    snap <- tibble::tibble(dex = "", coin = "BTC", n_sig_figs = 0L,
                           bid_px = list(b$bid_px), bid_sz = list(b$bid_sz),
                           ask_px = list(b$ask_px), ask_sz = list(b$ask_sz))
    books <- dplyr::bind_rows(replicate(3, snap, simplify = FALSE))
    depth <- fe$hl_book_depth_summary(books, min_snapshots = 3L)
    markets <- tibble::tibble(dex = c("", "xyz"), coin = c("BTC", "xyz:GOLD"),
                              asset_class = c("crypto", "commodity"))
    fe$hl_cob_build_table(set, fa, vol, params, dp, spread, cfg, etf, markets = markets, depth = depth)
  })
  pe <- page_env()
  d <- pe$hl_cob_page_table(t, "long", "since_listing")
  expect_s3_class(d, "data.frame")
  expect_equal(names(d)[1:2], c("market", "class"))
  expect_true(all(c("book_spread_bps", "book_cost_1000_usd_bps", "book_cost_10000_usd_bps",
                    "book_cost_100000_usd_bps") %in% names(d)))
})
