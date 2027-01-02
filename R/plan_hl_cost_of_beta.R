# Cost-of-beta plan (#1105, part B). Reported only: no strategy and no signal.
#
# Chain: committed inputs -> Hugging Face tables (read only) -> the liquid set ->
# funding / volatility / spread per market -> ETF route inputs -> one table
# (hl_cost_of_beta) that docs/hyperliquid.qmd renders cell by cell.
#
# Reads: hf://datasets/JohnGavin/finance-data/hyperliquid/ (perp_daily, perp_markets,
# perp_funding, perp_ctx_5m, and perp_dex_params once the weekly job has published it),
# one published raw Worker document (market parameters), Yahoo (ETF prices and dividends)
# and FRED (DTB3). Yahoo has answered HTTP 429 from some networks: the failure is recorded
# in the target and the dependent cells are INDETERMINATE with that reason, never zero.

source(here::here("R/hl_cob_inputs.R"))
source(here::here("R/hl_cob_table.R"))
source(here::here("R/hl_t0_inputs.R"))

# TRUE only for the error of a MISSING object at the URL: an HTTP 404 status (as "HTTP 404"
# or "404 (Not Found)") or DuckDB's "No files found that match". A bare "404" inside another
# number, or a generic "not found" (a missing extension or symbol), is NOT a missing table.
.hl_cob_is_not_published <- function(reason) {
  !is.na(reason) && grepl("HTTP 404\\b|\\b404 \\(Not Found\\)|\\b404 Not Found|No files found that match",
                          reason)
}

# The Hugging Face dataset revision (commit SHA) from the repo's API reply. Anything but a
# 40-hex SHA aborts: a refresh signal that cannot be read must not look like "no change".
.hl_cob_parse_hf_sha <- function(text) {
  sha <- tryCatch(jsonlite::fromJSON(text, simplifyVector = FALSE)[["sha"]], error = function(e) NULL)
  if (!is.character(sha) || length(sha) != 1L || !grepl("^[0-9a-f]{40}$", sha)) {
    cli::cli_abort(c("x" = "The Hugging Face reply has no 40-character revision (sha)."))
  }
  sha
}

# The revision the five Hugging Face-backed targets depend on. This target has the "always"
# cue (one small request per tar_make()); the five rebuild only when the dataset has a new
# commit, so new bars, funding or a first perp_dex_params are read, and an unchanged dataset
# costs nothing. A failed request aborts the build rather than serving stale data.
.hl_cob_hf_revision <- function(repo = .HL_COB_HF_REPO) {
  .hl_cob_parse_hf_sha(.hl_get_text(paste0("https://huggingface.co/api/datasets/", repo)))
}

# A read that may legitimately find nothing (a table not published yet): returns the data
# frame, or NULL with the stated reason. Only a missing object is "nothing"; any other
# failure is rethrown.
.hl_cob_read_optional <- function(url, prep = identity) {
  # Set up httpfs outside the tryCatch below: a set-up failure must abort here,
  # never be read as "not published" by the message check. Internal, so it
  # relies on the package being loaded with load_all(), as every R/ plan file does.
  hd_ensure_httpfs()
  out <- tryCatch(
    list(data = dplyr::collect(prep(hd_read_parquet(url))), reason = NA_character_),
    error = function(e) list(data = NULL, reason = conditionMessage(e))
  )
  if (is.null(out$data) && !.hl_cob_is_not_published(out$reason)) {
    cli::cli_abort(c("x" = "Reading {.url {url}} failed for a reason other than 'not published'.",
                     "i" = out$reason))
  }
  out
}

# The newest published raw metaAndAssetCtxs document: today (UTC) and the 3 days before.
# Every attempt is recorded and a total failure aborts listing them.
.hl_cob_fetch_raw_ctx <- function(today = as.Date(Sys.time(), tz = "UTC"), back = 3L) {
  attempts <- character()
  for (d in as.character(today - 0:back)) {
    url <- sprintf("https://huggingface.co/datasets/%s/resolve/main/hyperliquid/raw/ctx_poll/date=%s/cf-1.jsonl.gz",
                   .HL_COB_HF_REPO, d)
    f <- tempfile(fileext = ".jsonl.gz")
    res <- tryCatch({
      utils::download.file(url, f, quiet = TRUE, mode = "wb")
      NA_character_
    }, error = function(e) conditionMessage(e), warning = function(w) conditionMessage(w))
    if (is.na(res) && file.exists(f) && file.size(f) > 0L) {
      con <- gzfile(f, "rt")
      on.exit(close(con), add = TRUE)
      return(list(date = d, lines = readLines(con, warn = FALSE)))
    }
    attempts <- c(attempts, paste(d, res))
  }
  cli::cli_abort(c("x" = "No published raw context document in the last {back + 1L} days.",
                   "i" = attempts))
}

# ETF route inputs with an explicit status per source (no silent fallback).
.hl_cob_etf_target <- function(symbols, asof = Sys.Date()) {
  # Yahoo first; on a Yahoo failure the committed snapshot (data/hl_cob/etf_yield_snapshot.csv,
  # written by scripts/fetch_t0_inputs.R) while it is young enough (see .hl_cob_etf_yields()).
  yields <- .hl_cob_etf_yields(symbols, asof)
  rf_res <- tryCatch(
    list(d = hl_fetch_fred_dtb3(), reason = NA_character_),
    error = function(e) list(d = NULL, reason = conditionMessage(e))
  )
  if (is.null(rf_res$d)) {
    msg <- trimws(gsub("[[:space:]]+", " ", cli::ansi_strip(rf_res$reason)))
    rf <- NA_real_; rf_reason <- paste0("FRED: ", msg); rf_date <- as.Date(NA)
  } else {
    d <- rf_res$d[!is.na(rf_res$d$dtb3_discount_pct), ]
    last <- d[which.max(d$date), ]
    rf <- hl_discount_to_bey(last$dtb3_discount_pct / 100)
    rf_reason <- NA_character_; rf_date <- last$date
  }
  list(yields = yields, rf = rf, rf_reason = rf_reason, rf_date = rf_date, asof = asof)
}

plan_hl_cost_of_beta <- function() {
  list(
    targets::tar_target(hl_cob_config_files, hl_cob_config_paths(), format = "file"),
    targets::tar_target(hl_cob_config, hl_cob_read_config(stats::setNames(hl_cob_config_files,
                                                                         names(HL_COB_CONFIG_FILES)))),
    # The revision of the Hugging Face dataset: the five reads below name it, so they refresh
    # when (and only when) it changes (see .hl_cob_hf_revision()).
    targets::tar_target(hl_cob_hf_rev, .hl_cob_hf_revision(), cue = targets::tar_cue(mode = "always")),
    targets::tar_target(hl_cob_daily, {
      hl_cob_hf_rev
      dplyr::collect(hd_read_parquet(paste0(.HL_COB_HF_BASE, "/perp_daily.parquet"))) |>
        dplyr::select(dex, coin, date, close, volume_base, traded)
    }),
    targets::tar_target(hl_cob_markets, {
      hl_cob_hf_rev
      dplyr::collect(hd_read_parquet(paste0(.HL_COB_HF_BASE, "/perp_markets.parquet"))) |>
        dplyr::select(dex, coin, is_delisted, asset_class)
    }),
    targets::tar_target(hl_cob_set, hl_liquid_set(hl_cob_daily, hl_cob_markets)),
    targets::tar_target(hl_cob_missing_legs, hl_liquid_set_missing_legs(hl_cob_set, hl_cob_daily, hl_cob_markets)),
    targets::tar_target(hl_cob_funding_raw, {
      hl_cob_hf_rev
      coins <- hl_cob_set$coin
      dplyr::collect(
        hd_read_parquet(paste0(.HL_COB_HF_BASE, "/perp_funding.parquet")) |>
          dplyr::filter(coin %in% !!coins) |>
          dplyr::select(dex, coin, time, rate_per_hour)
      )
    }, tidy_eval = FALSE),
    targets::tar_target(hl_cob_ctx_raw, {
      hl_cob_hf_rev
      coins <- hl_cob_set$coin
      dplyr::collect(
        hd_read_parquet(paste0(.HL_COB_HF_BASE, "/perp_ctx_5m/date=*/cf-1.parquet")) |>
          dplyr::filter(coin %in% !!coins) |>
          dplyr::select(dex, coin, fetched_at, mid_px, impact_bid_px, impact_ask_px)
      )
    }, tidy_eval = FALSE),
    targets::tar_target(hl_cob_dex_params_raw, {
      hl_cob_hf_rev
      .hl_cob_read_optional(paste0(.HL_COB_HF_BASE, "/perp_dex_params.parquet"))
    }),
    # Order books (#1103): may be absent until the collector has published (a missing object is
    # "not published yet", any other failure aborts). Cut in the read: see hl_cob_book_prep().
    targets::tar_target(hl_cob_book_raw, {
      hl_cob_hf_rev
      .hl_cob_read_optional(
        paste0(.HL_COB_HF_BASE, "/perp_l2_book/date=*/cf-2.parquet"),
        hl_cob_book_prep(hl_cob_set$coin,
                         as.POSIXct(max(hl_cob_daily$date) - .HL_COB_BOOK_WINDOW_DAYS, tz = "UTC")))
    }, tidy_eval = FALSE),
    targets::tar_target(hl_cob_book_depth_tbl,
                        if (is.null(hl_cob_book_raw$data)) NULL else hl_book_depth_summary(hl_cob_book_raw$data)),
    targets::tar_target(hl_cob_ctx_params_raw, .hl_cob_fetch_raw_ctx(), cue = targets::tar_cue(mode = "always")),
    targets::tar_target(hl_cob_etf_raw, .hl_cob_etf_target(unique(hl_cob_config$perp_etf_map$etf)),
                        cue = targets::tar_cue(mode = "always")),
    targets::tar_target(hl_cob_windows_tbl, {
      hl_cob_windows(hl_cob_set, hl_cob_daily, hl_cob_config$funding_change,
                     end = as.Date(max(hl_cob_funding_raw$time), tz = "UTC"))
    }),
    targets::tar_target(hl_cob_funding_stats_tbl, hl_cob_funding_all(hl_cob_funding_raw, hl_cob_windows_tbl)),
    targets::tar_target(hl_cob_vol_tbl, hl_cob_vol_all(hl_cob_daily, hl_cob_set)),
    targets::tar_target(hl_cob_spread_tbl, hl_impact_spread_summary(hl_cob_ctx_raw)),
    targets::tar_target(hl_cost_of_beta, {
      etf <- hl_cob_etf_inputs(hl_cob_config$perp_etf_map, hl_cob_config$expense_ratios,
                               hl_cob_etf_raw$yields, hl_cob_etf_raw$rf, hl_cob_etf_raw$rf_reason)
      hl_cob_build_table(
        set = hl_cob_set, funding_all = hl_cob_funding_stats_tbl, vol = hl_cob_vol_tbl,
        params = hl_parse_ctx_market_params(hl_cob_ctx_params_raw$lines),
        dex_params = hl_cob_latest_dex_params(hl_cob_dex_params_raw$data),
        spread = hl_cob_spread_tbl, cfg = hl_cob_config, etf = etf,
        markets = hl_cob_markets, depth = hl_cob_book_depth_tbl
      )
    }),
    targets::tar_target(hl_cob_notes, list(
      ctx_params_date = hl_cob_ctx_params_raw$date,
      dex_params_published = !is.null(hl_cob_dex_params_raw$data),
      dex_params_reason = hl_cob_dex_params_raw$reason,
      etf_asof = hl_cob_etf_raw$asof,
      # ETFs whose distribution yield came from the committed snapshot, with its date
      # (zero rows when Yahoo answered): the cell reason is empty then, so the date travels here.
      etf_yield_fallback = .hl_cob_snapshot_used(hl_cob_etf_raw$yields),
      rf = hl_cob_etf_raw$rf, rf_reason = hl_cob_etf_raw$rf_reason,
      rf_date = hl_cob_etf_raw$rf_date, funding_end = max(hl_cob_windows_tbl$end),
      daily_end = max(hl_cob_daily$date),
      missing_legs = hl_cob_missing_legs,
      min_capital_usd = hl_min_capital(trade_share = .HL_COB_TRADE_SHARE, leg_weight = .HL_COB_LEG_WEIGHT),
      min_order_usd = .HL_COB_MIN_ORDER_USD,
      top_n = .HL_COB_TOP_N,
      # Every number or date the page's prose states, from its one home (never retyped there).
      trade_share = .HL_COB_TRADE_SHARE, leg_weight = .HL_COB_LEG_WEIGHT,
      min_funding_days = .HL_COB_MIN_FUNDING_DAYS, min_weekday_days = .HL_COB_MIN_WEEKDAY_DAYS,
      liq_window_days = .HL_COB_LIQ_WINDOW_DAYS, hours_per_year = .HL_COB_HOURS_PER_YEAR,
      boot_level = .HL_COB_BOOT_LEVEL,
      depth_sizes_usd = .HL_COB_DEPTH_SIZES_USD, depth_pctl = .HL_COB_DEPTH_PCTL,
      min_book_snapshots = .HL_COB_MIN_BOOK_SNAPSHOTS, book_window_days = .HL_COB_BOOK_WINDOW_DAYS,
      book_published = !is.null(hl_cob_book_raw$data),
      default_interest_per_8h = .HL_COB_DEFAULT_INTEREST_PER_8H,
      funding_change = hl_cob_config$funding_change,
      futures_funds = sort(unique(hl_cob_config$perp_etf_map$etf[hl_cob_config$perp_etf_map$etf_kind == "futures_fund"]))
    ))
  )
}
