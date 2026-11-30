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

# A read that may legitimately find nothing (a table not published yet): returns the data
# frame, or NULL with the stated reason. Only a missing object is "nothing"; any other
# failure is rethrown.
.hl_cob_read_optional <- function(url) {
  out <- tryCatch(
    list(data = dplyr::collect(duckplyr::read_parquet_duckdb(url)), reason = NA_character_),
    error = function(e) list(data = NULL, reason = conditionMessage(e))
  )
  if (is.null(out$data) && !grepl("404|No files found|does not exist|not found", out$reason, ignore.case = TRUE)) {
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
    url <- sprintf("https://huggingface.co/datasets/JohnGavin/finance-data/resolve/main/hyperliquid/raw/ctx_poll/date=%s/cf-1.jsonl.gz", d)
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
  one <- function(sym) {
    res <- tryCatch(
      list(parsed = hl_parse_yahoo_chart(hl_fetch_yahoo_chart(sym), sym), reason = NA_character_),
      error = function(e) list(parsed = NULL, reason = conditionMessage(e))
    )
    if (is.null(res$parsed)) {
      msg <- trimws(gsub("[[:space:]]+", " ", cli::ansi_strip(res$reason)))
      return(list(yield = NA_real_, reason = paste0("Yahoo: ", msg)))
    }
    y <- hl_distribution_yield(res$parsed$prices, res$parsed$dividends, sym, asof)
    list(yield = y, reason = if (is.na(y)) "Yahoo history shorter than 365 days" else NA_character_)
  }
  fetched <- c("SPY", "GLD")
  got <- stats::setNames(lapply(fetched, one), fetched)
  yields <- tibble::tibble(
    etf = symbols,
    distribution_yield = vapply(symbols, function(s) if (s %in% fetched) got[[s]]$yield else NA_real_, numeric(1)),
    reason = vapply(symbols, function(s) {
      if (s %in% fetched) got[[s]]$reason else "no Yahoo history fetched for this ETF"
    }, character(1))
  )
  rf_res <- tryCatch(
    list(d = hl_parse_fred_dtb3(hl_fetch_fred_dtb3()), reason = NA_character_),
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
    targets::tar_target(hl_cob_daily, {
      dplyr::collect(duckplyr::read_parquet_duckdb(paste0(.HL_COB_HF_BASE, "/perp_daily.parquet"))) |>
        dplyr::select(dex, coin, date, close, volume_base, traded)
    }),
    targets::tar_target(hl_cob_markets, {
      dplyr::collect(duckplyr::read_parquet_duckdb(paste0(.HL_COB_HF_BASE, "/perp_markets.parquet"))) |>
        dplyr::select(dex, coin, is_delisted)
    }),
    targets::tar_target(hl_cob_set, hl_liquid_set(hl_cob_daily, hl_cob_markets)),
    targets::tar_target(hl_cob_missing_legs, hl_liquid_set_missing_legs(hl_cob_set, hl_cob_daily, hl_cob_markets)),
    targets::tar_target(hl_cob_funding_raw, {
      coins <- hl_cob_set$coin
      dplyr::collect(
        duckplyr::read_parquet_duckdb(paste0(.HL_COB_HF_BASE, "/perp_funding.parquet")) |>
          dplyr::filter(coin %in% !!coins) |>
          dplyr::select(dex, coin, time, rate_per_hour)
      )
    }, tidy_eval = FALSE),
    targets::tar_target(hl_cob_ctx_raw, {
      coins <- hl_cob_set$coin
      dplyr::collect(
        duckplyr::read_parquet_duckdb(paste0(.HL_COB_HF_BASE, "/perp_ctx_5m/date=*/cf-1.parquet")) |>
          dplyr::filter(coin %in% !!coins) |>
          dplyr::select(dex, coin, fetched_at, mid_px, impact_bid_px, impact_ask_px)
      )
    }, tidy_eval = FALSE),
    targets::tar_target(hl_cob_dex_params_raw, .hl_cob_read_optional(paste0(.HL_COB_HF_BASE, "/perp_dex_params.parquet"))),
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
        spread = hl_cob_spread_tbl, cfg = hl_cob_config, etf = etf
      )
    }),
    targets::tar_target(hl_cob_notes, list(
      ctx_params_date = hl_cob_ctx_params_raw$date,
      dex_params_published = !is.null(hl_cob_dex_params_raw$data),
      dex_params_reason = hl_cob_dex_params_raw$reason,
      etf_asof = hl_cob_etf_raw$asof, rf = hl_cob_etf_raw$rf, rf_reason = hl_cob_etf_raw$rf_reason,
      rf_date = hl_cob_etf_raw$rf_date, funding_end = max(hl_cob_windows_tbl$end),
      daily_end = max(hl_cob_daily$date),
      missing_legs = hl_cob_missing_legs,
      min_capital_usd = hl_min_capital(trade_share = 0.10, leg_weight = 0.5),
      min_order_usd = .HL_COB_MIN_ORDER_USD,
      top_n = .HL_COB_TOP_N
    ))
  )
}
