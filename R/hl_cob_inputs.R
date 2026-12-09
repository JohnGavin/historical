# Cost-of-beta table of the Hyperliquid plan (#1105): inputs, parsers and pure arithmetic.
#
# What it answers: which exposures are cheap to hold on Hyperliquid, before any strategy is
# built on them. Reported, no strategy. Per market and per side (long, short): funding,
# volatility, funding per unit of volatility, fees, spread at the venue's impact size, the
# minimum order, each beside the cost of the matching ETF.
#
# Layout: PURE functions over data already in memory (tested on small fixtures), then thin
# readers that fetch (Hugging Face, the ETF inputs); the plan is R/plan_hl_cost_of_beta.R.
# One home per value: constants below; hand-typed inputs live in data/hl_cob/*.csv with a
# `# MANUAL: no source` marker and an issue (#1109). Nothing here is a trading signal.

# ── Constants (one home each) ───────────────────────────────────────────────
.HL_COB_HOURS_PER_YEAR     <- 8760L   # funding accrues hourly; a perp trades every hour of every day
.HL_COB_DAYS_PER_YEAR      <- 365L    # perp volatility: bars are 7-day
.HL_COB_WEEKDAYS_PER_YEAR  <- 252L    # the ETF comparison's volatility
.HL_COB_BOOT_REPS          <- 1000L
.HL_COB_BOOT_LEVEL         <- 0.90    # #1105 T2: weekly-block bootstrap 90% interval
.HL_COB_BOOT_SEED          <- 20261130L
.HL_COB_MIN_FUNDING_DAYS   <- 30L     # fewer: INDETERMINATE
.HL_COB_MIN_WEEKDAY_DAYS   <- 20L     # spread: fewer weekday days of snapshots: INDETERMINATE
.HL_COB_MIN_ORDER_USD      <- 10      # "Order must have minimum value of $10." (API error responses page)
.HL_COB_TOP_N              <- 10L     # top markets by 30-day median traded value
.HL_COB_LIQ_WINDOW_DAYS    <- 30L
# Default interest term of the funding formula: 0.01% every 8 hours (Hyperliquid docs,
# https://hyperliquid.gitbook.io/hyperliquid-docs/trading/funding.md, read 2026-11-30). A
# per-market `assetToFundingInterestRate` replaces it; its unit is ASSUMED to be the same
# (a fraction per 8 hours), which the reply does not state.
.HL_COB_DEFAULT_INTEREST_PER_8H <- 0.0001
# Markets that are legs of a strategy of #1105, in the liquid set unconditionally: the
# two-leg mf_tsm variant's SP500 and GOLD (T0, PR #1106) and CMR's xyz energy legs (T2).
.HL_COB_LEG_COINS <- c("xyz:SP500", "xyz:GOLD", "xyz:CL", "xyz:BRENTOIL", "xyz:NATGAS")
.HL_COB_HF_REPO   <- "JohnGavin/finance-data"
.HL_COB_HF_BASE   <- paste0("hf://datasets/", .HL_COB_HF_REPO, "/hyperliquid")
# The page's one illustrative rebalance: a trade of this share of a leg's capital, a leg
# holding this share of capital (#1105: the two-leg variant is half and half).
.HL_COB_TRADE_SHARE <- 0.10
.HL_COB_LEG_WEIGHT  <- 0.5
# The committed distribution-yield snapshot (written by scripts/fetch_t0_inputs.R, not by hand):
# used for SPY and GLD only when Yahoo fails at build, and only while it is at most this many
# days old. One home for the age limit, the largest plausible yield and the file name.
.HL_COB_SNAPSHOT_MAX_AGE_DAYS  <- 45
.HL_COB_MAX_DISTRIBUTION_YIELD <- 0.2
.HL_COB_SNAPSHOT_FILE          <- "etf_yield_snapshot.csv"
# Order-book depth (#1103): the three trade sizes, in USD notional per side, at which the cost
# of crossing the book is shown. Chosen to span a small to a large account, NOT from data: they
# were fixed before any book data was read, and they are never tuned to what the books show.
.HL_COB_DEPTH_SIZES_USD <- c(1000, 10000, 100000)
# The summary across snapshots: the median and this percentile (90th, no interpolation).
.HL_COB_DEPTH_PCTL      <- 0.9
# Fewer full-precision book snapshots than this for a market: INDETERMINATE. A floor chosen
# before the data (a few hours at one snapshot a minute), so a market seen for minutes shows no figure.
.HL_COB_MIN_BOOK_SNAPSHOTS <- 100L
# Window of book snapshots read (days, ending at the latest daily bar): bounds the read.
.HL_COB_BOOK_WINDOW_DAYS   <- 30L

# ── Committed hand-entered inputs (data/hl_cob/) ────────────────────────────

# The five files, in one home. Each starts with a MANUAL marker line naming the tracking
# issue, then the source URL and the date read (checked by tests, so a file cannot lose them).
HL_COB_CONFIG_FILES <- c(
  fee_schedule     = "fee_schedule_base_tier.csv",
  impact_notional  = "impact_notional.csv",
  funding_change   = "xyz_funding_multiplier_change.csv",
  expense_ratios   = "etf_expense_ratios.csv",
  perp_etf_map     = "perp_etf_map.csv"
)

#' Paths of the committed cost-of-beta input files
#' @param dir Directory holding them.
#' @return Character vector of absolute paths, named as `HL_COB_CONFIG_FILES`.
#' @noRd
hl_cob_config_paths <- function(dir = here::here("data/hl_cob")) {
  paths <- file.path(dir, HL_COB_CONFIG_FILES)
  names(paths) <- names(HL_COB_CONFIG_FILES)
  missing <- paths[!file.exists(paths)]
  if (length(missing) > 0L) {
    cli::cli_abort(c(
      "x" = "Cost-of-beta input file{?s} missing: {.file {unname(missing)}}.",
      "i" = "They are committed under data/hl_cob/ (#1109)."
    ))
  }
  paths
}

#' Read the committed cost-of-beta inputs
#'
#' Comment lines (`#`) are skipped. Every file must carry the MANUAL marker line, an
#' issue number, a source URL and a read date, else abort:
#' a hand-entered value with no recorded source is never used.
#'
#' @param paths Named character vector from [hl_cob_config_paths()].
#' @return Named list of data frames (names as `HL_COB_CONFIG_FILES`).
#' @noRd
hl_cob_read_config <- function(paths) {
  stopifnot(is.character(paths), !is.null(names(paths)))
  out <- lapply(names(paths), function(nm) {
    p <- paths[[nm]]
    lines <- readLines(p, warn = FALSE)
    head <- lines[startsWith(lines, "#")]
    has_manual <- any(grepl("^# MANUAL: no source", head))
    has_issue  <- any(grepl("#[0-9]{3,}", head))
    has_url    <- any(grepl("https?://", lines))
    has_date   <- any(grepl("[0-9]{4}-[0-9]{2}-[0-9]{2}", head))
    # The ETF map is a judgement, not read from a page, so it has no source URL.
    needs_url  <- !identical(nm, "perp_etf_map")
    if (!(has_manual && has_issue && has_date && (has_url || !needs_url))) {
      cli::cli_abort(c(
        "x" = "{.file {p}} lacks its MANUAL marker, issue number, source URL or date.",
        "i" = "Every hand-entered input records them (#1109); this file is not used."
      ))
    }
    utils::read.csv(p, comment.char = "#", stringsAsFactors = FALSE,
                    colClasses = if (nm == "funding_change") c(change_date = "character") else NA)
  })
  names(out) <- names(paths)
  out
}

# ── Source parsers ──────────────────────────────────────────────────────────

# A numeric string from the API ("1.0") -> number; anything else aborts, never NA-coerced.
.hl_cob_num <- function(x, what) {
  if (is.null(x)) return(NA_real_)
  if (!is.character(x) || length(x) != 1L || !grepl("^-?[0-9]+(\\.[0-9]+)?([eE][-+]?[0-9]+)?$", x)) {
    cli::cli_abort(c("x" = "{.field {what}} is not a plain number: {.val {x}}."))
  }
  as.numeric(x)
}

#' Per-market parameters from a published raw `metaAndAssetCtxs` document
#'
#' The Cloudflare collector publishes, per UTC day, `hyperliquid/raw/ctx_poll/date=D/cf-1.jsonl.gz`:
#' one JSON document per 5-minute slot, each holding every exchange's unparsed reply
#' (`[meta, ctxs]`). Only `meta.universe` is read here: `szDecimals`, `growthMode` and
#' `deployerFeeScale`. An absent `growthMode` is OFF (`FALSE`), not NA; only the value
#' `"enabled"` is on, and any other present value aborts (never silently read as off).
#' An absent `deployerFeeScale` (every core market has none) is NA. The LATEST usable
#' reply of each exchange wins: parameter history is not read (the plan's G4).
#'
#' @param lines Character vector of JSON documents (one per slot), oldest first.
#' @param max_docs Most documents scanned, from the newest.
#' @return Tibble: dex, coin, sz_decimals, growth_mode, deployer_fee_scale, slot (UTC).
#' @noRd
hl_parse_ctx_market_params <- function(lines, max_docs = 24L) {
  if (!is.character(lines) || length(lines) == 0L) {
    cli::cli_abort(c("x" = "{.arg lines} must be a non-empty character vector of JSON documents."))
  }
  seen <- character()
  rows <- list()
  for (ln in rev(utils::tail(lines, max_docs))) {
    if (!nzchar(ln)) next
    doc <- jsonlite::fromJSON(ln, simplifyVector = FALSE)
    for (r in doc$replies) {
      if (!isTRUE(r$ok) || is.null(r$reply) || r$dex %in% seen) next
      meta <- r$reply[[1L]]
      u <- meta$universe
      if (length(u) == 0L) next
      seen <- c(seen, r$dex)
      slot <- as.POSIXct(substr(doc$slot, 1L, 19L), format = "%Y-%m-%dT%H:%M:%S", tz = "UTC")
      rows[[length(rows) + 1L]] <- tibble::tibble(
        dex = r$dex,
        coin = vapply(u, function(m) as.character(m$name), character(1)),
        sz_decimals = vapply(u, function(m) {
          if (is.null(m$szDecimals)) NA_real_ else as.numeric(m$szDecimals)
        }, numeric(1)),
        growth_mode = vapply(u, function(m) {
          g <- m$growthMode
          if (is.null(g)) return(FALSE)
          if (!identical(g, "enabled")) {
            cli::cli_abort(c("x" = "Unknown {.field growthMode} {.val {g}} on {.val {m$name}}.",
                             "i" = "Only \"enabled\" or absent is defined; refusing to guess."))
          }
          TRUE
        }, logical(1)),
        deployer_fee_scale = vapply(u, function(m) .hl_cob_num(m$deployerFeeScale, "deployerFeeScale"),
                                    numeric(1)),
        slot = slot
      )
    }
  }
  if (length(rows) == 0L) {
    cli::cli_abort(c("x" = "No usable {.field metaAndAssetCtxs} reply in the last {max_docs} document{?s}.",
                     "i" = "Cannot read szDecimals, growthMode or deployerFeeScale."))
  }
  dplyr::bind_rows(rows)
}

#' Funding parameters, newest value per market and field
#'
#' @param params The `perp_dex_params` table (dex, coin, field, value, fetched_at), or NULL
#'   when it is not published yet.
#' @return Tibble: coin, multiplier, interest_per_8h (NA where the reply gives none),
#'   params_fetched_at. Empty when `params` is NULL or has no rows.
#' @noRd
hl_cob_latest_dex_params <- function(params) {
  empty <- tibble::tibble(coin = character(), multiplier = numeric(),
                          interest_per_8h = numeric(), params_fetched_at = as.POSIXct(character(), tz = "UTC"))
  if (is.null(params) || nrow(params) == 0L) return(empty)
  need <- c("dex", "coin", "field", "value", "fetched_at")
  if (!all(need %in% names(params))) {
    cli::cli_abort(c("x" = "{.arg params} lacks column{?s} {.field {setdiff(need, names(params))}}."))
  }
  latest <- params |>
    dplyr::arrange(.data$coin, .data$field, dplyr::desc(.data$fetched_at)) |>
    dplyr::distinct(.data$coin, .data$field, .keep_all = TRUE)
  mult <- latest[latest$field == "assetToFundingMultiplier", c("coin", "value", "fetched_at")]
  intr <- latest[latest$field == "assetToFundingInterestRate", c("coin", "value")]
  out <- tibble::tibble(
    coin = mult$coin,
    multiplier = vapply(mult$value, .hl_cob_num, numeric(1), what = "assetToFundingMultiplier",
                        USE.NAMES = FALSE),
    params_fetched_at = mult$fetched_at
  )
  io <- vapply(intr$value, .hl_cob_num, numeric(1), what = "assetToFundingInterestRate",
               USE.NAMES = FALSE)
  out$interest_per_8h <- io[match(out$coin, intr$coin)]
  out[c("coin", "multiplier", "interest_per_8h", "params_fetched_at")]
}

# ── Pure arithmetic ─────────────────────────────────────────────────────────

#' Hourly funding rate to a rate a year paid by a LONG
#'
#' Funding accrues every hour, so a year is 8,760 hourly rates. The sign follows the
#' venue: positive means longs pay shorts.
#' @param rate_per_hour Numeric: the stored hourly rate (`perp_funding.rate_per_hour`).
#' @return Numeric, a fraction a year (0.05 is 5%).
#' @noRd
hl_cob_annualise_funding <- function(rate_per_hour) {
  if (!is.numeric(rate_per_hour)) {
    cli::cli_abort(c("x" = "{.arg rate_per_hour} must be numeric, not {.cls {class(rate_per_hour)}}."))
  }
  rate_per_hour * .HL_COB_HOURS_PER_YEAR
}

#' Funding paid by one side
#'
#' A short receives what a long pays, so its paid funding is the negative.
#' @param long_paid Numeric: funding paid by a long.
#' @param side "long" or "short".
#' @noRd
hl_cob_side_paid <- function(long_paid, side = c("long", "short")) {
  side <- match.arg(side)
  if (side == "long") long_paid else -long_paid
}

# ISO year-week label of UTC times: the bootstrap's block.
.hl_cob_week <- function(time) format(as.POSIXct(time, tz = "UTC"), "%G-%V", tz = "UTC")

#' Weekly-block bootstrap interval of a mean or a median
#'
#' Whole ISO weeks are resampled with replacement (hourly funding is serially correlated,
#' so single observations are not exchangeable), `reps` times; the interval is the
#' percentile one at `level`. Deterministic: the seed is fixed and restored.
#'
#' @param x Numeric, finite, no NA.
#' @param block Character/factor of the same length: the week of each value.
#' @param stat "mean" or "median".
#' @param level Coverage (0.90 gives the 5th to 95th percentile).
#' @param reps Number of resamples.
#' @param seed Integer seed.
#' @return Named numeric `c(lo, hi)`.
#' @noRd
hl_cob_block_boot_ci <- function(x, block, stat = c("mean", "median"),
                                 level = .HL_COB_BOOT_LEVEL, reps = .HL_COB_BOOT_REPS,
                                 seed = .HL_COB_BOOT_SEED) {
  stat <- match.arg(stat)
  if (!is.numeric(x) || length(x) == 0L || anyNA(x) || !all(is.finite(x))) {
    cli::cli_abort(c("x" = "{.arg x} must be a non-empty, finite, NA-free numeric vector."))
  }
  if (length(block) != length(x)) {
    cli::cli_abort(c("x" = "{.arg block} has {length(block)} value{?s}, {.arg x} has {length(x)}."))
  }
  if (!is.numeric(level) || length(level) != 1L || level <= 0 || level >= 1) {
    cli::cli_abort(c("x" = "{.arg level} must be one number in (0, 1)."))
  }
  groups <- split(x, factor(block))
  nb <- length(groups)
  if (nb < 2L) {
    cli::cli_abort(c("x" = "A block bootstrap needs at least 2 weekly blocks; got {nb}."))
  }
  sums <- vapply(groups, sum, numeric(1))
  cnts <- vapply(groups, length, numeric(1))
  one <- function() {
    i <- sample.int(nb, nb, replace = TRUE)
    if (stat == "mean") sum(sums[i]) / sum(cnts[i]) else stats::median(unlist(groups[i], use.names = FALSE))
  }
  draws <- withr::with_seed(seed, vapply(seq_len(reps), function(.) one(), numeric(1)))
  a <- (1 - level) / 2
  stats::setNames(unname(stats::quantile(draws, c(a, 1 - a), names = FALSE)), c("lo", "hi"))
}

#' Funding statistics of one market over one window (LONG side)
#'
#' Mean and median of the annualised hourly funding rate with weekly-block bootstrap 90%
#' intervals, and a status: fewer than 30 distinct days is INDETERMINATE; a mean whose
#' interval spans zero is INDETERMINATE for ranking (its sign is not established).
#'
#' @param time POSIXct (UTC) of the funding rows of ONE market.
#' @param rate_per_hour Numeric hourly rates, same length.
#' @param start,end Window, dates (inclusive).
#' @return One-row tibble: n_hours, n_days, mean/median with `_lo`/`_hi` (fractions a year,
#'   paid by a long), `status` ("ranked" or "INDETERMINATE: <why>").
#' @noRd
hl_cob_funding_stats <- function(time, rate_per_hour, start, end,
                                 reps = .HL_COB_BOOT_REPS, seed = .HL_COB_BOOT_SEED) {
  if (length(time) != length(rate_per_hour)) {
    cli::cli_abort(c("x" = "{.arg time} and {.arg rate_per_hour} differ in length."))
  }
  day <- as.Date(time, tz = "UTC")
  keep <- day >= as.Date(start) & day <= as.Date(end) & !is.na(rate_per_hour)
  t <- time[keep]; r <- hl_cob_annualise_funding(rate_per_hour[keep])
  n_days <- length(unique(as.Date(t, tz = "UTC")))
  empty <- tibble::tibble(
    n_hours = length(r), n_days = n_days,
    mean = NA_real_, mean_lo = NA_real_, mean_hi = NA_real_,
    median = NA_real_, median_lo = NA_real_, median_hi = NA_real_,
    status = NA_character_
  )
  if (n_days < .HL_COB_MIN_FUNDING_DAYS) {
    empty$status <- sprintf("INDETERMINATE: %d days of funding, fewer than %d", n_days,
                            .HL_COB_MIN_FUNDING_DAYS)
    return(empty)
  }
  wk <- .hl_cob_week(t)
  m  <- hl_cob_block_boot_ci(r, wk, "mean", reps = reps, seed = seed)
  md <- hl_cob_block_boot_ci(r, wk, "median", reps = reps, seed = seed)
  spans <- m[["lo"]] <= 0 && m[["hi"]] >= 0
  empty$mean <- mean(r); empty$mean_lo <- m[["lo"]]; empty$mean_hi <- m[["hi"]]
  empty$median <- stats::median(r); empty$median_lo <- md[["lo"]]; empty$median_hi <- md[["hi"]]
  empty$status <- if (spans) "INDETERMINATE: mean interval spans zero" else "ranked"
  empty
}

#' Interest-term baseline of the funding rate (fraction a year paid by a long)
#'
#' HIP-3 funding is `multiplier x (premium + clamp(interest - premium, +/-0.0005))` per 8
#' hours, so with the premium inside the clamp band it is `multiplier x interest`, paid
#' hourly at one eighth. A multiplier of 0.5 and the default interest of 0.01% per 8
#' hours give 5.475% a year. Returns NA, with the reason, when the multiplier is unknown.
#'
#' @param multiplier Numeric or NA: `assetToFundingMultiplier`.
#' @param interest_per_8h Numeric or NA: the market's own interest term, NA for the default.
#' @return Numeric.
#' @noRd
hl_cob_interest_baseline <- function(multiplier, interest_per_8h = NA_real_) {
  i <- ifelse(is.na(interest_per_8h), .HL_COB_DEFAULT_INTEREST_PER_8H, interest_per_8h)
  multiplier * i / 8 * .HL_COB_HOURS_PER_YEAR
}

#' Annualised volatility from daily closes
#'
#' Log close-to-close returns between CONSECUTIVE calendar days only.
#' @param date Date vector, strictly increasing.
#' @param close Numeric closes (> 0), same length.
#' @param weekday_only If TRUE, only returns whose bar is Monday to Friday, scaled by
#'   sqrt(252) (the ETF comparison's basis); else every day, scaled by sqrt(365).
#' @return Numeric fraction a year, NA when fewer than 2 returns.
#' @noRd
hl_cob_volatility <- function(date, close, weekday_only = FALSE) {
  if (length(date) != length(close)) {
    cli::cli_abort(c("x" = "{.arg date} and {.arg close} differ in length."))
  }
  if (length(date) < 2L) return(NA_real_)
  if (is.unsorted(date, strictly = TRUE)) {
    cli::cli_abort(c("x" = "{.arg date} must be strictly increasing."))
  }
  if (any(!is.na(close) & close <= 0)) {
    cli::cli_abort(c("x" = "{.arg close} must be positive."))
  }
  n <- length(date)
  ret <- log(close[-1L] / close[-n])
  consecutive <- as.numeric(diff(date)) == 1L
  d <- date[-1L]
  keep <- consecutive & is.finite(ret)
  if (weekday_only) keep <- keep & as.POSIXlt(d)$wday %in% 1:5
  if (sum(keep) < 2L) return(NA_real_)
  ppy <- if (weekday_only) .HL_COB_WEEKDAYS_PER_YEAR else .HL_COB_DAYS_PER_YEAR
  stats::sd(ret[keep]) * sqrt(ppy)
}

#' Taker-fee multiplier on a perp's base rate, from the published description
#'
#' Re-implemented from the PROSE of Hyperliquid's fee page (never from its code sample):
#' a builder-deployed (HIP-3) perp charges the protocol fee plus a deployer share of it,
#' `deployerFeeScale` being the deployer's share as a fraction of the user's fee. Above
#' 100% the protocol fee is raised to equal the deployer fee. So the all-in multiplier on
#' the base rate is `1 + s` for `s <= 1` and `2 s` above (at the standard `s = 1`, twice
#' the base rate: trade.xyz states 2x). Growth mode then cuts the all-in fee by 90% and
#' applies on top. A core (validator-operated) perp is charged the base rate.
#'
#' @param is_builder TRUE for a builder-deployed perp.
#' @param deployer_fee_scale Numeric >= 0, or NA where the reply gives none.
#' @param growth_mode Logical.
#' @return Numeric multiplier (NA when a builder perp's scale is unknown).
#' @noRd
hl_fee_multiplier <- function(is_builder, deployer_fee_scale, growth_mode) {
  n <- max(length(is_builder), length(deployer_fee_scale), length(growth_mode))
  lens <- c(length(is_builder), length(deployer_fee_scale), length(growth_mode))
  if (any(lens == 0L) || any(!lens %in% c(1L, n))) {
    cli::cli_abort(c("x" = "All three arguments must have the same length (or length 1)."))
  }
  is_builder <- rep_len(is_builder, n)
  deployer_fee_scale <- rep_len(deployer_fee_scale, n)
  growth_mode <- rep_len(growth_mode, n)
  if (any(deployer_fee_scale < 0, na.rm = TRUE)) {
    cli::cli_abort(c("x" = "{.arg deployer_fee_scale} cannot be negative."))
  }
  hip3 <- ifelse(is.na(deployer_fee_scale), NA_real_,
                 ifelse(deployer_fee_scale <= 1, 1 + deployer_fee_scale, 2 * deployer_fee_scale))
  growth <- ifelse(growth_mode, 0.1, 1)
  ifelse(is_builder, hip3 * growth, 1)
}

#' Round-trip taker cost in basis points of notional
#' @param taker_rate Base taker rate as a fraction (0.00045 is 0.045%).
#' @param multiplier From [hl_fee_multiplier()].
#' @return Numeric bps: opening and closing, both at the taker rate.
#' @noRd
hl_round_trip_taker_bps <- function(taker_rate, multiplier) {
  2 * taker_rate * multiplier * 1e4
}

#' Spread at the venue's impact size, weekday against weekend
#'
#' From 5-minute context snapshots: `(impact_ask_px - impact_bid_px) / mid_px` in basis
#' points, per snapshot (a missing price, a non-positive mid or a crossed book is dropped
#' and counted), then the median per day type (UTC Monday to Friday, or Saturday and
#' Sunday) with the number of distinct days each rests on. Fewer than 20 weekday days:
#' INDETERMINATE. The impact notional is NOT in the data (a column of the table says where
#' it comes from).
#'
#' @param ctx Data frame: dex, coin, fetched_at (POSIXct UTC), mid_px, impact_bid_px,
#'   impact_ask_px.
#' @return Tibble, one row per market: spread_weekday_bps, spread_weekday_days,
#'   spread_weekend_bps, spread_weekend_days, n_dropped, spread_status.
#' @noRd
hl_impact_spread_summary <- function(ctx) {
  need <- c("dex", "coin", "fetched_at", "mid_px", "impact_bid_px", "impact_ask_px")
  if (!all(need %in% names(ctx))) {
    cli::cli_abort(c("x" = "{.arg ctx} lacks column{?s} {.field {setdiff(need, names(ctx))}}."))
  }
  if (nrow(ctx) == 0L) {
    return(tibble::tibble(dex = character(), coin = character(), spread_weekday_bps = numeric(),
                          spread_weekday_days = integer(), spread_weekend_bps = numeric(),
                          spread_weekend_days = integer(), n_dropped = integer(),
                          spread_status = character()))
  }
  d <- ctx |>
    dplyr::mutate(
      spread_bps = (.data$impact_ask_px - .data$impact_bid_px) / .data$mid_px * 1e4,
      valid = is.finite(.data$spread_bps) & .data$mid_px > 0 & .data$impact_ask_px >= .data$impact_bid_px,
      day = as.Date(.data$fetched_at, tz = "UTC"),
      day_type = ifelse(as.POSIXlt(.data$fetched_at, tz = "UTC")$wday %in% 1:5, "weekday", "weekend")
    )
  d |>
    dplyr::group_by(.data$dex, .data$coin) |>
    dplyr::summarise(
      spread_weekday_bps = stats::median(.data$spread_bps[.data$valid & .data$day_type == "weekday"]),
      spread_weekday_days = length(unique(.data$day[.data$valid & .data$day_type == "weekday"])),
      spread_weekend_bps = stats::median(.data$spread_bps[.data$valid & .data$day_type == "weekend"]),
      spread_weekend_days = length(unique(.data$day[.data$valid & .data$day_type == "weekend"])),
      n_dropped = sum(!.data$valid),
      .groups = "drop"
    ) |>
    dplyr::mutate(
      spread_status = ifelse(
        .data$spread_weekday_days < .HL_COB_MIN_WEEKDAY_DAYS,
        sprintf("INDETERMINATE: %d weekday days of snapshots, fewer than %d",
                .data$spread_weekday_days, .HL_COB_MIN_WEEKDAY_DAYS),
        "ok"
      )
    )
}

#' Smallest tradeable notional of a market
#'
#' A size is rounded to `szDecimals`, so the smallest size step is `10^-szDecimals` units;
#' its value is that times the price. An order below $10 is rejected, so the smallest
#' tradeable notional is the larger of $10 and one step.
#'
#' @param sz_decimals Numeric: the market's `szDecimals`.
#' @param price Numeric: the latest price in USD.
#' @return Tibble: step_usd, min_notional_usd.
#' @noRd
hl_min_notional <- function(sz_decimals, price) {
  if (length(sz_decimals) != length(price)) {
    cli::cli_abort(c("x" = "{.arg sz_decimals} and {.arg price} differ in length."))
  }
  if (any(!is.na(price) & price <= 0) || any(!is.na(sz_decimals) & sz_decimals < 0)) {
    cli::cli_abort(c("x" = "{.arg price} must be positive and {.arg sz_decimals} non-negative."))
  }
  step <- 10^(-sz_decimals) * price
  tibble::tibble(step_usd = step, min_notional_usd = pmax(.HL_COB_MIN_ORDER_USD, step))
}

#' Capital below which a rebalance trade falls under the $10 minimum
#'
#' The one note on the page (not a column): a trade of `trade_share` of a leg's capital is
#' at least $10 only if capital is at least `10 / (trade_share x leg_weight)`.
#' @param trade_share Fraction of a leg's capital a rebalance moves (illustrative).
#' @param leg_weight A leg's share of capital.
#' @return Numeric USD.
#' @noRd
hl_min_capital <- function(trade_share, leg_weight) {
  if (!is.numeric(trade_share) || !is.numeric(leg_weight) || any(trade_share <= 0) || any(leg_weight <= 0)) {
    cli::cli_abort(c("x" = "{.arg trade_share} and {.arg leg_weight} must be positive numbers."))
  }
  .HL_COB_MIN_ORDER_USD / trade_share / leg_weight
}

#' Cost of getting the same exposure through an ETF, per unit of notional a year
#'
#' On the excess-return basis of #1105's identity. A LONG pays the risk-free rate it does
#' not earn, less the distributions it receives, plus the expense ratio:
#' `rf - distribution_yield + expense_ratio`. A SHORT earns that carry and the expense
#' ratio is charged to the fund, not the short: `-(rf - distribution_yield) - expense_ratio`,
#' plus a borrow cost. With no borrow source the short route is NA, never zero.
#'
#' @param side "long" or "short".
#' @param rf Risk-free rate, fraction a year (bond-equivalent DTB3).
#' @param distribution_yield Trailing 12-month distributions over price, fraction.
#' @param expense_ratio Fraction a year.
#' @param borrow Borrow cost of a short, fraction a year, or NA when there is no source.
#' @return Numeric (NA if any needed input is NA).
#' @noRd
hl_etf_route_cost <- function(side = c("long", "short"), rf, distribution_yield,
                              expense_ratio, borrow = NA_real_) {
  side <- match.arg(side)
  if (side == "long") {
    rf - distribution_yield + expense_ratio
  } else {
    -(rf - distribution_yield) - expense_ratio + borrow
  }
}

#' Trailing 12-month distribution yield of an ETF
#' @param prices Tibble: symbol, date, close (the B0 Yahoo parser's `prices`).
#' @param dividends Tibble: symbol, date, dividend (its `dividends`).
#' @param symbol The ETF.
#' @param asof Date: the last day counted.
#' @return Numeric fraction; NA when the price history does not cover 365 days before
#'   `asof` (a missing history is not a zero yield).
#' @noRd
hl_distribution_yield <- function(prices, dividends, symbol, asof) {
  p <- prices[prices$symbol == symbol & prices$date <= asof & !is.na(prices$close), ]
  if (nrow(p) == 0L || min(p$date) > asof - .HL_COB_DAYS_PER_YEAR) return(NA_real_)
  last <- p[which.max(p$date), ]
  d <- dividends[dividends$symbol == symbol & dividends$date > asof - .HL_COB_DAYS_PER_YEAR &
                   dividends$date <= asof, ]
  sum(d$dividend) / last$close
}

# ── The distribution-yield snapshot (fallback when Yahoo fails at build) ─────

#' TRUE where a distribution yield is finite and in [0, 0.2] (GLD legitimately pays 0)
#' @param y Numeric vector.
#' @return Logical vector, FALSE for NA.
#' @noRd
.hl_cob_yield_ok <- function(y) {
  !is.na(y) & is.finite(y) & y >= 0 & y <= .HL_COB_MAX_DISTRIBUTION_YIELD
}

#' Read the committed yield snapshot, validating it
#'
#' Not a MANUAL file (it is written by `scripts/fetch_t0_inputs.R --yield-snapshot=`), so it
#' has its own reader. A row with an unreadable yield or date is kept with NA so that the
#' picker can say so; a missing file, missing columns or duplicated ETFs give no data.
#' @param path The CSV path.
#' @return List: `data` (tibble etf, distribution_yield, asof, source; or NULL) and `reason`.
#' @noRd
.hl_cob_read_yield_snapshot <- function(path = here::here("data/hl_cob", .HL_COB_SNAPSHOT_FILE)) {
  bad <- function(why) list(data = NULL, reason = why)
  if (!file.exists(path)) return(bad("no snapshot file"))
  d <- tryCatch(utils::read.csv(path, comment.char = "#", stringsAsFactors = FALSE,
                                colClasses = "character"),
                error = function(e) e)
  if (inherits(d, "error")) return(bad(paste0("snapshot unreadable: ", conditionMessage(d))))
  need <- c("etf", "distribution_yield", "asof", "source")
  if (!all(need %in% names(d)) || nrow(d) == 0L) return(bad("snapshot has no rows or lacks a column"))
  if (anyDuplicated(d$etf) > 0L) return(bad("snapshot lists an ETF twice"))
  num_ok <- grepl("^[0-9]+(\\.[0-9]+)?([eE]-?[0-9]+)?$", d$distribution_yield)
  y <- rep(NA_real_, nrow(d))
  y[num_ok] <- as.numeric(d$distribution_yield[num_ok])
  date_ok <- grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", d$asof)
  dt <- rep(as.Date(NA), nrow(d))
  dt[date_ok] <- as.Date(d$asof[date_ok], format = "%Y-%m-%d")
  list(data = tibble::tibble(etf = d$etf, distribution_yield = y, asof = dt, source = d$source),
       reason = NA_character_)
}

#' The usable snapshot yield of one ETF, or why there is none
#' @param snap Result of [.hl_cob_read_yield_snapshot()].
#' @param sym The ETF.
#' @param today The build date.
#' @param max_age Oldest snapshot (days) still used.
#' @return List: `yield` (NA when unusable), `asof` (Date), `why` (NA when usable).
#' @noRd
.hl_cob_snapshot_pick <- function(snap, sym, today, max_age = .HL_COB_SNAPSHOT_MAX_AGE_DAYS) {
  no <- function(why) list(yield = NA_real_, asof = as.Date(NA), why = why)
  if (is.null(snap$data)) return(no(snap$reason))
  r <- snap$data[snap$data$etf == sym, ]
  if (nrow(r) == 0L) return(no(paste0("no row for ", sym)))
  if (!.hl_cob_yield_ok(r$distribution_yield) || is.na(r$asof)) {
    return(no(paste0("the row for ", sym, " is invalid")))
  }
  age <- as.numeric(today - r$asof)
  if (age < 0) return(no(paste0("snapshot of ", format(r$asof), " is dated after the build")))
  if (age > max_age) {
    return(no(sprintf("snapshot of %s is older than %d days", format(r$asof), as.integer(max_age))))
  }
  list(yield = r$distribution_yield, asof = r$asof, why = NA_character_)
}

#' A short, cell-sized cause from an error message
#'
#' No cli glyphs or "Host:" lines reach a cell: an HTTP status becomes a fixed phrase,
#' anything else its first sentence, cut at 80 characters.
#' @param msg The error message text.
#' @return One character string.
#' @noRd
.hl_cob_short_cause <- function(msg) {
  m <- trimws(gsub("[[:space:]]+", " ", cli::ansi_strip(paste(msg, collapse = " "))))
  m <- trimws(gsub("[✖ℹ✔•!]", " ", m))
  m <- trimws(gsub("[[:space:]]+", " ", m))
  code <- regmatches(m, regexpr("HTTP [0-9]{3}", m))
  if (length(code) == 1L) {
    n <- as.integer(sub("HTTP ", "", code))
    return(if (n >= 400L && n < 500L) sprintf("Yahoo refused the request (HTTP %d)", n)
           else sprintf("Yahoo failed (HTTP %d)", n))
  }
  first <- sub("\\. .*$", "", m)
  first <- sub("\\.$", "", first)
  if (!nzchar(first)) first <- "unknown cause"
  if (nchar(first) > 80L) first <- paste0(substr(first, 1L, 77L), "...")
  paste0("Yahoo failed (", first, ")")
}

#' Distribution yields of the ETFs, Yahoo first, the committed snapshot as fallback
#'
#' Only SPY and GLD are ever fetched. When Yahoo fails for one of them, a usable snapshot row
#' (see [.hl_cob_snapshot_pick()]) supplies the yield and the source is recorded as
#' "snapshot" with its date; otherwise the yield is NA and the reason carries the actual cause.
#' @param symbols ETF tickers wanted.
#' @param asof The build date.
#' @param fetch Function(symbol) returning the raw Yahoo chart text.
#' @param snapshot Result of [.hl_cob_read_yield_snapshot()].
#' @param fetched Tickers that are fetched at all.
#' @return Tibble: etf, distribution_yield, reason, yield_source ("yahoo", "snapshot" or NA),
#'   snapshot_asof (Date, set only for a snapshot).
#' @noRd
.hl_cob_etf_yields <- function(symbols, asof = Sys.Date(), fetch = hl_fetch_yahoo_chart,
                               snapshot = .hl_cob_read_yield_snapshot(),
                               fetched = c("SPY", "GLD")) {
  na_date <- as.Date(NA)
  one <- function(sym) {
    res <- tryCatch(
      list(parsed = hl_parse_yahoo_chart(fetch(sym), sym), reason = NA_character_),
      error = function(e) list(parsed = NULL, reason = conditionMessage(e))
    )
    if (is.null(res$parsed)) {
      cause <- .hl_cob_short_cause(res$reason)
      pk <- .hl_cob_snapshot_pick(snapshot, sym, asof)
      if (!is.na(pk$yield)) {
        return(list(yield = pk$yield, reason = NA_character_, source = "snapshot", asof = pk$asof))
      }
      return(list(yield = NA_real_, asof = na_date, source = NA_character_,
                  reason = paste0(cause, " at build; no usable snapshot (", pk$why, ")")))
    }
    y <- hl_distribution_yield(res$parsed$prices, res$parsed$dividends, sym, asof)
    list(yield = y, source = if (is.na(y)) NA_character_ else "yahoo", asof = na_date,
         reason = if (is.na(y)) "Yahoo history shorter than 365 days" else NA_character_)
  }
  got <- stats::setNames(lapply(intersect(fetched, symbols), one), intersect(fetched, symbols))
  pick <- function(field, type) {
    vapply(symbols, function(s) if (s %in% names(got)) got[[s]][[field]] else type, type)
  }
  tibble::tibble(
    etf = symbols,
    distribution_yield = unname(pick("yield", NA_real_)),
    reason = unname(vapply(symbols, function(s) {
      if (s %in% names(got)) got[[s]]$reason else "no Yahoo history fetched for this ETF"
    }, character(1))),
    yield_source = unname(pick("source", NA_character_)),
    snapshot_asof = as.Date(unname(pick("asof", NA_real_)))
  )
}

#' The ETFs whose yield came from the snapshot, with its date (for the page's note)
#' @param yields Result of [.hl_cob_etf_yields()].
#' @return Tibble: etf, snapshot_asof (zero rows when none).
#' @noRd
.hl_cob_snapshot_used <- function(yields) {
  k <- !is.na(yields$yield_source) & yields$yield_source == "snapshot"
  tibble::tibble(etf = yields$etf[k], snapshot_asof = yields$snapshot_asof[k])
}

#' Write the yield snapshot from prices and dividends already validated
#'
#' Computes [hl_distribution_yield()] per symbol (no second fetch). Writes only when every
#' yield is finite and in [0, 0.2]; otherwise nothing is written.
#' @param prices,dividends The validated T0 tables.
#' @param path Output CSV path.
#' @param asof The date the yields are computed to (default today).
#' @param symbols The ETFs.
#' @return List: `status` (0 written, 3 refused) and `message`.
#' @noRd
hl_cob_write_yield_snapshot <- function(prices, dividends, path, asof = Sys.Date(),
                                        symbols = c("SPY", "GLD")) {
  y <- vapply(symbols, function(s) hl_distribution_yield(prices, dividends, s, asof), numeric(1))
  if (!all(.hl_cob_yield_ok(y))) {
    return(list(status = 3L, message = paste0(
      "refused: yield(s) not finite or outside [0, ", .HL_COB_MAX_DISTRIBUTION_YIELD, "]: ",
      paste0(symbols, "=", format(y), collapse = ", "))))
  }
  last_day <- vapply(symbols, function(s) {
    as.numeric(max(prices$date[prices$symbol == s & prices$date <= asof]))
  }, numeric(1))
  snap_asof <- as.Date(min(last_day))
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  lines <- c(
    "# Written by scripts/fetch_t0_inputs.R --yield-snapshot=PATH; do not edit by hand (not a MANUAL file).",
    "# Trailing 12-month distributions over the last close, fraction a year; asof = date of the last close used.",
    "etf,distribution_yield,asof,source",
    paste(symbols, format(y, digits = 10, trim = TRUE), format(snap_asof),
          "Yahoo v8 chart via scripts/fetch_t0_inputs.R", sep = ",")
  )
  writeLines(lines, path)
  list(status = 0L, message = paste0("wrote ", path))
}

# ── Order-book depth at fixed trade sizes (#1103) ───────────────────────────

# Cost of crossing one side of a book at one size, walking the levels: list(fill_px, reason).
# `px`, `sz` are one side's levels from the touch outwards (price in USD, size in COIN units);
# `size_usd` is the notional to fill. The fill price is the volume-weighted average price:
# the notional divided by the quantity it buys (or sells) across the levels it eats.
.hl_book_walk <- function(px, sz, size_usd) {
  cum <- cumsum(px * sz)
  n <- length(cum)
  if (cum[n] < size_usd) {
    return(list(fill_px = NA_real_,
                reason = sprintf("book too thin: %d levels hold %s USD, size is %s USD", n,
                                 format(round(cum[n]), big.mark = ","),
                                 format(size_usd, big.mark = ",", scientific = FALSE))))
  }
  k <- which(cum >= size_usd)[1L]
  qty_before <- if (k > 1L) sum(sz[seq_len(k - 1L)]) else 0
  usd_before <- if (k > 1L) cum[k - 1L] else 0
  qty <- qty_before + (size_usd - usd_before) / px[k]
  list(fill_px = size_usd / qty, reason = NA_character_)
}

# TRUE when a book is usable: equal-length finite positive levels, bids falling, asks rising,
# not crossed. The drain's parser enforces the same; a summary over many snapshots drops a bad
# one and counts it, the single-book function aborts.
.hl_book_valid <- function(bid_px, bid_sz, ask_px, ask_sz) {
  ok_side <- function(px, sz) {
    length(px) > 0L && length(px) == length(sz) && all(is.finite(px)) && all(is.finite(sz)) &&
      all(px > 0) && all(sz > 0)
  }
  ok_side(bid_px, bid_sz) && ok_side(ask_px, ask_sz) &&
    !is.unsorted(rev(bid_px), strictly = TRUE) && !is.unsorted(ask_px, strictly = TRUE) &&
    bid_px[1L] < ask_px[1L]
}

#' Quoted spread of one book in basis points of the mid price
#' @param bid_px,ask_px Best bid and best ask (USD).
#' @return Numeric bps: `(ask - bid) / mid * 1e4`.
#' @noRd
hl_book_quoted_spread_bps <- function(bid_px, ask_px) {
  (ask_px - bid_px) / ((ask_px + bid_px) / 2) * 1e4
}

#' Fill price and cost of buying and selling fixed notionals against one book snapshot
#'
#' A BUY walks the asks, a SELL walks the bids, each for `size_usd` of notional (price x
#' size in coin units summed over the levels eaten). The fill price is the volume-weighted
#' average; the cost is its distance from the mid price in basis points, positive when it
#' is worse than mid (a buy above mid, a sell below). A side whose levels hold less than the
#' size cannot be filled: the fill price and cost are NA and `reason` says how much it holds.
#'
#' @param bid_px,bid_sz Bid levels from the best outwards: price (USD), size (coin units).
#' @param ask_px,ask_sz Ask levels from the best outwards.
#' @param sizes_usd Notional per side, USD.
#' @return Tibble, one row per side and size: side ("buy"/"sell"), size_usd, fill_px, cost_bps, reason.
#' @noRd
hl_book_fill_cost <- function(bid_px, bid_sz, ask_px, ask_sz, sizes_usd = .HL_COB_DEPTH_SIZES_USD) {
  if (!is.numeric(sizes_usd) || length(sizes_usd) == 0L || anyNA(sizes_usd) || any(sizes_usd <= 0)) {
    cli::cli_abort(c("x" = "{.arg sizes_usd} must be positive numbers (USD notional)."))
  }
  if (!.hl_book_valid(bid_px, bid_sz, ask_px, ask_sz)) {
    cli::cli_abort(c("x" = "The book is not usable: levels must be finite and positive, bids falling, asks rising, best bid below best ask."))
  }
  mid <- (bid_px[1L] + ask_px[1L]) / 2
  one <- function(side, size) {
    w <- if (side == "buy") .hl_book_walk(ask_px, ask_sz, size) else .hl_book_walk(bid_px, bid_sz, size)
    cost <- if (is.na(w$fill_px)) NA_real_ else if (side == "buy") (w$fill_px / mid - 1) * 1e4 else (1 - w$fill_px / mid) * 1e4
    tibble::tibble(side = side, size_usd = size, fill_px = w$fill_px, cost_bps = cost, reason = w$reason)
  }
  grid <- expand.grid(size = sizes_usd, side = c("buy", "sell"), stringsAsFactors = FALSE)
  dplyr::bind_rows(Map(one, grid$side, grid$size))
}

#' Per-market summary of order-book depth across snapshots
#'
#' Full-precision snapshots only (`n_sig_figs == 0`: the coarse one merges levels, so its depth
#' is not the book's). Per snapshot, the cost of a buy and of a sell at each size, as in
#' [hl_book_fill_cost()]; a snapshot too thin to fill a size counts as an INFINITE cost, so the
#' median and the percentile are never taken over only the books that happened to be deep
#' enough. A median or percentile that is infinite is NA (the book was too thin that often).
#' The percentile is `pctl` with no interpolation (an observed snapshot's cost). A market with
#' fewer than `min_snapshots` usable snapshots is INDETERMINATE and shows no figure.
#'
#' @param books Data frame: dex, coin, n_sig_figs, bid_px, bid_sz, ask_px, ask_sz (the last
#'   four are list columns, one numeric vector per snapshot).
#' @param sizes_usd,pctl,min_snapshots See the constants.
#' @return Tibble, one row per market, side ("buy"/"sell") and size: n_snapshots (usable),
#'   n_invalid, n_thin, cost_median_bps, cost_p90_bps (the `pctl` percentile), spread_median_bps, status
#'   ("ok", "NA: ..." or "INDETERMINATE: ...").
#' @noRd
hl_book_depth_summary <- function(books, sizes_usd = .HL_COB_DEPTH_SIZES_USD, pctl = .HL_COB_DEPTH_PCTL,
                                  min_snapshots = .HL_COB_MIN_BOOK_SNAPSHOTS) {
  need <- c("dex", "coin", "n_sig_figs", "bid_px", "bid_sz", "ask_px", "ask_sz")
  if (!all(need %in% names(books))) {
    cli::cli_abort(c("x" = "{.arg books} lacks column{?s} {.field {setdiff(need, names(books))}}."))
  }
  if (!is.numeric(pctl) || length(pctl) != 1L || pctl <= 0 || pctl >= 1) {
    cli::cli_abort(c("x" = "{.arg pctl} must be one number in (0, 1)."))
  }
  empty <- tibble::tibble(dex = character(), coin = character(), side = character(),
                          size_usd = numeric(), n_snapshots = integer(), n_invalid = integer(),
                          n_thin = integer(), cost_median_bps = numeric(), cost_p90_bps = numeric(),
                          spread_median_bps = numeric(), status = character())
  b <- books[books$n_sig_figs %in% 0L, ]
  if (nrow(b) == 0L) return(empty)
  ns <- length(sizes_usd)
  inf_if_na <- function(v) ifelse(is.na(v), Inf, v)
  per_snapshot <- function(i) {
    bp <- b$bid_px[[i]]; bs <- b$bid_sz[[i]]; ap <- b$ask_px[[i]]; az <- b$ask_sz[[i]]
    if (!.hl_book_valid(bp, bs, ap, az)) return(rep(NA_real_, 2L * ns + 1L))
    f <- hl_book_fill_cost(bp, bs, ap, az, sizes_usd)
    c(inf_if_na(f$cost_bps[f$side == "buy"]), inf_if_na(f$cost_bps[f$side == "sell"]),
      hl_book_quoted_spread_bps(bp[1L], ap[1L]))
  }
  m <- vapply(seq_len(nrow(b)), per_snapshot, numeric(2L * ns + 1L))
  m <- matrix(m, nrow = 2L * ns + 1L)
  rows <- list()
  key <- paste(b$dex, b$coin, sep = "\r")
  for (kk in unique(key)) {
    idx <- which(key == kk)
    sub <- m[, idx, drop = FALSE]
    valid <- !is.na(sub[1L, ])
    n_ok <- sum(valid)
    spread <- if (n_ok >= min_snapshots) stats::median(sub[2L * ns + 1L, valid]) else NA_real_
    for (dir in c("buy", "sell")) {
      for (j in seq_len(ns)) {
        v <- sub[(if (dir == "buy") 0L else ns) + j, valid]
        thin <- sum(is.infinite(v))
        med <- if (n_ok >= min_snapshots) stats::median(v) else NA_real_
        p90 <- if (n_ok >= min_snapshots) unname(stats::quantile(v, pctl, type = 1)) else NA_real_
        status <- if (n_ok < min_snapshots) {
          sprintf("INDETERMINATE: %d order-book snapshots, fewer than %d", n_ok, min_snapshots)
        } else if (is.infinite(med)) {
          sprintf("NA: book too thin to fill %s USD in %d of %d snapshots",
                  format(sizes_usd[j], big.mark = ",", scientific = FALSE), thin, n_ok)
        } else "ok"
        rows[[length(rows) + 1L]] <- tibble::tibble(
          dex = b$dex[idx[1L]], coin = b$coin[idx[1L]], side = dir, size_usd = sizes_usd[j],
          n_snapshots = n_ok, n_invalid = length(idx) - n_ok, n_thin = thin,
          cost_median_bps = if (is.infinite(med)) NA_real_ else med,
          cost_p90_bps = if (is.infinite(p90)) NA_real_ else p90,
          spread_median_bps = spread, status = status)
      }
    }
  }
  dplyr::bind_rows(rows)
}

#' The read-step of the book snapshots: filter and column choice, as a function of the data
#'
#' The table is large (20 levels a side as list columns), so it is cut in the read: the coins
#' of the liquid set, full precision only, snapshots since `since`, and only the columns the
#' summary uses. Reads `hyperliquid/perp_l2_book/date=*/cf-2.parquet`.
#' @param coins Coins of the liquid set.
#' @param since POSIXct (UTC): the earliest `run_time` kept.
#' @return A function(lazy_table) -> lazy_table, for `.hl_cob_read_optional(url, prep)`.
#' @noRd
hl_cob_book_prep <- function(coins, since) {
  function(x) {
    x |>
      dplyr::filter(coin %in% !!coins, n_sig_figs == 0L, run_time >= !!since) |>
      dplyr::select(dex, coin, run_time, n_sig_figs, bid_px, bid_sz, ask_px, ask_sz)
  }
}

# ── The liquid set ──────────────────────────────────────────────────────────

#' The liquid set of markets (one function: this target now, `trade_set.json` later)
#'
#' Live perps only (a market the venue lists as delisted, or one absent from the market
#' table, is out), ranked by the 30-day MEDIAN of traded value, `volume_base x close` in
#' USD per UTC day (a day with no volume is a zero, it is not skipped; the median is over
#' the bars present in the window). The strategy
#' legs are in unconditionally, even below the threshold; the rest of the set is the top
#' `n_top` by that median. This first version is a SNAPSHOT with no hysteresis (a market
#' near the cut can drop out next week): hysteresis needs a history of weekly reads, and
#' the `trade_set.json` writer adds it.
#'
#' @param daily Data frame: dex, coin, date, close, volume_base.
#' @param markets Data frame: dex, coin, is_delisted (the venue's own flag).
#' @param legs Character: strategy-leg coins, always included if live.
#' @param n_top Number of top markets by median traded value.
#' @param window_days Window of the median, ending at the latest bar of `daily`.
#' @return Tibble: dex, coin, traded_value_median_usd, rank, selection ("strategy leg",
#'   "top N", or both), ordered by rank. A leg that is delisted or absent is not returned:
#'   it is reported by the caller through [hl_liquid_set_missing_legs()].
#' @noRd
hl_liquid_set <- function(daily, markets, legs = .HL_COB_LEG_COINS,
                          n_top = .HL_COB_TOP_N, window_days = .HL_COB_LIQ_WINDOW_DAYS) {
  need_d <- c("dex", "coin", "date", "close", "volume_base")
  need_m <- c("dex", "coin", "is_delisted")
  if (!all(need_d %in% names(daily)) || !all(need_m %in% names(markets))) {
    cli::cli_abort(c("x" = "{.arg daily} needs {.field {need_d}}; {.arg markets} needs {.field {need_m}}."))
  }
  if (nrow(daily) == 0L) {
    cli::cli_abort(c("x" = "{.arg daily} has no rows; the liquid set cannot be built."))
  }
  last_day <- max(daily$date)
  live <- markets[!is.na(markets$is_delisted) & !markets$is_delisted, c("dex", "coin")]
  med <- daily |>
    dplyr::filter(.data$date > last_day - window_days) |>
    dplyr::mutate(traded_value = .data$volume_base * .data$close) |>
    dplyr::group_by(.data$dex, .data$coin) |>
    dplyr::summarise(traded_value_median_usd = stats::median(.data$traded_value, na.rm = TRUE),
                     .groups = "drop") |>
    dplyr::semi_join(live, by = c("dex", "coin")) |>
    dplyr::arrange(dplyr::desc(.data$traded_value_median_usd), .data$dex, .data$coin) |>
    dplyr::mutate(rank = dplyr::row_number())
  is_leg <- med$coin %in% legs
  is_top <- med$rank <= n_top
  med$selection <- ifelse(is_leg & is_top, "strategy leg; top N",
                          ifelse(is_leg, "strategy leg", ifelse(is_top, "top N", NA_character_)))
  med[!is.na(med$selection), ]
}

#' Legs that could not enter the liquid set, with the reason
#' @param set Result of [hl_liquid_set()].
#' @param daily,markets As for it.
#' @param legs The legs asked for.
#' @return Tibble: coin, reason (empty when every leg is in).
#' @noRd
hl_liquid_set_missing_legs <- function(set, daily, markets, legs = .HL_COB_LEG_COINS) {
  miss <- setdiff(legs, set$coin)
  reason <- vapply(miss, function(cn) {
    mk <- markets[markets$coin == cn, ]
    if (nrow(mk) == 0L) "not in the venue's market table"
    else if (isTRUE(mk$is_delisted[1L])) "delisted"
    else if (!cn %in% daily$coin) "no daily bars"
    else "not selected"
  }, character(1))
  tibble::tibble(coin = miss, reason = unname(reason))
}
