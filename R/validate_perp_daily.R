# Validation gate for the published Hyperliquid daily perp table (#870)
#
# Follows the repo's pointblank pattern (R/validate*.R): a plain function that
# builds an agent, interrogates it and reports. Unlike validate_equity() it ABORTS
# on a failure, because this table is published and a bad bar must not go out.
# Not wired into docs/_targets.R: the table is built and published by
# scripts/fetch_hyperliquid.R, outside the targets store, and the existing
# validate_*() functions are not targets either.

# The columns every published perp_daily row must carry (one home for the list).
PERP_DAILY_REQUIRED_COLS <- c(
  "dex", "coin", "date", "open", "high", "low", "close", "volume_base",
  "instrument_type"
)

#' Validate the published `perp_daily` table
#'
#' Checks, in order: the required columns exist; the table has rows; the key
#' (`dex`, `coin`, `date`) is unique (the upsert key of
#' scripts/fetch_hyperliquid.R); `low <= open`, `low <= close`, `open <= high`,
#' `close <= high`; `volume_base >= 0`; no `date` after `today`. A missing value
#' in a price or volume passes that step (pre-launch bars are kept, #870).
#' The four price-order steps skip a row with `volume_base` exactly 0 (no trade,
#' so its open and close are not prices that bar saw); NA volume is not skipped.
#'
#' Three outcomes, never collapsed: PASS returns `df` invisibly; FAIL aborts with
#' class `perp_daily_invalid` and names each failed check; INDETERMINATE (a
#' zero-row table, which would make every check pass vacuously) aborts with class
#' `perp_daily_indeterminate`.
#'
#' @param df Data frame read from `perp_daily.parquet`.
#' @param today Date. The latest date allowed; defaults to the current UTC date.
#' @return `df`, invisibly, when every check passes.
#' @noRd
validate_perp_daily <- function(df, today = as.Date(format(Sys.time(), tz = "UTC"))) {
  if (!is.data.frame(df)) {
    cli::cli_abort(c("x" = "{.arg df} must be a data frame, not {.cls {class(df)}}."))
  }
  missing_cols <- setdiff(PERP_DAILY_REQUIRED_COLS, names(df))
  if (length(missing_cols) > 0L) {
    cli::cli_abort(c(
      "x" = "perp_daily is missing required column{?s}: {.field {missing_cols}}."
    ), class = "perp_daily_invalid")
  }
  if (nrow(df) == 0L) {
    cli::cli_abort(c(
      "x" = "perp_daily has zero rows: every check would pass vacuously.",
      "i" = "INDETERMINATE, not a pass (checks-must-distinguish-unknown)."
    ), class = "perp_daily_indeterminate")
  }

  traded <- function(x) x[!(x$volume_base %in% 0), , drop = FALSE]

  agent <- pointblank::create_agent(df, label = "perp_daily") |>
    pointblank::col_is_date(columns = "date") |>
    pointblank::col_vals_not_null(columns = c("dex", "coin", "date")) |>
    pointblank::rows_distinct(columns = pointblank::vars(dex, coin, date)) |>
    pointblank::col_vals_lte(columns = "low", value = pointblank::vars(open), na_pass = TRUE,
                             preconditions = traded) |>
    pointblank::col_vals_lte(columns = "low", value = pointblank::vars(close), na_pass = TRUE,
                             preconditions = traded) |>
    pointblank::col_vals_lte(columns = "open", value = pointblank::vars(high), na_pass = TRUE,
                             preconditions = traded) |>
    pointblank::col_vals_lte(columns = "close", value = pointblank::vars(high), na_pass = TRUE,
                             preconditions = traded) |>
    pointblank::col_vals_gte(columns = "volume_base", value = 0, na_pass = TRUE) |>
    pointblank::col_vals_lte(columns = "date", value = as.Date(today), na_pass = TRUE) |>
    pointblank::interrogate()

  vs <- agent$validation_set
  failed <- !vapply(vs$all_passed, isTRUE, logical(1L))
  if (any(failed)) {
    what <- sprintf("%s on %s (%s row(s) failed)", vs$assertion_type[failed],
                    vapply(vs$column[failed], function(x) paste(unlist(x), collapse = ", "), character(1L)),
                    ifelse(is.na(vs$n_failed[failed]), "unknown number of", vs$n_failed[failed]))
    cli::cli_abort(c(
      "x" = "perp_daily failed {sum(failed)} check{?s}:",
      stats::setNames(what, rep("*", length(what)))
    ), class = "perp_daily_invalid")
  }
  invisible(df)
}
