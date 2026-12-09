# Sample-size counts for the closed-market hourly pre-registration (#1080).
#
# COUNTS ONLY: rows, markets, hours, date range. No premium or return value is
# summarised; cm_sample_counts() replaces every price and premium with a
# constant before it builds the panel (see R/hl_closed_market.R).
#
# Run (repo root, project shell):
#   nix develop . --command Rscript scripts/closed_market_sample_counts.R <dist_dir>
# <dist_dir> holds perp_markets.parquet, perp_funding.parquet, perp_hourly.parquet.

args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 1L) stop("usage: closed_market_sample_counts.R <dist_dir>")
dist <- args[[1]]

source(here::here("R", "utils_nyse_sessions.R"))
source(here::here("R", "hl_closed_market.R"))

mk <- arrow::read_parquet(file.path(dist, "perp_markets.parquet"))
mk <- mk[mk$dex == "xyz", ]
cls <- hl_us_listing_class(mk$long_name, mk$category, mk$definition)
cls <- cbind(coin = mk$coin, is_delisted = mk$is_delisted, cls)
cat("xyz markets:", nrow(cls), "\n")
print(table(cls$us_class, useNA = "ifany"))
cat("in scope:", sum(cls$in_scope %in% TRUE),
    " (of which delisted:", sum(cls$in_scope %in% TRUE & cls$is_delisted), ")\n")
cat("unclassified:", sum(is.na(cls$in_scope)), "\n")

scope <- cls$coin[cls$in_scope %in% TRUE]
fu <- arrow::read_parquet(file.path(dist, "perp_funding.parquet"))
fu <- fu[fu$dex == "xyz" & fu$coin %in% scope, ]
cat("funding rows in scope:", nrow(fu), " markets:", length(unique(fu$coin)),
    " premium NA:", sum(is.na(fu$premium)),
    " offset outliers:", sum(fu$offset_outlier), "\n")
cat("funding first/last:", format(min(fu$time)), format(max(fu$time)), "\n")

bars <- arrow::read_parquet(file.path(dist, "perp_hourly.parquet"))
bars <- bars[bars$dex == "xyz" & bars$coin %in% scope, ]
cat("hourly bars in scope:", nrow(bars), " markets:", length(unique(bars$coin)),
    " untraded:", sum(!bars$traded), "\n")
cat("bars first/last:", format(min(bars$time)), format(max(bars$time)), "\n")

for (cfg in list(c(0L, 20L), c(1L, 20L), c(0L, 10L), c(0L, 50L))) {
  skip <- cfg[[1]]; mt <- cfg[[2]]
  n <- cm_sample_counts(fu, bars, skip = skip, min_trades = mt)
  cat(sprintf(
    "skip=%d min_trades=%d: markets=%d bars=%d closed_bars=%d closed_hours=%d open_hours=%d closed_blocks=%d (long %d, short %d) halves=%d/%d  %s .. %s\n",
    skip, mt, n$n_markets, n$n_bars, n$n_closed_bars, n$n_closed_hours,
    n$n_open_hours, n$n_closed_blocks, n$n_long_blocks, n$n_short_blocks,
    n$n_closed_hours_half1, n$n_closed_hours_half2, format(n$first), format(n$last)))
  if (skip == 0L && mt == 20L) {
    n_int <- cm_n_eff_interaction(n$n_closed_hours, n$n_open_hours)
    cat(sprintf("  interaction n_eff (hours)=%.0f  smallest detectable=%.4f\n",
                n_int, cm_min_detectable_effect(n_int)))
    need <- (cm_prereg()$t_bar + stats::qnorm(cm_prereg()$power)) / cm_prereg()$target_effect
    cat(sprintf("  interaction n_eff needed to detect the target effect %.3f: %.0f\n",
                cm_prereg()$target_effect, need^2))
  }
}
