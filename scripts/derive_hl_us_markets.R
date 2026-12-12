# Derive the committed US-listed market list for xyz perps (#1080, #1090).
#
# One row per xyz market in perp_markets.parquet. The class comes from the
# machine-readable fields (long_name listing venue, category, definition) by
# hl_us_listing_class(); nothing is typed by hand. A market no rule can place
# gets us_class NA, in_scope NA and source "# MANUAL: no source": it stays OUT
# of the population until a machine-readable source classifies it.
#
# NOTE: PR #1165 (not merged when this was written) adds an `underlying` column
# and a coverage check. When it lands, derive this list from `underlying` and
# retire the venue-regex rule here.
#
# Run (repo root, project shell):
#   nix develop . --command Rscript scripts/derive_hl_us_markets.R <dist_dir> [out_csv]

args <- commandArgs(trailingOnly = TRUE)
if (length(args) < 1L || length(args) > 2L) {
  stop("usage: derive_hl_us_markets.R <dist_dir> [out_csv]")
}
out_csv <- if (length(args) == 2L) args[[2]] else
  here::here("data", "hl_xyz_us_markets.csv")

source(here::here("R", "hl_closed_market.R"))

mk <- arrow::read_parquet(file.path(args[[1]], "perp_markets.parquet"))
mk <- mk[mk$dex == "xyz", ]
mk <- mk[order(mk$coin), ]
cls <- hl_us_listing_class(mk$long_name, mk$category, mk$definition)
out <- data.frame(coin = mk$coin, is_delisted = mk$is_delisted, cls,
                  stringsAsFactors = FALSE)
utils::write.csv(out, out_csv, row.names = FALSE, na = "")
cat(sprintf("derive_hl_us_markets: wrote %d rows to %s (in scope %d, out %d, unclassified %d)\n",
            nrow(out), basename(out_csv), sum(out$in_scope %in% TRUE),
            sum(out$in_scope %in% FALSE), sum(is.na(out$in_scope))))
