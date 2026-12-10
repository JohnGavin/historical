# Fill (or check) the generated figures in the closed-market pre-registration.
#
# Every derived figure in docs/prereg/closed-market-hourly-1080.md sits in a span
# <!--fig:KEY-->value<!--/fig-->. cm_doc_figures() computes each value from the
# committed inputs (data/hl_xyz_us_markets.csv, data/hl_closed_market_counts.csv)
# and the constants in cm_prereg(). Nothing here reads a premium or a return.
#
# Run (repo root):
#   nix develop . --command Rscript scripts/closed_market_doc_figures.R          # check, exit 1 on drift
#   nix develop . --command Rscript scripts/closed_market_doc_figures.R --write  # rewrite the spans

source(here::here("R", "hl_closed_market.R"))

doc_path <- here::here("docs", "prereg", "closed-market-hourly-1080.md")
pop_path <- here::here("data", "hl_xyz_us_markets.csv")
cnt_path <- here::here("data", "hl_closed_market_counts.csv")
pop <- utils::read.csv(pop_path, stringsAsFactors = FALSE)
cnt <- utils::read.csv(cnt_path, stringsAsFactors = FALSE, colClasses = "character")
fig <- cm_doc_figures(pop, cnt, pop_path)
txt <- readLines(doc_path, warn = FALSE)

if ("--write" %in% commandArgs(trailingOnly = TRUE)) {
  body <- paste(txt, collapse = "\n")
  for (k in names(fig)) {
    body <- gsub(sprintf("<!--fig:%s-->.*?<!--/fig-->", k),
                 sprintf("<!--fig:%s-->%s<!--/fig-->", k, fig[[k]]),
                 body, perl = TRUE)
  }
  writeLines(strsplit(body, "\n", fixed = TRUE)[[1]], doc_path)
  txt <- readLines(doc_path, warn = FALSE)
}
bad <- cm_check_doc_figures(txt, fig)
if (nrow(bad)) {
  print(bad)
  quit(status = 1L)
}
cat(sprintf("closed_market_doc_figures: %d figures agree with their sources\n", length(fig)))
