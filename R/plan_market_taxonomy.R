# Market-taxonomy plan (#870, #1111). Reported only: no page, no published file.
#
# Chain: three committed files (file targets, so an edit to any of them rebuilds what reads
# it) -> the vocabulary and the Hyperliquid mapping -> the published perp_markets table read
# whole from Hugging Face -> the mapped table -> a coverage check and an agreement gate.
# Since slice 2 the weekly job (scripts/fetch_hl_market_reference.R) reads the same three
# files to write the published asset_class, so the mapping file is the one home of a
# Hyperliquid perpetual's class for the job and for these targets.
#
#   mt_vocab_file, mt_venues_file, mt_map_hl_file   data/market_taxonomy/*.csv
#   mt_vocab, mt_map_hl                             parsed and validated
#   mt_hl_markets_raw                               every column of perp_markets.parquet
#   mt_hl_markets                                   the mapped table (mt_apply with unmapped
#                                                   values marked: a new annotation word, page
#                                                   category or market class gives that market
#                                                   no class, never an errored target)
#   mt_coverage_hl                                  PASS / FAIL / INDETERMINATE (does not abort;
#                                                   a non-PASS is a warning in the build output,
#                                                   naming any unmapped value). Runs on every
#                                                   build (cue "always"), so the warning shows
#                                                   every time, not only when an input changed
#   qa_mt_legacy_agrees                             aborts when a live market's class, read
#                                                   back as the published class word, differs
#                                                   from the published one; delisted differences
#                                                   are a reported count. Kept until the first
#                                                   clean weekly run of the slice-2 job, then
#                                                   removed (before the VIX/DXY corrections)
#
# Nothing in the cost-of-beta chain (hl_cob_*) reads a target of this plan, so editing the
# mapping file rebuilds these targets and no hl_cob_* target. This plan reads
# hl_cob_hf_rev (the Hugging Face dataset revision) and .HL_COB_HF_BASE from that chain.
# duckplyr is called namespaced, then collected, then sorted: it is never attached (#1233).

source(here::here("R/market_taxonomy.R"))

plan_market_taxonomy <- function() {
  list(
    targets::tar_target(mt_vocab_file, here::here("data/market_taxonomy/vocab.csv"),
                        format = "file"),
    targets::tar_target(mt_venues_file, here::here("data/market_taxonomy/venues.csv"),
                        format = "file"),
    targets::tar_target(mt_map_hl_file, here::here("data/market_taxonomy/map_hyperliquid.csv"),
                        format = "file"),
    targets::tar_target(mt_vocab, mt_read_vocab(mt_vocab_file, mt_venues_file)),
    targets::tar_target(mt_map_hl, mt_read_map(mt_map_hl_file, mt_vocab)),
    targets::tar_target(mt_hl_markets_raw, {
      hl_cob_hf_rev
      dplyr::arrange(
        dplyr::collect(duckplyr::read_parquet_duckdb(paste0(.HL_COB_HF_BASE, "/perp_markets.parquet"))),
        dex, coin)
    }),
    targets::tar_target(mt_hl_markets,
                        mt_apply(mt_source_hyperliquid(mt_hl_markets_raw, mt_vocab),
                                 mt_map_hl, mt_vocab, on_unmapped = "mark")),
    targets::tar_target(mt_coverage_hl,
                        mt_coverage_warn(mt_coverage(mt_hl_markets, mt_vocab)),
                        cue = targets::tar_cue(mode = "always")),
    targets::tar_target(qa_mt_legacy_agrees, mt_legacy_agreement_gate(mt_hl_markets, mt_vocab))
  )
}
