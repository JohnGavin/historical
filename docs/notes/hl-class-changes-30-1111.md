# The 30 class changes of the 2026-12-27 weekly run (#1111)

Written 2026-12-31. Read-only finding: nothing here changes a table. Source runs:
[2026-12-20 run 50608318643](https://github.com/JohnGavin/historical/actions/runs/50608318643)
and [2026-12-27 run 52095453003](https://github.com/JohnGavin/historical/actions/runs/52095453003)
(the latter printed `class changes against the previously published table: 30`, where the
2026-12-25 CHANGELOG entry says the first clean run must print 0).

## How it was measured

- Published tables: `hyperliquid/perp_markets.parquet` of the public dataset
  `JohnGavin/finance-data` at dataset commit `28b6b976` (weekly history 2026-12-20, 587 rows)
  and `edfb9a03` (weekly history 2026-12-27, 599 rows). The 2026-12-27 file is also the
  current file (34,532 bytes on the dataset's main).
- Raw replies: the weekly archives `hyperliquid/raw/weekly/date=2026-12-20/50608318643.tar`
  and `date=2026-12-27/52095453003.tar`, file `perpAnnotation_<dex>_<coin>_na.json.gz`.
  The specification page itself is not in either archive, so the page inputs are read from
  the published `category` and `definition` columns (they are the page text the job parsed).
- Per (dex, coin): `asset_class` in both tables, `category`, whether `definition` is empty,
  and the exchange's annotation word in each archive.

## Is the mapping the cause? No (acceptance A1)

The committed mapping reproduces the earlier published words. The fixture
`tests/testthat/fixtures/hyperliquid/perp_markets_inputs.csv` is the table at dataset commit
`f3489522` (2026-12-24); its `asset_class` equals the 2026-12-20 table's on all 587 rows
(0 differ), and `tests/testthat/test-hl-market-reference-a1.R` passes: the committed
`map_hyperliquid.csv` gives the same word on every row of that table. The slice-2 merge
(2026-12-25, #1248) falls between the two runs, so the 2026-12-27 run was the first to use
the mapping; A1 is the proof that this swap alone changes no word. The mapping file has no
later commit (`git log` of `data/market_taxonomy/`: 0b82c42c, 352e0776 only), so a changed
word needs a changed input, and every one of the 30 has one.

## The 30 changes, by cause

All 30 have a changed input. None is unintended.

| Cause | Count | Markets |
|---|---|---|
| The trade.xyz specification page gained the market (page category and description appear; 2026-12-20 had neither) | 22 | xyz: ACN, ADVANTEST, AMEC, APP, CBRS, COHR, CXMT, IBIDEN, JIO, KRE, MELI, NU, RBLX, SHEIN, SKHY, SMCI, SNOW, SPCX, STX, TENCENT, U, UNITREE |
| The exchange gained an annotation word (no page row) | 8 | io: AMD, EWY, LMT, MSFT, SOXL, SOXS, TSLA (word `stocks`); xyz:OPENAI (word `preipo`) |

Words by change:

- 14 `unclassified -> stock` (xyz, page category `stock`).
- 7 `equity -> stock` (xyz: CBRS, CXMT, JIO, SHEIN, SKHY, SPCX, UNITREE): the market was
  classed by the exchange's annotation `stocks` (word `equity`) and now has a page row,
  which outranks the annotation (precedence 3 before 5), so it reads `stock`.
- 7 `unclassified -> equity` (io: the annotation `stocks` was null or not asked on
  2026-12-20, now read).
- 1 `unclassified -> pre_ipo` (xyz:OPENAI, annotation `preipo`).
- 1 `unclassified -> other` (xyz:KRE, page category `etf`, a fund: published as `other`).

(Check: 14 + 7 + 7 + 1 + 1 = 30, with the 21 page `stock` rows being 14 + 7.)

## What is left open

- `xyz:KRE` and `xyz:URNM` are funds no holdings rule decides, so coverage FAILs naming them;
  `mkts:BVIV` has no source that describes it. These are the three live markets with no
  class in the 2026-12-27 run, handled in the commits that follow in the same pull request.
- The page-over-annotation precedence means a market that moves from the exchange's word to
  a page row changes its published word (`equity -> stock`). That is the documented order,
  not a fault; it is why the first run after a page change prints changes.
