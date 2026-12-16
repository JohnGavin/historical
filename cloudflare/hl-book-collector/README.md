# hl-book-collector: Hyperliquid order books on Cloudflare (#1103, Worker 2)

A Cloudflare Worker (a small program that Cloudflare runs for you) with a cron trigger.
Every 5 minutes it fetches the `l2Book` order book (20 levels a side) of every market in the
liquid set L three times, 20 seconds apart, and stores the raw reply text, unparsed, in one
Cloudflare D1 row (D1 is Cloudflare's free SQLite database). Nothing runs on the laptop.
A GitHub Actions job, which GitHub starts about twice a day (measured 1-15 December 2026; its cron asks for every 3 hours) (`.github/workflows/hl-book-drain.yml`, script
`scripts/drain_hl_l2book_d1.R`) parses the rows into per-day files on Hugging Face and then
deletes the rows it has published and read back. D1 is only a buffer of about 14 hours.

What it needs from you: [`OWNER_STEPS.md`](OWNER_STEPS.md) (Cloudflare account, D1, the
Worker shell, token permissions; all in the Cloudflare web dashboard, nothing to install).
Code deploys are not an owner step: merging a change to `worker.js` triggers
`.github/workflows/cloudflare-workers.yml`, which tests, deploys, reads back and checks that a
new run appears (a daily job also verifies the deployed code equals this file).

- `worker.js`: the whole Worker, plain JavaScript, no dependencies.
- `schema.sql`: two tables, `runs` (one row per run) and `trade_set` (last good copy of L).
- `wrangler.toml`: the cron trigger (`crons` is the one home of the 5-minute cadence that
  `scripts/check_hl_book_coverage.R` expects), the Worker name and the D1 binding, with a
  placeholder id and no account. The CI deploy reads only the name; cron and binding stay as set
  in the dashboard.
- `known_outages.tsv`: windows in which the collector is known to have collected nothing, with
  the reason; the coverage check reports an explained gap as KNOWN instead of failing.
- Test: `node --test tests/hl_book_collector/worker.test.mjs` (also run by the R suite,
  `tests/testthat/test-hl-book-collector.R`). It stubs `fetch` and D1 with recorded replies
  and counts every subrequest.

## The liquid set L

Read each run from `trade_set.json` on the public Hugging Face dataset (the weekly job
writes it). Contract the Worker relies on: `{"markets": [{"coin": "BTC", "leg": false,
"rank": 1}, ...]}`. Only `coin` is required; `leg: true` marks a strategy leg (never
dropped while any other market is left) and `rank` orders the rest (smaller is more
liquid). If the read fails, the last good copy in D1 is used, and if there is none, the
15-market `FALLBACK_SET` in `worker.js` (a 2026-11-30 snapshot). `set_source` in each row
says which one was used.

## Request budget (free plan: 50 subrequests per invocation)

`requests = 4 (overhead) + markets x snapshots`. The overhead is one constant that counts
every fetch that is not a snapshot, on the worst path: the market-list read counts 2 (the
Hugging Face URL answers with one redirect, measured 2026-12-05 with
`curl -sIL -o /dev/null -w '%{num_redirects}\n' <trade_set URL>` (result 1), and each hop is a
subrequest), the D1 read of the
cached list 1 (only when the list read failed), the D1 write 1. A D1 query counts as one
subrequest and a `db.batch()` counts as one (D1 limits page, read 2026-11-30). The constants
(`SUBREQUEST_LIMIT`, `SUBREQUEST_OVERHEAD`, `SNAPSHOTS`, `MIN_SNAPSHOTS`) are in `worker.js`
and nowhere else; each stored row records `budget` and the snapshot list.

| Markets | Snapshots a run | Requests |
|---|---|---|
| 15 (today; the cap the weekly job writes) | 3 (full, full, nSigFigs 4) | 4 + 45 = 49 |
| 16 | 2 (the coarse one is dropped: 16 x 3 + 4 = 52 is over 50) | 4 + 32 = 36 |
| 20 | 2 | 4 + 40 = 44 |
| 23 | 2 | 4 + 46 = 50 |
| 24 or more | 2, and markets are dropped: non-legs with the highest `rank` first, a leg last; 23 are kept | 50 |

A non-200 reply keeps the first 512 bytes of its body (`ok:false`, `status` as received),
cut on a character boundary, so the drain can preserve why a snapshot failed. A request that
threw has `status` 0 and no body.

Other free-plan limits: 100,000 Worker requests a day (we use 288); 5 cron triggers per
account (this takes 1; the 5-minute ctx collector takes another); 10 ms CPU per run (the
Worker only moves text); D1 writes about 600 to 900 a day against 100,000 (a run row, its
deletion, and a list upsert only when the list changed); a row is about 70 KB against D1's 2 MB limit;
about 20 MB a day before deletion against 500 MB a database.

## Committed file hash

sha256 of `worker.js`: `3ed7ad78ef72037c4675841e3fb77067ebc5fcd8f7b85f47b7530493df3413bc`

Recompute after any edit (macOS; on Linux use `sha256sum`) and update the line above:

```sh
shasum -a 256 cloudflare/hl-book-collector/worker.js
```

The test fails when this line and the file disagree.
