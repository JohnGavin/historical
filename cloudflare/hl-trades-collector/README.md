# hl-trades-collector: Hyperliquid stablecoin trades on Cloudflare (#1167, Worker 1)

A Cloudflare Worker (a small program that Cloudflare runs for you) with a cron trigger.
Every 5 minutes it opens one websocket (a connection the server pushes messages down) to
Hyperliquid, subscribes to the trades of ten spot pairs, holds it for 870 s (inside the
15-minute limit of a cron run), so 2 or 3 sockets are open at once, and stores every
message, unparsed, in Cloudflare D1 (Cloudflare's free SQLite database), one row per 60 s.
Trades cannot be fetched again later. Nothing runs on the laptop.

Why 870 s (#1167, 14-day acceptance of 2026-12-31 failed on one 271 s hole): at a 300 s cadence a
the old 5.5-minute hold left about a 270 s hole after ONE run that does not start, starts late or dies. With
870 s one lost run leaves no hole (the neighbours overlap it), two lost leave 30 s (3 x 300 - 870),
three leave 330 s. This is "PR A"; the cron stays `*/5`. A later PR may shorten the cadence.

Nine of the ten are USD stablecoin pairs. The tenth, `@259` (CASH/USDC), was added at the
owner's request: no evidence was found that CASH is a stablecoin, and on 2026-12-14 it had no
candles and an empty order book. Until it trades, the gate reports it as `NO TRADES`.

**Drain and publish** (`scripts/drain_hl_trades_d1.R`, three steps of
`.github/workflows/hl-book-drain.yml`, started late by GitHub's scheduler (cadence: header of
that file); a late run catches up on everything in D1): parses the rows and publishes to the
public dataset `JohnGavin/finance-data`, in one commit read back afterwards:

- `hyperliquid/spot_trades/date=<day of the trade>/cf-1t.parquet`: one row per trade, key
  (`coin`, `time`, `tid`), with `px`, `sz`, `side`, `hash` and `live` (seen as a push). A
  published `px`, `sz`, `side` or `hash` never changes; `live` can change from `false` to `true`
  (never back) when a later drain reads the push;
- `hyperliquid/spot_trades_runs/date=<day of the run>/cf-1t.parquet`: one row per D1 chunk;
- `hyperliquid/spot_trades_raw/date=<day of the drain>/*.jsonl`: the text of a corrupt row or
  one with a server error message, wallet addresses removed.

A D1 row is deleted only when its slot is older than 48 hours, the ledger lists it with the
md5 of the row as it is now, and every trade in it is on Hugging Face with the same values
(and flagged `live` if D1 shows it as a push).
Anything that cannot be checked keeps the row. D1 therefore holds about 2 days (about 45 MB at
the estimated 21 MB a day; free limit 500 MB, health alert at 300 MB).

**Not yet proven.** Whether a free-plan cron run can hold an outbound websocket for 870 s
inside the 10 ms CPU limit, with 2 or 3 sockets from the same Worker open at once, is only known
once deployed. The gate below decides, and the rollback rule below says when to go back.

There are no owner steps in the dashboard. The push-to-main job of
`.github/workflows/cloudflare-workers.yml` runs `scripts/cf_worker_create.sh` (creates the
database, Worker and cron trigger only if absent, never overwrites), then
`scripts/cf_worker_deploy.sh --worker trades`, then `cf_worker_create.sh --prove`. A Worker
that exists but has never worked is still deployed to, so a corrected `worker.js` replaces it;
the run stays red until a stored row holds a trades message and no server error. A push that
touches only another collector creates what is missing but does not deploy this Worker or wait
for that proof. It uses the order-book account's existing
secrets `CF_D1_ACCOUNT_ID` and `CF_D1_API_TOKEN` (D1 edit, Workers Scripts edit).

- `worker.js`: the whole Worker. The ten pairs (`COINS`) live only here.
- `schema.sql`: one table, `chunks`, key (`run_time`, `chunk`).
- `wrangler.toml`: Worker name, compatibility date, cron trigger, database name. The CI
  scripts read it; `wrangler` is not used. A changed cron or compatibility date is not applied
  to an existing Worker: the create script reports a differing cron as exit 3.
- Parser: `scripts/parse_hl_trades.R` (de-duplicates on coin, time, trade id; drops the
  wallet addresses in `users`).
- Tests: `node --test tests/hl_trades_collector/worker.test.mjs tests/hl_cf_create/create.test.mjs`.

## Stored row (format `hl-trades-v1`)

One header line of JSON, a newline, then the messages back to back; each is `bytes` long as
listed in the header's `messages` (with its connection number, sequence number and arrival
time). The header also holds the pairs, `connected`, `has_trades` (the chunk holds a trades
message), `has_errors`, `final`, `connected_s` (seconds connected, all connections of the run),
`invocation` (two runs of one slot are both kept), the
connections with their open and close times and close codes, `dropped`, `write_errors` and
`subrequests`. A run that could not connect writes a row saying so.

## Request budget (free plan: 50 subrequests per invocation)

A websocket connect is one subrequest, as is each D1 write; messages on an open socket are
not. Worst case 20 connects (`MAX_CONNECTS`) + 19 writes (`MAX_WRITES`: 14 periodic, one per 60 s
of the 870 s hold, plus 5 kept back for the end) = 39. A quiet run is 1 connect + 15 writes = 16.
Rows: at most 19 a run, normally 15 (4,320 a day, deletions later the same again, against 100,000
row writes a day shared with the order-book collector). Bytes do not grow with the hold: they scale
with connection starts (98.9% are the 30-trade snapshots), and the cron is unchanged.

## Checks

- **Daily** (`cloudflare-workers.yml`): the deployed code equals `worker.js`, and
  `scripts/cf_hl_trades_health.sh`: of the 5-minute slots of the last 24 h, at least 99% stored
  a trades message and a final row saying the run was connected 300 s or longer and dropped no
  message (2 more may be missed, for a redeploy; the first 30
  minutes after the database is created are not judged); no server error message; newest
  chunk, and newest chunk with a trades message, at most 60 minutes old; database at most
  300 MB. Unreadable is exit 3, never a pass. About 2 queries, under 20,000 rows read, of
  5,000,000 free a day. It reads D1 only: the drain keeps every row 48 hours.
- **Weekly** (`hl-trades-pairs.yml`): `scripts/check_hl_trades_pairs.R` compares `COINS` with
  spotMeta. A new stablecoin-named pair fails; an unlisted pair with a mid within 2% of 1.0 is
  a warning.
- **The gate**, daily and by hand from Actions, workflow "Hyperliquid stablecoin trades,
  coverage gate" (`scripts/check_hl_trades_coverage.R`); it reads D1 plus the published ledger
  and trades (so a window longer than 48 h works), it can first pass after 24 hours, and
  a scheduled run before anything is deployed says NOT CHECKED. Pass needs all of: at least 99%
  of 5-minute slots connected 300 s or longer with nothing dropped; per pair, trades and size collected are
  within 0.5% of the official 15-minute candles; at least 100 `@166` trades arrived as live
  pushes. PASS 0, FAIL 1, could not decide 3. A run that wrote chunks but no final row (died, or
  killed by the CPU limit) counts as cover from its first connection for the seconds its last chunk
  says it was connected. Each second in no connection is classed R1a (no invocation was alive:
  lost, late or dead) or R1b (an invocation was alive but its socket was down: an outage), listed
  per day; a day FAILs when it has such a second AND the candles show trades lost in the 15-minute
  bars that hold it.

  **CPU rollback rule.** The gate counts invocations (by the header's `invocation`) that never wrote
  a final row, per day. More than 2% of a day's invocations (a day with at least 200) on 2
  consecutive days is a FAIL that says: revert `HOLD_MS` to `330000` (a one-line PR). A killed run
  that wrote no chunk at all leaves no trace in D1, so also read the Worker's Metrics page after the
  merge. A run of the gate over 72 hours (`--hours=72`) is what can see 2 days.

## Stopping it

Delete the cron trigger in the dashboard (Worker, Settings, Triggers). The health check then
fails daily, and the next merge that changes a collector's `worker.js` or the create script
sets the trigger again, so remove this folder in the same change to stop for good.

## Committed file hash

sha256 of `worker.js`: `ab32b2e9568e616d054d602fa38f57666b90a89e1a8c08c127723476af3f043f`

Recompute after any edit and update the line above; the test fails when they disagree:

```sh
shasum -a 256 cloudflare/hl-trades-collector/worker.js
```
