# hl-ctx-collector: Hyperliquid 5-minute snapshots on Cloudflare (#1088)

A Cloudflare Worker (a small program that Cloudflare runs for you) with a cron
trigger. Every 5 minutes it fetches the Hyperliquid `metaAndAssetCtxs` reply of
every exchange and stores the raw bytes in one Workers KV value. Nothing runs on
the laptop. A daily GitHub Actions job (`.github/workflows/hl-ctx-drain.yml`,
script `scripts/drain_hl_ctx_kv.R`) turns those values into the public dataset
on Hugging Face (prefix `hyperliquid/`). KV is only a 10-day buffer.

- `worker.js`: the whole Worker, plain JavaScript, no dependencies, about 200 lines.
- Stored value, key `ctx/<YYYY-MM-DD>/<HHMM>` (UTC slot of the cron event): one JSON
  header line (`format`, `collector` = `cf-1`, `slot`, one entry per reply with
  `dex`, `fetched_at_us`, `status`, `ok`, `bytes`), a newline, then the reply bodies
  as raw bytes in header order. A failed reply is `ok:false` with no body. If
  `perpDexs` fails it is retried once after 2 seconds; if it fails again the Worker uses
  the last good exchange list (key `meta/perpdexs`, written on every success, kept 30
  days) and the header says `perp_dexs.source: "cached"` with the failed status. With no
  stored list the value is the header alone, so a failed fetch is told apart from a
  missing run (#1113). The exchange requests are sent one at a time, 1 second apart, so
  a slot's replies span about 11 seconds, not under 1 second: the replies of one slot are
  not simultaneous snapshots (compare `fetched_at_us`). Requests that fail (mostly HTTP
  429, a rate limit) are retried in up to four more passes, after waits of 15, 40, 75 and
  70 seconds, each pass again one at a time and only over the requests still failing; a
  retry's reply takes the failed one's place, and a request that fails every time stays
  `ok:false`. No pass starts that could not end by 260 seconds after the slot's scheduled
  time (a rule about starting a pass, not a hard end: a pass whose requests hang can end
  some seconds late). A request with no answer after 10 seconds is abandoned and recorded as status `0`,
  `ok:false`, like a network failure. A reply's `fetched_at_us` minus the slot time says
  which pass produced it.
- Expiry: 10 days (`expirationTtl` 864000), so there is no delete job.
- Test: `node --test tests/hl_ctx_collector/worker.test.mjs` (also run by the R test
  suite, `tests/testthat/test-hl-ctx-collector.R`). It stubs `fetch` and the KV binding
  with recorded replies.

## Free-plan limits this stays inside

Cloudflare docs (<https://developers.cloudflare.com/workers/platform/limits/>), read
2026-11-22 and again 2026-12-19: 100,000 Worker requests a day (we use 288); 50
subrequests per run on the free plan, where KV calls count as well as fetches (the Worker
counts its own and stops at 49 including the slot write: the worst run is `perpDexs`, one
retry, one KV read, one KV write and five passes over the exchanges, 49 for 11 exchanges
(four full passes, the fifth cut to one request); at the cap of 22 exchanges the later
passes shrink to 22, 22 and 1 requests; more than 22 exchanges are cut off and
`truncated:true` is recorded; the live count is 11); 15
minutes of wall time per Cron Trigger invocation (a run takes about 260 seconds at most,
by its own deadline, so the limit is far off; waiting is not CPU time). The deploy
workflow's liveness check polls for 600 seconds for a new key written after the deploy; the
cron fires at second :30, so the first qualifying run can start 330 seconds after a deploy
and writes its frame by about 575 seconds (never later than 330 + 260 = 590). If that poll
is missed, the old Worker is restored automatically and no data is lost; 1,000 KV writes a
day (we use 576: the slot value and the stored exchange list, 288 each); 1 GB KV storage (10 days is about 0.7 GB); 10 ms CPU per
cron run (the Worker only moves bytes). Reading values through the REST API is limited
to 1,200 requests per 5 minutes; the drain paces itself under that.

## Owner steps (cannot be scripted)

1. Create a free Cloudflare account that is used for nothing else, so the API token
   in step 6 can reach nothing but this data. No card is needed for the free Workers
   plan (confirm at sign-up).
2. Create a KV namespace (Workers & Pages, KV, Create). Note its ID.
3. Create a Worker (the Hello World template is fine) and deploy it once. Do not paste
   code: the CI deploy fills it in. Menu names move; the docs for the dashboard are at
   <https://developers.cloudflare.com/workers/get-started/dashboard/>.
4. In the Worker's settings add a KV namespace binding named exactly `HL_CTX`, pointing
   at the namespace from step 2.
5. In the Worker's settings add a Cron Trigger with the expression `*/5 * * * *`.
6. Create an API token with two permissions: Account, Workers KV Storage, Read (account
   level; it cannot be limited to one namespace) and Account, Workers Scripts, Edit (the CI
   deploy replaces the Worker's code). If the token already exists, edit it in place and add
   the second permission: the value is unchanged, so no secret is pasted again. Note the
   account ID.
7. Add three repository secrets on the GitHub repository: `CF_ACCOUNT_ID`,
   `CF_KV_NAMESPACE_ID`, `CF_API_TOKEN`. (`HF_TOKEN` already exists for the other
   workflows and needs write access to the dataset.)
8. Code deploys: merging is the deploy. A merged change to
   `cloudflare/hl-ctx-collector/worker.js` triggers `.github/workflows/cloudflare-workers.yml`,
   which tests, uploads the file, reads it back and compares its hash, waits for a new KV key,
   and restores the previous code if a check fails. A daily run verifies the deployed code
   still equals the file, so there is no hand comparison. The dashboard steps above remain
   only for a cron or binding change (steps 4 and 5). The CI finds this Worker by listing the
   account for the one whose deployed code is a committed version of `worker.js` (a Worker
   whose reply has several modules and none named `worker.js` is skipped as a non-match). If
   the ctx Worker was edited in the dashboard, its code matches no committed version, so the
   daily verify cannot identify it and ends INDETERMINATE (exit 3, "expected exactly one
   Worker"), not FAIL (exit 1); the job still goes red. Restore the committed code, or
   commit the edit.

## Committed file hash

sha256 of `worker.js`: `bae2cc6aef53e74b3b51553e5d915c23814f08d4f4dbf066e95d3e7c68796d01`

Recompute after any edit (macOS; on Linux use `sha256sum`) and update the line above:

```sh
shasum -a 256 cloudflare/hl-ctx-collector/worker.js
```

The test fails when this line and the file disagree.
