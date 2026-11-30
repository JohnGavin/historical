# Owner steps for the order-book Worker (cannot be scripted)

Nothing here costs money. Everything below uses the free plans of Cloudflare, GitHub and
Hugging Face. Names in `<angle brackets>` are values you get along the way; they are never
committed (the repo is public).

## A. Cloudflare account and the Worker

1. **Account.** Use the free Cloudflare account that already hosts the 5-minute ctx
   collector, or create one used for nothing else. No card is needed for Workers or D1 on
   the free plan (confirm at sign-up). The free plan allows 5 cron triggers per account;
   the ctx collector uses 1 and this Worker uses 1.
2. **Wrangler (Cloudflare's command-line tool).** Needs Node 18 or newer. From the repo root:
   `npx wrangler login` (opens a browser; the login stays on your machine).
3. **Create the database.** `npx wrangler d1 create hl-books`. It prints a `database_id`.
   Copy `cloudflare/hl-book-collector/wrangler.toml` to
   `cloudflare/hl-book-collector/wrangler.local.toml` (git-ignored) and put the
   `database_id` into the copy only. Do not edit or commit the original.
4. **Create the tables.**
   `npx wrangler d1 execute hl-books --remote --file=cloudflare/hl-book-collector/schema.sql`
5. **Dry run (uploads nothing).**
   `npx wrangler deploy --dry-run --config cloudflare/hl-book-collector/wrangler.local.toml`
6. **Deploy.**
   `npx wrangler deploy --config cloudflare/hl-book-collector/wrangler.local.toml`
   The cron trigger `* * * * *` and the D1 binding `DB` come from the file. Confirm in the
   dashboard (Workers & Pages, `hl-book-collector`, Settings, Triggers) that the cron is
   listed once.
7. **Confirm the deployed code is the committed code.** Compare
   `shasum -a 256 cloudflare/hl-book-collector/worker.js` with the hash in `README.md`
   (a test keeps the README line equal to the file).

## B. Let the GitHub job read and clean D1

8. **API token.** Cloudflare dashboard, My Profile, API Tokens, Create Token, custom token
   with ONE permission: Account, D1, Edit (the drain must delete the rows it has published).
   Note your account ID (dashboard, Workers & Pages, right-hand side).
9. **Repository secrets** on the GitHub repository (Settings, Secrets and variables,
   Actions): `CF_ACCOUNT_ID` (probably there already for the ctx drain), `CF_D1_DATABASE_ID`
   (from step 3) and `CF_D1_API_TOKEN` (step 8). `HF_TOKEN` already exists. Only names are
   listed here; paste the values into GitHub, never into a file or a chat.
10. **Merge the pull request** that adds `.github/workflows/hl-book-drain.yml` (it is a
    scheduled collector, so it needs your explicit "merge").

## C. Verify the first snapshots

11. **After 3 to 5 minutes** (rows exist):
    `npx wrangler d1 execute hl-books --remote --config cloudflare/hl-book-collector/wrangler.local.toml --command "SELECT count(*) AS runs, min(run_time) AS first, max(run_time) AS last, sum(length(body)) AS bytes FROM runs"`
    Expect `runs` growing by one a minute and `bytes` near 70,000 a run.
12. **Read one header.** `... --command "SELECT substr(body, 1, 700) FROM runs ORDER BY run_time DESC LIMIT 1"`.
    Expect `"format":"hl-l2book-v1"`, `"set_source":"fallback"` until `trade_set.json` exists
    (then `"hf"`), `"snapshots":[0,0,4]`, `"budget":{"limit":50,"overhead":3,"requests":45}`,
    and replies with `"ok":true`. The three `fetched_at_us` values per market should be
    about 20 seconds apart.
13. **Worker health.** Dashboard, `hl-book-collector`, Metrics: errors 0, CPU time under
    10 ms, and no "Too many subrequests" message in the logs. If errors appear, the most
    likely cause is a subrequest limit hit; the header's `budget` shows what was planned.
    (Not yet verified: whether Hugging Face's redirect on the list read counts as a second
    subrequest. If it does, 16 markets would be 51; the first runs with 15 markets, 48,
    still fit.)
14. **First drain.** GitHub, Actions, "Hyperliquid order-book drain", Run workflow. Expect all
    steps green, then on Hugging Face (dataset `JohnGavin/finance-data`):
    `hyperliquid/perp_l2_book/date=<today>/cf-2.parquet` and
    `hyperliquid/perp_l2_book_runs/date=<today>/cf-2.parquet`. The drain's table in the job log
    shows runs, snapshots and failed replies per day.
15. **Day-1 size check.** `npx wrangler d1 info hl-books --config cloudflare/hl-book-collector/wrangler.local.toml`
    should stay far below 300 MB after the drains have run (rows are deleted after each
    publish). If it passes 300 MB the job log says so; the fallback is gzip in the Worker.

## D. Stopping it

Comment out the `crons` line in your local copy and run the deploy command again, or run
`npx wrangler delete --config cloudflare/hl-book-collector/wrangler.local.toml`. Rows already
in D1 and files already on Hugging Face stay.
