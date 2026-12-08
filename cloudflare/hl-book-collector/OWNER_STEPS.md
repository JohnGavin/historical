# Owner steps for the order-book Worker (cannot be scripted)

Nothing here costs money. Everything below uses the free plans of Cloudflare, GitHub and
Hugging Face. Names in `<angle brackets>` are values you get along the way; they are never
committed (the repo is public).

Part A uses only the Cloudflare web dashboard. Nothing is installed on your laptop. This is
the same way the 5-minute ctx collector was set up (see `cloudflare/hl-ctx-collector/README.md`).
Once the shell, binding, cron and token permission exist, every code change is deployed by CI
when it is merged.

## A. Cloudflare account and the Worker

Docs for the dashboard route: <https://developers.cloudflare.com/workers/get-started/dashboard/>

1. **Account.** The book collector may live in its own Cloudflare account, separate from the
   ctx collector. Its drain workflow reads its own repository secret, `CF_D1_ACCOUNT_ID`
   (the ctx drain keeps using `CF_ACCOUNT_ID`), so the account ID you note here is the one
   for the account that holds the `hl-books` database and this Worker. The free plan allows
   5 cron triggers per account; this Worker uses 1.
2. **Create the database.** D1 is Cloudflare's free SQLite database service. Dashboard,
   Storage & Databases, D1, Create database. Name it `hl-books`. Note its database ID
   (shown on the database page); you need it in step 9.
3. **Create the tables.** Open the database, then its Console tab. Paste the whole of
   `cloudflare/hl-book-collector/schema.sql` and run it. The console accepts the whole file
   at once (it uses block comments only, because the console joins pasted lines into one
   line). Docs: <https://developers.cloudflare.com/d1/>
4. **Create the Worker shell (once).** Dashboard, Workers & Pages, Create, Worker. Name it
   `hl-book-collector` and use the Hello World template, then Deploy. Do not paste code: the
   CI deploy fills in the code (see "Code deploys" below).
5. **Add the database binding.** Worker, Settings, Bindings, Add, D1 database. The variable
   name must be exactly `DB`. Pick `hl-books`. Save and deploy.
6. **Add the cron trigger.** Worker, Settings, Triggers, Add Cron Trigger: `*/5 * * * *`
   (every 5 minutes). Confirm it is listed once.
7. **Code deploys: merging is the deploy.** A merged change to
   `cloudflare/hl-book-collector/worker.js` triggers `.github/workflows/cloudflare-workers.yml`,
   which runs the tests, uploads the file, reads it back and checks its hash, waits for a run
   newer than the deploy, and restores the previous code if either check fails. A daily run
   of the same workflow verifies the deployed code still equals the file. You do not paste
   or compare code by hand. A hand edit in the dashboard editor is not a way to deploy:
   the deploy refuses to overwrite code that is not a committed version, and the daily
   verify fails. The dashboard steps in this section remain only for a cron or binding
   change (steps 5 and 6).

### Optional: command line via Nix

You do not need this. If you prefer a command line, Wrangler (Cloudflare's command-line
tool) is in nixpkgs: run `nix shell nixpkgs#wrangler`, then `wrangler login`. Copy
`cloudflare/hl-book-collector/wrangler.toml` to `cloudflare/hl-book-collector/wrangler.local.toml`
(git-ignored), put your database ID into the copy only, and use:

- `wrangler d1 create hl-books` (replaces step 2)
- `wrangler d1 execute hl-books --remote --file=cloudflare/hl-book-collector/schema.sql` (step 3)
- Do not run `wrangler deploy` for code changes: the CI deploy is the only route (step 7), and
  a code upload outside it is what the daily verify exists to catch. A cron or binding change
  can still be made in the dashboard (steps 5 and 6).

## B. Let the GitHub job read and clean D1

8. **API token.** Create an API token on the account that holds `hl-books`, with two
   permissions: Account, D1, Edit (the drain must delete the rows it has published) and
   Account, Workers Scripts, Edit (the CI deploy replaces the Worker's code). If the token
   already exists, edit it in place and add the second permission: the value is unchanged, so
   no secret needs pasting again. Direct URL: <https://dash.cloudflare.com/profile/api-tokens>.
   Dashboard menu labels change, so this file names the target, not the clicks.
9. **Repository secrets** on the GitHub repository (Settings, Secrets and variables,
   Actions). `HF_TOKEN` already exists (shared with the other drains). `CF_ACCOUNT_ID`
   belongs to the ctx collector's account and is not used here. Add three secrets:
   `CF_D1_ACCOUNT_ID` (the account ID from step 1), `CF_D1_DATABASE_ID` (from step 2) and
   `CF_D1_API_TOKEN` (step 8).
   Only names are listed here; paste the values into GitHub, never into a file or a chat.
   If you keep the values in a password manager, you can pipe them into GitHub without
   showing them: `gh secret set CF_D1_API_TOKEN --repo JohnGavin/historical` reads the value
   from standard input.

## C. Verify the first snapshots

Dashboard first; the Wrangler command (inside `nix shell nixpkgs#wrangler`) is optional.

10. **After 5 to 10 minutes** (rows exist). Cloudflare dashboard, the D1 database `hl-books`, its Console, run:
    `SELECT count(*) AS runs, min(run_time) AS first, max(run_time) AS last, sum(length(body)) AS bytes FROM runs`
    Expect `runs` growing by one every 5 minutes and `bytes` near 70,000 a run.
    Optional: `wrangler d1 execute hl-books --remote --config cloudflare/hl-book-collector/wrangler.local.toml --command "<the same SELECT>"`.
11. **Read one header.** In the Console run
    `SELECT substr(body, 1, 700) FROM runs ORDER BY run_time DESC LIMIT 1`.
    Expect `"format":"hl-l2book-v1"`, `"set_source":"fallback"` until `trade_set.json` exists
    (then `"hf"`), `"snapshots":[0,0,4]`, `"budget":{"limit":50,"overhead":4,"requests":45}`,
    and replies with `"ok":true`. The three `fetched_at_us` values per market should be
    about 20 seconds apart.
12. **Worker health.** Dashboard, `hl-book-collector`, Metrics: errors 0, CPU time under
    10 ms, and no "Too many subrequests" message in the logs. If errors appear, the most
    likely cause is a subrequest limit hit; the header's `budget` shows what was planned.
    (The list read counts as two subrequests because Hugging Face answers with one redirect,
    measured 2026-12-05; a run of 15 markets plans 49 of the 50. More than 15 markets lose the
    coarse snapshot, so the weekly job caps the set at 15.)
13. **First drain.** GitHub, Actions, "Hyperliquid order-book drain", Run workflow. Expect all
    steps green, then on Hugging Face (dataset `JohnGavin/finance-data`):
    `hyperliquid/perp_l2_book/date=<today>/cf-2.parquet` and
    `hyperliquid/perp_l2_book_runs/date=<today>/cf-2.parquet`. The drain's table in the job log
    shows runs, snapshots and failed replies per day.
14. **Day-1 size check.** Dashboard, D1, `hl-books`: the database size should stay far below
    300 MB after the drains have run (rows are deleted after each publish).
    Optional: `wrangler d1 info hl-books --config cloudflare/hl-book-collector/wrangler.local.toml`.
    If it passes 300 MB the job log says so; the fallback is gzip in the Worker.

## D. Stopping it

Dashboard, `hl-book-collector`, Settings, Triggers: delete the cron trigger. Rows already in
D1 and files already on Hugging Face stay. Optional with Wrangler:
`wrangler delete --config cloudflare/hl-book-collector/wrangler.local.toml` (after that, the
CI deploy exits 3 because the Worker no longer exists; it never creates one).
