# Current Work (2026-12-07 to 2026-12-09)

## State

Merged: #1146, #1147, #1148, #1149, #1150, #1151, #1152. Main at d4857ab before this docs PR.
Both Hyperliquid collector Workers now deploy only from GitHub Actions
(`.github/workflows/cloudflare-workers.yml`); never paste Worker code in the dashboard.

## Evidence that collection is healthy

- Order-book collector: 12 of 12 runs an hour outside the 2026-12-07 16:20 to 20:15 UTC outage
  (row in `cloudflare/hl-book-collector/known_outages.tsv`).
- Deploy run 48116758735: book Worker uploaded, read back equal, new run seen; ctx Worker skipped
  as equal.

## Open

- roborev 16894 to 16896: new reviews of the merged collector PRs, being triaged.
- roborev 16378: two low findings in `scripts/upload_hl_ctx_laptop.R`.
- ctx collector KV at about 621 MB of 1 GB: shorten the TTL from 10 to 5 days.
- Older: month-end PR3, #1119 simulator re-home.

## Process notes

- Every Cloudflare plan is reviewed by Fable to cut the owner's manual steps; checks run from CI.
- Probe "already fixed?" before dispatching (an asks-outcomes fix was already in llm#1988).
- A test that passes locally can be cancelled on CI Node 22 when only an abort timer is pending.
