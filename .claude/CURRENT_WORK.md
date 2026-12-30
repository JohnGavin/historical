# Current Work (2026-12-30)

## State

Triage group 1 ("data refreshes that break or silently change results") on branch
`fix/data-refresh-group1`, draft PR. Main at 1696671f; its full build fails at S51 until this merges.
The build worker died on an API error; its work was committed by the main session.

## Owner decisions (2026-12-30)

- Existing strategies are judged on the published trial count, new ones on the logged count (#1279, #972).
- Delete the Guardian monthly counts (#1253); keep `hd_guardian()`.

## Left on this branch, in order

1. DONE: Guardian deletion (af74f4d4); version 0.8.0.
2. DONE: `scripts/regen_api_context.sh` and `scripts/verify.sh` in full.
3. DONE: roborev 19309 closed; 19310 and 19311 fixed in the restore/DATA_SOURCES commit that follows af74f4d4.
4. Rerun `scripts/restore_commodity_history.R` (with `--allow-no-overlap` only if no date is shared) if main's `commodities.parquet` moved; the next weekly poll is Sat 2027-01-02. Still open.
5. Finish the PR body, mark it ready, ask for "merge". After merge: `scripts/build.sh` in the main checkout.

## Open for the owner

- Nothing waits on the owner here. `EXSA.DE`: left as published (owner decision 2026-12-30; the European overlay is retired).
- The 7 roborev reviews with high findings on earlier merged commits are deferred to a separate triage pass after PR #1280 merges.
