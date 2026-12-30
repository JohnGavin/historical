# Current Work (2026-12-30)

## State

Triage group 1 ("data refreshes that break or silently change results") on branch
`fix/data-refresh-group1`, draft PR. Main at 1696671f; its full build fails at S51 until this merges.
The build worker died on an API error; its work was committed by the main session.

## Owner decisions (2026-12-30)

- Existing strategies are judged on the published trial count, new ones on the logged count (#1279, #972).
- Delete the Guardian monthly counts (#1253); keep `hd_guardian()`.

## Left on this branch, in order

1. Guardian deletion: reviewed plan in `~/.claude/logs/issue_triage/historical-group1-20261230/plan_guardian_delete.md`.
   The cross-project search is done: no other user. Version goes to 0.8.0 (removed export), not 0.7.3.
2. `scripts/regen_api_context.sh` (it hung once: give it a time limit), then `scripts/verify.sh` in full.
3. roborev 19309, 19310, 19311: low findings on this branch's commits.
4. Rerun `scripts/restore_commodity_history.R` if main's `commodities.parquet` moved (Saturday poll).
5. Finish the PR body, mark it ready, ask for "merge". After merge: `scripts/build.sh` in the main checkout.

## Open for the owner

- `EXSA.DE` closes sit on the wrong dates in the retired European overlay: correct them or leave as published.
- roborev with high findings on earlier merged commits: 17274, 17275, 17733, 18302, 18312, 18508, 18510.
