# Studies (research harness, part 1)

A study is one YAML file here. It states a claim, the settings to try and one primary trial.
Trials are the full cross product of its grids; every trial is logged BEFORE any result.
Details: [issue 1270](https://github.com/JohnGavin/historical/issues/1270).

## Write a study
Copy `trend_crypto5.yaml`. Every field is required and an unknown field aborts. Quote the key
`"null"`. State the mechanism with a source token (`[doi:...]`, `[#nnn]` or `[wiki:...]`), the
counterparty and a kill criterion that is not about returns. Put every assumed number under
`assumptions` with its reason; none may be tuned to a result.

## Dry run (reads data, writes nothing, prints no returns)
    nix develop . --command Rscript scripts/run_study.R studies/<name>.yaml --dry-run
It prints the trial list, the markets eligible at each month start, data completeness and the
preflight. The preflight looks, from the data alone, for every way the run could abort: a
(market, date) cell that would be held or filled, for any horizon and delay of the study, with no
close or no funding row (a coin that left the eligible set at a month start is still held until the
next rebalance plus the delay); a signal with no close; fewer eligible markets than slots; a fee
tier or half-spread class the study cannot cost; market-selection bars with a missing close or
volume; and anything that would stop the log rows from being written. It exits 1 when it finds
any, and a real run then logs nothing.

## Run
    nix develop . --command Rscript scripts/run_study.R studies/<name>.yaml
Needs a clean git tree (the code version is the commit; it is kept in the implementation and
results rows and shown in `report.md`, and is in no trial id or hash). It runs the preflight, then
logs the admission row, one sealed hypothesis row and one implementation row per trial, reads the
log back, and only then runs the engine. It then writes `studies/results/<name>/` and the results
and status rows. A study already logged is not logged again: a rerun compares with the logged
results first, and when anything differs (or is missing, or is NA against a number) it leaves the
existing report alone and exits 1.

A market whose bars end is cash in both arms after its last bar; the report counts the forced
exits and the weights that could not be filled because the market had stopped trading. A gap in
the middle of a series, and missing funding while a market is held, abort.

## Exit codes
0 done; 1 the study failed a check (the preflight, a rerun that differs from the logged results),
or its interval could not be computed (status stays testing); 2 usage; 3 the data, the commit hash
or the git tree could not be read.

## Limits
Daily bars only. No bar, funding row or volume dated after the end of the Holdout partition is
ever read. Crypto markets only, from the Hyperliquid daily tables at a pinned dataset version.
For `markets: liquid_crypto` the values of `data/harness/market_rule.csv` are part of the study
hash and the sealed sample spec: changing the rule is a different study.
Testing and test-only options: `--log-dir DIR` logs to a temporary folder; `--source-dir DIR`
reads fixture tables, and is allowed only with `--log-dir`.
