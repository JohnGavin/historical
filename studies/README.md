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
It prints the trial list, the markets eligible at each month start and data completeness.

## Run
    nix develop . --command Rscript scripts/run_study.R studies/<name>.yaml
Needs a clean git tree (the code version is the commit). It logs the admission row, one sealed
hypothesis row and one implementation row per trial, reads the log back, and only then runs the
engine. It then writes `studies/results/<name>/` and the results and status rows. A study already
logged is not logged again: a rerun only compares.

## Exit codes
0 done; 1 the study failed a check, or its interval could not be computed (status stays
testing); 2 usage; 3 the data could not be read.

## Limits
Daily bars only. No bar, funding row or volume dated after the end of the Holdout partition is
ever read. Crypto markets only, from the Hyperliquid daily tables at a pinned dataset version.
Testing and test-only options: `--log-dir DIR` logs to a temporary folder; `--source-dir DIR`
reads fixture tables, and is allowed only with `--log-dir`.
