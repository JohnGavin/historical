# an unchanged tree passes the check

    Code
      cat(r$lines, sep = "\n")
    Output
      files=2 compliant=1 below=1 snapshots_short=2
      PASS: snapshot ratio ratchet: baseline tests/snapshot_ratio_baseline.tsv matches the scan (1 file(s) below ratio, shortfall total 2)

# a new below-ratio file fails the check and is named

    Code
      cat(r$lines, sep = "\n")
    Output
      files=3 compliant=1 below=2 snapshots_short=4
      FAIL: snapshot ratio ratchet (baseline tests/snapshot_ratio_baseline.tsv)
      ABOVE BASELINE (the snapshot gap grew):
        tests/testthat/test-newbie.R: shortfall 2, baseline allows 0
      Closing a gap means adding snapshots a reviewer can read and judge (#578):
        - error messages: expect_snapshot(error = TRUE, fn(bad_input))
        - function signatures: expect_snapshot(args(fn))
        - column names or shapes of a result: expect_snapshot(names(result))
      Read each new _snaps entry, confirm it is correct, and quote it in the PR body.
      Do not bulk-generate snapshots to turn this check green.

# a listed file whose shortfall rises fails the check

    Code
      cat(r$lines, sep = "\n")
    Output
      files=2 compliant=1 below=1 snapshots_short=3
      FAIL: snapshot ratio ratchet (baseline tests/snapshot_ratio_baseline.tsv)
      ABOVE BASELINE (the snapshot gap grew):
        tests/testthat/test-short.R: shortfall 3, baseline allows 2
      Closing a gap means adding snapshots a reviewer can read and judge (#578):
        - error messages: expect_snapshot(error = TRUE, fn(bad_input))
        - function signatures: expect_snapshot(args(fn))
        - column names or shapes of a result: expect_snapshot(names(result))
      Read each new _snaps entry, confirm it is correct, and quote it in the PR body.
      Do not bulk-generate snapshots to turn this check green.

# a shortfall that fell below its row fails until the row is lowered

    Code
      cat(r$lines, sep = "\n")
    Output
      files=2 compliant=1 below=1 snapshots_short=1
      FAIL: snapshot ratio ratchet (baseline tests/snapshot_ratio_baseline.tsv)
      BASELINE OUT OF DATE (the gap shrank; lower the row):
        tests/testthat/test-short.R: baseline row 2, now 1
      Regenerate (lower-only) and commit the TSV:
        Rscript scripts/audit_snapshot_ratio.R --write-baseline=tests/snapshot_ratio_baseline.tsv

# a row whose file no longer exists is stale and fails the check

    Code
      cat(r$lines, sep = "\n")
    Output
      files=1 compliant=1 below=0 snapshots_short=0
      FAIL: snapshot ratio ratchet (baseline tests/snapshot_ratio_baseline.tsv)
      STALE ROW (file does not exist under the root):
        tests/testthat/test-short.R: baseline row 2
      If a file was renamed, edit that row's path by hand, keeping its shortfall.
      Regenerate (lower-only) and commit the TSV:
        Rscript scripts/audit_snapshot_ratio.R --write-baseline=tests/snapshot_ratio_baseline.tsv

# a file that does not parse gives INDETERMINATE and writes nothing

    Code
      cat(r$lines, sep = "\n")
    Output
      INDETERMINATE: 1 file(s) could not be parsed: tests/testthat/test-broken.R
      
      files=3 compliant=1 below=1 snapshots_short=2

# a missing baseline is INDETERMINATE, not a pass

    Code
      cat(r$lines, sep = "\n")
    Output
      files=1 compliant=1 below=0 snapshots_short=0
      INDETERMINATE: baseline file not found: tests/snapshot_ratio_baseline.tsv

# an empty baseline cannot certify a tree with below-ratio files

    Code
      cat(r$lines, sep = "\n")
    Output
      files=2 compliant=1 below=1 snapshots_short=2
      INDETERMINATE: baseline tests/snapshot_ratio_baseline.tsv has no rows but 1 file(s) are below ratio; an empty list must not certify.

# bad, non-integer and duplicate baseline rows are INDETERMINATE

    Code
      cat(c(bad$lines, dup$lines), sep = "\n")
    Output
      files=2 compliant=1 below=1 snapshots_short=2
      INDETERMINATE: bad baseline row (want <file><TAB><positive integer>): tests/testthat/test-short.R	two
      files=2 compliant=1 below=1 snapshots_short=2
      INDETERMINATE: duplicate baseline row for tests/testthat/test-short.R

# the written baseline has the committed format and round-trips

    Code
      cat(first, sep = "\n")
    Output
      # Snapshot-ratio ratchet baseline (#578). One home for the allowed gap.
      # <file><TAB><snapshot calls the file is short of its ratio>; a file not listed is allowed 0.
      # Must equal the current scan exactly. Lower it after adding snapshots with:
      #   Rscript scripts/audit_snapshot_ratio.R --write-baseline=tests/snapshot_ratio_baseline.tsv
      # Raising or adding a row needs --allow-increase and is a review decision.
      tests/testthat/test-alpha.R	1
      tests/testthat/test-zeta.R	2

# --write-baseline refuses to raise a row and writes nothing

    Code
      cat(r$lines, sep = "\n")
    Output
      files=3 compliant=1 below=2 snapshots_short=4
      REFUSED: --write-baseline would raise or add rows (lower-only without --allow-increase). Nothing written.
        tests/testthat/test-newbie.R: shortfall 1, baseline allows 0
        tests/testthat/test-short.R: shortfall 3, baseline allows 2

# creating the baseline for the first time needs --allow-increase

    Code
      cat(r$lines, sep = "\n")
    Output
      files=1 compliant=0 below=1 snapshots_short=2
      REFUSED: tests/snapshot_ratio_baseline.tsv does not exist; creating it needs --allow-increase (a review decision). Nothing written.

# conflicting or dangling flags are usage errors

    Code
      cat(c(both$lines, alone$lines), sep = "\n")
    Output
      audit_snapshot_ratio.R: --baseline and --write-baseline cannot be used together
      Usage: Rscript scripts/audit_snapshot_ratio.R [--dirs=d1,d2] [--root=PATH] [--out=FILE] [--quiet] [--baseline=FILE | --write-baseline=FILE [--allow-increase]] [-h|--help]
      audit_snapshot_ratio.R: --allow-increase only applies with --write-baseline
      Usage: Rscript scripts/audit_snapshot_ratio.R [--dirs=d1,d2] [--root=PATH] [--out=FILE] [--quiet] [--baseline=FILE | --write-baseline=FILE [--allow-increase]] [-h|--help]

