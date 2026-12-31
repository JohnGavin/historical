#!/usr/bin/env bash
# scripts/verify.sh — single entry point to verify a change to this repo.
#
# This project uses flake.nix (NOT default.nix) and has no R on the bare
# PATH. This script wraps everything in `nix develop --command` so it works
# the same for a human or an agent, and runs (full mode) with NOT_CRAN=true
# set — WITHOUT it, testthat silently skips every skip_on_cran()-gated test,
# which includes this repo's mandated snapshot tests:
#   1. parse("_targets.R")                                    (always)
#   2. parse("docs/_targets.R")                                (always, #680)
#   3. tar_validate(script="docs/_targets.R")                  (always, #680)
#   4. dashboard freshness Check 1 + Check 2 (#695)            (full mode only)
#   5. root testthat suite  (tests/testthat/)                  (full mode only)
#   6. package testthat suite (packages/historicaldata/)        (full mode only)
#   7. snapshot-ratio ratchet: tests/snapshot_ratio_baseline.tsv must equal
#      the scan of scripts/audit_snapshot_ratio.R (#578 Phase 3) (full mode only)
#
# TWO PIPELINES — always pass script= explicitly (#680). `_targets.R` at repo
# root is a small "rn node" sandbox pipeline (~4 plan_ references). The real
# one is `docs/_targets.R` (~148 plan_ references) — it produces `leaderboard`
# and everything this repo publishes. Which one `targets` uses by default is
# decided by `_targets.yaml`, and that file is GITIGNORED — it exists only in
# the main checkout, never in a worktree. Any check that omits an explicit
# `script =` therefore silently validates the wrong pipeline in a worktree.
# Checks 1-3 above avoid that trap by naming the file directly.
#
# WHAT THIS SCRIPT DOES NOT PROVE — read before trusting a PASS (#680).
# tar_validate() needs no store and runs no target body: it only confirms the
# pipeline is STRUCTURALLY sound (parses, no duplicate target names, no
# circular deps, no unresolved symbols). It would NOT have caught either
# failure that broke `main` this week:
#   - PR #678 — a runtime cli_abort() inside ltr_portfolio (rf coverage).
#   - PR #683 — the same class, from stk_rf being scoped to one consumer's
#     window.
#   Both are structurally valid pipelines that abort on real data. Catching
#   that class needs an actual build (`tar_make()`) plus
#   `tar_meta(fields = error)` against a real store — see
#   scripts/check_pipeline_errors.R, a separate, post-build, main-checkout-
#   only script (a worktree has no store, and must not build one that could
#   race the main checkout's store).
# `error = "continue"` is set project-wide in docs/_targets.R, which means
# tar_make() itself EXITS 0 even when targets errored — a green tar_make()
# run is not proof either. That is exactly why check_pipeline_errors.R reads
# tar_meta() directly instead of trusting the exit code.
# A THIRD surface — docs/*.qmd chunks calling tar_read()/tar_read_raw()/
# safe_tar_read() for a specific target name — used to be entirely
# uncovered: a chunk referencing a target that no longer exists (typo,
# rename, removal) fails only at RENDER time, not at parse, not at
# tar_validate(), not at tar_make(). scripts/check_dashboard_freshness.R
# (#695) now closes the DEAD-REFERENCE half of that gap (its Check 1, run
# below in full mode only — see the fragment's own comment for why it is
# not in --quick) plus a related but distinct gap, source-vs-render
# staleness (its Check 2: a committed .html older than its own .qmd source —
# GitHub Pages serves the committed .html directly, so nothing else notices
# this). What remains uncovered by THIS script: DATA staleness — a
# correctly-rendered page still showing month-old target values because
# nothing re-renders it after the pipeline rebuilds. That needs a real
# targets store, so it is Check 3 of the same script, wired into
# scripts/build.sh instead (main-checkout only) — see that script and
# check_dashboard_freshness.R own header comment.
#
# The R program itself is scripts/verify_main.R (#1252); this script runs it
# inside `nix develop` and turns its ::VERIFY:...:: marker lines into PASS/FAIL
# and the exit code. In full mode it also prints the first lines of each
# failing test's message (between ::VERIFY:ROOT_FAIL_MESSAGES_START:: and
# _END::, and the same for PKG_); this script does not parse those blocks.
#
# Both testthat suites carry a small number of known pre-existing failures
# (see the BASELINE_* arrays below, issue #569) that predate this script and
# are NOT regressions. verify.sh exits 0 only if a suite's failing-test
# signatures are EXACTLY its baseline set — any addition, removal, or
# substitution is treated as a change worth a human's attention. A NEW
# failure that testthat reports as snapshot-related is called out as
# [NEW-SNAPSHOT] rather than [NEW] — it means a snapshot is missing or stale,
# not that behaviour regressed. SKIP counts are always printed alongside
# PASS/FAIL; for the package suite, a rise above BASELINE_PKG_SKIP_COUNT now
# FAILS the run (#654) rather than merely printing a warning. The root suite
# has no maintained skip baseline (normally 0) and is printed only.
#
# Usage:
#   scripts/verify.sh            # full verification (can take a few minutes)
#   scripts/verify.sh --quick    # parse + structural DAG validate (fast; the
#                                 # tar_validate() call measured ~7s warm —
#                                 # see #680 PR body — so it stays in --quick)
#
# Exit codes:
#   0  verified: both pipelines parse, docs/_targets.R validates structurally
#      OK, dashboard freshness Check 1 found no dead target references (full
#      mode only — see #695), and both testthat suites' failures == their
#      baseline exactly
#   1  verification RAN and found a problem (new/missing test failure, a
#      parse error in docs/_targets.R, a tar_validate() structural error, a
#      dead target reference in a docs/*.qmd chunk (#695 Check 1 — always a
#      hard failure), or — only when HD_FAIL_ON_STALE_DASHBOARDS is set — a
#      stale dashboard (#695 Check 2, informational-only by default; see
#      scripts/check_dashboard_freshness.R header comment for why), or the
#      snapshot-ratio ratchet failing or being indeterminate (full mode only —
#      a file below its snapshot ratio by more than the baseline allows, a
#      baseline row that is out of date, or an unreadable baseline)
#   2  verification did NOT run at all (nix develop / Rscript unavailable or
#      crashed, or the ROOT _targets.R failed to parse) — this is NOT a pass,
#      never treat it as one

set -euo pipefail

# ---------------------------------------------------------------------------
# Known pre-existing failures in the ROOT testthat suite (tests/testthat/),
# confirmed 2026-07-19 (issue #569). These predate this script and are
# tracked here deliberately so an agent doesn't misread them as its own
# regression. Format: one line per failure, "<file>::<test description>".
# Do NOT add an entry here to silence a new failure; fix it, or get explicit
# sign-off and update this list on purpose.
# ---------------------------------------------------------------------------
BASELINE_ROOT_FAILURES=(
  "test-crypto-momentum.R::C1: as.Date coercion makes POSIXct dates filterable against Date bounds"
  "test-qa-summary-deps.R::qa_summary declares every *_metrics target defined in plan files"
  "test-stock-backtest.R::raw POSIXct vs Date comparison emits Ops.POSIXt warning (baseline)"
)

# ---------------------------------------------------------------------------
# Known pre-existing failures in the packages/historicaldata testthat suite,
# confirmed 2026-07-19 (issue #569). Same rules as BASELINE_ROOT_FAILURES.
# ---------------------------------------------------------------------------
BASELINE_PKG_FAILURES=(
  "test-mom-prepeak-portfolio.R::.mom_prepeak_compute_returns caps short returns at +100%"
)

# ---------------------------------------------------------------------------
# Normal SKIP count for the package suite, updated 2026-09-23 (following
# #868). Composition (verify with the [SKIP] detail lines this script
# prints once the count exceeds this baseline):
#   - 4: {alphavantager} not installed (test-alphavantage.R x3,
#        test-column-naming.R x1) — pre-existing, unrelated to #580.
#   - 11: test-remote-live.R — the opt-in live-endpoint coverage file added
#        by #580 Phase 2. These intentionally skip by default (gated on
#        `HD_TEST_LIVE` being set) because Phase 2 made the 13 tests that
#        used to call `skip_if_no_remote_data()` in test-query.R,
#        test-ranked.R, and test-registry.R hermetic against bundled sample
#        fixtures (inst/extdata/sample/*.parquet) instead — they now run
#        unconditionally and contribute 0 to this count. test-remote-live.R
#        preserves the original live-endpoint assertions for opt-in use
#        (`HD_TEST_LIVE=1`) so "does the real remote schema still match?"
#        stays checkable on demand.
#   - 1: test-bdbb.R::"the pre-#868 join on origin/main was contemporaneous
#        (falsification)" — a deliberately self-obsoleting falsification
#        test written for #868's PR review. It `git show`s
#        origin/main:packages/historicaldata/R/bdbb.R and proves the OLD
#        buggy contemporaneous join existed there. Now that #868's fix is
#        merged to origin/main itself, the old join string can never again
#        be found there, so this test correctly self-skips (rather than
#        failing or silently passing) with the message "origin/main
#        bdbb_tail_predict() no longer contains the pre-#868 join --
#        already fixed". This is a PERMANENT, by-design skip barring a
#        revert of #868 — it is kept (not deleted) for its ongoing audit
#        value as a record of how #868 was verified.
# Do NOT bump this number to silence a rising skip count from any OTHER
# source — a jump above it means something besides the known 4+11+1 above is
# skipping; investigate, don't hide it.
# ---------------------------------------------------------------------------
BASELINE_PKG_SKIP_COUNT=16

REPO_ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"

# CRITICAL: cd into the repo this script belongs to.
# `nix develop "$REPO_ROOT"` only selects which flake provides the shell — the
# Rscript process it launches INHERITS THE CALLER'S CWD. Without this cd, running
# e.g. /path/to/worktree-A/scripts/verify.sh from inside worktree-B silently
# verifies worktree-B while reporting worktree-A's path in its header. That is a
# false PASS: it tests a tree the caller never asked about.
# Symptom to watch for: the suite's total test count differs between runs that
# should be identical. See #575.
cd "$REPO_ROOT"

# Fail loudly if this is not actually a checkout of this repo.
if [[ ! -f "$REPO_ROOT/_targets.R" ]]; then
  echo "!!! $REPO_ROOT does not contain _targets.R — not a valid checkout !!!"
  echo "!!! VERIFICATION DID NOT RUN. This is NOT a pass.                 !!!"
  exit 2
fi

# testthat edition 3 for the ROOT suite (#578/#579).
#
# The repo root is not a package, so testthat's find_edition() finds no
# DESCRIPTION and falls back to edition 2:
#     from_environment <- Sys.getenv("TESTTHAT_EDITION")
#     if (nzchar(from_environment)) return(as.integer(from_environment))
#     desc <- find_description(path, package)
#     if (is.null(desc)) return(2L)
#
# TESTTHAT_EDITION is the only lever that works without a DESCRIPTION, and it
# must be set BEFORE test_dir() — edition_get() caches into `the$edition`, so
# a tests/setup.R cannot do it (setup runs too late). Measured, all variants:
#     setup.R local_edition(3, .env = teardown_env())  -> edition 2  (no-op)
#     setup.R local_edition(3, .env = globalenv())     -> edition 2  (no-op)
#     setup.R options(testthat.edition = 3)            -> edition 2  (no-op)
#     setup.R Sys.setenv(TESTTHAT_EDITION = 3)         -> edition 2  (too late)
#     TESTTHAT_EDITION=3 exported before test_dir()    -> edition 3  (works)
#
# Note the global snapshot-tests-mandatory rule prescribes the first form,
# which does nothing — see JohnGavin/llm#799.
#
# This does NOT make the per-file `testthat::local_edition(3)` declarations
# redundant: they are the only thing that holds when someone runs test_dir()
# directly without this script. Keep declaring it in new root test files.
export TESTTHAT_EDITION=3

QUICK=0
if [[ "${1:-}" == "--quick" ]]; then
  QUICK=1
fi

echo "=== scripts/verify.sh ==="
echo "Repo root: $REPO_ROOT"
if [[ "$QUICK" -eq 1 ]]; then
  echo "Mode: --quick (parse + docs/_targets.R structural validate)"
else
  echo "Mode: full (parse + docs/_targets.R structural validate + root suite + package suite)"
fi
echo ""

WORK_DIR="$(mktemp -d)"
trap 'rm -rf "$WORK_DIR"' EXIT
R_OUT="$WORK_DIR/r_out.txt"

# The R program lives in scripts/verify_main.R (#1252): it used to be a shell
# string passed to Rscript with -e, which R limits to 10,000 characters. This
# script only reads the ::VERIFY:...:: marker lines it prints.
MAIN_ARGS=()
if [[ "$QUICK" -eq 1 ]]; then
  MAIN_ARGS=(--quick)
fi

echo "--- entering nix develop (warm: ~13s, cold build: 10+ min compiling R packages) ---"
set +e
nix develop "$REPO_ROOT" --command Rscript "$REPO_ROOT/scripts/verify_main.R" ${MAIN_ARGS[@]+"${MAIN_ARGS[@]}"} 2>&1 | tee "$R_OUT"
NIX_STATUS=${PIPESTATUS[0]}
set -e
echo "--- nix develop exited $NIX_STATUS ---"
echo ""

if [[ "$NIX_STATUS" -ne 0 ]] || ! grep -q "::VERIFY:PARSE_OK::" "$R_OUT"; then
  echo "!!! VERIFICATION DID NOT RUN — nix develop / Rscript failed or exited early !!!"
  echo "!!! This is NOT a pass. Do not report this as verified-clean.             !!!"
  exit 2
fi

# Guard against the #575 class of bug: confirm R actually ran in REPO_ROOT and
# not in some inherited cwd. If these ever diverge the results describe a
# different tree than the one this script claims to be verifying.
R_CWD="$(grep '::VERIFY:CWD::' "$R_OUT" | head -1 | sed 's/.*::VERIFY:CWD:: *//' | sed 's/[[:space:]]*$//' | tr -d '\r')"
if [[ "$(cd "$R_CWD" 2>/dev/null && pwd -P)" != "$(cd "$REPO_ROOT" && pwd -P)" ]]; then
  echo "!!! CWD MISMATCH — R ran in '$R_CWD' but this script targets '$REPO_ROOT' !!!"
  echo "!!! Results would describe the WRONG TREE. This is NOT a pass.           !!!"
  exit 2
fi
echo "PASS: _targets.R parses (verified tree: $R_CWD)"

# The REAL pipeline (#680) — root _targets.R above is a small sandbox
# pipeline; docs/_targets.R is the one that builds `leaderboard`. A failure
# here is a genuine problem, reported below (exit 1), never the "did not run"
# gate above (exit 2) — see the header comment for exactly what tar_validate()
# does and does not prove.
DOCS_STATUS=0
if grep -q '::VERIFY:DOCS_PARSE_OK:: TRUE' "$R_OUT"; then
  echo "PASS: docs/_targets.R parses"
else
  echo "FAIL: docs/_targets.R failed to parse — see DOCS_PARSE_ERROR above"
  DOCS_STATUS=1
fi

VALIDATE_STATUS=0
VALIDATE_ELAPSED="$(grep '::VERIFY:TAR_VALIDATE_ELAPSED::' "$R_OUT" | head -1 | sed 's/.*:: *//' | tr -d '[:space:]')"
if grep -q '::VERIFY:TAR_VALIDATE_OK:: TRUE' "$R_OUT"; then
  echo "PASS: docs/_targets.R is structurally valid (tar_validate, ${VALIDATE_ELAPSED}s — structural only, see header comment for what this does not prove)"
else
  echo "FAIL: docs/_targets.R failed tar_validate() (${VALIDATE_ELAPSED}s) — see TAR_VALIDATE_ERROR above"
  VALIDATE_STATUS=1
fi

# Edition guard. If this ever reads 2, every skip_on_cran()-gated snapshot test
# silently changes behaviour while the suite still reports green — the #574
# failure mode. Loud is the only acceptable outcome.
if [[ "$QUICK" -eq 0 ]]; then
  R_EDITION="$(grep '::VERIFY:EDITION::' "$R_OUT" | head -1 | sed 's/.*::VERIFY:EDITION:: *//' | sed 's/[[:space:]]*$//')"
  if [[ "$R_EDITION" != "3" ]]; then
    echo "!!! testthat edition is '$R_EDITION', expected 3 !!!"
    echo "!!! Snapshot tests do not behave as intended. This is NOT a pass. !!!"
    exit 2
  fi
  echo "PASS: testthat edition 3 active"
fi

if [[ "$QUICK" -eq 1 ]]; then
  echo ""
  if [[ "$DOCS_STATUS" -eq 0 ]] && [[ "$VALIDATE_STATUS" -eq 0 ]]; then
    echo "=== scripts/verify.sh: PASS (--quick, parse + docs/_targets.R structural validate) ==="
    exit 0
  fi
  echo "=== scripts/verify.sh: FAIL (--quick) ==="
  exit 1
fi

if ! grep -q "::VERIFY:DONE::" "$R_OUT"; then
  echo "!!! VERIFICATION DID NOT COMPLETE — R script did not reach the end !!!"
  echo "!!! This is NOT a pass. Do not report this as verified-clean.     !!!"
  exit 2
fi

# compare_failure_set LABEL BASELINE_NL CURRENT_NL SNAPSHOT_CURRENT_NL SUMMARY_LINE
# Prints a PASS/FAIL block (with SKIP count) for one suite and returns 0
# (match) or 1 (differs). NEW failures that testthat flagged as
# snapshot-related (SNAPSHOT_CURRENT_NL) are called out distinctly — a
# missing/stale snapshot means the test never ran before, not a regression.
compare_failure_set() {
  local label="$1"
  local baseline="$2"
  local current="$3"
  local snapshot_current="$4"
  local summary_line="$5"
  local baseline_sorted current_sorted snapshot_sorted new_failures resolved_failures skipped_n line

  baseline_sorted="$(printf '%s\n' "$baseline" | sed '/^[[:space:]]*$/d' | sort)"
  current_sorted="$(printf '%s\n' "$current" | sed '/^[[:space:]]*$/d' | sort)"
  snapshot_sorted="$(printf '%s\n' "$snapshot_current" | sed '/^[[:space:]]*$/d' | sort)"
  skipped_n="$(printf '%s\n' "$summary_line" | grep -oE 'skipped=[0-9]+' | grep -oE '[0-9]+' || echo '?')"

  echo ""
  echo "=== $label ==="
  echo "SKIP count this run: $skipped_n"
  if [[ "$current_sorted" == "$baseline_sorted" ]]; then
    if [[ -z "$baseline_sorted" ]]; then
      echo "PASS: no failures (fully green)"
    else
      echo "PASS: failures match the known baseline exactly:"
      echo "$baseline_sorted" | sed 's/^/  [baseline, expected] /'
    fi
    return 0
  fi

  echo "FAIL: failures differ from the known baseline."
  new_failures="$(comm -13 <(echo "$baseline_sorted") <(echo "$current_sorted") | sed '/^[[:space:]]*$/d' || true)"
  resolved_failures="$(comm -23 <(echo "$baseline_sorted") <(echo "$current_sorted") | sed '/^[[:space:]]*$/d' || true)"
  if [[ -n "$new_failures" ]]; then
    echo "  NEW failures (not in baseline — investigate, these may be your regression):"
    while IFS= read -r line; do
      [[ -z "$line" ]] && continue
      if printf '%s\n' "$snapshot_sorted" | grep -qxF "$line"; then
        echo "    [NEW-SNAPSHOT] $line"
        echo "        -> missing/stale snapshot, NOT necessarily a behaviour regression."
        echo "           Review with testthat::snapshot_review()/snapshot_accept(), then commit the _snaps/ file."
      else
        echo "    [NEW] $line"
      fi
    done <<< "$new_failures"
  fi
  if [[ -n "$resolved_failures" ]]; then
    echo "  Baseline failures NOT seen this run (may be fixed — update the baseline deliberately if confirmed):"
    echo "$resolved_failures" | sed 's/^/    [RESOLVED?] /'
  fi
  return 1
}

OVERALL_STATUS=0
if [[ "$DOCS_STATUS" -ne 0 ]] || [[ "$VALIDATE_STATUS" -ne 0 ]]; then
  OVERALL_STATUS=1
fi

# scripts/check_dashboard_freshness.R Check 1 + Check 2 (#695). The full
# human-readable report already streamed to the terminal above (tee), since
# this check runs embedded inside the same nix develop -- command Rscript
# call as everything else in this section -- only the final status marker is
# parsed here. A status of 2 (the check itself could not run, e.g.
# tar_manifest() failed to evaluate docs/_targets.R) is folded into
# OVERALL_STATUS=1 rather than exiting this script with 2: by this point the
# root and package test suites have ALREADY run and their results are known
# (this R process never quit() early -- see check_dashboard_freshness.R
# header comment on why), so discarding that information to report "did not
# run at all" would be wrong. A tar_manifest() failure of the real pipeline
# is also very likely to have already surfaced above as a tar_validate()
# FAILURE (VALIDATE_STATUS), since both evaluate the same docs/_targets.R.
DASHBOARD_FRESHNESS_STATUS_RAW="$(grep '::VERIFY:DASHBOARD_FRESHNESS_STATUS::' "$R_OUT" | tail -1 | sed 's/.*:: *//' | tr -d '[:space:]')"
case "$DASHBOARD_FRESHNESS_STATUS_RAW" in
  0)
    echo "PASS: dashboard freshness (scripts/check_dashboard_freshness.R Check 1 + Check 2 — see full report above)"
    ;;
  1)
    echo "FAIL: dashboard freshness found a problem — see [DEAD-REF]/[STALE] lines in the report above"
    OVERALL_STATUS=1
    ;;
  2)
    echo "!!! dashboard freshness check could not run (status 2) — see the report above for the underlying error !!!"
    OVERALL_STATUS=1
    ;;
  *)
    echo "!!! dashboard freshness check produced no ::VERIFY:DASHBOARD_FRESHNESS_STATUS:: marker at all — see report above !!!"
    OVERALL_STATUS=1
    ;;
esac

# Snapshot-ratio ratchet (#578 Phase 3): scripts/audit_snapshot_ratio.R
# --baseline=tests/snapshot_ratio_baseline.tsv, run by verify_main.R as a child
# process after both suites; only its status marker is parsed here (its report
# already streamed above). 0 = the baseline equals the scan, 1 = the gap grew or
# the baseline is out of date, 3 = the audit could not decide (a test file did
# not parse, the baseline is missing/empty/malformed). Anything else, or no
# marker at all, is folded into OVERALL_STATUS=1 like the freshness check above:
# the suites' results are already known, so "did not run" (exit 2) would discard
# them.
SNAPSHOT_RATIO_STATUS_RAW="$(grep '::VERIFY:SNAPSHOT_RATIO_STATUS::' "$R_OUT" | tail -1 | sed 's/.*:: *//' | tr -d '[:space:]')"
case "$SNAPSHOT_RATIO_STATUS_RAW" in
  0)
    echo "PASS: snapshot ratio ratchet (tests/snapshot_ratio_baseline.tsv equals the scan — see report above)"
    ;;
  1)
    echo "FAIL: snapshot ratio ratchet — the snapshot gap grew or the baseline is out of date; see the ABOVE BASELINE / BASELINE OUT OF DATE / STALE ROW lines above"
    OVERALL_STATUS=1
    ;;
  3)
    echo "!!! snapshot ratio ratchet is INDETERMINATE (status 3) — a test file did not parse or the baseline is missing, empty or malformed; see the report above !!!"
    OVERALL_STATUS=1
    ;;
  *)
    echo "!!! snapshot ratio ratchet did not report a usable status (got '${SNAPSHOT_RATIO_STATUS_RAW}') — see the report above !!!"
    OVERALL_STATUS=1
    ;;
esac

CURRENT_ROOT_SIGNATURES="$(awk '/::VERIFY:ROOT_SIGNATURES_START::/{flag=1; next} /::VERIFY:ROOT_SIGNATURES_END::/{flag=0} flag' "$R_OUT")"
CURRENT_ROOT_SNAPSHOT="$(awk '/::VERIFY:ROOT_SNAPSHOT_FAILS_START::/{flag=1; next} /::VERIFY:ROOT_SNAPSHOT_FAILS_END::/{flag=0} flag' "$R_OUT")"
ROOT_SUMMARY_LINE="$(grep '::VERIFY:ROOT_SUMMARY::' "$R_OUT" || true)"
BASELINE_ROOT_STR="$(printf '%s\n' "${BASELINE_ROOT_FAILURES[@]+"${BASELINE_ROOT_FAILURES[@]}"}")"
if ! compare_failure_set "root suite (tests/testthat/, ${#BASELINE_ROOT_FAILURES[@]} known baseline failure(s), issue #569)" \
     "$BASELINE_ROOT_STR" "$CURRENT_ROOT_SIGNATURES" "$CURRENT_ROOT_SNAPSHOT" "$ROOT_SUMMARY_LINE"; then
  OVERALL_STATUS=1
fi

CURRENT_PKG_SIGNATURES="$(awk '/::VERIFY:PKG_SIGNATURES_START::/{flag=1; next} /::VERIFY:PKG_SIGNATURES_END::/{flag=0} flag' "$R_OUT")"
CURRENT_PKG_SNAPSHOT="$(awk '/::VERIFY:PKG_SNAPSHOT_FAILS_START::/{flag=1; next} /::VERIFY:PKG_SNAPSHOT_FAILS_END::/{flag=0} flag' "$R_OUT")"
PKG_SUMMARY_LINE="$(grep '::VERIFY:PKG_SUMMARY::' "$R_OUT" || true)"
BASELINE_PKG_STR="$(printf '%s\n' "${BASELINE_PKG_FAILURES[@]+"${BASELINE_PKG_FAILURES[@]}"}")"
if ! compare_failure_set "package suite (packages/historicaldata/, ${#BASELINE_PKG_FAILURES[@]} known baseline failure(s), issue #569)" \
     "$BASELINE_PKG_STR" "$CURRENT_PKG_SIGNATURES" "$CURRENT_PKG_SNAPSHOT" "$PKG_SUMMARY_LINE"; then
  OVERALL_STATUS=1
fi

# Skip-reason surfacing (#580) + skip-count assertion (#654): a package-suite
# SKIP count above its normal baseline (16 -- see BASELINE_PKG_SKIP_COUNT
# above) must be impossible to miss silently AND must fail the script, not
# merely print a warning that scrolls past. #654 found this block only ever
# echoed a warning -- it never set OVERALL_STATUS, so the count could have
# kept rising forever while verify.sh reported PASS. Any rise above the
# baseline now fails the run (exit 1), matching how the failure-signature
# comparisons above already behave.
PKG_SKIPPED_N="$(printf '%s\n' "$PKG_SUMMARY_LINE" | grep -oE 'skipped=[0-9]+' | grep -oE '[0-9]+' || echo '')"
if [[ -n "$PKG_SKIPPED_N" ]] && [[ "$PKG_SKIPPED_N" -gt "$BASELINE_PKG_SKIP_COUNT" ]]; then
  echo ""
  echo "!!! package suite SKIP count ($PKG_SKIPPED_N) exceeds normal baseline ($BASELINE_PKG_SKIP_COUNT) !!!"
  echo "!!! This is lost coverage, not a pass. Skipped tests and their reasons:                        !!!"
  PKG_SKIP_DETAILS="$(awk '/::VERIFY:PKG_SKIP_DETAILS_START::/{flag=1; next} /::VERIFY:PKG_SKIP_DETAILS_END::/{flag=0} flag' "$R_OUT")"
  echo "$PKG_SKIP_DETAILS" | sed '/^[[:space:]]*$/d' | sed 's/^/    [SKIP] /'
  OVERALL_STATUS=1
fi

echo ""
if [[ "$OVERALL_STATUS" -eq 0 ]]; then
  echo "=== scripts/verify.sh: PASS ==="
else
  echo "=== scripts/verify.sh: FAIL ==="
fi
exit "$OVERALL_STATUS"
