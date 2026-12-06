#!/usr/bin/env bash
# The verdict of a workflow that records one exit code per step (#877).
#
# Usage: bash scripts/worst_exit_code.sh <label> <ENV_VAR_NAME>...
#   Each named environment variable holds the exit code a step recorded. The script exits with the
#   worst of them: 1 (FAIL) outranks 3 (INDETERMINATE), and 3 outranks 0. A code that is not
#   exactly "0" or "1" (empty, unset, 2, 3, "abc", "01") counts as 3: an unknown code is never a
#   pass. With no variable named, nothing was recorded and the answer is 3.
#
# Exit status: 0 every code is 0 | 1 at least one code is 1 | 3 otherwise.
set -uo pipefail

label="${1:-}"
if [ -z "$label" ]; then
  echo "usage: bash scripts/worst_exit_code.sh <label> <ENV_VAR_NAME>..." >&2
  exit 3
fi
shift

summary=""
worst=0
if [ "$#" -eq 0 ]; then
  worst=3
fi
for name in "$@"; do
  code="${!name:-}"
  lower="$(printf '%s' "$name" | tr 'A-Z' 'a-z')"
  summary="$summary $lower=${code:-unknown}"
  if [ "$code" = "1" ]; then
    worst=1
  elif [ "$code" != "0" ] && [ "$worst" -eq 0 ]; then
    worst=3
  fi
done
echo "${summary# }"
if [ "$worst" -ne 0 ]; then
  echo "::error::$label did not pass (worst exit code $worst: 1 = FAIL, 3 = INDETERMINATE). See the steps above."
fi
exit "$worst"
