#!/usr/bin/env bash
# Has the Hyperliquid drain published lately? (#1186)
#
# GitHub starts hl-book-drain.yml far less often than its cron asks (measured gaps in that
# file's header), and nothing else checks that it ran. This measures "the drain published",
# not how fresh the data in it is: the age of the newest drain commit of each kind on the
# public Hugging Face dataset (commit titles written by hl-book-drain.yml; a commit is made
# only when something was staged). Read only, no token. Page 1 of the commit list only.
# Run daily by cloudflare-workers.yml, on the same late scheduler: it reports a stalled
# drain, it does not start one, and it can itself be late.
#
# Usage: check_hl_drain_staleness.sh
# Exit status: 0 PASS | 1 FAIL (a kind has no commit in the last HL_STALE_MAX_HOURS)
#   | 2 usage | 3 INDETERMINATE (the list could not be read or parsed, or a kind is absent and
#   the page does not reach back far enough to say). 1 outranks 3.
# HL_STALE_URL, HL_STALE_NOW (epoch s) and HL_STALE_RETRY_WAIT_S are for the tests.
set -uo pipefail

# Longest gap between scheduled drains seen so far was 26.2 h; this is that plus a margin.
HL_STALE_MAX_HOURS=36
URL="${HL_STALE_URL:-https://huggingface.co/api/datasets/JohnGavin/finance-data/commits/main}"
NOW="${HL_STALE_NOW:-$(date -u +%s)}"
RETRY_WAIT_S="${HL_STALE_RETRY_WAIT_S:-30}"

[ $# -eq 0 ] || { echo "usage: check_hl_drain_staleness.sh (no arguments)" >&2; exit 2; }

undecided() { echo "INDETERMINATE: $1"; exit 3; }
command -v curl > /dev/null || undecided "curl is not installed"
command -v jq > /dev/null || undecided "jq is not installed"

work="$(mktemp -d)" || undecided "no temporary folder"
trap 'rm -rf "$work"' EXIT

get() { curl -sS --max-time 60 -o "$work/commits.json" -w '%{http_code}' "$URL" 2> /dev/null; }
status="$(get)"
case "$status" in
  429 | 5??)
    sleep "$RETRY_WAIT_S"
    status="$(get)"
    ;;
esac
[ "$status" = "200" ] || undecided "the Hugging Face commit list could not be read (HTTP ${status:-none})"

# One line per commit, "<epoch s><TAB><title>"; anything unexpected fails the whole list.
TZ=UTC jq -r 'if type != "array" or length == 0 then error("not a list of commits") else .[]
    | if (.title | type) != "string" then error("a commit has no title") else . end
    | "\(.date | sub("\\.[0-9]+Z$"; "Z") | fromdateiso8601)\t\(.title)" end' \
  "$work/commits.json" > "$work/commits.tsv" 2> /dev/null ||
  undecided "the Hugging Face commit list could not be parsed"

max_s=$((HL_STALE_MAX_HOURS * 3600))
oldest="$(cut -f1 "$work/commits.tsv" | sort -n | head -n 1)"
worst=0

# judge <kind> <commit title prefix>
judge() {
  local newest
  newest="$(P="$2" awk -F '\t' 'index($2, ENVIRON["P"]) == 1 && $1 + 0 > m { m = $1 + 0 } END { if (m) printf "%d", m }' "$work/commits.tsv")"
  if [ -n "$newest" ]; then
    if [ $((NOW - newest)) -gt "$max_s" ]; then
      echo "FAIL $1: the newest drain commit is $(((NOW - newest) / 3600)) h old (limit $HL_STALE_MAX_HOURS h)"
      worst=1
    else
      echo "PASS $1: the newest drain commit is $(((NOW - newest) / 3600)) h old (limit $HL_STALE_MAX_HOURS h)"
    fi
  elif [ $((NOW - oldest)) -gt "$max_s" ]; then
    echo "FAIL $1: no drain commit in the last $HL_STALE_MAX_HOURS h"
    worst=1
  else
    echo "INDETERMINATE $1: no drain commit on page 1, which goes back only $(((NOW - oldest) / 3600)) h"
    [ "$worst" -eq 1 ] || worst=3
  fi
}

judge "order books" "data: hyperliquid order books, drain "
judge "stablecoin trades" "data: hyperliquid stablecoin trades, drain "
exit "$worst"
