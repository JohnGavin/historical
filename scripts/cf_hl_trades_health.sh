#!/usr/bin/env bash
# Daily health gate of the stablecoin trade collector (#1167). Read only.
#
# FAIL when the newest chunk, or the newest chunk that had a websocket connection, is older
# than 60 minutes (the cron runs every 5), or the D1 database is above 300 MB (the free limit
# is 500 MB; no drain exists until the second pull request of #1167). The limits are in
# cf_hl_trades_lib.sh.
#
# Usage: cf_hl_trades_health.sh
# Env (never printed): CF_ACCOUNT_ID, CF_API_TOKEN. Optional: CF_API_BASE, CF_DEPLOY_REPO
#   (tests only).
# Exit status: 0 PASS | 1 FAIL | 2 usage | 3 INDETERMINATE (something could not be read).
#   1 outranks 3.

set -uo pipefail

[ $# -eq 0 ] || { echo "usage: cf_hl_trades_health.sh (no arguments)" >&2; exit 2; }
HERE="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
# shellcheck source=cf_hl_trades_lib.sh
. "$HERE/cf_hl_trades_lib.sh"
cf_hl_trades_init

REPO="${CF_DEPLOY_REPO:-$(cd "$HERE/.." && pwd)}"
DIR="$REPO/cloudflare/hl-trades-collector"
DB_NAME="$(toml_value "$DIR/wrangler.toml" database_name)"
case "$DB_NAME" in "" | *[!0-9A-Za-z_-]*) echo "INDETERMINATE: no database_name in wrangler.toml" >&2; exit 3 ;; esac
COLLECTOR="$(trades_collector "$DIR/worker.js")"
[ -n "$COLLECTOR" ] || { echo "INDETERMINATE: no collector string found in worker.js" >&2; exit 3; }

d1_lookup "$DB_NAME"
rc=$?
if [ "$rc" -eq 1 ]; then
  echo "FAIL: the D1 database $DB_NAME does not exist"
  exit 1
fi
[ "$rc" -eq 0 ] || { echo "INDETERMINATE: the D1 database could not be looked up" >&2; exit 3; }

failed=0
undecided=0

# ── size ────────────────────────────────────────────────────────────
api GET "/accounts/$CF_ACCOUNT_ID/d1/database/$D1_ID" "$WORK/db.json"
size=""
api_ok "$WORK/db.json" && size="$(jq -r '.result.file_size | if type == "number" then floor else empty end' "$WORK/db.json" 2>/dev/null)"
case "$size" in
  "" | *[!0-9]*) echo "INDETERMINATE: the database size could not be read (HTTP $STATUS)" >&2; undecided=1 ;;
  *)
    if [ "$size" -gt "$TRADES_MAX_DB_BYTES" ]; then
      echo "FAIL: the database holds $((size / 1000000)) MB (limit $((TRADES_MAX_DB_BYTES / 1000000)) MB)"
      failed=1
    else
      echo "database size: $((size / 1000000)) MB"
    fi
    ;;
esac

# ── age of the newest chunk ─────────────────────────────────────────
prefix="$(trades_prefix "$COLLECTOR")"
if d1_query "$WORK/age.json" \
  "SELECT MAX(run_time) AS newest, MAX(CASE WHEN substr(body, 1, length(?)) = ? THEN run_time END) AS connected FROM chunks" \
  "$prefix" "$prefix"; then
  now="$(date -u +%s)"
  for key in newest connected; do
    label="newest chunk"
    [ "$key" = connected ] && label="newest chunk with a connection"
    value="$(jq -r --arg k "$key" '.result[0].results[0] | if has($k) then (.[$k] // "none") else "unreadable" end' "$WORK/age.json" 2>/dev/null)"
    if [ "$value" = none ]; then
      echo "FAIL: there is no ${label#newest }"
      failed=1
      continue
    fi
    at="$(jq -rn --arg t "$value" '$t | sub("\\.[0-9]+Z$"; "Z") | fromdateiso8601' 2>/dev/null)"
    case "$at" in
      "" | *[!0-9]*) echo "INDETERMINATE: the time of the $label is unreadable" >&2; undecided=1; continue ;;
    esac
    age=$((now - at))
    if [ "$age" -gt "$TRADES_MAX_AGE_S" ]; then
      echo "FAIL: the $label is $((age / 60)) minutes old (limit $((TRADES_MAX_AGE_S / 60)))"
      failed=1
    else
      echo "$label: $((age / 60)) minutes old"
    fi
  done
else
  echo "INDETERMINATE: the chunks table could not be read (HTTP $STATUS)" >&2
  undecided=1
fi

if [ "$failed" -eq 1 ]; then exit 1; fi
if [ "$undecided" -eq 1 ]; then exit 3; fi
echo "PASS: the trade collector is writing and the database is within its limit"
exit 0
