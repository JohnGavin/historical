#!/usr/bin/env bash
# Daily health gate of the stablecoin trade collector (#1167). Read only.
#
# FAIL when, of the 5-minute slots of the last 24 h, too few stored a trades message and a
# final row of a run that was connected long enough and dropped no message (the seconds, the
# share and the allowance are in cf_hl_trades_lib.sh); when a server error
# message was stored in those 24 h; when the newest chunk, or the newest chunk holding a trades
# message, is older than 60 minutes; or when the D1 database is above 300 MB (the free limit is
# 500 MB). The drain (drain_hl_trades_d1.R) keeps every row at least 48 h, longer than the
# window here, so these checks read D1 only. Slots count from the start
# of the window, clipped only by the database's creation time plus a start-up grace.
# D1 cost per run: two SELECTs, about 1,700 rows read for the slots and the whole table for the
# newest times (about 3,500 rows with the drain running), against 5,000,000 free rows read a day.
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

# iso EPOCH: the form of run_time.
iso() { jq -rn --argjson t "$1" '$t | todateiso8601 | sub("Z$"; ".000Z")'; }
# epoch ISO: seconds, fractions dropped; empty if unreadable.
epoch() { jq -rn --arg t "$1" '$t[0:19] + "Z" | fromdateiso8601' 2>/dev/null; }

# ── size and creation time ──────────────────────────────────────────
api GET "/accounts/$CF_ACCOUNT_ID/d1/database/$D1_ID" "$WORK/db.json"
size=""
created=""
if api_ok "$WORK/db.json"; then
  size="$(jq -r '.result.file_size | if type == "number" then floor else empty end' "$WORK/db.json" 2>/dev/null)"
  created="$(epoch "$(jq -r '.result.created_at // empty' "$WORK/db.json" 2>/dev/null)")"
fi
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

prefix="$(trades_prefix "$COLLECTOR")"
now="$(date -u +%s)"

# ── slots of the last 24 h ──────────────────────────────────────────
case "$created" in
  "" | *[!0-9]*) echo "INDETERMINATE: the creation time of the database could not be read" >&2; undecided=1 ;;
  *)
    from=$((now - TRADES_WINDOW_S))
    [ $((created + TRADES_START_GRACE_S)) -le "$from" ] || from=$((created + TRADES_START_GRACE_S))
    from=$(((from + 299) / 300 * 300))
    until=$(((now - 300 - TRADES_RUN_END_S) / 300 * 300))
    if [ "$until" -lt "$from" ]; then
      echo "INDETERMINATE: no slot is due yet (the database is new)" >&2
      undecided=1
    elif d1_query "$WORK/slots.json" \
      "SELECT COALESCE(SUM(g), 0) AS good, COALESCE(SUM(u), 0) AS unfinished, COALESCE(SUM(e), 0) AS errors FROM (SELECT MAX(t AND ok AND slot <= CAST(? AS INTEGER)) AS g, SUM(NOT f AND slot <= CAST(? AS INTEGER)) AS u, SUM(e) AS e FROM (SELECT CAST(strftime('%s', substr(run_time, 1, 19)) AS INTEGER) / 300 * 300 AS slot, MAX(substr(body, 1, length(?)) = ?) AS t, MAX(instr(substr(body, 1, 160), '\"final\":true,') > 0) AS f, MAX(CASE WHEN instr(substr(body, 1, 160), '\"final\":true,') > 0 THEN COALESCE(json_extract(substr(body, 1, instr(body, char(10)) - 1), '\$.connected_s') >= CAST(? AS INTEGER) AND json_extract(substr(body, 1, instr(body, char(10)) - 1), '\$.dropped') = 0 AND CAST(strftime('%s', substr(json_extract(substr(body, 1, instr(body, char(10)) - 1), '\$.connected_at'), 1, 19)) AS INTEGER) - CAST(strftime('%s', substr(run_time, 1, 19)) AS INTEGER) <= CAST(? AS INTEGER), 0) ELSE 0 END) AS ok, MAX(instr(substr(body, 1, 160), '\"has_errors\":true,') > 0) AS e FROM chunks WHERE run_time >= ? GROUP BY run_time) GROUP BY slot)" \
      "$until" "$until" "$prefix" "$prefix" "$TRADES_MIN_HELD_S" "$TRADES_MAX_START_S" "$(iso "$from")"; then
      counts="$(jq -r '.result[0].results[0] | "\(.good) \(.unfinished) \(.errors)"' "$WORK/slots.json" 2>/dev/null)"
      read -r good unfinished errors <<< "$counts"
      case "${good:-x}${unfinished:-x}${errors:-x}" in
        *[!0-9]*) echo "INDETERMINATE: the slot counts are unreadable" >&2; undecided=1 ;;
        *)
          expected=$(((until - from) / 300 + 1))
          allowed=$((expected * (100 - TRADES_MIN_SLOT_PCT) / 100 + TRADES_SLOT_ALLOWANCE))
          summary="$good of $expected slots collected, with ${TRADES_MIN_HELD_S} s or more connected and nothing dropped ($allowed may be missed); $unfinished never wrote their final row"
          if [ $((expected - good)) -gt "$allowed" ]; then
            echo "FAIL: only $summary"
            failed=1
          else
            echo "$summary"
          fi
          if [ "$errors" -gt 0 ]; then
            echo "FAIL: $errors run(s) stored a server error message (a rejected subscription?)"
            failed=1
          fi
          ;;
      esac
    else
      echo "INDETERMINATE: the chunks table could not be read (HTTP $STATUS)" >&2
      undecided=1
    fi
    ;;
esac

# ── age of the newest chunk ─────────────────────────────────────────
if d1_query "$WORK/age.json" \
  "SELECT MAX(run_time) AS newest, MAX(CASE WHEN substr(body, 1, length(?)) = ? THEN run_time END) AS traded FROM chunks" \
  "$prefix" "$prefix"; then
  for key in newest traded; do
    label="newest chunk"
    [ "$key" = traded ] && label="newest chunk with trade messages"
    value="$(jq -r --arg k "$key" '.result[0].results[0] | if has($k) then (.[$k] // "none") else "unreadable" end' "$WORK/age.json" 2>/dev/null)"
    if [ "$value" = none ]; then
      echo "FAIL: there is no ${label#newest }"
      failed=1
      continue
    fi
    at="$(epoch "$value")"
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
