#!/usr/bin/env bash
# Deploy or verify one Hyperliquid collector Worker through the Cloudflare REST API (#1103, #1088).
#
# WHY: a manual dashboard redeploy once put the ctx collector's code into the order-book Worker,
# collection stopped and nothing went red. This script is the only deploy route: it is run by
# .github/workflows/cloudflare-workers.yml, uses curl and jq only (no wrangler), and never
# creates a Worker or touches its config, cron triggers or bindings: it replaces the script
# CONTENT of an existing Worker ("Replace Worker script content without touching config or
# metadata": PUT .../workers/scripts/<name>/content).
#
# Usage: cf_worker_deploy.sh --worker book|ctx|trades --mode verify|deploy
# trades (#1167, the stablecoin trade collector, created by cf_worker_create.sh): named by its
# wrangler.toml like book; its D1 database is looked up by name (no database id secret), and
# liveness asks for an hl-trades-v1 chunk newer than the deploy that had a websocket connection.
#
# Env (never printed): CF_ACCOUNT_ID, CF_API_TOKEN (Workers Scripts edit on that account).
#   deploy mode also needs CF_D1_DATABASE_ID (book) or CF_KV_NAMESPACE_ID (ctx), for the
#   liveness poll (the same token reads them).
#   Optional: CF_API_BASE (tests only: http://127.0.0.1:<port> or http://localhost:<port>; any
#   other value than the real API base is refused), CF_DEPLOY_REPO (a repo root, tests only),
#   CF_SAVE_DIR (where the previous content is saved), LIVENESS_TIMEOUT_S (600),
#   LIVENESS_INTERVAL_S (15).
#
# Steps:
#   1 preflight: required variables present and well formed, else exit 3.
#   2 resolve the Worker: book = `name` in cloudflare/hl-book-collector/wrangler.toml; ctx = the
#     ONE script on that account whose deployed content hash-equals some committed version of
#     cloudflare/hl-ctx-collector/worker.js (every script is listed and read; zero or several
#     matches, or an unreadable script, is exit 3). A script whose reply is well-formed
#     multipart with no identifiable main module is skipped as a non-match. The name is never
#     printed. Because ctx is found by content, a ctx Worker edited in the dashboard matches no
#     committed version: verify then ends exit 3 ("expected exactly one Worker"), not 1.
#   3 read the deployed content (GET .../workers/scripts/<name>); not 200 is exit 3. The API
#     answers multipart/form-data (one part per module), not raw text: the main module (the part
#     named worker.js, else the only part) is extracted byte for byte, and EVERY hash, the guard,
#     the skip-when-equal, the read-back and the restore use the extracted bytes. A reply that
#     cannot be parsed is exit 3. The reply itself (which may hold other modules) is read into the
#     scratch folder only and never saved. The save folder (kept 7 days by the workflow) gets
#     previous_<worker>.js (the extracted main module, what a restore uploads) ONLY when its
#     content hash-equals a committed version of the file (anything else is never written there;
#     the log keeps just its hash), so a public artifact never carries unknown content.
#   verify mode: compare sha256 with the repo file: equal 0, differ 1 (a dashboard edit, or a
#     deploy that did not happen), unreadable 3. Writes nothing.
#   deploy mode:
#   4 skip when equal: the deployed hash equals the repo file, nothing is uploaded.
#   5 guard: the deployed content must hash-equal SOME committed version of the repo file
#     (git history; a shallow clone cannot answer). Matches none (a dashboard edit, another
#     Worker's code) is exit 3 and NOTHING is uploaded.
#   6 upload the repo file (multipart: metadata {"main_module":"worker.js"} + the file). Book:
#     the collector string the liveness query looks for is read from the repo file
#     (`collector: "cf-N"` in worker.js, one home); not found is exit 3 BEFORE any upload.
#   7 read back and compare sha256 with the repo file. Differs: restore the saved content, read
#     back again, exit 1 (a `DESTRUCTIVE:` line is logged with hashes only).
#   8 liveness: poll up to LIVENESS_TIMEOUT_S for a run slot newer than the deploy (book: a D1
#     row of the collector string read from worker.js; ctx: a KV key ctx/<day>/<HHMM>). A hit
#     is latched, so the drain deleting the row afterwards cannot turn a pass into a fail. Only
#     the FINAL poll answers "none": an early "no new slot yet" (a 5-minute cron may not have
#     fired) counts for nothing. When the final (deadline) poll fails, it is retried up to 3 more
#     times, LIVENESS_INTERVAL_S apart: a retry that finds a slot passes, a retry answering none
#     restores and exits 1 (this also catches a lost cron), and only when no retry answers is it
#     exit 3 with nothing restored.
#
# Output: only HTTP status codes and sha256 hashes (no account id, Worker name, host or token).
# Exit status: 0 PASS (or skipped as equal) | 1 FAIL | 2 usage | 3 INDETERMINATE.

set -uo pipefail

usage() { echo "usage: cf_worker_deploy.sh --worker book|ctx|trades --mode verify|deploy" >&2; }

WORKER=""
MODE=""
while [ $# -gt 0 ]; do
  case "$1" in
    --worker) [ $# -ge 2 ] || { usage; exit 2; }; WORKER="$2"; shift 2 ;;
    --mode) [ $# -ge 2 ] || { usage; exit 2; }; MODE="$2"; shift 2 ;;
    *) usage; exit 2 ;;
  esac
done
case "$WORKER" in
  book) DIR="hl-book-collector" ;;
  ctx) DIR="hl-ctx-collector" ;;
  trades) DIR="hl-trades-collector" ;;
  *) usage; exit 2 ;;
esac
case "$MODE" in verify | deploy) ;; *) usage; exit 2 ;; esac

REPO="${CF_DEPLOY_REPO:-$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)}"
REL="cloudflare/$DIR/worker.js"
FILE="$REPO/$REL"
BASE="${CF_API_BASE:-https://api.cloudflare.com/client/v4}"
case "$BASE" in
  "https://api.cloudflare.com/client/v4" | http://127.0.0.1:* | http://localhost:*) ;;
  *) echo "usage: CF_API_BASE is not the Cloudflare API base or a local test address: refused" >&2; exit 2 ;;
esac
LIVENESS_TIMEOUT_S="${LIVENESS_TIMEOUT_S:-600}"
LIVENESS_INTERVAL_S="${LIVENESS_INTERVAL_S:-15}"
case "$LIVENESS_TIMEOUT_S$LIVENESS_INTERVAL_S" in *[!0-9]*) usage; exit 2 ;; esac

# ── 1 preflight ─────────────────────────────────────────────────────
missing=""
[ -n "${CF_ACCOUNT_ID:-}" ] || missing="$missing CF_ACCOUNT_ID"
[ -n "${CF_API_TOKEN:-}" ] || missing="$missing CF_API_TOKEN"
if [ "$MODE" = deploy ]; then
  case "$WORKER" in
    book) [ -n "${CF_D1_DATABASE_ID:-}" ] || missing="$missing CF_D1_DATABASE_ID" ;;
    ctx) [ -n "${CF_KV_NAMESPACE_ID:-}" ] || missing="$missing CF_KV_NAMESPACE_ID" ;;
  esac
fi
if [ -n "$missing" ]; then
  echo "INDETERMINATE: not configured; missing:$missing" >&2
  exit 3
fi
for v in "$CF_ACCOUNT_ID" "${CF_D1_DATABASE_ID:-x}" "${CF_KV_NAMESPACE_ID:-x}"; do
  case "$v" in
    *[!0-9A-Za-z_-]*) echo "INDETERMINATE: an id has characters outside [0-9A-Za-z_-]" >&2; exit 3 ;;
  esac
done
[ -f "$FILE" ] || { echo "INDETERMINATE: the repo file $REL is missing" >&2; exit 3; }
command -v jq >/dev/null 2>&1 || { echo "INDETERMINATE: jq is not installed" >&2; exit 3; }

WORK="$(mktemp -d)"
trap 'rm -rf "$WORK"' EXIT
SAVE_DIR="${CF_SAVE_DIR:-$WORK/saved}"
mkdir -p "$SAVE_DIR"
SAVE_FILE="$SAVE_DIR/previous_$WORKER.js"
PREV_RAW="$WORK/previous.raw"
PREV_JS="$WORK/previous.js"

# The token goes into a header file (mode 600), never into an argument list.
HDR="$WORK/auth.hdr"
umask 077
printf 'Authorization: Bearer %s\n' "$CF_API_TOKEN" > "$HDR"

STATUS=""
# api METHOD PATH OUTFILE [curl args...]: sets STATUS (HTTP code, 000 when curl failed).
api() {
  local method="$1" path="$2" out="$3"
  shift 3
  STATUS="$(curl -s --max-time 60 -D "$WORK/resp.hdr" -o "$out" -w '%{http_code}' -X "$method" -H "@$HDR" "$@" "$BASE$path" 2>/dev/null)"
  [ -n "$STATUS" ] || STATUS=000
}

sha() {
  if command -v sha256sum >/dev/null 2>&1; then sha256sum | cut -d' ' -f1; else shasum -a 256 | cut -d' ' -f1; fi
}

# utc_fmt EPOCH FORMAT (GNU date, else BSD date)
utc_fmt() { date -u -d "@$1" "+$2" 2>/dev/null || date -u -r "$1" "+$2"; }

command -v python3 >/dev/null 2>&1 || { echo "INDETERMINATE: python3 is not installed" >&2; exit 3; }
EXTRACT="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)/cf_extract_main_module.py"
[ -f "$EXTRACT" ] || { echo "INDETERMINATE: cf_extract_main_module.py is missing" >&2; exit 3; }

# read_content PATH RAW OUT: GET the Worker; RAW gets the reply, OUT the main module's bytes
# (the reply is multipart/form-data). Returns 0, 3 (HTTP status not 200; STATUS has it), 4 (the
# reply cannot be parsed) or 5 (well-formed multipart with no identifiable main module).
read_content() {
  local prc
  api GET "$1" "$2"
  [ "$STATUS" = 200 ] || return 3
  python3 -I "$EXTRACT" "$2" "$WORK/resp.hdr" "$3" 2>/dev/null
  prc=$?
  [ "$prc" -eq 0 ] && return 0
  [ "$prc" -eq 3 ] && return 5
  return 4
}

# Whether a sha256 equals some committed version of the repo file: match | nomatch | unknown.
history_state() {
  local commits c tmp
  if [ "$(git -C "$REPO" rev-parse --is-shallow-repository 2>/dev/null)" != "false" ]; then echo unknown; return; fi
  commits="$(git -C "$REPO" log --format=%H -- "$REL" 2>/dev/null)" || { echo unknown; return; }
  [ -n "$commits" ] || { echo unknown; return; }
  tmp="$WORK/version.js"
  for c in $commits; do
    if git -C "$REPO" show "$c:$REL" > "$tmp" 2>/dev/null; then
      if [ "$(sha < "$tmp")" = "$1" ]; then echo match; return; fi
    fi
  done
  echo nomatch
}

# ── 2 resolve the Worker ────────────────────────────────────────────
if [ "$WORKER" != ctx ]; then
  NAME="$(sed -n 's/^name *= *"\([A-Za-z0-9_-]*\)".*/\1/p' "$REPO/cloudflare/$DIR/wrangler.toml" 2>/dev/null | head -n 1)"
else
  api GET "/accounts/$CF_ACCOUNT_ID/workers/scripts" "$WORK/list.json"
  if [ "$STATUS" != 200 ]; then
    echo "INDETERMINATE: listing the Workers failed (HTTP $STATUS)" >&2
    exit 3
  fi
  IDS="$(jq -r '.result[].id' "$WORK/list.json" 2>/dev/null)" || { echo "INDETERMINATE: the Worker list is unreadable" >&2; exit 3; }
  NAME=""
  matches=0
  total=0
  for id in $IDS; do
    case "$id" in
      "" | null | *[!0-9A-Za-z_-]*) echo "INDETERMINATE: a Worker name has characters outside [0-9A-Za-z_-]" >&2; exit 3 ;;
    esac
    total=$((total + 1))
    read_content "/accounts/$CF_ACCOUNT_ID/workers/scripts/$id" "$WORK/cand.raw" "$WORK/cand.js"
    rc=$?
    if [ "$rc" -eq 5 ]; then continue; fi # several modules, no main one: cannot match, not ours
    if [ "$rc" -ne 0 ]; then
      echo "INDETERMINATE: a Worker on the account could not be read or parsed (rc $rc, HTTP $STATUS)" >&2
      exit 3
    fi
    hs="$(history_state "$(sha < "$WORK/cand.js")")"
    if [ "$hs" = unknown ]; then
      echo "INDETERMINATE: the git history of $REL cannot be read (shallow clone?)" >&2
      exit 3
    fi
    if [ "$hs" = match ]; then
      matches=$((matches + 1))
      NAME="$id"
    fi
  done
  if [ "$matches" != 1 ]; then
    echo "INDETERMINATE: expected exactly one Worker whose content is a committed version of $REL, found $matches among $total" >&2
    exit 3
  fi
fi
case "$NAME" in
  "" | null | *[!0-9A-Za-z_-]*) echo "INDETERMINATE: the Worker name could not be resolved" >&2; exit 3 ;;
esac
SP="/accounts/$CF_ACCOUNT_ID/workers/scripts/$NAME"

# ── 3 read the deployed content ─────────────────────────────────────
read_content "$SP" "$PREV_RAW" "$PREV_JS"
rc=$?
echo "read deployed content: HTTP $STATUS"
if [ "$rc" -eq 3 ]; then
  echo "INDETERMINATE: the Worker does not exist or cannot be read (nothing is created or changed)" >&2
  exit 3
fi
if [ "$rc" -ne 0 ]; then
  echo "INDETERMINATE: the read reply could not be parsed; nothing uploaded" >&2
  exit 3
fi
PREV_HASH="$(sha < "$PREV_JS")"
REPO_HASH="$(sha < "$FILE")"
echo "deployed sha256: $PREV_HASH"
echo "repo file sha256: $REPO_HASH"

# Only the extracted main module, and only when it is a committed version, is copied into the save
# folder (the workflow publishes it as an artifact in a public repo); the raw reply never is.
STATE="$(history_state "$PREV_HASH")"
if [ "$STATE" = match ]; then
  cp "$PREV_JS" "$SAVE_FILE"
else
  echo "the deployed content is not a committed version ($STATE): not kept in the save folder"
fi

if [ "$MODE" = verify ]; then
  if [ "$PREV_HASH" = "$REPO_HASH" ]; then
    echo "PASS: the deployed Worker equals the repo file"
    exit 0
  fi
  echo "FAIL: the deployed Worker differs from the repo file ($STATE against committed versions)"
  exit 1
fi

# ── 4 skip when equal ───────────────────────────────────────────────
if [ "$PREV_HASH" = "$REPO_HASH" ]; then
  echo "SKIP: the deployed Worker already equals the repo file; nothing uploaded"
  exit 0
fi

# ── 5 guard ─────────────────────────────────────────────────────────
if [ "$STATE" != match ]; then
  echo "INDETERMINATE: the deployed content is not a committed version of $REL ($STATE); nothing uploaded" >&2
  exit 3
fi

# Book and trades: the collector string the rows carry is read from the file being uploaded
# (one home).
COLLECTOR=""
if [ "$WORKER" != ctx ]; then
  COLLECTOR="$(sed -n 's/^[[:space:]]*collector:[[:space:]]*"\(cf-[0-9A-Za-z._-]*\)".*/\1/p' "$FILE" | head -n 1)"
  case "$COLLECTOR" in
    "" | *[!0-9A-Za-z._-]*) echo "INDETERMINATE: no collector string (collector: \"cf-N\") found in $REL; nothing uploaded" >&2; exit 3 ;;
  esac
fi

# Trades: the database is looked up by name BEFORE the upload, so a failed lookup changes nothing.
if [ "$WORKER" = trades ]; then
  LIB="$(dirname "$EXTRACT")/cf_hl_trades_lib.sh"
  [ -f "$LIB" ] || { echo "INDETERMINATE: cf_hl_trades_lib.sh is missing; nothing uploaded" >&2; exit 3; }
  # shellcheck source=cf_hl_trades_lib.sh
  . "$LIB"
  DB_NAME="$(toml_value "$REPO/cloudflare/$DIR/wrangler.toml" database_name)"
  case "$DB_NAME" in
    "" | *[!0-9A-Za-z_-]*) echo "INDETERMINATE: no database_name in wrangler.toml; nothing uploaded" >&2; exit 3 ;;
  esac
  d1_lookup "$DB_NAME" || { echo "INDETERMINATE: the D1 database $DB_NAME could not be looked up; nothing uploaded" >&2; exit 3; }
fi

DEPLOY_EPOCH="$(date -u +%s)"
DEPLOY_ISO="$(utc_fmt "$DEPLOY_EPOCH" '%Y-%m-%dT%H:%M:%S.000Z')"
DEPLOY_SLOT="$(utc_fmt "$DEPLOY_EPOCH" '%Y-%m-%d/%H%M')"

put_content() {
  api PUT "$SP/content" "$WORK/put.out" \
    -F 'metadata={"main_module":"worker.js"};type=application/json' \
    -F "worker.js=@$1;type=application/javascript+module;filename=worker.js"
}

RB_HASH=""
# readback: sets RB_HASH; returns 0, or 3 when the content could not be read.
readback() {
  local rrc
  read_content "$SP" "$WORK/rb.raw" "$WORK/rb.js"
  rrc=$?
  if [ "$rrc" -ne 0 ]; then
    echo "read-back: HTTP $STATUS (rc $rrc)"
    return 3
  fi
  RB_HASH="$(sha < "$WORK/rb.js")"
  return 0
}

restore() {
  echo "DESTRUCTIVE: restoring the previous content ($1); previous sha256 $PREV_HASH, current sha256 ${RB_HASH:-unknown}"
  put_content "$SAVE_FILE"
  echo "restore upload: HTTP $STATUS"
  if readback && [ "$RB_HASH" = "$PREV_HASH" ]; then
    echo "restore: the read-back equals the saved content"
  else
    echo "restore: the read-back does NOT equal the saved content (sha256 ${RB_HASH:-unreadable}); check the Worker by hand"
  fi
}

# ── 6 upload, 7 read back ───────────────────────────────────────────
put_content "$FILE"
echo "upload: HTTP $STATUS"
if ! readback; then
  echo "INDETERMINATE: the upload was sent but the content could not be read back" >&2
  exit 3
fi
echo "read-back sha256: $RB_HASH"
if [ "$RB_HASH" = "$PREV_HASH" ]; then
  echo "FAIL: the upload had no effect (the deployed content is unchanged)"
  exit 1
fi
if [ "$RB_HASH" != "$REPO_HASH" ]; then
  restore "the read-back differs from the repo file"
  echo "FAIL: the read-back differs from the repo file"
  exit 1
fi
echo "read-back equals the repo file"

# ── 8 liveness ──────────────────────────────────────────────────────
# live_check: 0 a slot newer than the deploy exists, 1 none, 3 the query failed.
live_check() {
  local body n days day names s
  if [ "$WORKER" = trades ]; then
    trades_live_count "$DEPLOY_ISO" "$COLLECTOR" || return 3
    [ "$LIVE_N" -gt 0 ] && return 0
    return 1
  fi
  if [ "$WORKER" = book ]; then
    body="$(jq -n --arg t "$DEPLOY_ISO" --arg c "$COLLECTOR" '{sql: "SELECT COUNT(*) AS n FROM runs WHERE run_time > ? AND body LIKE ?", params: [$t, ("{\"format\":\"hl-l2book-v1\",\"collector\":\"" + $c + "\"%")]}')"
    api POST "/accounts/$CF_ACCOUNT_ID/d1/database/$CF_D1_DATABASE_ID/query" "$WORK/live.json" \
      -H 'content-type: application/json' --data-binary "$body"
    [ "$STATUS" = 200 ] || return 3
    jq -e '.success == true' "$WORK/live.json" >/dev/null 2>&1 || return 3
    n="$(jq -r '.result[0].results[0].n' "$WORK/live.json" 2>/dev/null)"
    case "$n" in "" | null | *[!0-9]*) return 3 ;; esac
    [ "$n" -gt 0 ] && return 0
    return 1
  fi
  days="$(utc_fmt "$DEPLOY_EPOCH" '%Y-%m-%d')"$'\n'"$(date -u +%Y-%m-%d)"
  for day in $(printf '%s\n' "$days" | sort -u); do
    api GET "/accounts/$CF_ACCOUNT_ID/storage/kv/namespaces/$CF_KV_NAMESPACE_ID/keys?prefix=ctx/$day/&limit=1000" "$WORK/live.json"
    [ "$STATUS" = 200 ] || return 3
    names="$(jq -r '.result[].name' "$WORK/live.json" 2>/dev/null)" || return 3
    for s in $names; do
      case "$s" in
        ctx/[0-9][0-9][0-9][0-9]-[0-9][0-9]-[0-9][0-9]/[0-9][0-9][0-9][0-9])
          [[ "${s#ctx/}" > "$DEPLOY_SLOT" ]] && return 0 ;;
      esac
    done
  done
  return 1
}

deadline=$(( $(date +%s) + LIVENESS_TIMEOUT_S ))
found=0
last=3
while :; do
  live_check
  rc=$?
  last=$rc
  if [ "$rc" -eq 0 ]; then found=1; break; fi
  [ "$(date +%s)" -lt "$deadline" ] || break
  sleep "$LIVENESS_INTERVAL_S"
done
# The deadline poll failed: retry it up to 3 more times; any answer (slot or none) is final.
retries=0
while [ "$found" -eq 0 ] && [ "$last" -eq 3 ] && [ "$retries" -lt 3 ]; do
  retries=$((retries + 1))
  sleep "$LIVENESS_INTERVAL_S"
  live_check
  rc=$?
  last=$rc
  if [ "$rc" -eq 0 ]; then found=1; fi
done
if [ "$found" -eq 1 ]; then
  echo "PASS: a run slot newer than the deploy exists"
  exit 0
fi
if [ "$last" -eq 1 ]; then # only the final poll, made at or after the deadline, answers "none"
  RB_HASH="$REPO_HASH"
  restore "no run slot newer than the deploy within ${LIVENESS_TIMEOUT_S}s"
  echo "FAIL: no new run after the upload; the previous content was restored"
  exit 1
fi
echo "INDETERMINATE: the liveness query failed at the deadline and at all $retries retries (HTTP $STATUS at the last one)" >&2
exit 3
