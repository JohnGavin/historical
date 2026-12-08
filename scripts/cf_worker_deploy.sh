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
# Usage: cf_worker_deploy.sh --worker book|ctx --mode verify|deploy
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
#     matches, or an unreadable script, is exit 3). The name is never printed.
#   3 read the deployed content (GET .../workers/scripts/<name>); not 200 is exit 3. The API
#     answers multipart/form-data (one part per module), not raw text: the main module (the part
#     named worker.js, else the only part) is extracted byte for byte, and EVERY hash, the guard,
#     the skip-when-equal, the read-back and the restore use the extracted bytes. A reply that
#     cannot be parsed is exit 3. Saved in the save folder (kept 7 days by the workflow):
#     previous_<worker>.js (extracted, what a restore uploads) and previous_<worker>.raw (reply).
#   verify mode: compare sha256 with the repo file: equal 0, differ 1 (a dashboard edit, or a
#     deploy that did not happen), unreadable 3. Writes nothing.
#   deploy mode:
#   4 skip when equal: the deployed hash equals the repo file, nothing is uploaded.
#   5 guard: the deployed content must hash-equal SOME committed version of the repo file
#     (git history; a shallow clone cannot answer). Matches none (a dashboard edit, another
#     Worker's code) is exit 3 and NOTHING is uploaded.
#   6 upload the repo file (multipart: metadata {"main_module":"worker.js"} + the file).
#   7 read back and compare sha256 with the repo file. Differs: restore the saved content, read
#     back again, exit 1 (a `DESTRUCTIVE:` line is logged with hashes only).
#   8 liveness: poll up to LIVENESS_TIMEOUT_S for a run slot newer than the deploy (book: a D1
#     row of collector cf-2; ctx: a KV key ctx/<day>/<HHMM>). A hit is latched, so the drain
#     deleting the row afterwards cannot turn a pass into a fail. None: restore, exit 1. Only
#     failed queries: exit 3. This also catches a lost cron trigger.
#
# Output: only HTTP status codes and sha256 hashes (no account id, Worker name, host or token).
# Exit status: 0 PASS (or skipped as equal) | 1 FAIL | 2 usage | 3 INDETERMINATE.

set -uo pipefail

usage() { echo "usage: cf_worker_deploy.sh --worker book|ctx --mode verify|deploy" >&2; }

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
  if [ "$WORKER" = book ]; then
    [ -n "${CF_D1_DATABASE_ID:-}" ] || missing="$missing CF_D1_DATABASE_ID"
  else
    [ -n "${CF_KV_NAMESPACE_ID:-}" ] || missing="$missing CF_KV_NAMESPACE_ID"
  fi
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
SAVE_RAW="$SAVE_DIR/previous_$WORKER.raw"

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
# (the reply is multipart/form-data). Returns 0, 3 (HTTP status not 200; STATUS has it) or 4
# (the reply cannot be parsed).
read_content() {
  api GET "$1" "$2"
  [ "$STATUS" = 200 ] || return 3
  python3 -I "$EXTRACT" "$2" "$WORK/resp.hdr" "$3" 2>/dev/null || return 4
  return 0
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
if [ "$WORKER" = book ]; then
  NAME="$(sed -n 's/^name *= *"\([A-Za-z0-9_-]*\)".*/\1/p' "$REPO/cloudflare/hl-book-collector/wrangler.toml" 2>/dev/null | head -n 1)"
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
read_content "$SP" "$SAVE_RAW" "$SAVE_FILE"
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
PREV_HASH="$(sha < "$SAVE_FILE")"
REPO_HASH="$(sha < "$FILE")"
echo "deployed sha256: $PREV_HASH"
echo "repo file sha256: $REPO_HASH"

if [ "$MODE" = verify ]; then
  if [ "$PREV_HASH" = "$REPO_HASH" ]; then
    echo "PASS: the deployed Worker equals the repo file"
    exit 0
  fi
  echo "FAIL: the deployed Worker differs from the repo file ($(history_state "$PREV_HASH") against committed versions)"
  exit 1
fi

# ── 4 skip when equal ───────────────────────────────────────────────
if [ "$PREV_HASH" = "$REPO_HASH" ]; then
  echo "SKIP: the deployed Worker already equals the repo file; nothing uploaded"
  exit 0
fi

# ── 5 guard ─────────────────────────────────────────────────────────
STATE="$(history_state "$PREV_HASH")"
if [ "$STATE" != match ]; then
  echo "INDETERMINATE: the deployed content is not a committed version of $REL ($STATE); nothing uploaded" >&2
  exit 3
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
  if [ "$WORKER" = book ]; then
    body="$(jq -n --arg t "$DEPLOY_ISO" '{sql: "SELECT COUNT(*) AS n FROM runs WHERE run_time > ? AND body LIKE ?", params: [$t, "{\"format\":\"hl-l2book-v1\",\"collector\":\"cf-2\"%"]}')"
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
answered=0
found=0
while :; do
  live_check
  rc=$?
  if [ "$rc" -eq 0 ]; then found=1; break; fi
  if [ "$rc" -eq 1 ]; then answered=1; fi
  [ "$(date +%s)" -lt "$deadline" ] || break
  sleep "$LIVENESS_INTERVAL_S"
done
if [ "$found" -eq 1 ]; then
  echo "PASS: a run slot newer than the deploy exists"
  exit 0
fi
if [ "$answered" -eq 1 ]; then
  RB_HASH="$REPO_HASH"
  restore "no run slot newer than the deploy within ${LIVENESS_TIMEOUT_S}s"
  echo "FAIL: no new run after the upload; the previous content was restored"
  exit 1
fi
echo "INDETERMINATE: the liveness queries failed for the whole window (HTTP $STATUS at the last one)" >&2
exit 3
