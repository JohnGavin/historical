# shellcheck shell=bash
# Shared by the scripts that handle the stablecoin trade collector (#1167):
# cf_worker_create.sh, cf_worker_deploy.sh (--worker trades) and cf_hl_trades_health.sh.
# Sourced, never run. Needs curl and jq. Nothing here prints a token, an account id, a
# database id or a host: only HTTP status codes and messages.
#
# Caller's variables: CF_ACCOUNT_ID, WORK (a scratch folder), BASE (the API base) and the
# function `api METHOD PATH OUTFILE [curl args...]` which sets STATUS. cf_hl_trades_init
# provides BASE, WORK and `api` for a script that has none of its own.

# The D1 database size the daily health check fails above (the free limit is 500 MB).
TRADES_MAX_DB_BYTES=300000000
# The oldest the newest chunk may be before the daily health check fails.
TRADES_MAX_AGE_S=3600
# The daily health check's slot share over the last 24 h. A slot is good when its run stored a
# trades message AND a final row saying it was connected TRADES_MIN_HELD_S or longer in total
# and dropped no message, and that first connected within TRADES_MAX_START_S of its run_time (a
# late re-delivery of a slot that never ran on time does not count). A run belongs to the slot
# floor(run_time / 300) * 300: Cloudflare fires the cron 48 s past the grid. A slot is due
# once now >= slot + 300 + TRADES_RUN_END_S. TRADES_RUN_END_S is derived from HOLD_MS of worker.js
# (its one home): the hold in seconds plus 30 s to flush (870 + 30); a test keeps them equal.
# TRADES_SLOT_ALLOWANCE is the stated allowance on
# top of (100 - TRADES_MIN_SLOT_PCT)% for a just-redeployed Worker; a new one is covered by
# TRADES_START_GRACE_S after the database was created. A test keeps TRADES_MIN_HELD_S,
# TRADES_MAX_START_S, TRADES_MIN_SLOT_PCT, TRADES_START_GRACE_S and TRADES_RUN_END_S equal to
# the constants of check_hl_trades_coverage.R.
TRADES_MIN_HELD_S=300
TRADES_MAX_START_S=60
TRADES_MIN_SLOT_PCT=99
TRADES_START_GRACE_S=1800
TRADES_SLOT_ALLOWANCE=2
TRADES_RUN_END_S=900
TRADES_WINDOW_S=86400
TRADES_FORMAT="hl-trades-v1"

# cf_hl_trades_init: preflight, scratch folder, auth header file and api(). Exits 2 or 3.
cf_hl_trades_init() {
  BASE="${CF_API_BASE:-https://api.cloudflare.com/client/v4}"
  case "$BASE" in
    "https://api.cloudflare.com/client/v4" | http://127.0.0.1:* | http://localhost:*) ;;
    *) echo "usage: CF_API_BASE is not the Cloudflare API base or a local test address: refused" >&2; exit 2 ;;
  esac
  local missing=""
  [ -n "${CF_ACCOUNT_ID:-}" ] || missing="$missing CF_ACCOUNT_ID"
  [ -n "${CF_API_TOKEN:-}" ] || missing="$missing CF_API_TOKEN"
  if [ -n "$missing" ]; then
    echo "INDETERMINATE: not configured; missing:$missing" >&2
    exit 3
  fi
  case "$CF_ACCOUNT_ID" in
    *[!0-9A-Za-z_-]*) echo "INDETERMINATE: an id has characters outside [0-9A-Za-z_-]" >&2; exit 3 ;;
  esac
  command -v jq >/dev/null 2>&1 || { echo "INDETERMINATE: jq is not installed" >&2; exit 3; }
  WORK="$(mktemp -d)"
  trap 'rm -rf "$WORK"' EXIT
  HDR="$WORK/auth.hdr"
  umask 077
  # The token goes into a header file (mode 600), never into an argument list.
  printf 'Authorization: Bearer %s\n' "$CF_API_TOKEN" > "$HDR"
  STATUS=""
  api() {
    local method="$1" path="$2" out="$3"
    shift 3
    STATUS="$(curl -s --max-time 60 -o "$out" -w '%{http_code}' -X "$method" -H "@$HDR" "$@" "$BASE$path" 2>/dev/null)"
    [ -n "$STATUS" ] || STATUS=000
  }
}

# api_ok OUTFILE: the last api call answered 200 with success true.
api_ok() {
  [ "$STATUS" = 200 ] && jq -e '.success == true' "$1" >/dev/null 2>&1
}

# toml_value FILE KEY: the quoted value of the one `KEY = "..."` line; empty if none.
toml_value() {
  sed -n "s/^$2 *= *\"\([^\"]*\)\".*/\1/p" "$1" 2>/dev/null | head -n 1
}

# toml_cron FILE: the one cron expression of `crons = ["..."]`; empty if not exactly one.
toml_cron() {
  sed -n 's/^crons *= *\[ *"\([^"]*\)" *\].*/\1/p' "$1" 2>/dev/null | head -n 1
}

# d1_lookup NAME: sets D1_ID to the database of exactly that name.
# Returns 0 found, 1 no such database, 3 could not be decided.
d1_lookup() {
  D1_ID=""
  api GET "/accounts/$CF_ACCOUNT_ID/d1/database?name=$1&per_page=100" "$WORK/d1list.json"
  api_ok "$WORK/d1list.json" || { echo "listing the D1 databases failed (HTTP $STATUS)" >&2; return 3; }
  jq -e '(.result | type) == "array" and (.result | length) < 100' "$WORK/d1list.json" >/dev/null 2>&1 \
    || { echo "the D1 database list is unreadable or too long to decide from" >&2; return 3; }
  local n
  n="$(jq -r --arg n "$1" '[.result[] | select(.name == $n)] | length' "$WORK/d1list.json" 2>/dev/null)"
  case "$n" in
    0) return 1 ;;
    1) ;;
    *) echo "the D1 database name is not unique, or the list is unreadable" >&2; return 3 ;;
  esac
  D1_ID="$(jq -r --arg n "$1" '.result[] | select(.name == $n) | .uuid' "$WORK/d1list.json")"
  case "$D1_ID" in
    "" | null | *[!0-9A-Za-z_-]*) echo "the D1 database id is unreadable" >&2; D1_ID=""; return 3 ;;
  esac
  return 0
}

# d1_query OUTFILE SQL [param...]: POST one query to database D1_ID. Returns 0 or 3.
d1_query() {
  local out="$1" sql="$2" body
  shift 2
  if [ "$#" -gt 0 ]; then
    body="$(jq -n --arg sql "$sql" '{sql: $sql, params: $ARGS.positional}' --args "$@")"
  else
    body="$(jq -n --arg sql "$sql" '{sql: $sql}')"
  fi
  api POST "/accounts/$CF_ACCOUNT_ID/d1/database/$D1_ID/query" "$out" \
    -H 'content-type: application/json' --data-binary "$body"
  api_ok "$out" || return 3
  jq -e '.result[0].success == true' "$out" >/dev/null 2>&1 || return 3
  return 0
}

# trades_prefix COLLECTOR: how a row of that collector holding a trades message starts
# (worker.js writes format, collector, connected, has_trades, has_errors, final in this
# order). A string comparison, not LIKE: D1 limits a LIKE pattern to 50 bytes and this prefix
# is longer.
trades_prefix() {
  printf '{"format":"%s","collector":"%s","connected":true,"has_trades":true,' "$TRADES_FORMAT" "$1"
}

# trades_live_count SINCE COLLECTOR: sets LIVE_N to the number of chunks newer than SINCE
# that prove the Worker collects: a trades message and no server error. An open socket alone
# proves nothing. Returns 0, or 3 when the query failed.
trades_live_count() {
  local prefix
  prefix="$(trades_prefix "$2")\"has_errors\":false,"
  LIVE_N=""
  d1_query "$WORK/live.json" \
    "SELECT COUNT(*) AS n FROM chunks WHERE run_time > ? AND substr(body, 1, length(?)) = ?" \
    "$1" "$prefix" "$prefix" || return 3
  LIVE_N="$(jq -r '.result[0].results[0].n' "$WORK/live.json" 2>/dev/null)"
  case "$LIVE_N" in "" | null | *[!0-9]*) return 3 ;; esac
  return 0
}

# trades_collector FILE: the collector string of worker.js (`collector: "cf-1t"`, one home).
trades_collector() {
  sed -n 's/^[[:space:]]*collector:[[:space:]]*"\(cf-[0-9A-Za-z._-]*\)".*/\1/p' "$1" | head -n 1
}
