#!/usr/bin/env bash
# Create-if-absent of the stablecoin trade collector through the Cloudflare REST API (#1167).
#
# WHY: trades cannot be fetched again later, and the owner's only step is "merge". The
# push-to-main job of .github/workflows/cloudflare-workers.yml runs this before the deploy.
# cf_worker_deploy.sh never creates anything; this script never overwrites anything.
#
# Creates, only if absent, by exact name (all names and the cron come from
# cloudflare/hl-trades-collector/wrangler.toml):
#   1 the D1 database, then the table of schema.sql;
#   2 the Worker (worker.js with the D1 binding DB), workers.dev route off;
#   3 the Worker's cron trigger.
# What exists and matches is left alone. What exists and DIFFERS (table columns, D1 binding,
# cron expression, a Worker whose database is gone) is exit 3 and nothing is written; all of
# these are read before the first write.
#
# PROOF that it runs: a stored row with a trades message and no server error (an open socket
# alone proves nothing), of a cron slot after this script started (an older row proves only
# that an earlier Worker ran). When this run creates the Worker, it polls for one for up to
# LIVENESS_TIMEOUT_S (1800: a new cron trigger takes up to 15 minutes to start, then up to 5 to
# the next slot and 1 to the first flush). A Worker that already existed is NOT waited for
# here, so that a corrected worker.js can still be deployed over a broken one: the workflow
# runs the deploy next and then --prove, which only reads and polls the same way. So a failed
# first run cannot turn green later without proof.
#
# NOT CONFIRMED by Cloudflare's docs (read 2026-12-13): whether PUT
# /accounts/{id}/workers/scripts/{name} ("Upload Worker Module") creates a script that does
# not exist. The script checks: if the upload is refused, or the Worker is not listed
# afterwards, it exits 3 and names the one dashboard step.
#
# Usage: cf_worker_create.sh [--prove]
# Env (never printed): CF_ACCOUNT_ID, CF_API_TOKEN (D1 edit and Workers Scripts edit).
#   Optional: CF_API_BASE, CF_DEPLOY_REPO (tests only), LIVENESS_TIMEOUT_S, LIVENESS_INTERVAL_S.
# Exit status: 0 PASS | 1 FAIL (no row proves that the Worker collects) | 2 usage |
#   3 INDETERMINATE (not configured, unreadable, or something existing differs).

set -uo pipefail

# Rows of a slot at or before this do not prove the Worker that runs now.
START_ISO="$(date -u +%Y-%m-%dT%H:%M:%S.000Z)"

PROVE_ONLY=0
if [ $# -eq 1 ] && [ "$1" = --prove ]; then PROVE_ONLY=1
elif [ $# -ne 0 ]; then echo "usage: cf_worker_create.sh [--prove]" >&2; exit 2; fi
HERE="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
# shellcheck source=cf_hl_trades_lib.sh
. "$HERE/cf_hl_trades_lib.sh"

LIVENESS_TIMEOUT_S="${LIVENESS_TIMEOUT_S:-1800}"
LIVENESS_INTERVAL_S="${LIVENESS_INTERVAL_S:-15}"
case "$LIVENESS_TIMEOUT_S$LIVENESS_INTERVAL_S" in *[!0-9]*) echo "usage: the liveness times must be whole seconds" >&2; exit 2 ;; esac

cf_hl_trades_init

REPO="${CF_DEPLOY_REPO:-$(cd "$HERE/.." && pwd)}"
DIR="$REPO/cloudflare/hl-trades-collector"
FILE="$DIR/worker.js"
SCHEMA="$DIR/schema.sql"
TOML="$DIR/wrangler.toml"
for f in "$FILE" "$SCHEMA" "$TOML"; do
  [ -f "$f" ] || { echo "INDETERMINATE: a file of cloudflare/hl-trades-collector is missing" >&2; exit 3; }
done

NAME="$(toml_value "$TOML" name)"
DB_NAME="$(toml_value "$TOML" database_name)"
BINDING="$(toml_value "$TOML" binding)"
COMPAT="$(toml_value "$TOML" compatibility_date)"
CRON="$(toml_cron "$TOML")"
COLLECTOR="$(trades_collector "$FILE")"
for v in "$NAME" "$DB_NAME" "$BINDING"; do
  case "$v" in "" | *[!0-9A-Za-z_-]*) echo "INDETERMINATE: a name in wrangler.toml is missing or unusable" >&2; exit 3 ;; esac
done
case "$COMPAT" in [0-9][0-9][0-9][0-9]-[0-9][0-9]-[0-9][0-9]) ;; *) echo "INDETERMINATE: no compatibility_date in wrangler.toml" >&2; exit 3 ;; esac
[ -n "$CRON" ] || { echo "INDETERMINATE: wrangler.toml does not hold exactly one cron expression" >&2; exit 3; }
[ -n "$COLLECTOR" ] || { echo "INDETERMINATE: no collector string (collector: \"cf-N\") found in worker.js" >&2; exit 3; }

SCRIPTS="/accounts/$CF_ACCOUNT_ID/workers/scripts"
SP="$SCRIPTS/$NAME"
# The columns of schema.sql as name:type:primary-key-position (a test keeps them in step).
WANT_COLUMNS="run_time:TEXT:1 chunk:INTEGER:2 body:TEXT:0"

# worker_listed: 0 the Worker is on the account, 1 it is not, 3 the list is unreadable.
worker_listed() {
  api GET "$SCRIPTS" "$WORK/scripts.json"
  api_ok "$WORK/scripts.json" || return 3
  jq -e '(.result | type) == "array"' "$WORK/scripts.json" >/dev/null 2>&1 || return 3
  jq -e --arg n "$NAME" 'any(.result[]; .id == $n)' "$WORK/scripts.json" >/dev/null 2>&1 && return 0
  return 1
}

# read_crons: sets CRONS to the Worker's cron expressions, one per line. 0 or 3.
read_crons() {
  api GET "$SP/schedules" "$WORK/sched.json"
  api_ok "$WORK/sched.json" || return 3
  jq -e '(.result.schedules | type) == "array"' "$WORK/sched.json" >/dev/null 2>&1 || return 3
  CRONS="$(jq -r '.result.schedules[].cron' "$WORK/sched.json")"
}

# table_columns: sets COLUMNS to the chunks table's columns, empty if the table is absent.
table_columns() {
  d1_query "$WORK/cols.json" "PRAGMA table_info(chunks)" || return 3
  jq -e '(.result[0].results | type) == "array"' "$WORK/cols.json" >/dev/null 2>&1 || return 3
  COLUMNS="$(jq -r '[.result[0].results[] | "\(.name):\(.type):\(.pk)"] | join(" ")' "$WORK/cols.json")"
}

# ── proof that it runs ──────────────────────────────────────────────
# prove: exits 0 as soon as a row proves collection, 1 or 3 after LIVENESS_TIMEOUT_S.
prove() {
  local deadline last
  echo "waiting up to ${LIVENESS_TIMEOUT_S}s for a new row with trade messages (slot after $START_ISO)"
  deadline=$(( $(date +%s) + LIVENESS_TIMEOUT_S ))
  last=3
  while :; do
    if trades_live_count "$START_ISO" "$COLLECTOR"; then
      last=0
      if [ "$LIVE_N" -gt 0 ]; then
        echo "PASS: a new row with trade messages was stored"
        exit 0
      fi
    else
      last=3
    fi
    [ "$(date +%s)" -lt "$deadline" ] || break
    sleep "$LIVENESS_INTERVAL_S"
  done
  if [ "$last" -eq 3 ]; then
    echo "INDETERMINATE: the liveness query failed at the deadline (HTTP $STATUS)" >&2
    exit 3
  fi
  if d1_query "$WORK/any.json" "SELECT COUNT(*) AS n FROM chunks"; then
    echo "rows stored, with or without a connection: $(jq -r '.result[0].results[0].n' "$WORK/any.json")"
  fi
  echo "FAIL: no row with trade messages from a new slot within ${LIVENESS_TIMEOUT_S}s (rows without them mean the Worker runs but the websocket is refused, silent or rejects the subscriptions; no rows mean the cron has not run it)"
  exit 1
}

if [ "$PROVE_ONLY" -eq 1 ]; then
  d1_lookup "$DB_NAME" || { echo "INDETERMINATE: the D1 database $DB_NAME could not be looked up" >&2; exit 3; }
  prove
fi

# ── read everything first ───────────────────────────────────────────
worker_listed
WORKER_STATE=$?
[ "$WORKER_STATE" -ne 3 ] || { echo "INDETERMINATE: listing the Workers failed (HTTP $STATUS); nothing created" >&2; exit 3; }
d1_lookup "$DB_NAME"
DB_STATE=$?
[ "$DB_STATE" -ne 3 ] || { echo "INDETERMINATE: the D1 database could not be looked up; nothing created" >&2; exit 3; }

COLUMNS=""
if [ "$DB_STATE" -eq 0 ]; then
  table_columns || { echo "INDETERMINATE: the existing D1 database could not be read (HTTP $STATUS); nothing changed" >&2; exit 3; }
  if [ -n "$COLUMNS" ] && [ "$COLUMNS" != "$WANT_COLUMNS" ]; then
    echo "INDETERMINATE: the existing table chunks has other columns than schema.sql; nothing changed" >&2
    exit 3
  fi
fi

CRONS=""
if [ "$WORKER_STATE" -eq 0 ]; then
  if [ "$DB_STATE" -ne 0 ]; then
    echo "INDETERMINATE: the Worker exists but its D1 database does not; nothing created (the binding would be wrong)" >&2
    exit 3
  fi
  api GET "$SP/settings" "$WORK/settings.json"
  api_ok "$WORK/settings.json" || { echo "INDETERMINATE: the Worker's settings cannot be read (HTTP $STATUS)" >&2; exit 3; }
  if ! jq -e --arg b "$BINDING" --arg id "$D1_ID" \
    'any(.result.bindings[]?; .type == "d1" and .name == $b and ((.id // .database_id) == $id))' \
    "$WORK/settings.json" >/dev/null 2>&1; then
    echo "INDETERMINATE: the existing Worker has no D1 binding $BINDING to the database $DB_NAME; nothing changed" >&2
    exit 3
  fi
  read_crons || { echo "INDETERMINATE: the Worker's cron triggers cannot be read (HTTP $STATUS)" >&2; exit 3; }
  if [ -n "$CRONS" ] && [ "$CRONS" != "$CRON" ]; then
    echo "INDETERMINATE: the existing Worker has another cron trigger than wrangler.toml; nothing changed" >&2
    exit 3
  fi
fi

# ── 1 database and table ────────────────────────────────────────────
if [ "$DB_STATE" -eq 1 ]; then
  api POST "/accounts/$CF_ACCOUNT_ID/d1/database" "$WORK/d1new.json" \
    -H 'content-type: application/json' --data-binary "$(jq -n --arg n "$DB_NAME" '{name: $n}')"
  api_ok "$WORK/d1new.json" || { echo "INDETERMINATE: creating the D1 database failed (HTTP $STATUS)" >&2; exit 3; }
  d1_lookup "$DB_NAME" || { echo "INDETERMINATE: the new D1 database is not found by name" >&2; exit 3; }
  echo "D1 database $DB_NAME: created"
else
  echo "D1 database $DB_NAME: exists"
fi
if [ -z "$COLUMNS" ]; then
  d1_query "$WORK/schema.json" "$(cat "$SCHEMA")" || { echo "INDETERMINATE: applying schema.sql failed (HTTP $STATUS)" >&2; exit 3; }
  table_columns || { echo "INDETERMINATE: the table cannot be read back (HTTP $STATUS)" >&2; exit 3; }
  [ "$COLUMNS" = "$WANT_COLUMNS" ] || { echo "INDETERMINATE: the table read back does not have the columns of schema.sql" >&2; exit 3; }
  echo "table chunks: created"
else
  echo "table chunks: exists and matches"
fi

# ── 2 the Worker ────────────────────────────────────────────────────
if [ "$WORKER_STATE" -eq 1 ]; then
  jq -n --arg d "$COMPAT" --arg b "$BINDING" --arg id "$D1_ID" \
    '{main_module: "worker.js", compatibility_date: $d, bindings: [{type: "d1", name: $b, id: $id}]}' > "$WORK/metadata.json"
  api PUT "$SP" "$WORK/put.json" \
    -F "metadata=<$WORK/metadata.json;type=application/json" \
    -F "worker.js=@$FILE;type=application/javascript+module;filename=worker.js"
  UPLOAD_OK=0
  api_ok "$WORK/put.json" && UPLOAD_OK=1
  UPLOAD_STATUS="$STATUS"
  worker_listed
  listed=$?
  if [ "$UPLOAD_OK" -ne 1 ] || [ "$listed" -ne 0 ]; then
    echo "INDETERMINATE: the Worker was not created (upload HTTP $UPLOAD_STATUS; listed afterwards: rc $listed)." >&2
    echo "One manual step: Cloudflare dashboard, Workers and Pages, Create, Worker named $NAME; in its code editor delete the sample code, paste the whole of cloudflare/hl-trades-collector/worker.js from main (the deploy refuses any other content) and deploy; add the D1 binding $BINDING to database $DB_NAME; then re-run this workflow in deploy mode." >&2
    exit 3
  fi
  echo "Worker: created"
  # Cron only: no public route. The Worker has no request handler, so a failure here is
  # harmless and reported, not fatal.
  api POST "$SP/subdomain" "$WORK/sub.json" -H 'content-type: application/json' \
    --data-binary '{"enabled":false,"previews_enabled":false}'
  if api_ok "$WORK/sub.json"; then
    echo "workers.dev route: disabled"
  else
    echo "WARNING: the workers.dev route could not be disabled (HTTP $STATUS)" >&2
  fi
else
  echo "Worker: exists, binding matches"
fi

# ── 3 the cron trigger ──────────────────────────────────────────────
if [ "$CRONS" != "$CRON" ]; then
  api PUT "$SP/schedules" "$WORK/put-sched.json" -H 'content-type: application/json' \
    --data-binary "$(jq -n --arg c "$CRON" '[{cron: $c}]')"
  api_ok "$WORK/put-sched.json" || { echo "INDETERMINATE: setting the cron trigger failed (HTTP $STATUS)" >&2; exit 3; }
  read_crons || { echo "INDETERMINATE: the cron trigger cannot be read back (HTTP $STATUS)" >&2; exit 3; }
  [ "$CRONS" = "$CRON" ] || { echo "INDETERMINATE: the cron trigger read back differs from wrangler.toml" >&2; exit 3; }
  echo "cron trigger: set"
else
  echo "cron trigger: exists and matches"
fi

# ── proof, only for a Worker this run created ───────────────────────
if [ "$WORKER_STATE" -eq 1 ]; then prove; fi
echo "the Worker existed already: not waited for here (deploy, then --prove)"
exit 0
