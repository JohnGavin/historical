-- D1 schema for the order-book collector (cloudflare/hl-book-collector/worker.js).
-- Apply once, to the remote database (OWNER_STEPS.md step 3: paste this file into the D1
-- Console in the Cloudflare dashboard). Command-line alternative, inside `nix shell nixpkgs#wrangler`:
--   wrangler d1 execute hl-books --remote --file=cloudflare/hl-book-collector/schema.sql

-- One row per cron run. TEXT, not BLOB: the drain reads rows through the REST API, which
-- returns a BLOB as an array of integers (about 4 times the size). Replies are JSON text.
-- WITHOUT ROWID: a write or delete touches one row, with no separate index row.
CREATE TABLE IF NOT EXISTS runs (
  run_time TEXT PRIMARY KEY, -- the cron's scheduled time, ISO 8601 UTC, e.g. 2026-12-01T12:05:00.000Z
  body TEXT NOT NULL         -- header line, newline, reply bodies (format hl-l2book-v1)
) WITHOUT ROWID;

-- The last good copy of trade_set.json, used when the Hugging Face read fails.
CREATE TABLE IF NOT EXISTS trade_set (
  id INTEGER PRIMARY KEY CHECK (id = 1),
  body TEXT NOT NULL
);
