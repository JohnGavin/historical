/* D1 schema for the order-book collector (cloudflare/hl-book-collector/worker.js). Apply once, to the remote database (OWNER_STEPS.md step 3: paste this whole file into the D1 Console in the Cloudflare dashboard). This file uses block comments only: the console joins pasted lines into one line, so a line comment would swallow the SQL after it. Command-line alternative: see OWNER_STEPS.md, section "Optional: command line via Nix". */

/* runs: one row per cron run. run_time is the cron's scheduled time, ISO 8601 UTC, e.g. 2026-12-01T12:05:00.000Z. body is the header line, a newline, then the reply bodies (format hl-l2book-v1). TEXT, not BLOB: the drain reads rows through the REST API, which returns a BLOB as an array of integers (about 4 times the size). WITHOUT ROWID: a write or delete touches one row, with no separate index row. */
CREATE TABLE IF NOT EXISTS runs (
  run_time TEXT PRIMARY KEY,
  body TEXT NOT NULL
) WITHOUT ROWID;

/* trade_set: the last good copy of trade_set.json, used when the Hugging Face read fails. */
CREATE TABLE IF NOT EXISTS trade_set (
  id INTEGER PRIMARY KEY CHECK (id = 1),
  body TEXT NOT NULL
);
