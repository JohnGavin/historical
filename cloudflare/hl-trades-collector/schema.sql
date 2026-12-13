/* D1 schema of the stablecoin trade collector (cloudflare/hl-trades-collector/worker.js). Applied by scripts/cf_worker_create.sh when the table is absent. Block comments only: the D1 Console joins pasted lines into one line, so a line comment would swallow the SQL after it. */

/* chunks: one row per chunk of a cron run. run_time is the cron's scheduled time, ISO 8601 UTC, e.g. 2026-12-13T12:05:00.000Z; chunk counts the writes of that run from 0. body is the header line, a newline, then the raw websocket messages (format hl-trades-v1). WITHOUT ROWID: a write or delete touches one row, with no separate index row. */
CREATE TABLE IF NOT EXISTS chunks (
  run_time TEXT NOT NULL,
  chunk INTEGER NOT NULL,
  body TEXT NOT NULL,
  PRIMARY KEY (run_time, chunk)
) WITHOUT ROWID;
