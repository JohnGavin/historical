// Prints the row worker.js stores for one short run against a fake websocket that sends one
// snapshot and one live push. Used by tests/testthat/test-hl-trades-coverage.R, so the R
// parser is tested against what the Worker really writes.
// Run: node tests/hl_trades_collector/make_row.mjs
import { readFileSync, writeFileSync, mkdtempSync } from "node:fs";
import { tmpdir } from "node:os";
import { join, dirname } from "node:path";
import { fileURLToPath, pathToFileURL } from "node:url";

const root = join(dirname(fileURLToPath(import.meta.url)), "..", "..");
const copy = join(mkdtempSync(join(tmpdir(), "hl-trades-row-")), "worker.mjs");
writeFileSync(copy, readFileSync(join(root, "cloudflare", "hl-trades-collector", "worker.js")));
const worker = (await import(pathToFileURL(copy).href)).default;

const trade = (tid) =>
  JSON.stringify({ channel: "trades", data: [{ coin: "@166", side: "B", px: "1.0001", sz: "2.5", time: 1797185700000 + tid, hash: "0x" + "cd".repeat(32), tid, users: ["0x" + "00".repeat(20), "0x" + "11".repeat(20)] }] });

globalThis.fetch = async () => {
  const listeners = {};
  setTimeout(() => {
    for (const tid of [1, 2]) listeners.message({ data: trade(tid) });
  }, 1);
  return { status: 101, webSocket: { accept() {}, send() {}, close() {}, addEventListener: (type, fn) => { listeners[type] = fn; } } };
};
let body = null;
const DB = { prepare: () => ({ bind: (...args) => ({ run: async () => { body = args[2]; return { meta: { changes: 1 } }; } }) }) };
await worker.scheduled({ scheduledTime: Date.parse("2026-12-13T12:05:00.000Z") }, { HOLD_MS: 20, DB }, {});
process.stdout.write(body);
