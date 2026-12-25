// Tests of scripts/check_hl_drain_staleness.sh (#1186) against a fake Hugging Face commit API
// on localhost. No network, no token. Every fixture states its expected exit code.
import { test } from "node:test";
import assert from "node:assert/strict";
import { createServer } from "node:http";
import { execFile } from "node:child_process";
import { readFileSync } from "node:fs";
import { fileURLToPath } from "node:url";

const path = (rel) => fileURLToPath(new URL(`../../${rel}`, import.meta.url));
const SCRIPT = path("scripts/check_hl_drain_staleness.sh");
const NOW = Date.parse("2026-12-20T12:00:00Z") / 1000;
const BOOKS = "data: hyperliquid order books, drain ";
const TRADES = "data: hyperliquid stablecoin trades, drain ";

const commit = (title, hoursAgo) => ({
  id: "x",
  title: `${title}2026 (Refs)`,
  date: new Date((NOW - hoursAgo * 3600) * 1000).toISOString(),
});
const other = (hoursAgo) => commit("data: crypto daily bars ", hoursAgo);

// `replies` are served in order, the last one repeating: [status, body].
async function run(replies, { args = [], url } = {}) {
  let hits = 0;
  const server = createServer((req, res) => {
    const [status, body] = replies[Math.min(hits, replies.length - 1)];
    hits += 1;
    res.writeHead(status, { "content-type": "application/json" });
    res.end(typeof body === "string" ? body : JSON.stringify(body));
  });
  await new Promise((ok) => server.listen(0, "127.0.0.1", ok));
  const env = {
    ...process.env,
    HL_STALE_URL: url ?? `http://127.0.0.1:${server.address().port}/commits`,
    HL_STALE_NOW: String(NOW),
    HL_STALE_RETRY_WAIT_S: "0",
    no_proxy: "127.0.0.1,localhost",
  };
  const out = await new Promise((done) => {
    execFile("bash", [SCRIPT, ...args], { env }, (err, stdout, stderr) => {
      done({ code: err ? err.code : 0, text: stdout + stderr });
    });
  });
  server.close();
  return { ...out, hits };
}

test("both kinds fresh: exit 0", async () => {
  const r = await run([[200, [other(0), commit(BOOKS, 1), commit(TRADES, 36), other(50)]]]);
  assert.equal(r.code, 0, r.text);
  assert.match(r.text, /PASS order books/);
  assert.match(r.text, /PASS stablecoin trades/);
});

test("both kinds older than 36 h: exit 1", async () => {
  const r = await run([[200, [other(0), commit(BOOKS, 37), commit(TRADES, 90)]]]);
  assert.equal(r.code, 1, r.text);
  assert.match(r.text, /FAIL order books/);
  assert.match(r.text, /FAIL stablecoin trades/);
});

test("one kind stale, the other fresh: exit 1", async () => {
  const r = await run([[200, [commit(BOOKS, 2), commit(TRADES, 37)]]]);
  assert.equal(r.code, 1, r.text);
  assert.match(r.text, /PASS order books/);
  assert.match(r.text, /FAIL stablecoin trades/);
});

test("the newest commit of a kind decides, whatever the order of the list", async () => {
  const r = await run([[200, [commit(BOOKS, 99), commit(BOOKS, 3), commit(TRADES, 3)]]]);
  assert.equal(r.code, 0, r.text);
});

test("a kind is absent and the page reaches back past 36 h: exit 1", async () => {
  const r = await run([[200, [commit(BOOKS, 2), other(37)]]]);
  assert.equal(r.code, 1, r.text);
  assert.match(r.text, /FAIL stablecoin trades/);
});

test("a kind is absent and the page does not reach back 36 h: exit 3", async () => {
  const r = await run([[200, [commit(BOOKS, 2), other(35)]]]);
  assert.equal(r.code, 3, r.text);
  assert.match(r.text, /INDETERMINATE stablecoin trades/);
});

test("a stale kind outranks an undecided one: exit 1", async () => {
  const r = await run([[200, [commit(BOOKS, 40)]]]);
  assert.equal(r.code, 1, r.text);
});

test("unreadable lists are exit 3, never a pass", async () => {
  const fresh = [commit(BOOKS, 1), commit(TRADES, 1)];
  for (const reply of [
    [404, fresh],
    [200, "<html>not JSON"],
    [200, []],
    [200, { error: "nope" }],
    [200, [{ title: BOOKS, date: "yesterday" }, ...fresh]],
    [200, [{ date: fresh[0].date }]],
  ]) {
    const r = await run([reply]);
    assert.equal(r.code, 3, `${JSON.stringify(reply)}\n${r.text}`);
    assert.equal(r.hits, 1);
  }
  const down = await run([[200, fresh]], { url: "http://127.0.0.1:1/commits" });
  assert.equal(down.code, 3, down.text);
});

test("429 and 5xx are retried once, then exit 3", async () => {
  const fresh = [commit(BOOKS, 1), commit(TRADES, 1)];
  for (const status of [429, 503]) {
    const ok = await run([[status, ""], [200, fresh]]);
    assert.equal(ok.code, 0, ok.text);
    assert.equal(ok.hits, 2);
    const bad = await run([[status, ""]]);
    assert.equal(bad.code, 3, bad.text);
    assert.equal(bad.hits, 2);
  }
});

test("an argument is a usage error: exit 2", async () => {
  const r = await run([[200, []]], { args: ["--x"] });
  assert.equal(r.code, 2, r.text);
});

test("the two commit-title prefixes are the ones hl-book-drain.yml writes", () => {
  const script = readFileSync(SCRIPT, "utf8");
  const drain = readFileSync(path(".github/workflows/hl-book-drain.yml"), "utf8");
  const prefixes = [...script.matchAll(/^\s*judge "[^"]+" "([^"]+)"$/gm)].map((m) => m[1]);
  assert.deepEqual(prefixes, [BOOKS, TRADES]);
  for (const p of prefixes) assert.ok(drain.includes(`hf_upload_commit.sh`) && drain.includes(`"${p}$(date`), p);
});
