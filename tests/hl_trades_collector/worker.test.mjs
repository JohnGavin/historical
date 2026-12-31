// Tests for cloudflare/hl-trades-collector/worker.js. No network: `fetch`, the websocket and
// the D1 binding are stubs; the timings are shortened through the Worker's env overrides.
// Messages follow the shape Hyperliquid sends (seen 2026-12-13), with made-up hashes and
// addresses.
// Run: node --test tests/hl_trades_collector/worker.test.mjs
import test from "node:test";
import assert from "node:assert/strict";
import { readFileSync, writeFileSync, mkdtempSync } from "node:fs";
import { createHash } from "node:crypto";
import { tmpdir } from "node:os";
import { join, dirname } from "node:path";
import { fileURLToPath, pathToFileURL } from "node:url";

const root = join(dirname(fileURLToPath(import.meta.url)), "..", "..");
const dir = join(root, "cloudflare", "hl-trades-collector");
const source = readFileSync(join(dir, "worker.js"), "utf8");
const copy = join(mkdtempSync(join(tmpdir(), "hl-trades-worker-")), "worker.mjs");
writeFileSync(copy, source);
const worker = (await import(pathToFileURL(copy).href)).default;

const WS_URL = "https://api.hyperliquid.xyz/ws";
const SLOT = "2026-12-13T12:05:00.000Z";
const event = { scheduledTime: Date.parse(SLOT), cron: "*/5 * * * *" };
const LIMIT = 50; // the free plan's subrequests per invocation
const FAST = { FINAL_RETRY_DELAYS_MS: [2, 4, 6], HOLD_MS: 150, FLUSH_MS: 1000, PING_MS: 20, IDLE_MS: 1000, STABLE_MS: 50, CONNECT_TIMEOUT_MS: 40, RECONNECT_DELAYS_MS: [0, 5, 10] };

const trade = (coin, tid, sz = "10.5") =>
  JSON.stringify({ channel: "trades", data: [{ coin, side: "A", px: "0.9995", sz, time: 1797185700000 + tid, hash: "0x" + "ab".repeat(32), tid, users: ["0x" + "00".repeat(20), "0x" + "11".repeat(20)] }] });
const ACK = JSON.stringify({ channel: "subscriptionResponse", data: { method: "subscribe" } });
const PONG = JSON.stringify({ channel: "pong" });

class FakeSocket {
  constructor() {
    this.listeners = {};
    this.sent = [];
    this.accepted = false;
    this.closed = null;
  }
  accept() { this.accepted = true; }
  addEventListener(type, fn) { (this.listeners[type] ??= []).push(fn); }
  send(text) { this.sent.push(JSON.parse(text)); }
  close(code, reason) { this.closed = { code, reason }; }
  emit(type, payload) { for (const fn of this.listeners[type] ?? []) fn(payload); }
}

// `script(socket, n)` drives connection n once the Worker has accepted and subscribed.
// `refuse(n)`: "error" (fetch throws), "status" (no websocket), "hang" (never answers).
// `rows` may be shared between harnesses: the fake table enforces its primary key, as D1 does.
function harness({ script = () => {}, refuse = () => null, writeFails = () => false, rows = [], writeMs = 0 } = {}) {
  const s = { subrequests: 0, connects: 0, sockets: [], rows, attempts: 0, connectAt: [], writeAt: [] };
  globalThis.fetch = async (url, init) => {
    assert.equal(url, WS_URL);
    assert.equal(init.headers.Upgrade, "websocket");
    s.subrequests += 1;
    s.connectAt.push(Date.now());
    const n = s.connects++;
    const how = refuse(n);
    if (how === "error") throw new Error("connection reset");
    if (how === "status") return { status: 429 };
    if (how === "hang") return new Promise(() => {});
    const socket = new FakeSocket();
    s.sockets.push(socket);
    setTimeout(() => script(socket, n), 1);
    return { status: 101, webSocket: socket };
  };
  const env = {
    ...FAST,
    DB: {
      prepare(sql) {
        return {
          bind(...args) {
            return {
              run: async () => {
                s.subrequests += 1;
                s.attempts += 1;
                s.writeAt.push(Date.now());
                const attempt = s.attempts;
                if (writeMs > 0) await new Promise((r) => setTimeout(r, writeMs));
                if (writeFails(attempt)) throw new Error("D1 unavailable");
                assert.match(sql, /^INSERT OR IGNORE INTO chunks \(run_time, chunk, body\)/);
                if (s.rows.some((r) => r.run_time === args[0] && r.chunk === args[1])) return { success: true, meta: { changes: 0 } };
                s.rows.push({ run_time: args[0], chunk: args[1], body: args[2] });
                return { success: true, meta: { changes: 1 } };
              },
            };
          },
        };
      },
    },
  };
  return { s, env };
}

function unframe(body) {
  const buf = Buffer.from(body, "utf8");
  const nl = buf.indexOf(0x0a);
  const header = JSON.parse(buf.subarray(0, nl).toString("utf8"));
  let at = nl + 1;
  const texts = header.messages.map((m) => {
    const text = buf.subarray(at, at + m.bytes).toString("utf8");
    at += m.bytes;
    return text;
  });
  assert.equal(at, buf.length, "the body lengths add up exactly");
  return { header, texts };
}
const allTexts = (s) => s.rows.flatMap((r) => unframe(r.body).texts);

test("one connection: subscribes the ten pairs, stores raw data messages only, closes itself", async () => {
  const msgs = [trade("@166", 1), trade("@150", 2), JSON.stringify({ channel: "error", data: "bad subscription é" })];
  const { s, env } = harness({ script: (ws) => { for (const m of [ACK, msgs[0], PONG, msgs[1], msgs[2]]) ws.emit("message", { data: m }); } });
  await worker.scheduled(event, env, {});
  const socket = s.sockets[0];
  assert.equal(socket.accepted, true);
  const subs = socket.sent.filter((m) => m.method === "subscribe");
  assert.equal(subs.length, 10);
  assert.equal(new Set(subs.map((m) => m.subscription.coin)).size, 10);
  assert.ok(subs.every((m) => m.subscription.type === "trades"));
  assert.ok(socket.sent.some((m) => m.method === "ping"), "pinged");
  assert.equal(socket.closed.code, 1000);
  assert.equal(s.rows.length, 1);
  const { header, texts } = unframe(s.rows[0].body);
  assert.deepEqual(texts, msgs, "byte for byte, pong and ack skipped, an unknown channel kept");
  assert.equal(s.rows[0].run_time, SLOT);
  assert.equal(header.format, "hl-trades-v1");
  assert.equal(header.slot, SLOT);
  assert.equal(header.coins.length, 10);
  assert.equal(header.final, true);
  assert.equal(header.connected, true);
  assert.equal(header.close_code, 1000);
  assert.ok(Date.parse(header.closed_at) - Date.parse(header.connected_at) >= 100, "held for the window");
  assert.equal(header.message_count, 3);
  assert.deepEqual([header.pongs, header.acks, header.dropped, header.write_errors], [1, 1, 0, 0]);
  assert.deepEqual(header.messages.map((m) => [m.conn, m.seq]), [[0, 0], [0, 1], [0, 2]]);
  assert.ok(s.rows[0].body.startsWith('{"format":"hl-trades-v1","collector":"cf-1t","connected":true,"has_trades":true,"has_errors":true,"final":true,'), "the prefix the scripts look for");
});

test("periodic flush: several chunks, new chunk numbers, every message exactly once", async () => {
  const sent = [];
  const { s, env } = harness({
    script: (ws) => {
      let i = 0;
      const t = setInterval(() => { const m = trade("@166", ++i); sent.push(m); ws.emit("message", { data: m }); if (i === 8) clearInterval(t); }, 12);
    },
  });
  await worker.scheduled(event, { ...env, FLUSH_MS: 30 }, {});
  assert.ok(s.rows.length >= 3, `chunks: ${s.rows.length}`);
  assert.deepEqual(s.rows.map((r) => r.chunk), s.rows.map((_, i) => i));
  assert.deepEqual(allTexts(s), sent);
  const headers = s.rows.map((r) => unframe(r.body).header);
  assert.deepEqual(headers.map((h) => h.final), headers.map((_, i) => i === headers.length - 1));
  assert.equal(headers[0].closed_at, null, "a mid-run chunk has no close");
});

test("the server closes: reconnect at once, both connections recorded", async () => {
  const { s, env } = harness({
    script: (ws, n) => {
      ws.emit("message", { data: trade("@166", n + 1) });
      if (n === 0) setTimeout(() => ws.emit("close", { code: 1006 }), 60);
    },
  });
  await worker.scheduled(event, env, {});
  assert.equal(s.connects, 2);
  const { header } = unframe(s.rows.at(-1).body);
  assert.deepEqual(header.connections.map((c) => [c.n, c.close_code, c.closed_by]), [[0, 1006, "server"], [1, 1000, "collector"]]);
  assert.deepEqual(header.messages.map((m) => [m.conn, m.seq]), [[0, 0], [1, 0]]);
  assert.equal(header.connected_at, header.connections[0].opened_at);
});

test("the end of the window is never followed by a reconnect, even when the timer fires early", async () => {
  const real = globalThis.setTimeout;
  const { s, env } = harness();
  // the hold timer fires 5 ms early, as a runtime timer may relative to Date.now()
  globalThis.setTimeout = (fn, ms, ...a) => real(fn, ms > 100 ? ms - 5 : ms, ...a);
  try {
    await worker.scheduled(event, env, {});
  } finally {
    globalThis.setTimeout = real;
  }
  assert.equal(s.connects, 1);
});

test("a silent socket is dropped and reconnected", async () => {
  const { s, env } = harness({ script: (ws, n) => { if (n > 0) ws.emit("message", { data: PONG }); } });
  await worker.scheduled(event, { ...env, IDLE_MS: 30, PING_MS: 15 }, {});
  assert.ok(s.connects >= 2);
  const { header } = unframe(s.rows.at(-1).body);
  assert.equal(header.connections[0].closed_by, "idle");
});

test("a run that cannot connect still writes a row saying so", async () => {
  for (const how of ["error", "status", "hang"]) {
    const { s, env } = harness({ refuse: () => how });
    await worker.scheduled(event, env, {});
    assert.equal(s.rows.length, 1, how);
    const { header } = unframe(s.rows[0].body);
    assert.equal(header.connected, false);
    assert.equal(header.connected_at, null);
    assert.equal(header.closed_at, null);
    assert.ok(header.connections.length > 1 && header.connections.every((c) => c.opened_at === null && c.error));
    assert.ok(s.connects <= 20, `${how}: ${s.connects} attempts`);
    assert.ok(!s.rows[0].body.startsWith('{"format":"hl-trades-v1","collector":"cf-1t","connected":true,'));
  }
});

test("worst case stays inside the budget: 20 connects and 19 writes", async () => {
  const { s, env } = harness({ script: (ws, n) => { ws.emit("message", { data: trade("@166", n + 1) }); ws.emit("close", { code: 1006 }); } });
  await worker.scheduled(event, { ...env, HOLD_MS: 400, STABLE_MS: 10000, RECONNECT_DELAYS_MS: [0, 2], FLUSH_MS: 1, FLUSH_BYTES: 1 }, {});
  assert.equal(s.connects, 20, "MAX_CONNECTS reached");
  assert.ok(s.attempts <= 19, `writes: ${s.attempts}`);
  assert.equal(s.subrequests, s.connects + s.attempts);
  assert.ok(s.subrequests <= 39 && s.subrequests <= LIMIT, `subrequests: ${s.subrequests}`);
  assert.equal(allTexts(s).length, 20, "nothing lost when the periodic writes run out");
  assert.equal(unframe(s.rows.at(-1).body).header.subrequests, s.subrequests);
});

test("a failed write is carried into the next chunk under a new number", async () => {
  const { s, env } = harness({
    script: (ws) => {
      ws.emit("message", { data: trade("@166", 1) });
      setTimeout(() => ws.emit("message", { data: trade("@166", 2) }), 60);
    },
    writeFails: (n) => n === 1,
  });
  await worker.scheduled(event, { ...env, FLUSH_MS: 30 }, {});
  assert.deepEqual(allTexts(s), [trade("@166", 1), trade("@166", 2)]);
  assert.equal(s.rows[0].chunk, 1, "chunk 0 failed and is not reused");
  assert.equal(unframe(s.rows.at(-1).body).header.write_errors, 1);
});

test("the last chunk failing once is retried; failing twice is a failed invocation", async () => {
  const one = harness({ script: (ws) => ws.emit("message", { data: trade("@166", 1) }), writeFails: (n) => n === 1 });
  await worker.scheduled(event, one.env, {});
  assert.equal(one.s.rows.length, 1);
  assert.deepEqual(allTexts(one.s), [trade("@166", 1)]);
  const two = harness({ script: (ws) => ws.emit("message", { data: trade("@166", 1) }), writeFails: () => true });
  await assert.rejects(worker.scheduled(event, two.env, {}), /could not be written: 1 message\(s\) lost/);
});

test("messages over the row limit are dropped and counted, never silently", async () => {
  const { s, env } = harness({ script: (ws) => { for (let i = 1; i <= 5; i += 1) ws.emit("message", { data: trade("@166", i) }); } });
  await worker.scheduled(event, { ...env, MAX_PENDING_BYTES: 800 }, {});
  const { header, texts } = unframe(s.rows[0].body);
  assert.ok(texts.length > 0 && texts.length < 5);
  assert.equal(header.dropped, 5 - texts.length);
});

test("pending bytes past FLUSH_BYTES are written before the next tick", async () => {
  const { s, env } = harness({ script: (ws) => { ws.emit("message", { data: trade("@166", 1) }); } });
  await worker.scheduled(event, { ...env, FLUSH_BYTES: 10 }, {});
  assert.equal(s.rows.length, 2);
  assert.equal(unframe(s.rows[0].body).header.final, false);
});

test("the real timings: hold 870 s, flush 60 s, ping 30 s", () => {
  for (const [name, value] of [["HOLD_MS", 870000], ["FLUSH_MS", 60000], ["PING_MS", 30000], ["MAX_CONNECTS", 20], ["MAX_WRITES", 19]]) {
    assert.match(source, new RegExp(`^const ${name} = ${value};`, "m"));
  }
});

// The constants as the shipped file states them (their one home), read as text.
const constant = (name) => Number(source.match(new RegExp(`^const ${name} = (\\d+);`, "m"))[1]);

test("the write budget covers every periodic flush of a full hold, and the whole run stays under 50 subrequests", () => {
  const ticks = Math.floor(constant("HOLD_MS") / constant("FLUSH_MS")); // 14 flushes in 870 s
  const periodic = constant("MAX_WRITES") - constant("FINAL_WRITES");
  assert.ok(periodic >= ticks, `periodic writes ${periodic} < ${ticks} flush ticks of a full hold`);
  assert.ok(constant("FINAL_WRITES") >= 5, "the final reserve (last chunk, its 3 retries, one split) is kept");
  assert.ok(constant("MAX_CONNECTS") + constant("MAX_WRITES") <= LIMIT, "connects plus writes inside the free plan's 50");
});

test("a full-length run (scaled 1:1000) writes every periodic chunk and the final one", async () => {
  // 870 ms hold, 60 ms flush, a message every 15 ms: 14 flush ticks, the same ratio as the real run
  const { s, env } = harness({
    script: (ws) => {
      let i = 0;
      const t = setInterval(() => ws.emit("message", { data: trade("@166", ++i) }), 15);
      setTimeout(() => clearInterval(t), 900);
    },
  });
  await worker.scheduled(event, { ...env, HOLD_MS: 870, FLUSH_MS: 60, PING_MS: 30, IDLE_MS: 1000 }, {});
  const headers = s.rows.map((r) => unframe(r.body).header);
  const periodic = headers.filter((h) => !h.final).length;
  assert.ok(periodic >= 13, `periodic chunks written: ${periodic} (14 ticks; one tick of timer slack allowed)`);
  assert.equal(headers.at(-1).final, true);
  assert.ok(s.subrequests <= LIMIT, `subrequests: ${s.subrequests}`);
});

// The coverage model (#1167): cron starts every `cadence` seconds, each held `hold` seconds.
// Dropping k consecutive starts (lost, late or dead invocations), what is the longest stretch with no
// connection open? Steady state: a start at every multiple of `cadence`; the window is the middle one.
function longestHole(cadence, hold, k, position) {
  const starts = [];
  for (let i = -20; i <= 20; i += 1) starts.push(i * cadence);
  const dropped = new Set();
  for (let j = 0; j < k; j += 1) dropped.add((position + j) * cadence);
  const ivs = starts.filter((t) => !dropped.has(t)).map((t) => [t, t + hold]).sort((a, b) => a[0] - b[0]);
  let longest = 0;
  let reach = ivs[0][1];
  for (const [from, to] of ivs.slice(1)) {
    if (from > reach) longest = Math.max(longest, from - reach);
    reach = Math.max(reach, to);
  }
  return longest;
}
const worstHole = (cadence, hold, k) => Math.max(...[-3, -2, -1, 0, 1, 2, 3].map((p) => longestHole(cadence, hold, k, p)));
const wranglerCron = readFileSync(join(dir, "wrangler.toml"), "utf8").match(/^crons = \["([^"]+)"\]/m)[1];

test("coverage model, shipped cadence and hold: 1 lost start leaves no hole, 2 leave 30 s, 3 leave 330 s", () => {
  assert.equal(wranglerCron, "*/5 * * * *", "PR A keeps the 5-minute cron");
  const cadence = 300;
  const hold = constant("HOLD_MS") / 1000;
  assert.equal(worstHole(cadence, hold, 0), 0, "no loss, no hole");
  assert.equal(worstHole(cadence, hold, 1), 0, "k = 1: no hole");
  assert.equal(worstHole(cadence, hold, 2), (2 + 1) * cadence - hold, "k = 2: a 30 s hole (the check can go red)");
  assert.equal(worstHole(cadence, hold, 2), 30);
  assert.equal(worstHole(cadence, hold, 3), 330);
});

test("coverage model: the old 330 s hold leaves a 270 s hole after ONE lost start (the 2026-12-29 gap)", () => {
  assert.equal(worstHole(300, 330, 1), 270);
});

test("coverage model: 3 connections are open for 270 s of every 300 s, 2 for 30 s", () => {
  const hold = constant("HOLD_MS") / 1000;
  const counts = [];
  for (let t = 0; t < 300; t += 1) {
    let open = 0;
    for (let i = -10; i <= 0; i += 1) if (i * 300 <= t && t < i * 300 + hold) open += 1;
    counts.push(open);
  }
  assert.equal(counts.filter((n) => n === 3).length, 270);
  assert.equal(counts.filter((n) => n === 2).length, 30);
  assert.equal(Math.max(...counts), 3, "at most 3 of Hyperliquid's 10 connections per IP");
});

test("the 870 s hold sits inside the 15-minute wall limit of a cron invocation, with the final writes", () => {
  const wall = 15 * 60;
  const hold = constant("HOLD_MS") / 1000;
  const retries = [1000, 5000, 15000].reduce((a, b) => a + b, 0) / 1000;
  assert.ok(hold + retries + 9 <= wall, `hold ${hold} s + final retries ${retries} s must leave margin under ${wall} s`);
});

test("the README and docs/DATA_SOURCES.md state the hold the Worker has, not an old one", () => {
  const hold = constant("HOLD_MS") / 1000;
  const readme = readFileSync(join(dir, "README.md"), "utf8");
  const sources = readFileSync(join(root, "docs", "DATA_SOURCES.md"), "utf8");
  for (const [name, text] of [["README.md", readme], ["docs/DATA_SOURCES.md", sources]]) {
    assert.ok(text.includes(`${hold} s`), `${name} must say the hold is ${hold} s`);
    assert.ok(!/330 s/.test(text.split("\n").filter((l) => /websocket|hold/i.test(l)).join("\n")), `${name} still mentions a 330 s hold`);
  }
});

test("a connection that never sends a trades message is not evidence of collection", async () => {
  const empty = JSON.stringify({ channel: "trades", data: [] });
  for (const msgs of [[], [ACK, PONG], [ACK, empty], [JSON.stringify({ channel: "newTrades", data: [{}] })]]) {
    const { s, env } = harness({ script: (ws) => { for (const m of msgs) ws.emit("message", { data: m }); } });
    await worker.scheduled(event, env, {});
    const { header } = unframe(s.rows[0].body);
    assert.equal(header.connected, true);
    assert.equal(header.has_trades, false);
    assert.equal(header.trade_messages, 0);
  }
  const { s, env } = harness({ script: (ws) => ws.emit("message", { data: trade("@166", 1) }) });
  await worker.scheduled(event, env, {});
  assert.ok(s.rows[0].body.startsWith('{"format":"hl-trades-v1","collector":"cf-1t","connected":true,"has_trades":true,"has_errors":false,"final":true,'));
});

test("instant refusals are retried with backoff until the run's end", async () => {
  const { s, env } = harness({ refuse: () => "error" });
  const started = Date.now();
  await worker.scheduled(event, { ...env, HOLD_MS: 660, RECONNECT_DELAYS_MS: [0, 2, 10, 30, 60] }, {});
  const last = s.connectAt.at(-1) - started;
  assert.ok(last >= 500, `last attempt at ${last} ms of 660`);
  assert.ok(s.connects <= 20, `${s.connects} attempts`);
});

test("the last write is retried with pauses", async () => {
  const { s, env } = harness({ script: (ws) => ws.emit("message", { data: trade("@166", 1) }), writeFails: (n) => n <= 3 });
  await worker.scheduled(event, { ...env, FINAL_RETRY_DELAYS_MS: [20, 30, 40] }, {});
  assert.deepEqual(allTexts(s), [trade("@166", 1)]);
  const gaps = s.writeAt.slice(1).map((t, i) => t - s.writeAt[i]);
  assert.ok(gaps.length === 3 && gaps[0] >= 18 && gaps[1] >= 28 && gaps[2] >= 38, `gaps: ${gaps}`);
});

test("a second invocation of the same slot is kept, not discarded", async () => {
  const rows = [];
  for (const tid of [1, 2]) {
    const { env } = harness({ rows, script: (ws) => ws.emit("message", { data: trade("@166", tid) }) });
    await worker.scheduled(event, env, {});
  }
  assert.deepEqual(rows.flatMap((r) => unframe(r.body).texts), [trade("@166", 1), trade("@166", 2)]);
  const headers = rows.map((r) => unframe(r.body).header);
  assert.equal(new Set(headers.map((h) => h.invocation)).size, 2, "the two runs are told apart");
  assert.deepEqual(headers.map((h) => h.chunk), rows.map((r) => r.chunk));
});

test("a failed chunk joined with newer messages is split under the row limit", async () => {
  const sent = [1, 2, 3, 4, 5, 6].map((i) => trade("@166", i));
  const { s, env } = harness({
    writeMs: 20,
    writeFails: (n) => n === 1,
    script: (ws) => {
      for (const m of sent.slice(0, 3)) ws.emit("message", { data: m });
      setTimeout(() => { for (const m of sent.slice(3)) ws.emit("message", { data: m }); }, 5);
    },
  });
  const limit = 1500;
  await worker.scheduled(event, { ...env, FLUSH_BYTES: 1000, MAX_PENDING_BYTES: limit }, {});
  assert.deepEqual(allTexts(s), sent, "every message once, in order");
  for (const r of s.rows) {
    const { header } = unframe(r.body);
    assert.ok(header.messages.reduce((n, m) => n + m.bytes + 80, 0) <= limit, `a row of ${header.messages.length} messages`);
  }
  assert.deepEqual(s.rows.map((r) => unframe(r.body).header.final), s.rows.map((_, i) => i === s.rows.length - 1));
});

test("the header carries the seconds connected, summed over the run's connections", async () => {
  const { s, env } = harness({
    script: (ws, n) => {
      ws.emit("message", { data: trade("@166", n + 1) });
      if (n === 0) setTimeout(() => ws.emit("close", { code: 1006 }), 1150);
    },
  });
  await worker.scheduled(event, { ...env, HOLD_MS: 2400, IDLE_MS: 5000, PING_MS: 500 }, {});
  const { header } = unframe(s.rows.at(-1).body);
  assert.equal(header.connections.length, 2);
  assert.equal(header.connected_s, 2, "about 1.15 s and 1.25 s: neither alone reaches 2 s");
  const refused = harness({ refuse: () => "error" });
  await worker.scheduled(event, refused.env, {});
  assert.equal(unframe(refused.s.rows.at(-1).body).header.connected_s, 0);
});

test("the README records the sha256 of worker.js", () => {
  const readme = readFileSync(join(dir, "README.md"), "utf8");
  const hash = createHash("sha256").update(source).digest("hex");
  assert.ok(readme.includes(hash), `README.md must record ${hash}`);
});
