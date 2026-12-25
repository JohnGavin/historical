// Tests for cloudflare/hl-ctx-collector/worker.js. No network: `fetch` and the KV
// binding are stubs fed with recorded Hyperliquid replies (tests/testthat/fixtures/
// hl_ctx_collector/). Run: node --test tests/hl_ctx_collector/worker.test.mjs
import test, { mock } from "node:test";
import assert from "node:assert/strict";
import { readFileSync, writeFileSync, mkdtempSync } from "node:fs";
import { tmpdir } from "node:os";
import { join, dirname } from "node:path";
import { fileURLToPath, pathToFileURL } from "node:url";

const here = dirname(fileURLToPath(import.meta.url));
const root = join(here, "..", "..");
const fx = (name) => readFileSync(join(root, "tests", "testthat", "fixtures", "hl_ctx_collector", name));

// Import the Worker as a module whatever the package's module type is.
const copy = join(mkdtempSync(join(tmpdir(), "hl-worker-")), "worker.mjs");
writeFileSync(copy, readFileSync(join(root, "cloudflare", "hl-ctx-collector", "worker.js")));
const worker = (await import(pathToFileURL(copy).href)).default;

const PERP_DEXS = fx("perpdexs.json"); // [null, xyz, flx]
const XYZ = fx("metaandassetctxs_xyz.json");
const FLX = fx("metaandassetctxs_flx.json");
// The core exchange: not a recorded reply. It carries bytes a re-serialising Worker
// would change (extra whitespace, a multi-byte character) to show bodies pass through.
const MAIN = Buffer.concat([XYZ, Buffer.from("\n  é中 \n")]);

const SCHEDULED = Date.parse("2026-11-22T12:05:00Z");
const event = { scheduledTime: SCHEDULED, cron: "*/5 * * * *" };

// The Worker's retry deadline is measured from the slot (scheduledTime + 260 s), so every test
// pins the clock near SCHEDULED: `Date.now()` is SCHEDULED + `clock.offset` + the real time that
// has passed since the pin. A test moves time on by raising `clock.offset`. Without the pin the
// real clock (weeks later than SCHEDULED) would put every run past its deadline.
const realNow = Date.now;
const clock = { offset: 0, t0: realNow() };
function pinClock(offset = 0) {
  clock.offset = offset;
  clock.t0 = realNow();
  Date.now = () => SCHEDULED + clock.offset + (realNow() - clock.t0);
}

// A fetch stub. `routes(body)` returns {status, body}, {hang: true} (a request that never
// answers until its abort signal fires) or throws. Records every call, the start time of each,
// every abort signal and the peak number of simultaneous requests.
function stubFetch(routes) {
  pinClock(0);
  const calls = [];
  let live = 0;
  const state = { calls, peak: 0, starts: [], signals: [] };
  globalThis.fetch = async (url, init) => {
    assert.equal(url, "https://api.hyperliquid.xyz/info");
    assert.equal(init.method, "POST");
    const body = JSON.parse(init.body);
    calls.push(body);
    state.starts.push(realNow());
    state.signals.push(init.signal);
    live += 1;
    state.peak = Math.max(state.peak, live);
    try {
      await new Promise((r) => setTimeout(r, 2));
      const r = routes(body);
      if (r.hang) {
        if (!init.signal) throw new Error("a hung request needs an abort signal");
        await new Promise((_, reject) => init.signal.addEventListener("abort", () => reject(init.signal.reason)));
      }
      return { status: r.status, arrayBuffer: async () => new Uint8Array(r.body).buffer.slice(0) };
    } finally {
      live -= 1;
    }
  };
  return state;
}

// A KV stub. `puts` holds only the slot documents (keys under ctx/); `ops` counts every KV
// call (each is a subrequest); `store` holds the other keys (the stored exchange list).
// `seed` pre-loads the stored list; the waits are 0 so tests do not sleep (HL_RETRY_WAIT_MS
// before the perpDexs retry, HL_STAGGER_MS between exchange requests, HL_RETRY_SCHEDULE_MS the
// waits before retry passes 2, 3, 4 and 5).
function stubKv(seed) {
  const puts = [];
  const store = new Map();
  const state = { puts, store, ops: 0 };
  if (seed !== undefined) store.set("meta/perpdexs", seed);
  state.env = {
    HL_RETRY_WAIT_MS: 0,
    HL_STAGGER_MS: 0,
    HL_RETRY_SCHEDULE_MS: "0,0,0,0",
    HL_CTX: {
      put: async (key, value, opts) => {
        state.ops += 1;
        if (key.startsWith("ctx/")) puts.push({ key, value, opts });
        else store.set(key, value);
      },
      get: async (key) => {
        state.ops += 1;
        return store.has(key) ? store.get(key) : null;
      },
    },
  };
  return state;
}

// Read a stored value back: header, then bodies by their declared lengths.
function unframe(value) {
  const buf = Buffer.from(value);
  const nl = buf.indexOf(0x0a);
  const header = JSON.parse(buf.subarray(0, nl).toString("utf8"));
  let at = nl + 1;
  const bodies = header.replies.map((r) => {
    const b = buf.subarray(at, at + r.bytes);
    at += r.bytes;
    return b;
  });
  assert.equal(at, buf.length, "no stray bytes after the last body");
  return { header, bodies };
}

const standard = (body) => {
  if (body.type === "perpDexs") return { status: 200, body: PERP_DEXS };
  if (body.dex === undefined) return { status: 200, body: MAIN };
  if (body.dex === "xyz") return { status: 200, body: XYZ };
  if (body.dex === "flx") return { status: 200, body: FLX };
  throw new Error("unexpected request " + JSON.stringify(body));
};

test("the exchange list comes from perpDexs: core exchange without dex, the others by name", async () => {
  const f = stubFetch(standard);
  const kv = stubKv();
  await worker.scheduled(event, kv.env, {});
  assert.deepEqual(f.calls, [
    { type: "perpDexs" },
    { type: "metaAndAssetCtxs" },
    { type: "metaAndAssetCtxs", dex: "xyz" },
    { type: "metaAndAssetCtxs", dex: "flx" },
  ]);
  const { header } = unframe(kv.puts[0].value);
  assert.deepEqual(header.replies.map((r) => r.dex), ["", "xyz", "flx"]);
  assert.equal(header.truncated, false);
});

test("the key and slot ignore the clock; 10-day expiry (the retry deadline does not: see the deadline tests)", async () => {
  stubFetch(standard);
  const kv = stubKv();
  Date.now = () => Date.parse("2031-01-01T00:00:00Z"); // the run-time clock must not matter
  try {
    await worker.scheduled(event, kv.env, {});
  } finally {
    pinClock(0);
  }
  assert.equal(kv.puts.length, 1);
  assert.equal(kv.puts[0].key, "ctx/2026-11-22/1205");
  assert.deepEqual(kv.puts[0].opts, { expirationTtl: 864000 });
  const { header } = unframe(kv.puts[0].value);
  assert.equal(header.slot, "2026-11-22T12:05:00.000Z");
  assert.equal(header.format, "hl-ctx-v1");
  assert.equal(header.collector, "cf-1");
  assert.equal(header.replies[0].fetched_at_us, String(Date.parse("2031-01-01T00:00:00Z") * 1000));
  // midnight edge: 23:55 on one day, 00:00 on the next
  const k2 = stubKv();
  await worker.scheduled({ scheduledTime: Date.parse("2026-11-22T23:55:00Z") }, k2.env, {});
  await worker.scheduled({ scheduledTime: Date.parse("2026-11-23T00:00:00Z") }, k2.env, {});
  assert.deepEqual(k2.puts.map((p) => p.key), ["ctx/2026-11-22/2355", "ctx/2026-11-23/0000"]);
});

test("framing round-trips: every body comes back byte for byte", async () => {
  stubFetch(standard);
  const kv = stubKv();
  await worker.scheduled(event, kv.env, {});
  const { header, bodies } = unframe(kv.puts[0].value);
  assert.deepEqual(header.replies.map((r) => [r.status, r.ok]), [[200, true], [200, true], [200, true]]);
  assert.ok(bodies[0].equals(MAIN));
  assert.ok(bodies[1].equals(XYZ));
  assert.ok(bodies[2].equals(FLX));
  assert.deepEqual(header.replies.map((r) => r.bytes), [MAIN.length, XYZ.length, FLX.length]);
  assert.ok(header.perp_dexs.ok);
});

test("a 429 HTML body becomes ok:false without breaking the other replies", async () => {
  stubFetch((b) =>
    b.dex === "xyz" ? { status: 429, body: Buffer.from("<html>Too Many Requests</html>") } : standard(b),
  );
  const kv = stubKv();
  await worker.scheduled(event, kv.env, {});
  const { header, bodies } = unframe(kv.puts[0].value);
  assert.deepEqual(header.replies.map((r) => [r.dex, r.status, r.ok, r.bytes === 0]), [
    ["", 200, true, false],
    ["xyz", 429, false, true],
    ["flx", 200, true, false],
  ]);
  assert.ok(bodies[0].equals(MAIN));
  assert.equal(bodies[1].length, 0);
  assert.ok(bodies[2].equals(FLX));
});

test("a request that throws is status 0, ok:false, and the others still arrive", async () => {
  stubFetch((b) => {
    if (b.dex === "flx") throw new Error("network down");
    return standard(b);
  });
  const kv = stubKv();
  await worker.scheduled(event, kv.env, {});
  const { header } = unframe(kv.puts[0].value);
  assert.deepEqual(header.replies.map((r) => [r.dex, r.status, r.ok]), [
    ["", 200, true],
    ["xyz", 200, true],
    ["flx", 0, false],
  ]);
});

test("a perpDexs failure with no stored list writes a header-only marker after one retry and polls nothing else", async () => {
  for (const routes of [
    () => ({ status: 500, body: Buffer.from("oops") }),
    () => {
      throw new Error("network down");
    },
    () => ({ status: 200, body: Buffer.from("not json") }),
    () => ({ status: 200, body: Buffer.from("[]") }),
  ]) {
    const f = stubFetch(routes);
    const kv = stubKv();
    await worker.scheduled(event, kv.env, {});
    assert.equal(f.calls.length, 2, "perpDexs, then one retry, nothing else");
    assert.ok(f.calls.every((c) => c.type === "perpDexs"));
    assert.equal(kv.puts.length, 1);
    assert.equal(kv.puts[0].key, "ctx/2026-11-22/1205");
    const { header } = unframe(kv.puts[0].value);
    assert.deepEqual(header.replies, []);
    assert.equal(header.perp_dexs.ok, false);
    const text = Buffer.from(kv.puts[0].value).toString("utf8");
    assert.equal(text.indexOf("\n"), text.length - 1, "the marker is the header line alone");
  }
});

test("more than 22 exchanges: the first 22 are polled one at a time in list order, truncated is recorded, 50 subrequests held", async () => {
  const names = Array.from({ length: 60 }, (_, i) => (i === 0 ? null : { name: "d" + i }));
  const f = stubFetch((b) =>
    b.type === "perpDexs" ? { status: 200, body: Buffer.from(JSON.stringify(names)) } : { status: 200, body: XYZ },
  );
  const kv = stubKv();
  await worker.scheduled(event, kv.env, {});
  assert.equal(f.calls.length, 1 + 22);
  assert.ok(f.calls.length + kv.ops <= 50, `subrequests ${f.calls.length + kv.ops} (fetches + KV calls)`);
  assert.equal(f.peak, 1, "no two requests in flight at once");
  assert.deepEqual(
    f.calls.slice(1).map((c) => c.dex ?? ""),
    ["", ...Array.from({ length: 21 }, (_, i) => "d" + (i + 1))],
    "fetch order is list order",
  );
  const { header } = unframe(kv.puts[0].value);
  assert.equal(header.replies.length, 22);
  assert.equal(header.truncated, true);
  assert.equal(header.replies[0].dex, "");
  assert.equal(header.replies[21].dex, "d21");
});

// Split the exchange requests of a run into passes: a pass starts when a dex is asked that
// the previous request was not before it (the list order restarts), so the passes of an
// always-failing run are runs of the same first-pass order. The Worker retries the failed
// requests in list order, so a new pass begins whenever the index does not increase.
function passSizes(calls, order) {
  const sizes = [];
  let last = -1;
  for (const c of calls.filter((x) => x.type === "metaAndAssetCtxs")) {
    const at = order.indexOf(c.dex ?? "");
    if (at <= last || sizes.length === 0) sizes.push(0);
    sizes[sizes.length - 1] += 1;
    last = at;
  }
  return sizes;
}

// Worst case, counted from the Worker's own behaviour: perpDexs fails and is retried (2), the
// stored list is read (1), the slot is written (1), and every pass over the exchanges spends one
// subrequest per request. 11 exchanges all failing run four full passes (2 + 1 + 44 = 47), and the
// budget cuts the fifth to one request: 47 + 1 + the slot write = 49.
test("11 exchanges, every request failing: four passes of 11 and a fifth of 1, 49 subrequests", async () => {
  const names = Array.from({ length: 11 }, (_, i) => (i === 0 ? "" : "d" + i));
  const f = stubFetch((b) => (b.type === "perpDexs" ? { status: 500, body: Buffer.from("x") } : { status: 429, body: Buffer.from("slow down") }));
  const kv = stubKv(JSON.stringify(names));
  await worker.scheduled(event, kv.env, {});
  assert.deepEqual(passSizes(f.calls, names), [11, 11, 11, 11, 1]);
  assert.equal(f.calls.length + kv.ops, 2 + 1 + 44 + 1 + 1);
  assert.ok(f.calls.length + kv.ops <= 49);
});

// 22 exchanges (the cap) all failing: the budget (49 including the slot write) shrinks the
// later passes instead of breaking the limit: 2 + 1 + 22 + 22 + 1 + 1 = 49.
test("22 exchanges, every request failing: passes of 22, 22 and 1, exactly 49 subrequests", async () => {
  const names = Array.from({ length: 60 }, (_, i) => (i === 0 ? "" : "d" + i));
  const f = stubFetch((b) => (b.type === "perpDexs" ? { status: 500, body: Buffer.from("x") } : { status: 429, body: Buffer.from("slow down") }));
  const kv = stubKv(JSON.stringify(names));
  await worker.scheduled(event, kv.env, {});
  assert.deepEqual(passSizes(f.calls, names.slice(0, 22)), [22, 22, 1]);
  assert.equal(f.calls.length + kv.ops, 49);
  const { header } = unframe(kv.puts[0].value);
  assert.equal(header.replies.length, 22);
  assert.ok(header.replies.every((r) => typeof r.status === "number" && r.ok === false));
});

test("with a real stagger, consecutive exchange requests start at least STAGGER_MS apart", async () => {
  const names = ["", "xyz", "flx"];
  const f = stubFetch(standard);
  const kv = stubKv(JSON.stringify(names));
  kv.env.HL_STAGGER_MS = 40;
  await worker.scheduled(event, kv.env, {});
  const starts = f.starts.slice(f.calls.findIndex((c) => c.type === "metaAndAssetCtxs"));
  assert.equal(starts.length, 3);
  for (let i = 1; i < starts.length; i += 1) {
    assert.ok(starts[i] - starts[i - 1] >= 40, `gap ${starts[i] - starts[i - 1]} ms between request ${i - 1} and ${i}`);
  }
});

test("exchange requests never overlap: peak concurrency is 1 over a whole run with retries", async () => {
  const f = stubFetch((b) => (b.dex === "xyz" ? { status: 429, body: Buffer.from("slow down") } : standard(b)));
  const kv = stubKv();
  await worker.scheduled(event, kv.env, {});
  assert.equal(f.peak, 1);
});

test("a request that fails twice and succeeds on the third pass: the slot is full, only failed requests repeat", async () => {
  let n = 0;
  const names = ["", "xyz", "flx"];
  const f = stubFetch((b) => {
    if (b.dex === "xyz" && (n += 1) <= 2) return { status: 429, body: Buffer.from("slow down") };
    return standard(b);
  });
  const kv = stubKv(JSON.stringify(names));
  await worker.scheduled(event, kv.env, {});
  assert.deepEqual(passSizes(f.calls, names), [3, 1, 1]);
  assert.equal(f.calls.filter((c) => c.dex === "xyz").length, 3);
  assert.equal(f.calls.filter((c) => c.dex === "flx").length, 1);
  const { header, bodies } = unframe(kv.puts[0].value);
  assert.deepEqual(header.replies.map((r) => [r.dex, r.status, r.ok]), [["", 200, true], ["xyz", 200, true], ["flx", 200, true]]);
  assert.ok(bodies[1].equals(XYZ));
});

test("the deadline: a clock already past slot + 260 s runs the first pass only, and the slot is still written", async () => {
  const f = stubFetch(() => ({ status: 429, body: Buffer.from("slow down") }));
  const kv = stubKv(JSON.stringify(["", "xyz", "flx"]));
  pinClock(259000);
  await worker.scheduled(event, kv.env, {});
  assert.equal(f.calls.filter((c) => c.type === "metaAndAssetCtxs").length, 3, "the first pass only");
  assert.equal(kv.puts.length, 1);
  const { header } = unframe(kv.puts[0].value);
  assert.deepEqual(header.replies.map((r) => [r.dex, r.status, r.ok]), [["", 429, false], ["xyz", 429, false], ["flx", 429, false]]);
});

test("the deadline stops the passes part-way: slow requests leave room for three passes, not four", async () => {
  // Each exchange request moves the fake clock on by 30 s: pass 1 ends at 90 s, pass 2 at 180 s,
  // pass 3 may start (180 s + the 2 s pass estimate is inside 260 s) and ends at 270 s, pass 4 may not.
  const f = stubFetch((b) => {
    if (b.type === "metaAndAssetCtxs") clock.offset += 30000;
    return { status: 429, body: Buffer.from("slow down") };
  });
  const names = ["", "xyz", "flx"];
  const kv = stubKv(JSON.stringify(names));
  await worker.scheduled(event, kv.env, {});
  assert.deepEqual(passSizes(f.calls, names), [3, 3, 3]);
  assert.equal(kv.puts.length, 1);
});

test("a clock past the deadline gets no retry pass (the key and slot still come from the event)", async () => {
  const f = stubFetch((b) => (b.dex === "xyz" ? { status: 429, body: Buffer.from("slow down") } : standard(b)));
  const kv = stubKv();
  Date.now = () => Date.parse("2031-01-01T00:00:00Z");
  try {
    await worker.scheduled(event, kv.env, {});
  } finally {
    pinClock(0);
  }
  assert.equal(f.calls.filter((c) => c.dex === "xyz").length, 1);
  assert.equal(kv.puts[0].key, "ctx/2026-11-22/1205");
});

test("a request that never answers is abandoned at its timeout: status 0 (a number), ok:false, the frame is still written", async () => {
  const f = stubFetch((b) => (b.dex === "xyz" ? { hang: true } : standard(b)));
  const kv = stubKv();
  kv.env.HL_FETCH_TIMEOUT_MS = 30;
  await worker.scheduled(event, kv.env, {});
  assert.ok(f.signals.every((s) => s instanceof AbortSignal), "every request carries an abort signal");
  assert.equal(kv.puts.length, 1);
  const { header, bodies } = unframe(kv.puts[0].value);
  assert.ok(header.replies.every((r) => typeof r.status === "number"), "every status is a number");
  assert.deepEqual(header.replies.map((r) => [r.dex, r.status, r.ok]), [["", 200, true], ["xyz", 0, false], ["flx", 200, true]]);
  assert.equal(bodies[1].length, 0);
  assert.equal(f.calls.filter((c) => c.dex === "xyz").length, 5, "asked on every pass, abandoned each time");
});

test("a perpDexs request that never answers is abandoned too, and the stored list is used", async () => {
  const f = stubFetch((b) => (b.type === "perpDexs" ? { hang: true } : standard(b)));
  const kv = stubKv(JSON.stringify(["", "xyz", "flx"]));
  kv.env.HL_FETCH_TIMEOUT_MS = 30;
  await worker.scheduled(event, kv.env, {});
  assert.ok(f.signals.every((s) => s instanceof AbortSignal), "every request carries an abort signal");
  const { header } = unframe(kv.puts[0].value);
  assert.equal(header.perp_dexs.source, "cached");
  assert.equal(header.perp_dexs.status, 0);
  assert.equal(typeof header.perp_dexs.status, "number");
  assert.equal(header.replies.length, 3);
});

test("one exchange 429 then 200: the retry pass fills it in, only that request is repeated", async () => {
  let n = 0;
  const f = stubFetch((b) => {
    if (b.dex === "xyz" && (n += 1) === 1) return { status: 429, body: Buffer.from("slow down") };
    return standard(b);
  });
  const kv = stubKv();
  await worker.scheduled(event, kv.env, {});
  assert.equal(f.calls.filter((c) => c.dex === "xyz").length, 2);
  assert.equal(f.calls.filter((c) => c.dex === "flx").length, 1);
  assert.equal(f.calls.filter((c) => c.dex === undefined && c.type === "metaAndAssetCtxs").length, 1);
  const { header, bodies } = unframe(kv.puts[0].value);
  assert.deepEqual(header.replies.map((r) => [r.dex, r.status, r.ok]), [["", 200, true], ["xyz", 200, true], ["flx", 200, true]]);
  assert.ok(bodies[1].equals(XYZ));
});

test("everything 429, then 200 after the backoff: the slot is written with ok replies, after a real wait", async () => {
  let phase = 0; // flips when the retry pass starts: all exchange replies fail until each dex has been asked once
  const seen = new Set();
  const stamps = [];
  const f = stubFetch((b) => {
    if (b.type === "perpDexs") return { status: 429, body: Buffer.from("slow down") };
    const k = b.dex ?? "";
    stamps.push(Date.now());
    if (!seen.has(k)) {
      seen.add(k);
      return { status: 429, body: Buffer.from("slow down") };
    }
    phase = 1;
    return standard(b);
  });
  const kv = stubKv(JSON.stringify(["", "xyz", "flx"]));
  kv.env.HL_RETRY_SCHEDULE_MS = "60,0,0,0";
  await worker.scheduled(event, kv.env, {});
  assert.equal(phase, 1);
  assert.equal(kv.puts.length, 1);
  const { header } = unframe(kv.puts[0].value);
  assert.deepEqual(header.replies.map((r) => [r.dex, r.status, r.ok]), [["", 200, true], ["xyz", 200, true], ["flx", 200, true]]);
  assert.equal(header.perp_dexs.source, "cached");
  assert.ok(stamps[3] - stamps[2] >= 50, `retry pass started ${stamps[3] - stamps[2]} ms after the first pass ended`);
});

test("everything 429 on every pass: the slot is written as failed, nothing throws, each exchange asked exactly five times", async () => {
  const f = stubFetch((b) => ({ status: 429, body: Buffer.from("slow down") }));
  const kv = stubKv(JSON.stringify(["", "xyz", "flx"]));
  await worker.scheduled(event, kv.env, {});
  assert.equal(kv.puts.length, 1);
  assert.equal(f.calls.filter((c) => c.type === "metaAndAssetCtxs").length, 15);
  const { header } = unframe(kv.puts[0].value);
  assert.deepEqual(header.replies.map((r) => [r.dex, r.status, r.ok, r.bytes]), [["", 429, false, 0], ["xyz", 429, false, 0], ["flx", 429, false, 0]]);
});

test("a successful perpDexs is marked live, and its names are stored for later", async () => {
  stubFetch(standard);
  const kv = stubKv();
  await worker.scheduled(event, kv.env, {});
  const { header } = unframe(kv.puts[0].value);
  assert.equal(header.perp_dexs.source, "live");
  assert.deepEqual(JSON.parse(kv.store.get("meta/perpdexs")), ["", "xyz", "flx"]);
});

test("perpDexs fails once then succeeds: the retry is used, the slot is live with parsed replies", async () => {
  let n = 0;
  const f = stubFetch((b) => {
    if (b.type === "perpDexs" && (n += 1) === 1) return { status: 429, body: Buffer.from("slow down") };
    return standard(b);
  });
  const kv = stubKv();
  await worker.scheduled(event, kv.env, {});
  assert.equal(f.calls.filter((c) => c.type === "perpDexs").length, 2);
  const { header } = unframe(kv.puts[0].value);
  assert.equal(header.perp_dexs.source, "live");
  assert.equal(header.perp_dexs.status, 200);
  assert.equal(header.replies.length, 3);
});

test("perpDexs fails twice: the stored list is used, marked cached, the failed status is kept", async () => {
  const f = stubFetch((b) =>
    b.type === "perpDexs" ? { status: 429, body: Buffer.from("slow down") } : standard(b),
  );
  const kv = stubKv(JSON.stringify(["", "xyz", "flx"]));
  await worker.scheduled(event, kv.env, {});
  assert.equal(f.calls.filter((c) => c.type === "perpDexs").length, 2, "one retry only");
  const { header, bodies } = unframe(kv.puts[0].value);
  assert.equal(header.perp_dexs.source, "cached");
  assert.equal(header.perp_dexs.status, 429);
  assert.equal(header.perp_dexs.ok, false);
  assert.deepEqual(header.replies.map((r) => [r.dex, r.ok]), [["", true], ["xyz", true], ["flx", true]]);
  assert.ok(bodies[1].equals(XYZ));
  assert.equal(kv.store.get("meta/perpdexs"), JSON.stringify(["", "xyz", "flx"]), "a failure does not overwrite the list");
});

test("the fallback run with 60 stored names stays inside 50 subrequests", async () => {
  const names = Array.from({ length: 60 }, (_, i) => (i === 0 ? "" : "d" + i));
  const f = stubFetch((b) => (b.type === "perpDexs" ? { status: 500, body: Buffer.from("x") } : { status: 200, body: XYZ }));
  const kv = stubKv(JSON.stringify(names));
  await worker.scheduled(event, kv.env, {});
  const total = f.calls.length + kv.ops;
  assert.equal(f.calls.length, 2 + 22);
  assert.ok(total <= 50, `subrequests ${total} (fetches + KV calls)`);
});

test("an unusable stored list is ignored: the slot stays header-only", async () => {
  for (const seed of ["not json", "[]", '[1,2]', '{"a":1}']) {
    stubFetch(() => ({ status: 500, body: Buffer.from("x") }));
    const kv = stubKv(seed);
    await worker.scheduled(event, kv.env, {});
    const { header } = unframe(kv.puts[0].value);
    assert.deepEqual(header.replies, []);
    assert.equal(header.perp_dexs.source, undefined);
  }
});

test("a request that fails four times and succeeds on the fifth pass: ok:true, in its original position", async () => {
  let n = 0;
  const names = ["", "xyz", "flx"];
  const f = stubFetch((b) => {
    if (b.dex === "xyz" && (n += 1) <= 4) return { status: 429, body: Buffer.from("slow down") };
    return standard(b);
  });
  const kv = stubKv(JSON.stringify(names));
  await worker.scheduled(event, kv.env, {});
  assert.deepEqual(passSizes(f.calls, names), [3, 1, 1, 1, 1]);
  assert.equal(f.calls.filter((c) => c.dex === "xyz").length, 5);
  const { header, bodies } = unframe(kv.puts[0].value);
  assert.deepEqual(header.replies.map((r) => [r.dex, r.status, r.ok]), [["", 200, true], ["xyz", 200, true], ["flx", 200, true]]);
  assert.ok(bodies[1].equals(XYZ));
});

// Run one slot under mock timers with the SHIPPED constants: the three HL_ test keys are unset, so the
// Worker uses its own RETRY_SCHEDULE_MS, DEADLINE_MS and STAGGER_MS. Only `setTimeout` is mocked
// (enabled after stubFetch, which pins the clock) and the harness clock moves by the same step as the
// timers. The promise is never awaited directly: each turn yields on a REAL setImmediate so the
// Worker's chain reaches its next timer, then ticks. Returns the requests made for "xyz" and the
// harness time (ms after the slot) at which the frame was written.
async function runShipped(extraEnv) {
  const f = stubFetch((b) => (b.dex === "xyz" ? { status: 429, body: Buffer.from("slow down") } : standard(b)));
  const kv = stubKv(JSON.stringify(["", "xyz", "flx"]));
  for (const key of ["HL_RETRY_SCHEDULE_MS", "HL_DEADLINE_MS", "HL_STAGGER_MS"]) delete kv.env[key];
  Object.assign(kv.env, extraEnv);
  const STEP = 250;
  let sim = 0;
  let putAt = null;
  const put = kv.env.HL_CTX.put;
  kv.env.HL_CTX.put = async (key, value, opts) => {
    if (key.startsWith("ctx/")) putAt = sim;
    return put(key, value, opts);
  };
  mock.timers.enable({ apis: ["setTimeout"] });
  try {
    Date.now = () => SCHEDULED + sim;
    let settled = false;
    let failure = null;
    const run = worker.scheduled(event, kv.env, {}).then(
      () => { settled = true; },
      (err) => { settled = true; failure = err; },
    );
    for (let i = 0; i < 4000 && !settled; i += 1) {
      await new Promise((resolve) => setImmediate(resolve));
      sim += STEP;
      mock.timers.tick(STEP);
    }
    await run;
    assert.ok(settled, "the run finished inside 1000 s of mock time");
    assert.equal(failure, null);
  } finally {
    mock.timers.reset();
    pinClock(0);
  }
  return { xyz: f.calls.filter((c) => c.dex === "xyz").length, others: f.calls.filter((c) => c.type === "metaAndAssetCtxs" && c.dex !== "xyz").length, putAt, header: unframe(kv.puts[0].value).header };
}

test("shipped constants: a request that never recovers is asked five times and the frame is written before slot + 260 s", async () => {
  const r = await runShipped({});
  assert.equal(r.xyz, 5, "five passes with the shipped schedule");
  assert.equal(r.others, 2, "requests that succeeded are not repeated");
  assert.ok(r.putAt < 260000, `frame written ${r.putAt} ms after the slot`);
  assert.ok(r.putAt > 200000, `the fifth pass ran late in the window: frame at ${r.putAt} ms`);
  assert.deepEqual(r.header.replies.map((x) => [x.dex, x.ok]), [["", true], ["xyz", false], ["flx", true]]);
});

test("shipped constants, contrast: with the old 200 s deadline the same run stops after four passes", async () => {
  const r = await runShipped({ HL_DEADLINE_MS: 200000 });
  assert.equal(r.xyz, 4, "the fifth pass would end after 200 s");
  assert.ok(r.putAt < 200000, `frame written ${r.putAt} ms after the slot`);
});

test("the sha256 recorded in the README is the hash of worker.js", async () => {
  const { createHash } = await import("node:crypto");
  const dir = join(root, "cloudflare", "hl-ctx-collector");
  const actual = createHash("sha256").update(readFileSync(join(dir, "worker.js"))).digest("hex");
  const m = readFileSync(join(dir, "README.md"), "utf8").match(/sha256 of `worker\.js`: `([0-9a-f]{64})`/);
  assert.ok(m, "README has no 'sha256 of `worker.js`: `<hex>`' line");
  assert.equal(m[1], actual);
});
