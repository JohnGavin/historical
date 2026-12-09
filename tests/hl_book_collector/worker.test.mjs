// Tests for cloudflare/hl-book-collector/worker.js. No network: `fetch` and the D1 binding
// are stubs fed with recorded l2Book replies (tests/testthat/fixtures/hl_l2book/).
// Run: node --test tests/hl_book_collector/worker.test.mjs
import test from "node:test";
import assert from "node:assert/strict";
import { readFileSync, writeFileSync, mkdtempSync } from "node:fs";
import { tmpdir } from "node:os";
import { join, dirname } from "node:path";
import { fileURLToPath, pathToFileURL } from "node:url";

const here = dirname(fileURLToPath(import.meta.url));
const root = join(here, "..", "..");
const fx = (name) => readFileSync(join(root, "tests", "testthat", "fixtures", "hl_l2book", name), "utf8");

const copy = join(mkdtempSync(join(tmpdir(), "hl-book-worker-")), "worker.mjs");
writeFileSync(copy, readFileSync(join(root, "cloudflare", "hl-book-collector", "worker.js")));
const worker = (await import(pathToFileURL(copy).href)).default;

const INFO = "https://api.hyperliquid.xyz/info";
const SET_URL = "https://huggingface.co/datasets/JohnGavin/finance-data/resolve/main/hyperliquid/trade_set.json";
const LIMIT = 50; // the free plan's subrequests per invocation
// The Hugging Face read answers with a redirect to a CDN and the Worker's fetch follows it:
// each hop is a subrequest, so one list read costs 2 here, the worst case (#1121).
const SET_READ_COST = 2;
const SLOT = "2026-11-22T12:05:00.000Z";
const event = { scheduledTime: Date.parse(SLOT), cron: "* * * * *" };
const NO_WAIT = { PASS_GAP_MS: 0 };

// The reply for a coin: the recorded one, with the coin name swapped in for any other coin.
function book(coin, nSigFigs) {
  const name = coin === "xyz:SP500" ? "xyz_sp500" : "btc";
  const text = fx(`l2book_${name}_${nSigFigs ? "sf4" : "full"}.json`);
  return name === "btc" && coin !== "BTC" ? text.replace('"coin":"BTC"', `"coin":${JSON.stringify(coin)}`) : text;
}

// One shared counter: every fetch and every D1 call is one subrequest.
function harness({ setReply, cached = null, books, d1Fails = false } = {}) {
  const s = { subrequests: 0, infoCalls: [], urls: [], batches: [], times: [], live: 0, peak: 0 };
  globalThis.fetch = async (url, init) => {
    s.urls.push(url);
    if (url === SET_URL) {
      s.subrequests += SET_READ_COST;
      const r = setReply ? setReply() : { status: 404, body: "not found" };
      if (r instanceof Error) throw r;
      return { status: r.status, text: async () => r.body };
    }
    assert.equal(url, INFO);
    s.subrequests += 1;
    const body = JSON.parse(init.body);
    s.infoCalls.push(body);
    s.times.push(Date.now());
    s.live += 1;
    s.peak = Math.max(s.peak, s.live);
    await new Promise((r) => setTimeout(r, 2));
    s.live -= 1;
    const r = books ? books(body) : { status: 200, body: book(body.coin, body.nSigFigs) };
    if (r instanceof Error) throw r;
    return { status: r.status, text: async () => r.body };
  };
  const env = {
    ...NO_WAIT,
    DB: {
      prepare(sql) {
        return {
          sql,
          args: [],
          bind(...args) {
            this.args = args;
            return this;
          },
          first: async () => {
            s.subrequests += 1;
            return cached === null ? null : { body: cached };
          },
        };
      },
      batch: async (statements) => {
        s.subrequests += 1;
        if (d1Fails) throw new Error("D1 unavailable");
        s.batches.push(statements.map((st) => ({ sql: st.sql, args: st.args })));
        return statements.map(() => ({ success: true }));
      },
    },
  };
  return { s, env };
}

function unframe(text) {
  const buf = Buffer.from(text, "utf8");
  const nl = buf.indexOf(0x0a);
  const header = JSON.parse(buf.subarray(0, nl).toString("utf8"));
  let at = nl + 1;
  const bodies = header.replies.map((r) => {
    const b = buf.subarray(at, at + r.bytes);
    at += r.bytes;
    return b.toString("utf8");
  });
  assert.equal(at, buf.length, "no stray bytes after the last body");
  return { header, bodies };
}

const setDoc = (markets) => JSON.stringify({ version: 1, markets });
const coins = (n, legs = 0) =>
  Array.from({ length: n }, (_, i) => ({ coin: "C" + i, leg: i < legs, rank: i + 1 }));
const run = async (opts) => {
  const h = harness(opts);
  await worker.scheduled(event, h.env, {});
  const row = h.s.batches[0][0].args; // [run_time, body]
  return { ...h, runTime: row[0], ...unframe(row[1]) };
};
const setOk = (markets) => () => ({ status: 200, body: setDoc(markets) });

test("no list on Hugging Face and none cached: the fallback set, 3 snapshots each, inside 50", async () => {
  const r = await run();
  assert.equal(r.header.set_source, "fallback");
  assert.equal(r.header.coins.length, 15);
  assert.deepEqual(r.header.snapshots, [0, 0, 4]);
  assert.equal(r.header.replies.length, 45);
  assert.deepEqual(r.header.skipped, []);
  // 2 (list read and its redirect) + 1 cache read + 45 books + 1 write
  assert.equal(r.s.subrequests, 49);
  assert.ok(r.s.subrequests <= LIMIT);
  assert.equal(r.header.budget.requests + r.header.budget.overhead, 49, "the recorded budget is what was used");
  for (const leg of ["xyz:SP500", "xyz:GOLD", "xyz:CL", "xyz:BRENTOIL", "xyz:NATGAS"]) {
    assert.ok(r.header.coins.includes(leg), leg);
  }
});

test("a list of 15 on Hugging Face: 48 subrequests counting the redirect, cached with the run in ONE batch", async () => {
  const r = await run({ setReply: setOk(coins(15)) });
  assert.equal(r.header.set_source, "hf");
  assert.equal(r.s.subrequests, 2 + 45 + 1);
  assert.ok(r.header.budget.requests + r.header.budget.overhead <= LIMIT);
  assert.equal(r.s.batches.length, 1);
  assert.equal(r.s.batches[0].length, 2, "run row + list upsert in one batch");
  assert.match(r.s.batches[0][0].sql, /INSERT OR IGNORE INTO runs/);
  assert.match(r.s.batches[0][1].sql, /WHERE trade_set\.body <> excluded\.body/);
  assert.equal(r.s.batches[0][1].args[0], setDoc(coins(15)), "the list is stored as read");
});

test("the cap: 15 markets keep 3 snapshots; 16 and 20 drop the coarse one; more drop markets, legs last", async () => {
  const total = async (n, legs = 0) => {
    const r = await run({ setReply: setOk(coins(n, legs)) });
    assert.ok(r.s.subrequests <= LIMIT, `${n} markets used ${r.s.subrequests}`);
    return r;
  };
  // snapshots a market gets, at the sizes the trade set can take (15 is the cap the weekly job writes)
  const r15 = await total(15);
  assert.deepEqual(r15.header.snapshots, [0, 0, 4]);
  assert.equal(r15.s.subrequests, 48);
  // 16 x 3 + 4 = 52 would break the limit: the coarse snapshot goes, every market is kept
  const r16 = await total(16);
  assert.deepEqual(r16.header.snapshots, [0, 0]);
  assert.equal(r16.header.coins.length, 16);
  assert.deepEqual(r16.header.skipped, []);
  const r20 = await total(20);
  assert.deepEqual(r20.header.snapshots, [0, 0]);
  assert.equal(r20.header.coins.length, 20);
  assert.equal(r20.header.replies.length, 40);
  assert.ok(r20.header.budget.requests + r20.header.budget.overhead <= LIMIT);
  assert.equal((await total(23)).header.coins.length, 23);
  assert.equal((await total(24)).s.subrequests, 2 + 46 + 1, "24 markets: the 24th is skipped");
  // 30 markets: two snapshots, 23 kept; the 7 skipped are the LEAST liquid non-legs, and
  // the three legs (ranked last) are all kept
  const markets = coins(30);
  for (const i of [27, 28, 29]) markets[i].leg = true;
  const r30 = await run({ setReply: setOk(markets) });
  assert.equal(r30.header.coins.length, 23);
  assert.equal(r30.header.skipped.length, 7);
  for (const leg of ["C27", "C28", "C29"]) assert.ok(r30.header.coins.includes(leg), leg);
  assert.ok(!r30.header.skipped.some((c) => ["C27", "C28", "C29"].includes(c)));
  assert.deepEqual(r30.header.skipped.slice().sort(), ["C20", "C21", "C22", "C23", "C24", "C25", "C26"]);
  assert.ok(r30.s.subrequests <= LIMIT);
});

test("no path through the Worker counts more than 50 subrequests, whatever the trade set holds (#1121)", async () => {
  for (const n of [1, 14, 15, 16, 20, 23, 24, 40]) {
    // the list read succeeds (2, with its redirect), fails and the cache answers (2 + 1), or both fail (fallback)
    for (const opts of [
      { setReply: setOk(coins(n)) },
      { setReply: () => ({ status: 500, body: "oops" }), cached: setDoc(coins(n)) },
      { setReply: () => new Error("network down"), cached: setDoc(coins(n)) },
    ]) {
      const r = await run(opts);
      assert.ok(r.s.subrequests <= LIMIT, `${n} markets, ${r.header.set_source}: ${r.s.subrequests}`);
      assert.ok(r.header.budget.requests + r.header.budget.overhead <= LIMIT);
    }
  }
});

test("when the list read fails the cached list is used, and its extra read is inside the budget", async () => {
  const cached = setDoc(coins(16));
  const r = await run({ setReply: () => ({ status: 500, body: "oops" }), cached });
  assert.equal(r.header.set_source, "cache");
  assert.equal(r.header.budget.overhead, 4, "the overhead is one constant, whichever list was used");
  assert.deepEqual(r.header.snapshots, [0, 0], "16 x 3 + 4 = 52 would break the limit, so the coarse snapshot goes");
  assert.ok(r.s.subrequests <= LIMIT);
  assert.equal(r.s.batches[0].length, 1, "a cached list is not written back");
  // a thrown fetch is a failure too
  const t = await run({ setReply: () => new Error("network down"), cached });
  assert.equal(t.header.set_source, "cache");
});

test("an unusable list (not JSON, no markets, bad names) never reaches the API; the fallback or cache takes over", async () => {
  for (const body of ["not json", "{}", '{"markets":[]}', '{"markets":[{"coin":"a b"},{"coin":"../x"},{"coin":5}]}']) {
    const r = await run({ setReply: () => ({ status: 200, body }) });
    assert.equal(r.header.set_source, "fallback", body);
  }
  const mixed = [{ coin: "BTC" }, { coin: "BTC" }, "ETH", { coin: "evil\",\"x" }, { coin: "xyz:GOLD", leg: true }];
  const r = await run({ setReply: () => ({ status: 200, body: setDoc(mixed) }) });
  assert.deepEqual(r.header.coins.slice().sort(), ["BTC", "ETH", "xyz:GOLD"]);
});

test("each snapshot is one request per market; full precision carries no nSigFigs, the coarse one has 4", async () => {
  const r = await run({ setReply: setOk(coins(3)) });
  assert.equal(r.s.infoCalls.length, 9);
  const per = (n) => r.s.infoCalls.filter((c) => (c.nSigFigs ?? 0) === n).length;
  assert.equal(per(0), 6);
  assert.equal(per(4), 3);
  assert.ok(r.s.infoCalls.every((c) => c.type === "l2Book"));
  assert.ok(r.s.infoCalls.filter((c) => c.nSigFigs === undefined).every((c) => !("nSigFigs" in c)));
  assert.deepEqual(r.header.replies.map((x) => x.pass), [0, 0, 0, 1, 1, 1, 2, 2, 2]);
  assert.deepEqual(r.header.replies.map((x) => x.n_sig_figs), [0, 0, 0, 0, 0, 0, 4, 4, 4]);
});

test("the snapshots are spread across the minute, and at most 6 requests are in flight", async () => {
  const h = harness({ setReply: setOk(coins(14)) });
  h.env.PASS_GAP_MS = 40;
  await worker.scheduled(event, h.env, {});
  assert.ok(h.s.peak <= 6, "peak concurrency " + h.s.peak);
  const t = h.s.times; // 14 per pass
  assert.ok(t[14] - t[13] >= 35, "second snapshot waited");
  assert.ok(t[28] - t[27] >= 35, "third snapshot waited");
});

test("the row is keyed by the scheduled time, not the clock; midnight edge", async () => {
  const realNow = Date.now;
  Date.now = () => Date.parse("2031-01-01T00:00:00Z");
  let r;
  try {
    r = await run({ setReply: setOk(coins(1)) });
  } finally {
    Date.now = realNow;
  }
  assert.equal(r.runTime, SLOT);
  assert.equal(r.header.slot, SLOT);
  assert.equal(r.header.format, "hl-l2book-v1");
  assert.equal(r.header.collector, "cf-2");
  assert.equal(r.header.replies[0].fetched_at_us, String(Date.parse("2031-01-01T00:00:00Z") * 1000));
  const h = harness({ setReply: setOk(coins(1)) });
  await worker.scheduled({ scheduledTime: Date.parse("2026-11-22T23:59:00Z") }, h.env, {});
  await worker.scheduled({ scheduledTime: Date.parse("2026-11-23T00:00:00Z") }, h.env, {});
  assert.deepEqual(h.s.batches.map((b) => b[0].args[0]), ["2026-11-22T23:59:00.000Z", "2026-11-23T00:00:00.000Z"]);
});

test("framing round-trips: every body comes back byte for byte, multi-byte text included", async () => {
  const odd = fx("l2book_btc_full.json").replace('"BTC"', '"BTC","note":"é中"');
  const r = await run({
    setReply: setOk([{ coin: "BTC" }, { coin: "ETH" }]),
    books: (b) => ({ status: 200, body: b.coin === "BTC" && !b.nSigFigs ? odd : book(b.coin, b.nSigFigs) }),
  });
  assert.equal(r.header.replies.length, 6);
  assert.ok(r.header.replies.every((x) => x.ok && x.status === 200));
  assert.equal(r.bodies[0], odd);
  assert.equal(r.header.replies[0].bytes, Buffer.byteLength(odd, "utf8"));
  assert.ok(Buffer.byteLength(odd, "utf8") > odd.length, "the test body does contain multi-byte characters");
  assert.equal(r.bodies[1], book("ETH", 0));
});

test("a 429, a thrown request and a non-200 body: the error body (first 512 bytes) is kept, ok:false; the other replies and the write survive", async () => {
  const big = "<html>Too Many Requests</html>" + "x".repeat(2000);
  const r = await run({
    setReply: setOk([{ coin: "A1" }, { coin: "A2" }, { coin: "A3" }]),
    books: (b) => {
      if (b.coin === "A1") return { status: 429, body: big };
      if (b.coin === "A2") return new Error("network down");
      return { status: 200, body: book(b.coin, b.nSigFigs) };
    },
  });
  const by = (c) => r.header.replies.filter((x) => x.coin === c);
  assert.ok(by("A1").every((x) => x.status === 429 && !x.ok && x.bytes === 512));
  assert.ok(by("A2").every((x) => x.status === 0 && !x.ok && x.bytes === 0));
  assert.ok(by("A3").every((x) => x.status === 200 && x.ok && x.bytes > 0));
  assert.equal(r.s.batches.length, 1);
  const kept = r.header.replies.map((x, i) => [x, r.bodies[i]]).filter(([x]) => x.coin === "A1");
  assert.ok(kept.every(([, b]) => b === big.slice(0, 512)), "the first 512 bytes of the error page");
  assert.ok(!r.bodies.join("").includes("x".repeat(513)), "never more than 512 bytes of an error body");
});

test("an error body is cut on a character boundary, never inside a multi-byte character", async () => {
  // 511 ASCII bytes then a 3-byte character: a cut at 512 would split it
  const body = "a".repeat(511) + "中文";
  const r = await run({ setReply: setOk([{ coin: "A1" }]), books: () => ({ status: 500, body }) });
  const x = r.header.replies[0];
  assert.equal(x.bytes, 511);
  assert.equal(r.bodies[0], "a".repeat(511));
  assert.equal(Buffer.byteLength(r.bodies[0], "utf8"), x.bytes);
  // a short error body is kept whole, multi-byte text included
  const short = await run({ setReply: setOk([{ coin: "A1" }]), books: () => ({ status: 403, body: "中 no" }) });
  assert.equal(short.bodies[0], "中 no");
  assert.equal(short.header.replies[0].bytes, Buffer.byteLength("中 no", "utf8"));
});

test("a failed D1 write fails the invocation (the one loss that must be visible)", async () => {
  const h = harness({ setReply: setOk(coins(1)), d1Fails: true });
  await assert.rejects(() => worker.scheduled(event, h.env, {}), /D1 unavailable/);
});

test("the sha256 recorded in the README is the hash of worker.js", async () => {
  const { createHash } = await import("node:crypto");
  const dir = join(root, "cloudflare", "hl-book-collector");
  const actual = createHash("sha256").update(readFileSync(join(dir, "worker.js"))).digest("hex");
  const m = readFileSync(join(dir, "README.md"), "utf8").match(/sha256 of `worker\.js`: `([0-9a-f]{64})`/);
  assert.ok(m, "README has no 'sha256 of `worker.js`: `<hex>`' line");
  assert.equal(m[1], actual);
});

test("a stalled l2Book request is aborted by a timeout: it becomes status 0, ok false, and the write still happens", async () => {
  const h = harness({ setReply: setOk([{ coin: "A1" }, { coin: "A2" }]) });
  const inner = globalThis.fetch;
  const signals = [];
  let timedOut = false;
  globalThis.fetch = (url, init) => {
    if (url !== INFO) return inner(url, init);
    signals.push(init.signal);
    const b = JSON.parse(init.body);
    if (b.coin !== "A1") return inner(url, init);
    // a connection that never answers: only the abort signal ends it. AbortSignal.timeout's timer
    // does not keep the Node event loop alive, so hold the loop open with a ref'd timer until abort.
    // Without a signal the request cannot be aborted: reject at once (the assertions below then fail).
    // With one, a ref'd 5 s timer is the fallback: it sets timedOut AND rejects, so a worker whose
    // timeout never fires fails the assertion instead of hanging the run.
    return new Promise((_, reject) => {
      if (!init.signal || timedOut) return reject(new Error("no abort signal on the request, or the worker's timeout already failed once"));
      const keepAlive = setTimeout(() => {
        timedOut = true;
        reject(new Error("the worker's own timeout never aborted the request"));
      }, 5000);
      init.signal.addEventListener("abort", () => {
        clearTimeout(keepAlive);
        reject(new Error("aborted"));
      });
    });
  };
  h.env.INFO_TIMEOUT_MS = 30;
  try {
    await worker.scheduled(event, h.env, {});
  } finally {
    globalThis.fetch = inner;
  }
  assert.ok(signals.length > 0 && signals.every((s) => s instanceof AbortSignal), "every l2Book request carries an abort signal");
  assert.equal(timedOut, false, "the worker's own timeout aborted the request, not the test's fallback timer");
  assert.equal(h.s.batches.length, 1, "the single D1 write happened");
  const { header } = unframe(h.s.batches[0][0].args[1]);
  const a1 = header.replies.filter((x) => x.coin === "A1");
  const a2 = header.replies.filter((x) => x.coin === "A2");
  assert.ok(a1.length > 0 && a1.every((x) => x.status === 0 && !x.ok && x.bytes === 0));
  assert.ok(a2.length > 0 && a2.every((x) => x.ok));
});

test("no account id, email, host name or token is committed in the Worker's folder (tracked files only)", async () => {
  const { execFileSync } = await import("node:child_process");
  const dir = join(root, "cloudflare", "hl-book-collector");
  // git-ignored local files (wrangler.local.toml with the real database id, .wrangler/) are not
  // committed and are not scanned; a UUID or token in a COMMITTED file still fails.
  const tracked = execFileSync("git", ["-C", dir, "ls-files", "-z", "--", "."], { encoding: "utf8" })
    .split("\0")
    .filter(Boolean);
  assert.ok(tracked.includes("worker.js") && tracked.includes("README.md"), "git ls-files returned the Worker's files");
  for (const f of tracked) {
    const text = readFileSync(join(dir, f), "utf8");
    assert.ok(!/\b[0-9a-f]{32}\b/.test(text), `${f}: a 32-hex id`);
    assert.ok(!/[0-9a-f]{8}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{12}/.test(text), `${f}: a UUID`);
    assert.ok(!/@[A-Za-z0-9-]+\.[a-z]{2,}/.test(text.replace(/@[a-z0-9-]+\/[a-z0-9-]+/g, "")), `${f}: an email`);
    assert.ok(!/\.workers\.dev|\.pages\.dev/.test(text), `${f}: a workers.dev host`);
  }
});
