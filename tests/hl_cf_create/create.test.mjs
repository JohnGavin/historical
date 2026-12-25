// Tests of the trade collector's Cloudflare scripts (#1167): scripts/cf_worker_create.sh,
// scripts/cf_worker_deploy.sh --worker trades and scripts/cf_hl_trades_health.sh, against a
// fake Cloudflare API on localhost whose D1 is a real SQLite database (node:sqlite), so the
// SQL the scripts send really runs. The rows are written by the real worker.js.
// No network, no real account.
//
// Run: node --test tests/hl_cf_create/create.test.mjs
import { test } from "node:test";
import assert from "node:assert/strict";
import http from "node:http";
import { spawn, execFileSync } from "node:child_process";
import { mkdtempSync, mkdirSync, writeFileSync, readFileSync, copyFileSync, readdirSync } from "node:fs";
import { DatabaseSync } from "node:sqlite";
import { tmpdir } from "node:os";
import { join, dirname } from "node:path";
import { fileURLToPath, pathToFileURL } from "node:url";

const root = join(dirname(fileURLToPath(import.meta.url)), "..", "..");
const REAL = join(root, "cloudflare", "hl-trades-collector");
const script = (name) => join(root, "scripts", name);
const CREATE = script("cf_worker_create.sh");
const DEPLOY = script("cf_worker_deploy.sh");
const HEALTH = script("cf_hl_trades_health.sh");

const ACCOUNT = "acct0123456789abcdef";
const TOKEN = "tok-SECRET-0123456789";
const DB_ID = "dbid-0123456789";
const DB_NAME = "hl-trades";
const NAME = "hl-trades-collector";
const BOUNDARY = "b0undary0123456789";
const V2 = readFileSync(join(REAL, "worker.js"), "utf8");
const V1 = "// an earlier version\n" + V2;

const git = (cwd, ...args) =>
  execFileSync("git", ["-c", "core.hooksPath=/dev/null", "-c", "commit.gpgsign=false", "-c", "user.name=t", "-c", "user.email=t@example.invalid", ...args], { cwd, stdio: "pipe" });

// A scratch repo holding the real collector files, with worker.js history V1 then V2.
function makeRepo() {
  const repo = mkdtempSync(join(tmpdir(), "cfcreate-repo-"));
  const dir = join(repo, "cloudflare", "hl-trades-collector");
  mkdirSync(dir, { recursive: true });
  git(repo, "init", "-q", "-b", "main");
  for (const f of ["wrangler.toml", "schema.sql"]) copyFileSync(join(REAL, f), join(dir, f));
  writeFileSync(join(dir, "worker.js"), V1);
  git(repo, "add", "-A");
  git(repo, "commit", "-q", "-m", "v1");
  writeFileSync(join(dir, "worker.js"), V2);
  git(repo, "add", "-A");
  git(repo, "commit", "-q", "-m", "v2");
  return repo;
}

// One stored row, written by the real worker.js against a fake websocket: `how` true (it sends
// one trade), false (refused), "silent" (accepted, sends nothing) or "error" (a trade and a
// server error message).
async function workerRow(runTime, how) {
  const copy = join(mkdtempSync(join(tmpdir(), "cfcreate-worker-")), "worker.mjs");
  writeFileSync(copy, V2);
  const worker = (await import(pathToFileURL(copy).href)).default;
  const realFetch = globalThis.fetch;
  const realError = console.error;
  let body = null;
  const trade = JSON.stringify({ channel: "trades", data: [{ coin: "@166", side: "B", px: "1", sz: "1", time: 1, tid: 1, hash: "0x00" }] });
  globalThis.fetch = async () => {
    if (how === false) return { status: 429 };
    const listeners = {};
    if (how !== "silent") {
      setTimeout(() => {
        listeners.message({ data: trade });
        if (how === "error") listeners.message({ data: '{"channel":"error","data":"rejected"}' });
      }, 1);
    }
    return { status: 101, webSocket: { accept() {}, send() {}, close() {}, addEventListener: (type, fn) => { listeners[type] = fn; } } };
  };
  console.error = () => {};
  try {
    await worker.scheduled(
      { scheduledTime: Date.parse(runTime) },
      { HOLD_MS: 20, RECONNECT_DELAYS_MS: [0, 100], DB: { prepare: () => ({ bind: (...a) => ({ run: async () => { body = a[2]; return { meta: { changes: 1 } }; } }) }) } },
    );
  } finally {
    globalThis.fetch = realFetch;
    console.error = realError;
  }
  return { run_time: runTime, body };
}

const at = (seconds) => new Date(Math.floor(Date.now() / 1000 + seconds) * 1000).toISOString();
const insert = (db, row, chunk = 0) => db.prepare("INSERT INTO chunks (run_time, chunk, body) VALUES (?, ?, ?)").run(row.run_time, chunk, row.body);

function newDb() {
  const db = new DatabaseSync(":memory:");
  db.exec(readFileSync(join(REAL, "schema.sql"), "utf8"));
  return db;
}

// The state of the fake account. `exists`: database and Worker already there.
function account({ db = null, worker = null, crons = [], binding = DB_ID } = {}) {
  return { db, worker, crons, binding, requests: [] };
}
const existing = (over = {}) => account({ db: newDb(), worker: V2, crons: ["*/5 * * * *"], ...over });

function uploadedFile(buf, contentType) {
  const m = /boundary=(.+)$/.exec(contentType || "");
  const parts = buf.toString("utf8").split("--" + m[1]);
  const part = (test) => {
    const p = parts.find((x) => test.test(x));
    return p === undefined ? null : p.slice(p.indexOf("\r\n\r\n") + 4).replace(/\r\n$/, "");
  };
  return { worker: part(/filename="worker\.js"/), metadata: part(/name="metadata"/) };
}

// cfg: onCron (called when the cron trigger is set), noCreate (module upload does not create),
// listStatus, d1ListStatus, queryStatus, fileSize (null: not reported).
async function withApi(state, cfg, fn) {
  const server = http.createServer((req, res) => {
    const chunks = [];
    req.on("data", (c) => chunks.push(c));
    req.on("end", async () => {
      const body = Buffer.concat(chunks);
      const url = new URL(req.url, "http://x");
      state.requests.push({ method: req.method, path: url.pathname, auth: req.headers.authorization, body: body.toString("utf8") });
      const json = (status, obj) => { res.writeHead(status, { "content-type": "application/json" }); res.end(JSON.stringify(obj)); };
      const ok = (result) => json(200, { success: true, result });
      const no = (status) => json(status, { success: false, result: null });
      const pre = `/accounts/${ACCOUNT}`;
      const p = url.pathname.slice(pre.length);
      const sp = `/workers/scripts/${NAME}`;
      if (req.method === "GET" && p === "/workers/scripts") {
        if (cfg.listStatus) return no(cfg.listStatus);
        return ok([{ id: "another-worker" }, ...(state.worker === null ? [] : [{ id: NAME }])]);
      }
      if (p === sp && req.method === "GET") {
        if (state.worker === null) return no(404);
        res.writeHead(200, { "content-type": `multipart/form-data; boundary=${BOUNDARY}` });
        return res.end(`--${BOUNDARY}\r\nContent-Disposition: form-data; name="worker.js"\r\n\r\n${state.worker}\r\n--${BOUNDARY}--\r\n`);
      }
      if (p === sp && req.method === "PUT") {
        if (cfg.noCreate) return no(404);
        const up = uploadedFile(body, req.headers["content-type"]);
        state.worker = up.worker;
        state.metadata = JSON.parse(up.metadata);
        state.binding = state.metadata.bindings[0].id;
        return ok({ id: NAME });
      }
      if (p === `${sp}/content` && req.method === "PUT") {
        state.worker = uploadedFile(body, req.headers["content-type"]).worker;
        if (cfg.onContent) await cfg.onContent(state);
        return ok({});
      }
      if (p === `${sp}/settings` && req.method === "GET") return ok({ bindings: [{ type: "d1", name: "DB", id: state.binding }] });
      if (p === `${sp}/subdomain` && req.method === "POST") { state.subdomain = JSON.parse(body.toString()); return ok(state.subdomain); }
      if (p === `${sp}/schedules`) {
        if (req.method === "PUT") {
          state.crons = JSON.parse(body.toString()).map((s) => s.cron);
          if (cfg.onCron) await cfg.onCron(state);
        }
        return ok({ schedules: state.crons.map((cron) => ({ cron })) });
      }
      if (p === "/d1/database" && req.method === "GET") {
        if (cfg.d1ListStatus) return no(cfg.d1ListStatus);
        // the name query is a search: another database whose name contains it comes back too
        return ok([{ name: `${DB_NAME}-old`, uuid: "other-id" }, ...(state.db === null ? [] : [{ name: DB_NAME, uuid: DB_ID }])]);
      }
      if (p === "/d1/database" && req.method === "POST") {
        assert.equal(JSON.parse(body.toString()).name, DB_NAME);
        state.db = new DatabaseSync(":memory:");
        return ok({ name: DB_NAME, uuid: DB_ID });
      }
      if (p === `/d1/database/${DB_ID}` && req.method === "GET") {
        const created_at = cfg.createdAt === null ? undefined : cfg.createdAt ?? at(-(cfg.createdAgo ?? 5400));
        return ok(cfg.fileSize === null ? { uuid: DB_ID, created_at } : { uuid: DB_ID, created_at, file_size: cfg.fileSize ?? 20_000_000 });
      }
      if (p === `/d1/database/${DB_ID}/query` && req.method === "POST") {
        if (cfg.queryStatus) return no(cfg.queryStatus);
        const q = JSON.parse(body.toString());
        try {
          let results = [];
          if (/^\s*(SELECT|PRAGMA)/i.test(q.sql)) results = state.db.prepare(q.sql).all(...(q.params ?? []));
          else state.db.exec(q.sql);
          return ok([{ success: true, results }]);
        } catch (err) {
          return json(400, { success: false, errors: [{ message: String(err.message) }] });
        }
      }
      return no(404);
    });
  });
  await new Promise((r) => server.listen(0, "127.0.0.1", r));
  try {
    return await fn(`http://127.0.0.1:${server.address().port}`);
  } finally {
    await new Promise((r) => server.close(r));
  }
}

function run(file, args, base, repo, extra = {}) {
  const env = {
    PATH: process.env.PATH, HOME: process.env.HOME || tmpdir(),
    CF_ACCOUNT_ID: ACCOUNT, CF_API_TOKEN: TOKEN, CF_API_BASE: base, CF_DEPLOY_REPO: repo,
    CF_SAVE_DIR: mkdtempSync(join(tmpdir(), "cfcreate-save-")), LIVENESS_TIMEOUT_S: "1", LIVENESS_INTERVAL_S: "1",
    ...extra,
  };
  return new Promise((resolve) => {
    const p = spawn("bash", [file, ...args], { env });
    let out = "";
    p.stdout.on("data", (d) => (out += d));
    p.stderr.on("data", (d) => (out += d));
    p.on("close", (code) => resolve({ code, out }));
  });
}

// Writes are every non-GET request except D1 queries that only read.
const writes = (state) => state.requests.filter((r) => r.method !== "GET" && !(r.path.endsWith("/query") && /"sql":\s*"(SELECT|PRAGMA)/.test(r.body)));
const quiet = (out) => {
  for (const secret of [TOKEN, ACCOUNT, DB_ID, "127.0.0.1"]) assert.ok(!out.includes(secret), `output leaked ${secret.slice(0, 6)}...`);
};
const connectedRow = async (state) => insert(state.db, await workerRow(at(60), true));
const deafRow = async (state) => insert(state.db, await workerRow(at(-60), false));

// ── create ──────────────────────────────────────────────────────────
test("create: nothing exists, so database, table, Worker and cron are created and proven", async () => {
  const repo = makeRepo();
  const state = account();
  await withApi(state, { onCron: connectedRow }, async (base) => {
    const r = await run(CREATE, [], base, repo);
    assert.equal(r.code, 0, r.out);
    assert.equal(state.worker, V2);
    assert.deepEqual(state.metadata, { main_module: "worker.js", compatibility_date: "2026-11-01", bindings: [{ type: "d1", name: "DB", id: DB_ID }] });
    assert.deepEqual(state.crons, ["*/5 * * * *"]);
    assert.deepEqual(state.subdomain, { enabled: false, previews_enabled: false });
    assert.deepEqual(state.db.prepare("PRAGMA table_info(chunks)").all().map((c) => c.name), ["run_time", "chunk", "body"]);
    assert.ok(state.requests.every((q) => q.auth === `Bearer ${TOKEN}`));
    quiet(r.out);
    // a second run changes nothing and does not wait
    state.requests = [];
    const again = await run(CREATE, [], base, repo);
    assert.equal(again.code, 0, again.out);
    assert.deepEqual(writes(state), []);
    assert.match(again.out, /already|has stored connected rows/);
  });
});

test("create: an upload that does not create the Worker is exit 3 and names the one manual step", async () => {
  const state = account();
  await withApi(state, { noCreate: true }, async (base) => {
    const r = await run(CREATE, [], base, makeRepo());
    assert.equal(r.code, 3, r.out);
    assert.match(r.out, /was not created \(upload HTTP 404/);
    assert.match(r.out, /One manual step/);
    // the deploy guard refuses any content that was never committed, Hello World included
    assert.match(r.out, /paste .*cloudflare\/hl-trades-collector\/worker\.js/);
    assert.deepEqual(state.crons, []);
  });
});

test("create: anything existing that differs is exit 3 and nothing is written", async () => {
  const repo = makeRepo();
  const otherTable = new DatabaseSync(":memory:");
  otherTable.exec("CREATE TABLE chunks (run_time TEXT PRIMARY KEY, body TEXT)");
  const cases = [
    [existing({ binding: "another-database" }), /no D1 binding/],
    [existing({ crons: ["* * * * *"] }), /another cron trigger/],
    [existing({ db: otherTable }), /other columns/],
    [account({ worker: V2 }), /database does not/],
  ];
  for (const [state, message] of cases) {
    await withApi(state, {}, async (base) => {
      const r = await run(CREATE, [], base, repo);
      assert.equal(r.code, 3, r.out);
      assert.match(r.out, message);
      assert.deepEqual(writes(state), [], r.out);
    });
  }
});

test("create: a listing that fails creates nothing (exit 3)", async () => {
  const repo = makeRepo();
  for (const cfg of [{ listStatus: 500 }, { d1ListStatus: 403 }]) {
    const state = account();
    await withApi(state, cfg, async (base) => {
      const r = await run(CREATE, [], base, repo);
      assert.equal(r.code, 3, r.out);
      assert.deepEqual(writes(state), []);
    });
  }
});

test("create: a new Worker that runs but cannot connect is a FAIL; --prove stays red on a re-run", async () => {
  const repo = makeRepo();
  const state = account();
  await withApi(state, { onCron: deafRow }, async (base) => {
    const r = await run(CREATE, [], base, repo);
    assert.equal(r.code, 1, r.out);
    assert.match(r.out, /with or without a connection: 1/);
    assert.match(r.out, /FAIL: no row with trade messages/);
    state.requests = [];
    const again = await run(CREATE, ["--prove"], base, repo);
    assert.equal(again.code, 1, again.out);
    assert.deepEqual(writes(state), [], "--prove only reads");
  });
});

test("create: no row at all is a FAIL; a liveness query that fails is exit 3", async () => {
  const repo = makeRepo();
  await withApi(existing(), {}, async (base) => {
    const r = await run(CREATE, ["--prove"], base, repo);
    assert.equal(r.code, 1, r.out);
  });
  const state = account();
  const cfg = {};
  cfg.onCron = () => { cfg.queryStatus = 500; };
  await withApi(state, cfg, async (base) => {
    const r = await run(CREATE, [], base, repo);
    assert.equal(r.code, 3, r.out);
    assert.match(r.out, /liveness query failed/);
  });
});

test("create: --prove needs a row newer than its own start, and waits for one", async () => {
  const repo = makeRepo();
  const old = existing();
  insert(old.db, await workerRow(at(-600), true));
  await withApi(old, {}, async (base) => {
    const r = await run(CREATE, ["--prove"], base, repo);
    assert.equal(r.code, 1, r.out);
    assert.match(r.out, /FAIL: no row with trade messages/);
  });
  const late = existing();
  insert(late.db, await workerRow(at(-600), true));
  const fresh = await workerRow(at(60), true);
  await withApi(late, {}, async (base) => {
    const timer = setTimeout(() => insert(late.db, fresh), 1500);
    const r = await run(CREATE, ["--prove"], base, repo, { LIVENESS_TIMEOUT_S: "8" });
    clearTimeout(timer);
    assert.equal(r.code, 0, r.out);
    assert.match(r.out, /waiting up to/);
  });
});

test("create: an open socket that sends no trade, or rejects a subscription, is not proof", async () => {
  const repo = makeRepo();
  for (const how of ["silent", "error"]) {
    const state = account();
    await withApi(state, { onCron: async (s) => insert(s.db, await workerRow(at(60), how)) }, async (base) => {
      const r = await run(CREATE, [], base, repo);
      assert.equal(r.code, 1, `${how}: ${r.out}`);
    });
    const deploy = existing({ worker: V1 });
    insert(deploy.db, await workerRow(at(600), how));
    await withApi(deploy, {}, async (base) => {
      const r = await run(DEPLOY, ["--worker", "trades", "--mode", "deploy"], base, repo);
      assert.equal(r.code, 1, `${how}: ${r.out}`);
      assert.equal(deploy.worker, V1);
    });
  }
});

test("create: the first-run wait covers a slow cron start", () => {
  const text = readFileSync(CREATE, "utf8");
  const wait = Number(/LIVENESS_TIMEOUT_S:-(\d+)/.exec(text)[1]);
  assert.ok(wait >= 1800, `${wait} s`);
  const workflow = readFileSync(join(root, ".github", "workflows", "cloudflare-workers.yml"), "utf8");
  const job = Math.max(...[...workflow.matchAll(/timeout-minutes: (\d+)/g)].map((m) => Number(m[1])));
  assert.ok(job * 60 >= wait + 40 * 60, `job timeout ${job} min`);
});

test("create: a Worker that exists without a cron trigger gets it", async () => {
  const state = existing({ crons: [] });
  await withApi(state, { onCron: connectedRow }, async (base) => {
    const r = await run(CREATE, [], base, makeRepo());
    assert.equal(r.code, 0, r.out);
    assert.deepEqual(state.crons, ["*/5 * * * *"]);
    assert.deepEqual(writes(state).map((w) => w.method), ["PUT"]);
  });
});

test("create: a missing secret is exit 3 with no request; an argument is exit 2", async () => {
  const state = account();
  await withApi(state, {}, async (base) => {
    const r = await run(CREATE, [], base, makeRepo(), { CF_API_TOKEN: "" });
    assert.equal(r.code, 3, r.out);
    assert.equal(state.requests.length, 0);
    assert.equal((await run(CREATE, ["--force"], base, makeRepo())).code, 2);
  });
  assert.equal((await run(CREATE, [], "https://example.org/client/v4", makeRepo())).code, 2);
});

// ── deploy --worker trades ──────────────────────────────────────────
const DEPLOY_TRADES = ["--worker", "trades", "--mode", "deploy"];

test("deploy trades: the database is found by name, and a newer connected row passes", async () => {
  const state = existing({ worker: V1 });
  insert(state.db, await workerRow(at(600), true)); // a slot after the deploy
  await withApi(state, {}, async (base) => {
    const r = await run(DEPLOY, DEPLOY_TRADES, base, makeRepo());
    assert.equal(r.code, 0, r.out);
    assert.equal(state.worker, V2);
    quiet(r.out);
  });
});

test("deploy trades: a newer row without a connection, or only an older one, restores and fails", async () => {
  for (const [when, connected] of [[600, false], [-600, true]]) {
    const state = existing({ worker: V1 });
    insert(state.db, await workerRow(at(when), connected));
    await withApi(state, {}, async (base) => {
      const r = await run(DEPLOY, DEPLOY_TRADES, base, makeRepo());
      assert.equal(r.code, 1, r.out);
      assert.equal(state.worker, V1);
      assert.match(r.out, /DESTRUCTIVE: restoring/);
    });
  }
});

test("deploy trades: no database is exit 3 before any upload; verify never writes", async () => {
  const repo = makeRepo();
  const state = account({ worker: V1 });
  await withApi(state, {}, async (base) => {
    const r = await run(DEPLOY, DEPLOY_TRADES, base, repo);
    assert.equal(r.code, 3, r.out);
    assert.deepEqual(writes(state), []);
  });
  for (const [worker, code] of [[V2, 0], [V1, 1], [null, 3]]) {
    const s = existing({ worker });
    await withApi(s, {}, async (base) => {
      const r = await run(DEPLOY, ["--worker", "trades", "--mode", "verify"], base, repo);
      assert.equal(r.code, code, r.out);
      assert.deepEqual(writes(s), []);
    });
  }
});

// ── health gate ─────────────────────────────────────────────────────
async function health(rows, cfg = {}, state = existing()) {
  let chunk = 0;
  for (const [seconds, how] of rows) insert(state.db, await workerRow(at(seconds), how), chunk++);
  return withApi(state, cfg, async (base) => {
    const r = await run(HEALTH, [], base, makeRepo());
    assert.deepEqual(writes(state), [], "the health gate only reads");
    quiet(r.out);
    return r;
  });
}

// A state with one row in every cron slot of the last `seconds`, except where `skip(i)`. Each
// run_time is its slot plus `offset` seconds (Cloudflare fires 48 s past the grid, #1167), and
// the header's connected_at is run_time + `start` seconds, as a run that started on time writes.
async function filled({ seconds = 7200, how = true, skip = () => false, edit = (b) => b, connected = 330, offset = 48, start = 0.5 } = {}) {
  const state = existing();
  const row = await workerRow(at(-60), how);
  const now = Math.floor(Date.now() / 1000);
  let i = 0;
  for (let t = Math.ceil((now - seconds) / 300) * 300; t <= now; t += 300, i += 1) {
    const connectedAt = new Date((t + offset + start) * 1000).toISOString();
    const body = row.body
      .replace(/"connected_s":\d+,/, `"connected_s":${connected},`)
      .replace(/"connected_at":(null|"[^"]*"),/, `"connected_at":"${connectedAt}",`);
    if (!skip(i)) insert(state.db, { run_time: new Date((t + offset) * 1000).toISOString(), body: edit(body, i) });
  }
  return state;
}

// "N of M slots collected" of the printed summary: the allowance hides a one-slot error from
// the exit status, so the tests read the counts.
function slotCounts(out) {
  const m = /(\d+) of (\d+) slots collected/.exec(out);
  assert.ok(m, `no slot count in: ${out}`);
  return { good: Number(m[1]), expected: Number(m[2]) };
}

test("health: every slot collected and a small database pass", async () => {
  const r = await health([], {}, await filled());
  assert.equal(r.code, 0, r.out);
  assert.match(r.out, /PASS/);
  const { good, expected } = slotCounts(r.out);
  assert.equal(good, expected, r.out);
});

test("health: runs off the grid by any offset are all counted (no spurious miss)", async () => {
  for (const offset of [0, 48, 299]) {
    const r = await health([], {}, await filled({ offset }));
    assert.equal(r.code, 0, r.out);
    const { good, expected } = slotCounts(r.out);
    assert.equal(good, expected, `offset ${offset}: ${r.out}`);
  }
});

test("health: a slot whose only run started late, or never connected, is not collected", async () => {
  // offset 0 as well: at offset 48 the old grid-equality SQL already lost one slot, which would hide this one
  for (const offset of [0, 48]) {
    const late = await health([], {}, await filled({ offset, edit: (b, i) => (i === 17 ? b.replace(/"connected_at":"([^"]*)",/, (m, t) => `"connected_at":"${new Date(Date.parse(t) + 1200_000).toISOString()}",`) : b) }));
    const l = slotCounts(late.out);
    assert.equal(l.good, l.expected - 1, `late, offset ${offset}: ${late.out}`);
    const never = await health([], {}, await filled({ offset, edit: (b, i) => (i === 17 ? b.replace(/"connected_at":"[^"]*",/, '"connected_at":null,') : b) }));
    const n = slotCounts(never.out);
    assert.equal(n.good, n.expected - 1, `never connected, offset ${offset}: ${never.out}`);
  }
});

test("health: one collected run an hour is a FAIL", async () => {
  const state = await filled({ seconds: 90000, skip: (i) => i % 12 !== 0 });
  const newest = await workerRow(at(-30), true);
  insert(state.db, newest, 7);
  const r = await health([], { createdAgo: 200000 }, state);
  assert.equal(r.code, 1, r.out);
  assert.match(r.out, /FAIL: only \d+ of 2\d\d slots/);
});

test("health: the allowance covers a few lost slots, not more", async () => {
  const some = await health([], { createdAgo: 200000 }, await filled({ seconds: 90000, skip: (i) => i === 40 || i === 80 }));
  assert.equal(some.code, 0, some.out);
  const many = await health([], { createdAgo: 200000 }, await filled({ seconds: 90000, skip: (i) => i >= 40 && i < 50 }));
  assert.equal(many.code, 1, many.out);
});

test("health: runs that never wrote their final row are counted as missed", async () => {
  const state = await filled({ edit: (b, i) => (i % 3 === 0 ? b.replace('"final":true,', '"final":false,') : b) });
  const r = await health([], {}, state);
  assert.equal(r.code, 1, r.out);
  assert.match(r.out, /[1-9]\d* never wrote their final row/);
});

test("health: a slot connected under 300 s, or that dropped a message, is not collected", async () => {
  const brief = await health([], {}, await filled({ connected: 5 }));
  assert.equal(brief.code, 1, brief.out);
  assert.match(brief.out, /FAIL: only 0 of/);
  const lossy = await health([], {}, await filled({ edit: (b) => b.replace('"dropped":0,', '"dropped":3,') }));
  assert.equal(lossy.code, 1, lossy.out);
  assert.match(lossy.out, /FAIL: only 0 of/);
  const edge = await health([], {}, await filled({ connected: 300 }));
  assert.equal(edge.code, 0, edge.out);
});

test("health: a server error message turns it red", async () => {
  const state = await filled();
  insert(state.db, await workerRow(at(-120), "error"), 9);
  const r = await health([], {}, state);
  assert.equal(r.code, 1, r.out);
  assert.match(r.out, /error message/);
});

test("health: each limit turns it red", async () => {
  const cases = [
    [await health([[-3900, true]]), /newest chunk is 6\d minutes old/],
    [await health([[-7200, true], [-300, false]]), /newest chunk with trade messages is 1\d\d minutes old/],
    [await health([[-300, true]], { fileSize: 300_000_001 }), /holds 300 MB/],
    [await health([]), /there is no chunk/],
    [await health([[-300, "silent"]]), /there is no .*trade messages/],
    [await health([], {}, account()), /does not exist/],
  ];
  for (const [r, message] of cases) {
    assert.equal(r.code, 1, r.out);
    assert.match(r.out, message);
  }
});

test("health: what cannot be read is exit 3, and a FAIL outranks it", async () => {
  const unsized = await health([], { fileSize: null }, await filled());
  assert.equal(unsized.code, 3, unsized.out);
  assert.match(unsized.out, /size could not be read/);
  const undated = await health([], { createdAt: null }, await filled());
  assert.equal(undated.code, 3, undated.out);
  assert.match(undated.out, /creation time/);
  const young = await health([[-30, true]], { createdAgo: 600 });
  assert.equal(young.code, 3, young.out);
  assert.match(young.out, /no slot is due yet/);
  const noQuery = await health([], { queryStatus: 500 });
  assert.equal(noQuery.code, 3, noQuery.out);
  assert.match(noQuery.out, /chunks table could not be read/);
  const noList = await health([], { d1ListStatus: 500 });
  assert.equal(noList.code, 3, noList.out);
  const both = await health([[-7200, true]], { fileSize: null });
  assert.equal(both.code, 1, both.out);
});

// ── the workflow's trade collector step, run as written ─────────────
// The `run:` block of the step "Trade collector" of cloudflare-workers.yml.
function tradesStep() {
  const lines = readFileSync(join(root, ".github", "workflows", "cloudflare-workers.yml"), "utf8").split("\n");
  const from = lines.findIndex((l) => l.trim() === "- name: Trade collector");
  const start = lines.findIndex((l, i) => i > from && l.trim() === "run: |") + 1;
  const indent = lines[start].length - lines[start].trimStart().length;
  const out = [];
  for (let i = start; i < lines.length && (lines[i].trim() === "" || lines[i].startsWith(" ".repeat(indent))); i += 1) out.push(lines[i].slice(indent));
  return out.join("\n");
}

// A repo as CI has it: the collector's history (V1 then V2) and the scripts. `bookOnly` adds
// a last commit that touches only another collector.
function ciRepo({ bookOnly = false } = {}) {
  const repo = makeRepo();
  mkdirSync(join(repo, "scripts"));
  for (const f of readdirSync(join(root, "scripts"))) if (/^cf_.*\.(sh|py)$/.test(f)) copyFileSync(script(f), join(repo, "scripts", f));
  if (bookOnly) {
    mkdirSync(join(repo, "cloudflare", "hl-book-collector"));
    writeFileSync(join(repo, "cloudflare", "hl-book-collector", "worker.js"), "// book\n");
    git(repo, "add", "cloudflare/hl-book-collector");
    git(repo, "commit", "-q", "-m", "book only");
  }
  return repo;
}

function runStep(base, repo, extra = {}) {
  const dir = mkdtempSync(join(tmpdir(), "cfcreate-step-"));
  const file = join(dir, "step.sh");
  const output = join(dir, "output");
  writeFileSync(file, tradesStep());
  writeFileSync(output, "");
  const rev = (r) => git(repo, "rev-parse", r).toString().trim();
  const env = {
    PATH: process.env.PATH, HOME: process.env.HOME || tmpdir(), MODE: "deploy", EVENT: "push", BEFORE: rev("HEAD~1"), SHA: rev("HEAD"),
    CF_ACCOUNT_ID: ACCOUNT, CF_API_TOKEN: TOKEN, CF_API_BASE: base, CF_DEPLOY_REPO: repo, RUNNER_TEMP: dir, GITHUB_OUTPUT: output,
    LIVENESS_TIMEOUT_S: "1", LIVENESS_INTERVAL_S: "1", ...extra,
  };
  return new Promise((resolve) => {
    const p = spawn("bash", ["-e", file], { env, cwd: repo });
    let out = "";
    p.stdout.on("data", (d) => (out += d));
    p.stderr.on("data", (d) => (out += d));
    p.on("close", () => resolve({ code: Number(/code=(\d+)/.exec(readFileSync(output, "utf8"))?.[1]), out }));
  });
}

test("broken Worker exists, repo has a new worker.js: it is uploaded and proves itself", async () => {
  for (const event of ["push", "workflow_dispatch"]) {
    const state = existing({ worker: V1 });
    await withApi(state, { onContent: async (s) => insert(s.db, await workerRow(at(600), true)) }, async (base) => {
      const r = await runStep(base, ciRepo(), { EVENT: event });
      assert.equal(state.worker, V2, r.out);
      assert.equal(r.code, 0, r.out);
    });
  }
});

test("broken Worker exists, the new worker.js is broken too: red, and the previous content is back", async () => {
  const state = existing({ worker: V1 });
  await withApi(state, {}, async (base) => {
    const r = await runStep(base, ciRepo());
    assert.equal(r.code, 1, r.out);
    assert.equal(state.worker, V1);
    assert.match(r.out, /upload: HTTP 200/);
  });
});

test("broken Worker equals the repo file: a push of its own files stays red", async () => {
  const state = existing({ worker: V2 });
  await withApi(state, {}, async (base) => {
    const r = await runStep(base, ciRepo());
    assert.equal(r.code, 1, r.out);
    assert.match(r.out, /FAIL: no row with trade messages/);
  });
});

test("another collector's push is neither slowed nor turned red by an unproven trade Worker", async () => {
  const state = existing({ worker: V2 });
  await withApi(state, {}, async (base) => {
    const r = await runStep(base, ciRepo({ bookOnly: true }), { LIVENESS_TIMEOUT_S: "30" });
    assert.equal(r.code, 0, r.out);
    assert.doesNotMatch(r.out, /waiting up to/);
    assert.deepEqual(writes(state), []);
  });
});

test("another collector's push does not upload over a rolled-back trade Worker", async () => {
  const state = existing({ worker: V1 });
  await withApi(state, {}, async (base) => {
    const r = await runStep(base, ciRepo({ bookOnly: true }));
    assert.equal(r.code, 0, r.out);
    assert.equal(state.worker, V1);
    assert.deepEqual(writes(state), [], r.out);
  });
});

test("another collector's push still creates a missing trade Worker", async () => {
  const state = account({ db: newDb() });
  await withApi(state, { onCron: connectedRow }, async (base) => {
    const r = await runStep(base, ciRepo({ bookOnly: true }));
    assert.equal(r.code, 0, r.out);
    assert.equal(state.worker, V2);
    assert.deepEqual(state.crons, ["*/5 * * * *"]);
  });
});

test("an object that is not ours is never overwritten by the step", async () => {
  const state = existing({ worker: "// someone else's code\n" });
  await withApi(state, {}, async (base) => {
    const r = await runStep(base, ciRepo());
    assert.equal(r.code, 3, r.out);
    assert.equal(state.worker, "// someone else's code\n");
  });
});
