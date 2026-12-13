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
import { mkdtempSync, mkdirSync, writeFileSync, readFileSync, copyFileSync } from "node:fs";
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

// One stored row, written by the real worker.js against a fake websocket (or none at all).
async function workerRow(runTime, connected) {
  const copy = join(mkdtempSync(join(tmpdir(), "cfcreate-worker-")), "worker.mjs");
  writeFileSync(copy, V2);
  const worker = (await import(pathToFileURL(copy).href)).default;
  const realFetch = globalThis.fetch;
  const realError = console.error;
  let body = null;
  globalThis.fetch = async () => {
    if (!connected) return { status: 429 };
    return { status: 101, webSocket: { accept() {}, send() {}, close() {}, addEventListener() {} } };
  };
  console.error = () => {};
  try {
    await worker.scheduled(
      { scheduledTime: Date.parse(runTime) },
      { HOLD_MS: 5, RECONNECT_DELAYS_MS: [0, 100], DB: { prepare: () => ({ bind: (...a) => ({ run: async () => { body = a[2]; return { meta: { changes: 1 } }; } }) }) } },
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
        return ok(cfg.fileSize === null ? { uuid: DB_ID } : { uuid: DB_ID, file_size: cfg.fileSize ?? 20_000_000 });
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
const connectedRow = async (state) => insert(state.db, await workerRow(at(-60), true));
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

test("create: a Worker that runs but cannot connect is a FAIL, also on a re-run", async () => {
  const repo = makeRepo();
  const state = account();
  await withApi(state, { onCron: deafRow }, async (base) => {
    const r = await run(CREATE, [], base, repo);
    assert.equal(r.code, 1, r.out);
    assert.match(r.out, /with or without a connection: 1/);
    assert.match(r.out, /FAIL: no connected row/);
    const again = await run(CREATE, [], base, repo);
    assert.equal(again.code, 1, again.out);
  });
});

test("create: no row at all is a FAIL; a liveness query that fails is exit 3", async () => {
  const repo = makeRepo();
  await withApi(existing(), {}, async (base) => {
    const r = await run(CREATE, [], base, repo);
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
  for (const [seconds, connected] of rows) insert(state.db, await workerRow(at(seconds), connected), chunk++);
  return withApi(state, cfg, async (base) => {
    const r = await run(HEALTH, [], base, makeRepo());
    assert.deepEqual(writes(state), [], "the health gate only reads");
    quiet(r.out);
    return r;
  });
}

test("health: recent connected chunks and a small database pass", async () => {
  const r = await health([[-7200, true], [-300, true]]);
  assert.equal(r.code, 0, r.out);
  assert.match(r.out, /PASS/);
});

test("health: each limit turns it red", async () => {
  const cases = [
    [await health([[-3900, true]]), /newest chunk is 6\d minutes old/],
    [await health([[-7200, true], [-300, false]]), /newest chunk with a connection is 1\d\d minutes old/],
    [await health([[-300, true]], { fileSize: 300_000_001 }), /holds 300 MB/],
    [await health([]), /there is no chunk/],
    [await health([[-300, false]]), /there is no .*connection/],
    [await health([], {}, account()), /does not exist/],
  ];
  for (const [r, message] of cases) {
    assert.equal(r.code, 1, r.out);
    assert.match(r.out, message);
  }
});

test("health: what cannot be read is exit 3, and a FAIL outranks it", async () => {
  const unsized = await health([[-300, true]], { fileSize: null });
  assert.equal(unsized.code, 3, unsized.out);
  assert.match(unsized.out, /size could not be read/);
  const noQuery = await health([], { queryStatus: 500 });
  assert.equal(noQuery.code, 3, noQuery.out);
  assert.match(noQuery.out, /chunks table could not be read/);
  const noList = await health([], { d1ListStatus: 500 });
  assert.equal(noList.code, 3, noList.out);
  const both = await health([[-7200, true]], { fileSize: null });
  assert.equal(both.code, 1, both.out);
});
