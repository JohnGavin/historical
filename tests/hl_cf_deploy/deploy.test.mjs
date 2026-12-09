// Tests of scripts/cf_worker_deploy.sh against a fake Cloudflare API (a local HTTP server).
// No network, no real account: the script is pointed at the stub through CF_API_BASE, and at a
// scratch git repository through CF_DEPLOY_REPO (the guard reads git history).
//
// Run: node --test tests/hl_cf_deploy/deploy.test.mjs

import { test } from "node:test";
import assert from "node:assert/strict";
import http from "node:http";
import { spawn, execFileSync } from "node:child_process";
import { mkdtempSync, mkdirSync, writeFileSync, readFileSync, readdirSync } from "node:fs";
import { createHash } from "node:crypto";
import { tmpdir } from "node:os";
import { join, dirname } from "node:path";
import { fileURLToPath } from "node:url";

const SCRIPT = join(dirname(fileURLToPath(import.meta.url)), "..", "..", "scripts", "cf_worker_deploy.sh");
const ACCOUNT = "acct0123456789abcdef";
const TOKEN = "tok-SECRET-0123456789";
const NAME = "stub-worker-name";
// worker.js carries the collector string the book's liveness query looks for (one home).
const V1 = '// version one\nconst row = {\n  collector: "cf-2",\n};\nexport default { async scheduled() {} };\n';
const V2 = '// version two\nconst row = {\n  collector: "cf-2",\n};\nexport default { async scheduled() { /* new */ } };\n';
const EDITED = "// edited in the dashboard\n";

const git = (cwd, ...args) =>
  execFileSync("git", ["-c", "core.hooksPath=/dev/null", "-c", "commit.gpgsign=false", "-c", "user.name=t", "-c", "user.email=t@example.invalid", ...args], { cwd, stdio: "pipe" });

// A scratch repo with worker.js history V1 then V2 for both Workers, and wrangler.toml for the book.
function makeRepo(v1 = V1, v2 = V2) {
  const repo = mkdtempSync(join(tmpdir(), "cfdeploy-repo-"));
  git(repo, "init", "-q", "-b", "main");
  for (const [dir, v] of [["hl-book-collector", v1], ["hl-ctx-collector", v1]]) {
    mkdirSync(join(repo, "cloudflare", dir), { recursive: true });
    writeFileSync(join(repo, "cloudflare", dir, "worker.js"), v);
  }
  writeFileSync(join(repo, "cloudflare", "hl-book-collector", "wrangler.toml"), `name = "${NAME}"\nmain = "worker.js"\n`);
  git(repo, "add", "-A");
  git(repo, "commit", "-q", "-m", "v1");
  for (const dir of ["hl-book-collector", "hl-ctx-collector"]) writeFileSync(join(repo, "cloudflare", dir, "worker.js"), v2);
  git(repo, "add", "-A");
  git(repo, "commit", "-q", "-m", "v2");
  return repo;
}

// The read reply of the real API is multipart/form-data: boundary line, a Content-Disposition
// header (CRLF line ends), a blank line, the file bytes, CRLF, the closing boundary, CRLF.
// BOUNDARY is the one of the saved real reply (fixtures/multipart_reply.bin).
const BOUNDARY = "9ff5cbfe3f738aa2a1829f32f406e9698220030bf445d87b85f18c525eb1";
const multipartReply = (content) =>
  Buffer.from(`--${BOUNDARY}\r\nContent-Disposition: form-data; name="worker.js"\r\n\r\n${content}\r\n--${BOUNDARY}--\r\n`, "utf8");

// The multipart `worker.js` part of a PUT body.
function uploadedFile(buf, contentType) {
  const m = /boundary=(.+)$/.exec(contentType || "");
  if (!m) return null;
  const parts = buf.toString("utf8").split("--" + m[1]);
  for (const p of parts) {
    if (/filename="worker\.js"/.test(p)) {
      const body = p.slice(p.indexOf("\r\n\r\n") + 4);
      return body.replace(/\r\n$/, "");
    }
  }
  return null;
}

// `cfg`: content (deployed), scripts (ids on the account), getStatus, put ("apply" | "ignore" |
// "corrupt-first"), d1n (rows newer than the deploy), kv (key names), d1Status.
async function withApi(cfg, fn) {
  const state = { content: cfg.content, requests: [], puts: 0 };
  const server = http.createServer((req, res) => {
    const chunks = [];
    req.on("data", (c) => chunks.push(c));
    req.on("end", () => {
      const body = Buffer.concat(chunks);
      const url = new URL(req.url, "http://x");
      state.requests.push({ method: req.method, path: url.pathname, query: url.search, auth: req.headers.authorization, body: body.toString("utf8").slice(0, 2000) });
      const json = (status, obj) => { res.writeHead(status, { "content-type": "application/json" }); res.end(JSON.stringify(obj)); };
      const pre = `/accounts/${ACCOUNT}`;
      if (req.method === "GET" && url.pathname === `${pre}/workers/scripts`) {
        return json(200, { success: true, result: (cfg.scripts ?? [NAME]).map((id) => ({ id })) });
      }
      const getScript = req.method === "GET" ? /^\/accounts\/[^/]+\/workers\/scripts\/([^/]+)$/.exec(url.pathname) : null;
      if (getScript && url.pathname.startsWith(pre)) {
        const id = getScript[1];
        if (id !== NAME && !(cfg.others && id in cfg.others) && !(cfg.multiModule && id in cfg.multiModule)) { res.writeHead(404); return res.end("{}"); }
        if (id === NAME && (cfg.getStatus ?? 200) !== 200) { res.writeHead(cfg.getStatus); return res.end("{}"); }
        const content = id === NAME ? state.content : cfg.others?.[id];
        const modules = id === NAME ? cfg.multiTarget : cfg.multiModule?.[id]; // [[name, text], ...]
        if (modules) {
          const body = modules.map(([n, t]) => `--${BOUNDARY}\r\nContent-Disposition: form-data; name="${n}"\r\n\r\n${t}\r\n`).join("") + `--${BOUNDARY}--\r\n`;
          res.writeHead(200, { "content-type": `multipart/form-data; boundary=${BOUNDARY}` });
          return res.end(body);
        }
        if (cfg.multipart) {
          res.writeHead(200, { "content-type": `multipart/form-data; boundary=${BOUNDARY}` });
          return res.end(multipartReply(content));
        }
        res.writeHead(200, { "content-type": "application/javascript" });
        return res.end(content);
      }
      if (req.method === "PUT" && url.pathname === `${pre}/workers/scripts/${NAME}/content`) {
        state.puts += 1;
        const file = uploadedFile(body, req.headers["content-type"]);
        const mode = cfg.put ?? "apply";
        if (mode === "apply") state.content = file;
        else if (mode === "corrupt-first" && state.puts === 1) state.content = file + "// tampered\n";
        else if (mode === "corrupt-first") state.content = file;
        return json(200, { success: true });
      }
      if (req.method === "POST" && url.pathname.startsWith(`${pre}/d1/database/`) && url.pathname.endsWith("/query")) {
        state.d1Queries = (state.d1Queries ?? 0) + 1;
        // d1Seq: answers per query in order ("500" fails, "none" = no new row, "slot" = a new row); the last one repeats
        if (cfg.d1Seq) {
          const a = cfg.d1Seq[Math.min(state.d1Queries, cfg.d1Seq.length) - 1];
          if (a === "500") { res.writeHead(500); return res.end("{}"); }
          state.liveBody = body.toString("utf8");
          return json(200, { success: true, result: [{ success: true, results: [{ n: a === "slot" ? 1 : 0 }] }] });
        }
        // d1First: the FIRST query answers "no new row" (200), every later one fails with this status
        if (cfg.d1First !== undefined && state.d1Queries > 1) { res.writeHead(cfg.d1First); return res.end("{}"); }
        if (cfg.d1First === undefined && (cfg.d1Status ?? 200) !== 200) { res.writeHead(cfg.d1Status); return res.end("{}"); }
        state.liveBody = body.toString("utf8");
        return json(200, { success: true, result: [{ success: true, results: [{ n: cfg.d1First !== undefined ? 0 : (cfg.d1n ?? 0) }] }] });
      }
      if (req.method === "GET" && url.pathname.includes("/storage/kv/namespaces/") && url.pathname.endsWith("/keys")) {
        return json(200, { success: true, result: (cfg.kv ?? []).map((name) => ({ name })) });
      }
      res.writeHead(404);
      res.end("{}");
    });
  });
  await new Promise((r) => server.listen(0, "127.0.0.1", r));
  try {
    return await fn(`http://127.0.0.1:${server.address().port}`, state);
  } finally {
    await new Promise((r) => server.close(r));
  }
}

function run(args, base, repo, extra = {}) {
  const save = mkdtempSync(join(tmpdir(), "cfdeploy-save-"));
  const env = {
    PATH: process.env.PATH, HOME: process.env.HOME || tmpdir(),
    CF_ACCOUNT_ID: ACCOUNT, CF_API_TOKEN: TOKEN, CF_D1_DATABASE_ID: "d1id0123", CF_KV_NAMESPACE_ID: "kvid0123",
    CF_API_BASE: base, CF_DEPLOY_REPO: repo, CF_SAVE_DIR: save, LIVENESS_TIMEOUT_S: "2", LIVENESS_INTERVAL_S: "1",
    ...extra,
  };
  for (const k of Object.keys(extra)) if (extra[k] === null) delete env[k];
  return new Promise((resolve) => {
    const p = spawn("bash", [SCRIPT, ...args], { env });
    let out = "";
    p.stdout.on("data", (d) => (out += d));
    p.stderr.on("data", (d) => (out += d));
    p.on("close", (code) => resolve({ code, out, save }));
  });
}

const DEPLOY_BOOK = ["--worker", "book", "--mode", "deploy"];
const puts = (state) => state.requests.filter((r) => r.method === "PUT");
const quiet = (out) => {
  for (const secret of [TOKEN, ACCOUNT, NAME, "127.0.0.1", "d1id0123", "kvid0123"]) {
    assert.ok(!out.includes(secret), `output leaked ${secret.slice(0, 6)}...`);
  }
};

test("the deployed content is an older committed version: it is uploaded, read back, and a new D1 row passes", async () => {
  const repo = makeRepo();
  await withApi({ content: V1, d1n: 1 }, async (base, state) => {
    const r = await run(DEPLOY_BOOK, base, repo);
    assert.equal(r.code, 0, r.out);
    assert.equal(puts(state).length, 1);
    assert.equal(state.content, V2);
    assert.match(r.out, /read-back equals the repo file/);
    assert.equal(readFileSync(join(r.save, "previous_book.js"), "utf8"), V1); // the recovery copy
    assert.ok(state.requests.every((q) => q.auth === `Bearer ${TOKEN}`));
    quiet(r.out);
  });
});

test("guard: deployed content that matches no committed version exits 3 and uploads nothing", async () => {
  const repo = makeRepo();
  await withApi({ content: EDITED, d1n: 1 }, async (base, state) => {
    const r = await run(DEPLOY_BOOK, base, repo);
    assert.equal(r.code, 3, r.out);
    assert.equal(puts(state).length, 0);
    assert.equal(state.content, EDITED);
    quiet(r.out);
  });
});

test("guard: the other Worker's code (a different file's history) is refused too", async () => {
  const repo = makeRepo();
  // the ctx Worker's V1 equals the book's V1 here, so use content that is in neither history
  await withApi({ content: "// ctx code in the book worker\n" }, async (base, state) => {
    const r = await run(DEPLOY_BOOK, base, repo);
    assert.equal(r.code, 3, r.out);
    assert.equal(puts(state).length, 0);
  });
});

test("equal: the deployed content already equals the repo file, so nothing is uploaded and no poll runs", async () => {
  const repo = makeRepo();
  await withApi({ content: V2 }, async (base, state) => {
    const r = await run(DEPLOY_BOOK, base, repo);
    assert.equal(r.code, 0, r.out);
    assert.match(r.out, /SKIP/);
    assert.equal(puts(state).length, 0);
    assert.equal(state.requests.filter((q) => q.method === "POST").length, 0);
  });
});

test("read-back mismatch: the saved content is restored and the exit is 1", async () => {
  const repo = makeRepo();
  await withApi({ content: V1, put: "corrupt-first", d1n: 1 }, async (base, state) => {
    const r = await run(DEPLOY_BOOK, base, repo);
    assert.equal(r.code, 1, r.out);
    assert.equal(puts(state).length, 2); // the upload and the restore
    assert.equal(state.content, V1);
    assert.match(r.out, /DESTRUCTIVE: restoring/);
    assert.match(r.out, /restore: the read-back equals the saved content/);
    quiet(r.out);
  });
});

test("an upload that changes nothing is a failure (1) and is not 'restored'", async () => {
  const repo = makeRepo();
  await withApi({ content: V1, put: "ignore" }, async (base, state) => {
    const r = await run(DEPLOY_BOOK, base, repo);
    assert.equal(r.code, 1, r.out);
    assert.equal(puts(state).length, 1);
    assert.match(r.out, /no effect/);
  });
});

test("liveness: no new D1 row within the window restores the previous content and exits 1", async () => {
  const repo = makeRepo();
  await withApi({ content: V1, d1n: 0 }, async (base, state) => {
    const r = await run(DEPLOY_BOOK, base, repo);
    assert.equal(r.code, 1, r.out);
    assert.equal(puts(state).length, 2);
    assert.equal(state.content, V1);
    const q = state.requests.find((x) => x.method === "POST");
    assert.match(q.body, /collector/); // asks for collector cf-2 rows newer than the deploy
    assert.match(q.body, /\d{4}-\d\d-\d\dT\d\d:\d\d:\d\d\.000Z/);
  });
});

test("liveness: a D1 query that keeps failing is INDETERMINATE (3), not a pass and not a restore", async () => {
  const repo = makeRepo();
  await withApi({ content: V1, d1Status: 500 }, async (base, state) => {
    const r = await run(DEPLOY_BOOK, base, repo);
    assert.equal(r.code, 3, r.out);
    assert.equal(puts(state).length, 1);
  });
});

test("exists check: a Worker that cannot be read (404) exits 3, nothing is created or uploaded", async () => {
  const repo = makeRepo();
  await withApi({ content: V1, getStatus: 404 }, async (base, state) => {
    const r = await run(DEPLOY_BOOK, base, repo);
    assert.equal(r.code, 3, r.out);
    assert.equal(puts(state).length, 0);
  });
});

test("ctx: the Worker is the one whose content is a committed version; none, two or an unreadable one exit 3", async () => {
  const repo = makeRepo();
  const args = ["--worker", "ctx", "--mode", "deploy"];
  await withApi({ content: V1, scripts: [], kv: [] }, async (base, state) => {
    assert.equal((await run(args, base, repo)).code, 3); // no script at all
    assert.equal(puts(state).length, 0);
  });
  await withApi({ content: EDITED, scripts: [NAME, "another-worker"], others: { "another-worker": "// unrelated\n" } }, async (base, state) => {
    const r = await run(args, base, repo);
    assert.equal(r.code, 3, r.out); // two scripts, none a committed version
    assert.match(r.out, /found 0 among 2/);
    assert.equal(puts(state).length, 0);
  });
  await withApi({ content: V1, scripts: [NAME, "another-worker"], others: { "another-worker": V2 } }, async (base, state) => {
    const r = await run(args, base, repo);
    assert.equal(r.code, 3, r.out); // two scripts, both committed versions
    assert.match(r.out, /found 2 among 2/);
    assert.equal(puts(state).length, 0);
  });
  await withApi({ content: V1, scripts: [NAME, "another-worker"], others: {} }, async (base, state) => {
    const r = await run(args, base, repo);
    assert.equal(r.code, 3, r.out); // the second script cannot be read
    assert.equal(puts(state).length, 0);
  });
  const tomorrow = new Date(Date.now() + 86400000).toISOString().slice(0, 10);
  await withApi({ content: V1, scripts: [NAME], kv: [`ctx/${tomorrow}/0000`] }, async (base, state) => {
    const r = await run(args, base, repo);
    assert.equal(r.code, 0, r.out);
    assert.equal(state.content, V2);
    quiet(r.out);
  });
});

test("ctx: with an unrelated second Worker on the account, the matching one is resolved (multipart reads)", async () => {
  const repo = makeRepo();
  const tomorrow = new Date(Date.now() + 86400000).toISOString().slice(0, 10);
  await withApi({ content: V1, multipart: true, scripts: ["another-worker", NAME], others: { "another-worker": "// unrelated\n" }, kv: [`ctx/${tomorrow}/0000`] }, async (base, state) => {
    const r = await run(["--worker", "ctx", "--mode", "deploy"], base, repo);
    assert.equal(r.code, 0, r.out);
    assert.equal(state.content, V2);
    quiet(r.out);
  });
});

test("multipart read: the main module is extracted, so the guard matches, the upload happens and the restore copy is the extracted file", async () => {
  const repo = makeRepo();
  await withApi({ content: V1, multipart: true, d1n: 1 }, async (base, state) => {
    const r = await run(DEPLOY_BOOK, base, repo);
    assert.equal(r.code, 0, r.out);
    assert.equal(puts(state).length, 1);
    assert.equal(state.content, V2);
    assert.match(r.out, /read-back equals the repo file/);
    assert.equal(readFileSync(join(r.save, "previous_book.js"), "utf8"), V1);
    assert.deepEqual(readdirSync(r.save), ["previous_book.js"], "the raw reply is never saved");
    quiet(r.out);
  });
});

test("multipart read: equal to the repo file is skipped (nothing uploaded)", async () => {
  const repo = makeRepo();
  await withApi({ content: V2, multipart: true }, async (base, state) => {
    const r = await run(DEPLOY_BOOK, base, repo);
    assert.equal(r.code, 0, r.out);
    assert.match(r.out, /SKIP/);
    assert.equal(puts(state).length, 0);
  });
});

test("multipart read with the wrong content: exit 3 and nothing is uploaded", async () => {
  const repo = makeRepo();
  await withApi({ content: EDITED, multipart: true, d1n: 1 }, async (base, state) => {
    const r = await run(DEPLOY_BOOK, base, repo);
    assert.equal(r.code, 3, r.out);
    assert.match(r.out, /nomatch/);
    assert.equal(puts(state).length, 0);
    assert.equal(state.content, EDITED);
  });
});

test("multipart read: CRLF inside and at the end of the file survive byte for byte", async () => {
  const crlf1 = '// v1\r\n  collector: "cf-2",\r\nexport default {};\r\n';
  const crlf2 = '// v2\r\n  collector: "cf-2",\r\nexport default { a: 1 };\r\n\r\n';
  const repo = makeRepo(crlf1, crlf2);
  await withApi({ content: crlf1, multipart: true, d1n: 1 }, async (base, state) => {
    const r = await run(DEPLOY_BOOK, base, repo);
    assert.equal(r.code, 0, r.out);
    assert.equal(state.content, crlf2);
    assert.equal(readFileSync(join(r.save, "previous_book.js"), "utf8"), crlf1);
  });
});

test("multipart read: a reply that cannot be parsed is exit 3 and nothing is uploaded", async () => {
  const repo = makeRepo();
  // a server that answers a multipart Content-Type but a body with no closing boundary
  const server = http.createServer((req, res) => {
    req.resume();
    if (req.method === "GET") {
      res.writeHead(200, { "content-type": `multipart/form-data; boundary=${BOUNDARY}` });
      return res.end(`--${BOUNDARY}\r\nContent-Disposition: form-data; name="worker.js"\r\n\r\n${V1}`);
    }
    res.writeHead(500); res.end("{}");
  });
  await new Promise((r) => server.listen(0, "127.0.0.1", r));
  try {
    const r = await run(DEPLOY_BOOK, `http://127.0.0.1:${server.address().port}`, repo);
    assert.equal(r.code, 3, r.out);
    assert.match(r.out, /could not be parsed/);
  } finally {
    await new Promise((r) => server.close(r));
  }
});

test("the real saved reply (fixtures/multipart_reply.bin) is read: its main module is the committed file", async () => {
  const fx = readFileSync(join(dirname(SCRIPT), "..", "tests", "hl_cf_deploy", "fixtures", "multipart_reply.bin"));
  const text = fx.toString("utf8");
  const start = text.indexOf("\r\n\r\n") + 4;
  const end = text.lastIndexOf(`\r\n--${BOUNDARY}--`);
  const extracted = text.slice(start, end);
  assert.equal(createHash("sha256").update(extracted).digest("hex"), "8ab0265be4765a258a46aae612eef4f09d9cbfb559197e6b0071b7d20674d6cf");
  assert.equal(multipartReply(extracted).toString("utf8"), text); // the fake speaks the real format
  assert.ok(!/(^|[^A-Za-z])(acct|account)[ _]?id/i.test(text)); // only our own public code
  const repo = makeRepo(extracted, V2);
  await withApi({ content: extracted, multipart: true, d1n: 1 }, async (base, state) => {
    const r = await run(DEPLOY_BOOK, base, repo);
    assert.equal(r.code, 0, r.out);
    assert.match(r.out, /deployed sha256: 8ab0265be4765a258a46aae612eef4f09d9cbfb559197e6b0071b7d20674d6cf/);
    assert.deepEqual(readdirSync(r.save), ["previous_book.js"], "the raw reply is never saved");
    assert.equal(readFileSync(join(r.save, "previous_book.js"), "utf8"), extracted);
    assert.equal(state.content, V2);
  });
});

test("ctx: a KV key older than the deploy is not liveness; the previous content is restored", async () => {
  const repo = makeRepo();
  await withApi({ content: V1, scripts: [NAME], kv: ["ctx/2020-01-01/0000"] }, async (base, state) => {
    const r = await run(["--worker", "ctx", "--mode", "deploy"], base, repo);
    assert.equal(r.code, 1, r.out);
    assert.equal(state.content, V1);
  });
});

test("verify mode: equal is 0; a dashboard edit is 1; an unreadable Worker is 3; it never writes", async () => {
  const repo = makeRepo();
  const args = ["--worker", "book", "--mode", "verify"];
  for (const [cfg, code] of [[{ content: V2 }, 0], [{ content: EDITED }, 1], [{ content: V1 }, 1], [{ content: V2, getStatus: 403 }, 3]]) {
    await withApi(cfg, async (base, state) => {
      const r = await run(args, base, repo);
      assert.equal(r.code, code, r.out);
      assert.equal(state.requests.filter((q) => q.method !== "GET").length, 0);
    });
  }
});

test("a missing secret is INDETERMINATE (3) and nothing is called", async () => {
  const repo = makeRepo();
  await withApi({ content: V1 }, async (base, state) => {
    const r = await run(DEPLOY_BOOK, base, repo, { CF_API_TOKEN: "" });
    assert.equal(r.code, 3, r.out);
    assert.match(r.out, /CF_API_TOKEN/);
    assert.equal(state.requests.length, 0);
    const r2 = await run(DEPLOY_BOOK, base, repo, { CF_D1_DATABASE_ID: "" });
    assert.equal(r2.code, 3, r2.out);
  });
});

test("usage errors are 2; an API base other than Cloudflare's or a local stub is refused", async () => {
  const repo = makeRepo();
  assert.equal((await run(["--worker", "nope", "--mode", "verify"], "http://127.0.0.1:1", repo)).code, 2);
  assert.equal((await run(["--worker", "book"], "http://127.0.0.1:1", repo)).code, 2);
  const r = await run(DEPLOY_BOOK, "https://example.org/client/v4", repo);
  assert.equal(r.code, 2, r.out);
});

test("a shallow clone cannot answer the guard: exit 3, nothing uploaded", async () => {
  const full = makeRepo();
  const shallow = mkdtempSync(join(tmpdir(), "cfdeploy-shallow-"));
  execFileSync("git", ["clone", "-q", "--depth", "1", "file://" + full, join(shallow, "r")], { stdio: "pipe" });
  await withApi({ content: V1, d1n: 1 }, async (base, state) => {
    const r = await run(DEPLOY_BOOK, base, join(shallow, "r"));
    assert.equal(r.code, 3, r.out);
    assert.equal(puts(state).length, 0);
  });
});

// ── review fixes (roborev 16778, 16831) ─────────────────────────────

test("liveness: an early 'no new row' followed by failing queries is INDETERMINATE (3), not a restore", async () => {
  const repo = makeRepo();
  await withApi({ content: V1, d1First: 500 }, async (base, state) => {
    const r = await run(DEPLOY_BOOK, base, repo);
    assert.equal(r.code, 3, r.out);
    assert.ok(state.d1Queries >= 2, "the later queries were made");
    assert.equal(puts(state).length, 1, "only the upload: nothing was restored");
    assert.equal(state.content, V2);
    assert.ok(!/DESTRUCTIVE/.test(r.out));
  });
});

test("liveness: the collector string asked for is the one in the uploaded worker.js, not a constant", async () => {
  const v1 = '// v1\n  collector: "cf-2",\n';
  const v2 = '// v2\n  collector: "cf-7",\n';
  const repo = makeRepo(v1, v2);
  await withApi({ content: v1, d1n: 1 }, async (base, state) => {
    const r = await run(DEPLOY_BOOK, base, repo);
    assert.equal(r.code, 0, r.out);
    const sql = JSON.parse(state.liveBody);
    assert.ok(sql.params[1].includes('"collector":"cf-7"'), state.liveBody);
    assert.ok(!sql.params[1].includes("cf-2"));
  });
});

test("a worker.js with no collector string is exit 3 before any upload", async () => {
  const v1 = "// v1\nexport default {};\n";
  const v2 = "// v2\nexport default {};\n";
  const repo = makeRepo(v1, v2);
  await withApi({ content: v1, d1n: 1 }, async (base, state) => {
    const r = await run(DEPLOY_BOOK, base, repo);
    assert.equal(r.code, 3, r.out);
    assert.match(r.out, /no collector string/);
    assert.equal(puts(state).length, 0);
  });
});

test("artifact: content that is not a committed version is never left in the save folder (verify and deploy)", async () => {
  const repo = makeRepo();
  for (const mode of ["verify", "deploy"]) {
    await withApi({ content: EDITED, multipart: true }, async (base) => {
      const r = await run(["--worker", "book", "--mode", mode], base, repo);
      assert.ok(r.code === 1 || r.code === 3, r.out);
      assert.deepEqual(readdirSync(r.save), [], `${mode}: the save folder must be empty`);
      assert.match(r.out, /not kept in the save folder/);
    });
  }
  // a committed version IS kept (the recovery trail)
  await withApi({ content: V1, multipart: true }, async (base) => {
    const r = await run(["--worker", "book", "--mode", "verify"], base, repo);
    assert.equal(r.code, 1, r.out);
    assert.equal(readFileSync(join(r.save, "previous_book.js"), "utf8"), V1);
  });
});

test("ctx: an unrelated Worker with several modules and no worker.js is skipped, the matching one still resolves", async () => {
  const repo = makeRepo();
  const tomorrow = new Date(Date.now() + 86400000).toISOString().slice(0, 10);
  const multiModule = { "another-worker": [["index.js", "// a\n"], ["helper.js", "// b\n"]] };
  await withApi({ content: V1, multipart: true, scripts: ["another-worker", NAME], multiModule, kv: [`ctx/${tomorrow}/0000`] }, async (base, state) => {
    const r = await run(["--worker", "ctx", "--mode", "deploy"], base, repo);
    assert.equal(r.code, 0, r.out);
    assert.equal(state.content, V2);
  });
});

test("a Worker we are about to change must still be read strictly: several modules and no worker.js is exit 3", async () => {
  const repo = makeRepo();
  await withApi({ content: V1, multiTarget: [["index.js", "// a\n"], ["helper.js", "// b\n"]], d1n: 1 }, async (base, state) => {
    const r = await run(DEPLOY_BOOK, base, repo);
    assert.equal(r.code, 3, r.out);
    assert.equal(puts(state).length, 0);
  });
});

test("ctx verify after a dashboard edit: INDETERMINATE (3), documented, and nothing is written", async () => {
  const repo = makeRepo();
  await withApi({ content: EDITED, scripts: [NAME] }, async (base, state) => {
    const r = await run(["--worker", "ctx", "--mode", "verify"], base, repo);
    assert.equal(r.code, 3, r.out);
    assert.match(r.out, /expected exactly one Worker/);
    assert.equal(state.requests.filter((q) => q.method !== "GET").length, 0);
  });
});

// ── review fixes (roborev 16895) ────────────────────────────────────

function saveFolderText(dir) {
  return readdirSync(dir).map((f) => readFileSync(join(dir, f), "utf8")).join("\n");
}

test("artifact: a reply with a second module never puts that module's bytes in the save folder", async () => {
  const repo = makeRepo();
  const EXTRA = "// SECOND-MODULE-BYTES-0123\n";
  for (const mode of ["verify", "deploy"]) {
    await withApi({ content: V1, multiTarget: [["worker.js", V1], ["extra.js", EXTRA]], d1n: 1 }, async (base) => {
      const r = await run(["--worker", "book", "--mode", mode], base, repo);
      assert.ok(r.code === 1 || r.code === 0, `${mode}: ${r.out}`);
      assert.deepEqual(readdirSync(r.save), ["previous_book.js"], `${mode}: only the extracted main module`);
      const text = saveFolderText(r.save);
      assert.ok(!text.includes("SECOND-MODULE-BYTES"), `${mode}: the second module leaked`);
      assert.equal(text, V1);
    });
  }
});

test("artifact: the save folder is empty after exit 3 on a 404 and after exit 3 on an unparsable reply", async () => {
  const repo = makeRepo();
  await withApi({ content: V1, getStatus: 404 }, async (base) => {
    const r = await run(DEPLOY_BOOK, base, repo);
    assert.equal(r.code, 3, r.out);
    assert.deepEqual(readdirSync(r.save), []);
  });
  const server = http.createServer((req, res) => {
    req.resume();
    res.writeHead(200, { "content-type": `multipart/form-data; boundary=${BOUNDARY}` });
    res.end(`--${BOUNDARY}\r\nContent-Disposition: form-data; name="worker.js"\r\n\r\n${V1}`);
  });
  await new Promise((r) => server.listen(0, "127.0.0.1", r));
  try {
    const r = await run(DEPLOY_BOOK, `http://127.0.0.1:${server.address().port}`, repo);
    assert.equal(r.code, 3, r.out);
    assert.deepEqual(readdirSync(r.save), []);
  } finally {
    await new Promise((r) => server.close(r));
  }
});

// ── review fixes (roborev 16895 #2): the deadline poll is retried ───

const liveRun = () => async (base, state) => {
  const repo = makeRepo();
  const r = await run(DEPLOY_BOOK, base, repo, { LIVENESS_TIMEOUT_S: "0", LIVENESS_INTERVAL_S: "0" });
  return { r, state };
};

test("liveness retry: the deadline poll fails, a retry answers none: restore and exit 1", async () => {
  await withApi({ content: V1, d1Seq: ["500", "none"] }, async (base, state) => {
    const { r } = await liveRun()(base, state);
    assert.equal(r.code, 1, r.out);
    assert.equal(puts(state).length, 2);
    assert.equal(state.content, V1);
    assert.match(r.out, /DESTRUCTIVE/);
  });
});

test("liveness retry: the deadline poll fails, a retry finds a slot: pass, nothing restored", async () => {
  await withApi({ content: V1, d1Seq: ["500", "slot"] }, async (base, state) => {
    const { r } = await liveRun()(base, state);
    assert.equal(r.code, 0, r.out);
    assert.equal(puts(state).length, 1);
    assert.equal(state.content, V2);
  });
});

test("liveness retry: the deadline poll and all 3 retries fail: exit 3, nothing restored, honest message", async () => {
  await withApi({ content: V1, d1Seq: ["500"] }, async (base, state) => {
    const { r } = await liveRun()(base, state);
    assert.equal(r.code, 3, r.out);
    assert.equal(state.d1Queries, 4, "1 deadline poll + 3 retries");
    assert.equal(puts(state).length, 1);
    assert.ok(!/DESTRUCTIVE/.test(r.out));
    assert.ok(!/whole window/.test(r.out));
    assert.match(r.out, /at the deadline and at all 3 retries/);
  });
});

test("liveness retry: a slot at the deadline poll passes with no retry", async () => {
  await withApi({ content: V1, d1Seq: ["slot"] }, async (base, state) => {
    const { r } = await liveRun()(base, state);
    assert.equal(r.code, 0, r.out);
    assert.equal(state.d1Queries, 1);
  });
});
