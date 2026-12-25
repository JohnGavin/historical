// Hyperliquid 5-minute context collector (Cloudflare Worker, cron trigger).
//
// Every 5 minutes: ask `perpDexs` which exchanges exist, ask `metaAndAssetCtxs`
// for the core exchange ("") and every listed exchange, and store ALL the reply
// bytes, unparsed, in ONE Workers KV value. Nothing is parsed except the
// `perpDexs` reply (its names are the only thing needed), nothing is compressed,
// nothing is dropped. The daily drain (scripts/drain_hl_ctx_kv.R) reads these
// values, parses them with the project's own R code and publishes the day.
//
// Stored value (format "hl-ctx-v1"): ONE header line of JSON, a newline, then the
// reply bodies as raw bytes, back to back, in the header's `replies` order. Each
// body's length is `bytes` in the header, so one bad body (an HTML rate-limit
// page, say) cannot corrupt the others. A failed or non-200 reply has ok:false,
// bytes:0 and no body. The exchange requests are sent ONE AT A TIME, STAGGER_MS apart (a slot's
// replies span about 11 s, not under 1 s). Requests that fail (a 429 rate limit, mostly) are retried in up
// to four more passes, after waits of 15, 40, 75 and 70 s, each pass again one at a time; a retry's reply
// replaces the failed one in the same position. No pass starts that could not finish by 260 s after the
// slot (a rule about starting a pass, not a hard end: a pass whose requests hang can end some seconds
// late), so the frame is written before the next slot. A request that gets no answer within its
// timeout is recorded like any failure: status 0, ok:false. If `perpDexs` fails (twice: it is retried once after a short wait)
// the Worker uses the last good exchange list, which it stores in KV on every success,
// and marks the header `perp_dexs.source: "cached"` (a fresh list is "live"); the failed
// status is kept. Only when there is no stored list either is the value the header alone.
//
// Key `ctx/<YYYY-MM-DD>/<HHMM>` comes from the cron event's scheduled time (UTC),
// never from the clock at run time, so a late start still files under its slot.
// The value expires by itself after 10 days; there is no delete job.
// Binding: HL_CTX (a Workers KV namespace). No secret: the info API is public.

const INFO_URL = "https://api.hyperliquid.xyz/info";
// 50 subrequests per run on the free plan (fetches and KV calls both count), and 15 minutes of
// wall time per Cron Trigger invocation (both: https://developers.cloudflare.com/workers/platform/limits/).
// The budget below keeps the whole run at 49 or fewer. Fixed costs: `perpDexs` (1, or 2 with its retry),
// the stored-list read (1, fallback only) or write (1, success only), the frame write (1). Every
// exchange request in every pass costs 1 more. 11 exchanges all failing in every pass: four full passes
// use 2 + 1 + 44 = 47, the fifth shrinks to 1 request, and with the frame write the total is 49. At the
// cap of 22 exchanges the later passes shrink (22, 22, 1) so the total stays at 49.
const MAX_EXCHANGES = 22;
const SUBREQUEST_BUDGET = 48; // everything before the frame write; the write is the 49th
const LIST_KEY = "meta/perpdexs"; // last good exchange list; not under ctx/, so the drain ignores it
const LIST_TTL_SECONDS = 2592000; // 30 days; refreshed on every success
const RETRY_WAIT_MS = 2000; // wait before the one retry of `perpDexs`
// Exchange requests go out one at a time, this far apart: a slot's 11 replies span about 11 s.
const STAGGER_MS = 1000;
// Waits before retry passes 2, 3, 4 and 5 over the requests that failed. Measured 2026-12-07..17 (#1113):
// a rate-limited request was still limited 13 s later (the old single 10 s retry recovered 12%), and
// the next slot, 5 minutes later, was fine; so the window is longer than 13 s and shorter than 5 minutes.
// Measured 2026-12-21..24: the fourth pass recovered 54 of the 65 requests that reached it, its replies
// landed 141-169 s after the slot, and 9 of the 11 requests that failed all four passes were fine on the
// next slot's first pass. The fifth pass, 70 s later, starts 211-239 s after the slot.
const RETRY_SCHEDULE_MS = [15000, 40000, 75000, 70000];
// A pass starts only if it can finish by this long after the slot's scheduled time. It is a rule about
// starting a pass, not a hard end: a pass whose requests hang can end some seconds late. With one request
// the fourth pass must end by 187 s for a fifth to start (latest observed: 169.5 s); a fifth pass of one or
// two requests ends by about 245 s. The cron fires at second :30 and the deploy workflow's liveness check
// needs a new key written after the deploy, so the first qualifying run can start 330 s after a deploy:
// the frame is then written by about 330 + 245 = 575 s and never later than 330 + 260 = 590 s, inside the
// check's 600 s poll. A missed poll restores the old Worker automatically, so no data is lost.
const DEADLINE_MS = 260000;
const FETCH_TIMEOUT_MS = 10000; // longest wait for one reply; shortened near the deadline
const PASS_LATENCY_MS = 2000; // allowance for one request's own latency when sizing a pass
const TTL_SECONDS = 864000; // 10 days
const encoder = new TextEncoder();

// A number from an environment variable (a string on Cloudflare); `fallback` when unset or not a number.
function num(value, fallback) {
  const n = Number(value ?? fallback);
  return Number.isFinite(n) && n >= 0 ? n : fallback;
}

// The retry waits: a comma list in HL_RETRY_SCHEDULE_MS (tests set zeros) or the default.
function schedule(env) {
  if (env.HL_RETRY_SCHEDULE_MS === undefined) return RETRY_SCHEDULE_MS;
  return String(env.HL_RETRY_SCHEDULE_MS).split(",").map((x) => num(x.trim(), 0));
}

const sleep = (ms) => new Promise((resolve) => setTimeout(resolve, ms));

// One info request. Never throws: a network failure or a timeout is status 0, ok false.
// `run` counts the run's subrequests; `limit` is the longest this request may wait.
async function info(body, run, limit) {
  run.used += 1;
  // A normal (ref'd) timer, not AbortSignal.timeout: that one is unref'd in Node, so a request
  // that never answers lets the event loop empty and the process (or test runner) gives up.
  const ctl = new AbortController();
  const timer = setTimeout(() => ctl.abort(new Error("request timed out")), Math.max(1, limit));
  try {
    const res = await fetch(INFO_URL, {
      method: "POST",
      headers: { "content-type": "application/json" },
      body: JSON.stringify(body),
      signal: ctl.signal,
    });
    const bytes = new Uint8Array(await res.arrayBuffer());
    return { status: res.status, ok: res.status === 200, bytes, at: Date.now() };
  } catch (err) {
    return { status: 0, ok: false, bytes: new Uint8Array(0), at: Date.now() };
  } finally {
    clearTimeout(timer);
  }
}

// The longest one request may wait: the configured cap, shortened so it cannot run past the
// deadline, but the deadline never cuts it under one second (a late first pass still polls once).
function limitFor(run) {
  return Math.min(run.timeoutMs, Math.max(1000, run.deadline - Date.now()));
}

// perpDexs -> exchange names, "" for the core exchange (its entry is null).
function exchangeNames(reply) {
  if (!reply.ok) return null;
  try {
    const list = JSON.parse(new TextDecoder().decode(reply.bytes));
    if (!Array.isArray(list) || list.length === 0) return null;
    const names = list.map((d) => (d === null ? "" : String(d.name)));
    return [...new Set(names)];
  } catch (err) {
    return null;
  }
}

// The stored exchange list, or null (nothing stored, unreadable, or not a list of names).
// Never throws: a KV failure just means no fallback.
async function storedNames(env, run) {
  run.used += 1;
  try {
    const raw = await env.HL_CTX.get(LIST_KEY);
    if (raw === null || raw === undefined) return null;
    const list = JSON.parse(raw);
    if (!Array.isArray(list) || list.length === 0 || !list.every((n) => typeof n === "string")) return null;
    return list;
  } catch (err) {
    return null;
  }
}

// metaAndAssetCtxs for each exchange, ONE AT A TIME, `stagger` ms between the starts of two requests;
// results in the order of `dexes`.
async function fetchAll(dexes, run) {
  const out = [];
  for (let i = 0; i < dexes.length; i += 1) {
    if (i > 0 && run.stagger > 0) await sleep(run.stagger);
    const dex = dexes[i];
    out.push(await info(dex === "" ? { type: "metaAndAssetCtxs" } : { type: "metaAndAssetCtxs", dex }, run, limitFor(run)));
  }
  return out;
}

function frame(header, bodies) {
  const head = encoder.encode(JSON.stringify(header) + "\n");
  const out = new Uint8Array(head.length + bodies.reduce((n, b) => n + b.length, 0));
  out.set(head, 0);
  let at = head.length;
  for (const b of bodies) {
    out.set(b, at);
    at += b.length;
  }
  return out;
}

export default {
  async scheduled(event, env, ctx) {
    const slot = new Date(event.scheduledTime).toISOString();
    const key = `ctx/${slot.slice(0, 10)}/${slot.slice(11, 13)}${slot.slice(14, 16)}`;
    const header = { format: "hl-ctx-v1", collector: "cf-1", slot, replies: [] };
    const run = {
      used: 0, // subrequests so far (fetches and KV calls)
      deadline: event.scheduledTime + num(env.HL_DEADLINE_MS, DEADLINE_MS),
      timeoutMs: num(env.HL_FETCH_TIMEOUT_MS, FETCH_TIMEOUT_MS),
      stagger: num(env.HL_STAGGER_MS, STAGGER_MS),
    };

    let listed = await info({ type: "perpDexs" }, run, limitFor(run));
    let names = exchangeNames(listed);
    if (names === null) {
      await sleep(num(env.HL_RETRY_WAIT_MS, RETRY_WAIT_MS)); // tests set 0; production leaves it unset
      listed = await info({ type: "perpDexs" }, run, limitFor(run));
      names = exchangeNames(listed);
    }
    header.perp_dexs = { status: listed.status, ok: listed.ok, fetched_at_us: String(listed.at * 1000) };
    const bodies = [];
    if (names !== null) {
      header.perp_dexs.source = "live";
      run.used += 1;
      try {
        await env.HL_CTX.put(LIST_KEY, JSON.stringify(names), { expirationTtl: LIST_TTL_SECONDS });
      } catch (err) {
        // the slot matters more than the fallback copy
      }
    } else {
      header.perp_dexs.ok = false; // a 200 that is not a usable list is a failure too
      names = await storedNames(env, run);
      if (names !== null) header.perp_dexs.source = "cached";
    }
    if (names !== null) {
      header.truncated = names.length > MAX_EXCHANGES;
      const todo = names.slice(0, MAX_EXCHANGES);
      const results = await fetchAll(todo, run);
      // Up to four more passes over the requests that failed, after growing waits, each as many
      // requests as the subrequest budget and the deadline allow.
      for (const wait of schedule(env)) {
        const failed = todo.map((_, i) => i).filter((i) => !results[i].ok);
        const n = Math.min(failed.length, SUBREQUEST_BUDGET - run.used);
        if (n <= 0) break;
        const estimate = n * run.stagger + PASS_LATENCY_MS; // the pass's stagger gaps plus one request's latency
        if (Date.now() + wait + estimate > run.deadline) break;
        await sleep(wait);
        const again = await fetchAll(failed.slice(0, n).map((i) => todo[i]), run);
        again.forEach((r, k) => {
          results[failed[k]] = r;
        });
      }
      results.forEach((r, i) => {
        const body = r.ok ? r.bytes : new Uint8Array(0);
        header.replies.push({
          dex: todo[i],
          fetched_at_us: String(r.at * 1000),
          status: r.status,
          ok: r.ok,
          bytes: body.length,
        });
        bodies.push(body);
      });
    }
    await env.HL_CTX.put(key, frame(header, bodies), { expirationTtl: TTL_SECONDS });
  },
};
