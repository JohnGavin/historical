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
// bytes:0 and no body. Exchange requests that fail (a 429 rate limit, mostly) are retried once,
// together, after a 10 s pause; the retry's reply replaces the failed one in the same position. If `perpDexs` fails (twice: it is retried once after a short wait)
// the Worker uses the last good exchange list, which it stores in KV on every success,
// and marks the header `perp_dexs.source: "cached"` (a fresh list is "live"); the failed
// status is kept. Only when there is no stored list either is the value the header alone.
//
// Key `ctx/<YYYY-MM-DD>/<HHMM>` comes from the cron event's scheduled time (UTC),
// never from the clock at run time, so a late start still files under its slot.
// The value expires by itself after 10 days; there is no delete job.
// Binding: HL_CTX (a Workers KV namespace). No secret: the info API is public.

const INFO_URL = "https://api.hyperliquid.xyz/info";
// 50 subrequests per run (fetches and KV calls both count). The worst case is the fallback
// run in which every exchange also fails once and is retried: `perpDexs` (1) + retry (1) +
// stored-list read (1) + frame write (1) = 4, plus 2 per exchange, so 22 exchanges make 48
// (23 would make 50, over the 49 the test holds). A successful run uses `perpDexs` + list
// write + frame write = 3, plus 2 per exchange if every one is retried.
const MAX_EXCHANGES = 22;
const LIST_KEY = "meta/perpdexs"; // last good exchange list; not under ctx/, so the drain ignores it
const LIST_TTL_SECONDS = 2592000; // 30 days; refreshed on every success
const RETRY_WAIT_MS = 2000; // wait before the one retry of `perpDexs`
// Wait before the one retry pass over the exchange requests that failed. Measured 2026-12-07/08
// (#1113): a rate-limited slot stayed limited for the 2 s between the two `perpDexs` tries and
// the sub-second burst after them, and the next slot, 5 minutes later, was always fine. So the
// window is longer than 2 s and shorter than 5 minutes; 10 s is well past the first and leaves
// the whole run (about 15 s) far inside the 5-minute interval.
const BACKOFF_MS = 10000;
const PARALLEL = 6; // simultaneous connections allowed per invocation
const TTL_SECONDS = 864000; // 10 days
const encoder = new TextEncoder();

// One info request. Never throws: a network failure is status 0, ok false.
async function info(body) {
  try {
    const res = await fetch(INFO_URL, {
      method: "POST",
      headers: { "content-type": "application/json" },
      body: JSON.stringify(body),
    });
    const bytes = new Uint8Array(await res.arrayBuffer());
    return { status: res.status, ok: res.status === 200, bytes, at: Date.now() };
  } catch (err) {
    return { status: 0, ok: false, bytes: new Uint8Array(0), at: Date.now() };
  }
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
async function storedNames(env) {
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

// metaAndAssetCtxs for each exchange, PARALLEL at a time; results in the order of `dexes`.
async function fetchAll(dexes) {
  const out = [];
  for (let i = 0; i < dexes.length; i += PARALLEL) {
    const batch = dexes.slice(i, i + PARALLEL);
    const got = await Promise.all(
      batch.map((dex) => info(dex === "" ? { type: "metaAndAssetCtxs" } : { type: "metaAndAssetCtxs", dex })),
    );
    out.push(...got);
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

    let listed = await info({ type: "perpDexs" });
    let names = exchangeNames(listed);
    if (names === null) {
      const wait = Number(env.HL_RETRY_WAIT_MS ?? RETRY_WAIT_MS); // tests set 0; production leaves it unset
      await new Promise((resolve) => setTimeout(resolve, wait));
      listed = await info({ type: "perpDexs" });
      names = exchangeNames(listed);
    }
    header.perp_dexs = { status: listed.status, ok: listed.ok, fetched_at_us: String(listed.at * 1000) };
    const bodies = [];
    if (names !== null) {
      header.perp_dexs.source = "live";
      try {
        await env.HL_CTX.put(LIST_KEY, JSON.stringify(names), { expirationTtl: LIST_TTL_SECONDS });
      } catch (err) {
        // the slot matters more than the fallback copy
      }
    } else {
      header.perp_dexs.ok = false; // a 200 that is not a usable list is a failure too
      names = await storedNames(env);
      if (names !== null) header.perp_dexs.source = "cached";
    }
    if (names !== null) {
      header.truncated = names.length > MAX_EXCHANGES;
      const todo = names.slice(0, MAX_EXCHANGES);
      const results = await fetchAll(todo);
      const failed = todo.map((_, i) => i).filter((i) => !results[i].ok);
      if (failed.length > 0) {
        // One retry pass over the failed requests only, after a pause past the rate-limit window.
        const backoff = Number(env.HL_BACKOFF_MS ?? BACKOFF_MS); // tests set 0; production leaves it unset
        await new Promise((resolve) => setTimeout(resolve, backoff));
        const again = await fetchAll(failed.map((i) => todo[i]));
        failed.forEach((i, k) => {
          results[i] = again[k];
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
