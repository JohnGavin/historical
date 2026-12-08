// Hyperliquid order-book collector, "Worker 2" of #1103 (Cloudflare Worker, cron trigger).
//
// Every 5 minutes (the cron trigger in wrangler.toml): read the liquid set L, then fetch
// `l2Book` (20 levels a side) for every market in L, three times across the run (two at full
// precision, one coarse with nSigFigs 4). ALL reply bytes are stored, unparsed, in ONE Cloudflare D1 row keyed by the
// cron's scheduled time. Nothing is parsed except the market list. The drain
// (scripts/drain_hl_l2book_d1.R) reads these rows, parses them with the project's own R
// code, publishes the day to Hugging Face, and only then deletes the rows.
//
// Request budget (free plan: 50 subrequests per invocation; a D1 query counts as one, a
// db.batch() as one, and every hop of a redirect counts). One home: the constants below; the
// header of every row records the budget planned, and the tests count the real calls.
//   requests = SUBREQUEST_OVERHEAD + markets x snapshots
//   SUBREQUEST_OVERHEAD counts EVERY fetch that is not a snapshot, on the worst path, as one
//   constant: the market-list read (2: the Hugging Face URL answers with ONE redirect, measured
//   2026-12-05 with `curl -sIL -o /dev/null -w '%{num_redirects}\n' <TRADE_SET_URL>` = 1, and each
//   hop is a subrequest) + the D1 read of the cached list (1, when the list
//   read failed) + the D1 write (1) = 4. It is the same on every path, so a run can never
//   exceed 50 whichever list was used.
//   15 markets x 3 snapshots + 4 = 49. More than 15 markets: the coarse snapshot goes first
//   (16 to 23 markets at 2 a run, 16 x 2 + 4 = 36; 20 x 2 + 4 = 44), then markets (24 or
//   more keep 23), never a strategy leg while any other market is left.
//
// The market list is `trade_set.json` on the public Hugging Face dataset (written weekly).
// If it cannot be read, the last good copy held in D1 is used; if there is none, the
// FALLBACK_SET below. Which one was used is `set_source` in the row header.
//
// Stored text (format "hl-l2book-v1"): ONE header line of JSON, a newline, then the reply
// bodies back to back in the header's `replies` order. Each body's length is `bytes`
// (UTF-8), so one bad body cannot corrupt the others. A non-200 reply has ok:false and keeps
// the first ERROR_BODY_BYTES bytes of its body (cut on a character boundary), so the drain
// can preserve why it failed; a request that threw has ok:false, status 0, bytes:0.
//
// Bindings: DB (a D1 database). No secret: both endpoints are public.

const INFO_URL = "https://api.hyperliquid.xyz/info";
const TRADE_SET_URL =
  "https://huggingface.co/datasets/JohnGavin/finance-data/resolve/main/hyperliquid/trade_set.json";
const SUBREQUEST_LIMIT = 50;
const SUBREQUEST_OVERHEAD = 2 + 1 + 1; // list read with its redirect, cached-list read, D1 write
const ERROR_BODY_BYTES = 512;
// One entry per snapshot in a run (so the snapshots a run is SNAPSHOTS.length).
// nSigFigs 0 = full precision (the request carries no nSigFigs).
const SNAPSHOTS = [{ nSigFigs: 0 }, { nSigFigs: 0 }, { nSigFigs: 4 }];
const MIN_SNAPSHOTS = 2; // below this a market is dropped instead
const PASS_GAP_MS = 20000; // spacing of the snapshots inside a run
const PARALLEL = 6; // simultaneous connections allowed per invocation
const SET_READ_TIMEOUT_MS = 5000;
// A stalled l2Book request becomes status 0 (ok false) after this, well inside PASS_GAP_MS, so
// one slow connection cannot hold a pass open and delay the single D1 write.
const INFO_TIMEOUT_MS = 8000;
// A snapshot of the 2026-11-30 liquid set: the five strategy legs of #1105 and the ten
// largest perps by that day's traded value. Used ONLY until trade_set.json exists.
const FALLBACK_SET = [
  { coin: "xyz:SP500", leg: true },
  { coin: "xyz:GOLD", leg: true },
  { coin: "xyz:CL", leg: true },
  { coin: "xyz:BRENTOIL", leg: true },
  { coin: "xyz:NATGAS", leg: true },
  ...["BTC", "ETH", "HYPE", "ZEC", "SOL", "XMR", "NEAR", "WLFI", "XRP", "TRUMP"].map((coin, i) => ({
    coin,
    leg: false,
    rank: i + 1,
  })),
];
const COIN_PATTERN = /^[A-Za-z0-9:_.@-]{1,40}$/;
const encoder = new TextEncoder();
const sleep = (ms) => (ms > 0 ? new Promise((r) => setTimeout(r, ms)) : Promise.resolve());

// The first `limit` bytes of `text`, never ending inside a multi-byte UTF-8 character.
function headBytes(text, limit) {
  const bytes = encoder.encode(text);
  if (bytes.length <= limit) return text;
  let end = limit;
  while (end > 0 && (bytes[end] & 0xc0) === 0x80) end -= 1; // bytes[end] is a continuation byte: step back
  return new TextDecoder().decode(bytes.subarray(0, end));
}

// One info request. Never throws: a network failure is status 0, ok false. The body is
// read as text, so its recorded length is that of the stored text. A non-200 body is kept
// only up to ERROR_BODY_BYTES.
async function info(body, timeoutMs = INFO_TIMEOUT_MS) {
  try {
    const res = await fetch(INFO_URL, {
      method: "POST",
      headers: { "content-type": "application/json" },
      body: JSON.stringify(body),
      signal: AbortSignal.timeout(timeoutMs),
    });
    const text = await res.text();
    const ok = res.status === 200;
    return { status: res.status, ok, text: ok ? text : headBytes(text, ERROR_BODY_BYTES), at: Date.now() };
  } catch (err) {
    return { status: 0, ok: false, text: "", at: Date.now() };
  }
}

// trade_set.json -> [{coin, leg, rank}] or null. Only `markets[].coin` is required; `leg`
// (boolean) and `rank` (smaller = more liquid) are optional, anything else is ignored.
function parseTradeSet(text) {
  try {
    const doc = JSON.parse(text);
    if (!doc || !Array.isArray(doc.markets)) return null;
    const seen = new Set();
    const out = [];
    for (const m of doc.markets) {
      const coin = typeof m === "string" ? m : m && m.coin;
      if (typeof coin !== "string" || !COIN_PATTERN.test(coin) || seen.has(coin)) continue;
      seen.add(coin);
      out.push({ coin, leg: !!(m && m.leg === true), rank: m && Number.isFinite(m.rank) ? m.rank : Infinity });
    }
    return out.length > 0 ? out : null;
  } catch (err) {
    return null;
  }
}

async function readTradeSetFromHf() {
  try {
    const res = await fetch(TRADE_SET_URL, { signal: AbortSignal.timeout(SET_READ_TIMEOUT_MS) });
    if (res.status !== 200) return null;
    const text = await res.text();
    const markets = parseTradeSet(text);
    return markets === null ? null : { markets, text };
  } catch (err) {
    return null;
  }
}

async function readTradeSetFromD1(env) {
  try {
    const row = await env.DB.prepare("SELECT body FROM trade_set WHERE id = 1").first();
    const markets = row && typeof row.body === "string" ? parseTradeSet(row.body) : null;
    return markets === null ? null : { markets };
  } catch (err) {
    return null;
  }
}

// Which markets, how many snapshots each, inside the request budget.
function planRun(markets) {
  const budget = SUBREQUEST_LIMIT - SUBREQUEST_OVERHEAD;
  // strategy legs first, then the more liquid; stable for ties
  const ordered = markets
    .map((m, i) => ({ ...m, i }))
    .sort((a, b) => Number(b.leg) - Number(a.leg) || a.rank - b.rank || a.i - b.i);
  let snapshots = SNAPSHOTS.length;
  while (snapshots > MIN_SNAPSHOTS && ordered.length * snapshots > budget) snapshots -= 1;
  const keep = Math.max(0, Math.min(ordered.length, Math.floor(budget / snapshots)));
  return {
    snapshots: SNAPSHOTS.slice(0, snapshots),
    coins: ordered.slice(0, keep).map((m) => m.coin),
    skipped: ordered.slice(keep).map((m) => m.coin),
    budget,
  };
}

function frame(header, bodies) {
  return JSON.stringify(header) + "\n" + bodies.join("");
}

export default {
  async scheduled(event, env, ctx) {
    const slot = new Date(event.scheduledTime).toISOString();
    const gap = env && Number.isFinite(env.PASS_GAP_MS) ? env.PASS_GAP_MS : PASS_GAP_MS;
    const infoTimeout = env && Number.isFinite(env.INFO_TIMEOUT_MS) ? env.INFO_TIMEOUT_MS : INFO_TIMEOUT_MS;

    let source = "hf";
    let set = await readTradeSetFromHf();
    if (set === null) {
      set = await readTradeSetFromD1(env);
      source = "cache";
      if (set === null) {
        set = { markets: FALLBACK_SET };
        source = "fallback";
      }
    }
    const plan = planRun(set.markets);

    const header = {
      format: "hl-l2book-v1",
      collector: "cf-2",
      slot,
      set_source: source,
      coins: plan.coins,
      skipped: plan.skipped,
      snapshots: plan.snapshots.map((s) => s.nSigFigs),
      budget: { limit: SUBREQUEST_LIMIT, overhead: SUBREQUEST_OVERHEAD, requests: plan.coins.length * plan.snapshots.length },
      replies: [],
    };
    const bodies = [];
    for (let pass = 0; pass < plan.snapshots.length; pass += 1) {
      if (pass > 0) await sleep(gap);
      const nSigFigs = plan.snapshots[pass].nSigFigs;
      for (let i = 0; i < plan.coins.length; i += PARALLEL) {
        const batch = plan.coins.slice(i, i + PARALLEL);
        const got = await Promise.all(
          batch.map((coin) =>
            info(nSigFigs > 0 ? { type: "l2Book", coin, nSigFigs } : { type: "l2Book", coin }, infoTimeout),
          ),
        );
        got.forEach((r, j) => {
          header.replies.push({
            coin: batch[j],
            pass,
            n_sig_figs: nSigFigs,
            fetched_at_us: String(r.at * 1000),
            status: r.status,
            ok: r.ok,
            bytes: encoder.encode(r.text).length,
          });
          bodies.push(r.text);
        });
      }
    }

    const statements = [
      env.DB.prepare("INSERT OR IGNORE INTO runs (run_time, body) VALUES (?1, ?2)").bind(slot, frame(header, bodies)),
    ];
    if (source === "hf") {
      // rewritten only when the list changed, so a steady list costs no row written
      statements.push(
        env.DB.prepare(
          "INSERT INTO trade_set (id, body) VALUES (1, ?1) ON CONFLICT(id) DO UPDATE SET body = excluded.body WHERE trade_set.body <> excluded.body",
        ).bind(set.text),
      );
    }
    // A failed write is the one failure that loses the run: let it show as a failed invocation.
    await env.DB.batch(statements);
  },
};
