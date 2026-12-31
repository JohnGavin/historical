// Hyperliquid stablecoin trade collector, "Worker 1" of #1167 (Cloudflare Worker, cron trigger).
//
// Every 5 minutes (the cron trigger in wrangler.toml): open ONE websocket to Hyperliquid,
// subscribe to the `trades` of the pairs in COINS, ping every 30 s, hold 870 s (HOLD_MS, inside the
// 15-minute wall limit of a cron invocation), close. Runs start every 300 s, so 2 or 3 sockets are
// open at once (3 for 270 s of every 300 s): one lost, late or dead run leaves no hole, two lost
// leave one of 30 s. A dropped or silent socket is reconnected (the new subscription
// snapshot reaches 30 trades back). Every data message is stored as the RAW TEXT the server
// sent: nothing is parsed here beyond framing, the R code does that (scripts/parse_hl_trades.R).
// Trades cannot be fetched again later, so a failed connection or write is recorded, never
// swallowed.
//
// Request budget (free plan: 50 subrequests per invocation; an outbound websocket connect and
// every D1 query count one each; messages on an open socket count nothing). Worst case:
//   MAX_CONNECTS connect attempts (20) + MAX_WRITES D1 writes (19) = 39 subrequests.
// The tests count the real calls on the worst path. Each stored row records `subrequests`,
// the number made by its run up to and including that write.
//
// Stored text (format "hl-trades-v1"), one D1 row per chunk, key (run_time, chunk): ONE header
// line of JSON, a newline, then the message texts back to back in the order of the header's
// `messages`; each is `bytes` long (UTF-8). The header starts format, collector, connected,
// has_trades, has_errors, final, so the deploy and health scripts can test them as plain
// strings. `connected` only says a socket was accepted; `has_trades` says this chunk holds a
// trades message (every subscription gets a snapshot), which is the evidence of collection.
// The final row's `connected_s` (seconds connected, all connections of the run) and `dropped`
// (messages over the row limit) are what the daily health check and the gate judge a run by.
// A chunk is flushed every 60 s (a crash loses at most 60 s) or sooner when FLUSH_BYTES are
// pending. Every chunk write uses a NEW chunk number, also after a failed write (the messages
// of a failed write are carried into the next one). If a key is taken (a second invocation of
// the same slot), this run moves its chunk numbers up by CHUNK_BLOCK and writes again;
// `invocation` tells the runs apart.
//
// Bindings: DB (a D1 database). No secret: the websocket is public.

// The fetch() form of a websocket takes an https: address (Workers docs, Upgrade header).
const WS_URL = "https://api.hyperliquid.xyz/ws";
// The one home of the collected pairs (#1167): the USD stablecoin spot pairs of spotMeta,
// 2026-12-13, and @259 (CASH/USDC), added at the owner's request 2026-12-14: no evidence found
// that CASH is a stablecoin, and it had no trades then. Every row header records the pairs; the
// parser and the checks read them from there.
const COINS = ["@150", "@152", "@153", "@166", "@178", "@180", "@230", "@244", "@259", "@302"];
const HOLD_MS = 870000;
const FLUSH_MS = 60000;
const PING_MS = 30000;
const IDLE_MS = 75000; // no message at all (not even a pong) for this long: the socket is dead
const CONNECT_TIMEOUT_MS = 10000;
const STABLE_MS = 60000; // a connection that lived this long resets the reconnect back-off
// Waits before reconnect number n after n short-lived connections in a row; the first
// reconnect after a stable connection is immediate.
const RECONNECT_DELAYS_MS = [0, 1000, 5000, 15000, 30000];
const MAX_CONNECTS = 20; // with the back-off below, instant refusals are retried to the run's end
// 14 periodic writes (one per FLUSH_MS in the 870 s hold: floor(870 / 60)) + FINAL_WRITES = 19. A test ties
// the three constants to HOLD_MS and FLUSH_MS.
const MAX_WRITES = 19;
const FINAL_WRITES = 5; // writes kept back for the end: the last chunk, its retries, one split
const FINAL_RETRY_DELAYS_MS = [1000, 5000, 15000]; // pauses between tries of the last chunk
const CHUNK_BLOCK = 1000; // chunk numbers of a second invocation of one slot start here
const FLUSH_BYTES = 1000000; // flush early at this size; D1 refuses a row over 2,000,000 bytes
const MAX_PENDING_BYTES = 1700000; // past this a message is dropped, counted in `dropped`
const META_BYTES = 80; // the header's own bytes per message, counted against the two limits
// Messages that carry no data. Anything else is stored, so an unknown shape (an error
// message, a new channel) reaches the parser and is reported there.
const PONG_PREFIX = '{"channel":"pong"';
const ACK_PREFIX = '{"channel":"subscriptionResponse"';
// Counted for the header only: a trades message with at least one trade, and a server error.
const TRADES_PREFIX = '{"channel":"trades","data":[{';
const ERROR_PREFIX = '{"channel":"error"';

const encoder = new TextEncoder();
const decoder = new TextDecoder();
const sleep = (ms) => (ms > 0 ? new Promise((r) => setTimeout(r, ms)) : Promise.resolve());
const iso = (ms) => (ms === null ? null : new Date(ms).toISOString());
const setting = (env, key, fallback) => (env && Number.isFinite(env[key]) ? env[key] : fallback);

// Opens the websocket, or throws. A reply that arrives after the timeout is closed again.
async function openSocket(timeoutMs) {
  const request = fetch(WS_URL, { headers: { Upgrade: "websocket" } });
  let timer;
  const timeout = new Promise((_, reject) => {
    timer = setTimeout(() => reject(new Error("connect timeout")), timeoutMs);
  });
  try {
    const res = await Promise.race([request, timeout]);
    if (!res.webSocket) throw new Error(`websocket upgrade refused: HTTP ${res.status}`);
    return res.webSocket;
  } catch (err) {
    request.then(
      (late) => {
        if (late && late.webSocket) {
          late.webSocket.accept();
          late.webSocket.close(1000, "late");
        }
      },
      (lateErr) => console.error(`late websocket reply failed: ${lateErr && lateErr.message}`),
    );
    throw err;
  } finally {
    clearTimeout(timer);
  }
}

// Subscribes and passes every data message to `add` until the server closes, the socket errors,
// it falls silent, or `ms` have passed. Records how it ended on `record`.
function holdSocket(ws, record, ms, timing, counts, add) {
  return new Promise((resolve) => {
    let done = false;
    let lastMessage = Date.now();
    let seq = 0;
    let ping = null;
    let end = null;
    const finish = (code, closedBy, error) => {
      if (done) return;
      done = true;
      if (ping !== null) clearInterval(ping);
      if (end !== null) clearTimeout(end);
      record.closed_ms = Date.now();
      record.close_code = code;
      record.closed_by = closedBy;
      if (error) record.error = error;
      if (closedBy !== "server") {
        try {
          ws.close(1000, "done");
        } catch (err) {
          console.error(`closing the websocket failed: ${err.message}`);
        }
      }
      resolve();
    };
    ws.addEventListener("message", (event) => {
      if (done) return;
      lastMessage = Date.now();
      const text = typeof event.data === "string" ? event.data : decoder.decode(event.data);
      if (text.startsWith(PONG_PREFIX)) counts.pongs += 1;
      else if (text.startsWith(ACK_PREFIX)) counts.acks += 1;
      else {
        add({ conn: record.n, seq, at: lastMessage, text });
        seq += 1;
      }
    });
    ws.addEventListener("close", (event) => finish(Number.isFinite(event.code) ? event.code : null, "server"));
    ws.addEventListener("error", (event) => {
      console.error(`websocket error: ${(event && event.message) || "unknown"}`);
      finish(null, "error", (event && event.message) || "websocket error");
    });
    try {
      for (const coin of COINS) {
        ws.send(JSON.stringify({ method: "subscribe", subscription: { type: "trades", coin } }));
      }
    } catch (err) {
      console.error(`subscribe failed: ${err.message}`);
      finish(null, "error", `subscribe failed: ${err.message}`);
      return;
    }
    end = setTimeout(() => finish(1000, "collector"), ms);
    ping = setInterval(() => {
      if (Date.now() - lastMessage > timing.idle) {
        console.error("websocket silent: reconnecting");
        finish(null, "idle", "no message within the idle limit");
        return;
      }
      try {
        ws.send(JSON.stringify({ method: "ping" }));
      } catch (err) {
        console.error(`ping failed: ${err.message}`);
        finish(null, "error", `ping failed: ${err.message}`);
      }
    }, timing.ping);
  });
}

export default {
  async scheduled(event, env, ctx) {
    const slot = new Date(event.scheduledTime).toISOString();
    const timing = {
      hold: setting(env, "HOLD_MS", HOLD_MS),
      flush: setting(env, "FLUSH_MS", FLUSH_MS),
      ping: setting(env, "PING_MS", PING_MS),
      idle: setting(env, "IDLE_MS", IDLE_MS),
      connect: setting(env, "CONNECT_TIMEOUT_MS", CONNECT_TIMEOUT_MS),
      stable: setting(env, "STABLE_MS", STABLE_MS),
      delays: env && Array.isArray(env.RECONNECT_DELAYS_MS) ? env.RECONNECT_DELAYS_MS : RECONNECT_DELAYS_MS,
      flushBytes: setting(env, "FLUSH_BYTES", FLUSH_BYTES),
      maxPendingBytes: setting(env, "MAX_PENDING_BYTES", MAX_PENDING_BYTES),
      finalDelays: env && Array.isArray(env.FINAL_RETRY_DELAYS_MS) ? env.FINAL_RETRY_DELAYS_MS : FINAL_RETRY_DELAYS_MS,
    };
    const invocation = crypto.randomUUID().slice(0, 8);
    const startedAt = Date.now();
    const deadline = startedAt + timing.hold;
    const counts = { pongs: 0, acks: 0 };
    const connections = [];
    let pending = [];
    let pendingBytes = 0;
    let chunk = 0;
    let block = 0; // added to the chunk number in the key; see CHUNK_BLOCK
    let writes = 0;
    let writeErrors = 0;
    let dropped = 0;
    let chain = Promise.resolve();
    let sizeFlushQueued = false;

    function frame(messages, number, final) {
      const open = connections.filter((c) => c.opened_ms !== null);
      const last = open.length > 0 ? open[open.length - 1] : null;
      const tradeMessages = messages.filter((m) => m.text.startsWith(TRADES_PREFIX)).length;
      const errorMessages = messages.filter((m) => m.text.startsWith(ERROR_PREFIX)).length;
      const connectedMs = open.reduce((ms, c) => ms + (c.closed_ms ?? Date.now()) - c.opened_ms, 0);
      const header = {
        format: "hl-trades-v1",
        collector: "cf-1t",
        connected: open.length > 0,
        has_trades: tradeMessages > 0,
        has_errors: errorMessages > 0,
        final,
        invocation,
        slot,
        coins: COINS,
        chunk: number,
        started_at: iso(startedAt),
        flushed_at: iso(Date.now()),
        connected_at: open.length > 0 ? iso(open[0].opened_ms) : null,
        closed_at: final && last ? iso(last.closed_ms) : null,
        close_code: final && last ? last.close_code : null,
        connected_s: Math.floor(connectedMs / 1000), // whole seconds, all connections of this run
        connections: connections.map((c) => ({
          n: c.n,
          opened_at: iso(c.opened_ms),
          closed_at: iso(c.closed_ms),
          close_code: c.close_code,
          closed_by: c.closed_by,
          error: c.error,
        })),
        message_count: messages.length,
        trade_messages: tradeMessages,
        error_messages: errorMessages,
        pongs: counts.pongs,
        acks: counts.acks,
        dropped,
        write_errors: writeErrors,
        subrequests: connections.length + writes,
        messages: messages.map((m) => ({ conn: m.conn, seq: m.seq, at: m.at, bytes: m.bytes })),
      };
      return JSON.stringify(header) + "\n" + messages.map((m) => m.text).join("");
    }

    // One chunk write of at most a row's worth of the pending messages. Returns "done" (nothing
    // left), "more" (written, the rest is still pending), "taken" (the key exists: move to the
    // next block) or "failed". The last two keep the messages for the next chunk.
    async function writeChunk(final) {
      let take = 0;
      let size = 0;
      while (take < pending.length && (take === 0 || size + pending[take].bytes + META_BYTES <= timing.maxPendingBytes)) {
        size += pending[take].bytes + META_BYTES;
        take += 1;
      }
      const messages = pending.slice(0, take);
      pending = pending.slice(take);
      pendingBytes -= size;
      const last = final && pending.length === 0;
      writes += 1;
      const n = block + chunk;
      const body = frame(messages, n, last);
      chunk += 1;
      const keep = () => {
        pending = messages.concat(pending);
        pendingBytes += size;
      };
      try {
        const result = await env.DB.prepare("INSERT OR IGNORE INTO chunks (run_time, chunk, body) VALUES (?1, ?2, ?3)")
          .bind(slot, n, body)
          .run();
        if (result && result.meta && result.meta.changes === 0) {
          console.error(`chunk ${n} of ${slot} is already stored (a second invocation of this slot): writing under new numbers`);
          block += CHUNK_BLOCK;
          keep();
          return "taken";
        }
        return pending.length === 0 ? "done" : "more";
      } catch (err) {
        console.error(`D1 write of chunk ${n} of ${slot} failed: ${err.message}`);
        writeErrors += 1;
        keep();
        return "failed";
      }
    }

    // Writes run one after another; the periodic ones leave FINAL_WRITES for the end.
    function flush() {
      chain = chain.then(async () => {
        sizeFlushQueued = false;
        if (writes < MAX_WRITES - FINAL_WRITES) await writeChunk(false);
      });
    }

    function add(message) {
      const bytes = encoder.encode(message.text).length;
      if (pendingBytes + bytes + META_BYTES > timing.maxPendingBytes) {
        dropped += 1;
        if (dropped === 1) console.error("pending messages over the row limit: dropping (counted in `dropped`)");
        return;
      }
      pending.push({ ...message, bytes });
      pendingBytes += bytes + META_BYTES;
      if (pendingBytes >= timing.flushBytes && !sizeFlushQueued) {
        sizeFlushQueued = true;
        flush();
      }
    }

    const flusher = setInterval(flush, timing.flush);
    let failures = 0; // short-lived connections in a row
    try {
      for (let n = 0; n < MAX_CONNECTS; n += 1) {
        if (deadline - Date.now() <= 0) break;
        if (n > 0) {
          const delay = timing.delays[Math.min(failures, timing.delays.length - 1)];
          if (delay >= deadline - Date.now()) break;
          await sleep(delay);
        }
        const record = { n, opened_ms: null, closed_ms: null, close_code: null, closed_by: null, error: null };
        connections.push(record);
        try {
          const ws = await openSocket(Math.min(timing.connect, Math.max(1, deadline - Date.now())));
          ws.binaryType = "arraybuffer";
          ws.accept();
          record.opened_ms = Date.now();
          await holdSocket(ws, record, Math.max(0, deadline - Date.now()), timing, counts, add);
        } catch (err) {
          record.error = String((err && err.message) || err);
          console.error(`websocket connect ${n} failed: ${record.error}`);
        }
        // We closed it because the window ended. A timer can fire a little before Date.now()
        // reaches the deadline, so this, not the clock, ends the run.
        if (record.closed_by === "collector") break;
        const lived = record.opened_ms === null ? 0 : record.closed_ms - record.opened_ms;
        failures = lived >= timing.stable ? 0 : failures + 1;
      }
    } finally {
      clearInterval(flusher);
    }
    await chain;
    let failed = 0;
    while (writes < MAX_WRITES) {
      const result = await writeChunk(true);
      if (result === "done") return;
      if (result === "failed") {
        if (failed >= timing.finalDelays.length) break;
        await sleep(timing.finalDelays[failed]);
        failed += 1;
      }
    }
    // The one failure that loses data: let it show as a failed invocation.
    throw new Error(`the last chunk of ${slot} could not be written: ${pending.length} message(s) lost`);
  },
};
