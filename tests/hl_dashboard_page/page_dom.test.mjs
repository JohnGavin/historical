// The page's own code (docs/hyperliquid-data.js), run against a small stand-in for the browser: a fake
// document, a fake fetch and a Plotly that records its calls (Refs #1099). It covers what the pure
// functions cannot: a late answer for an old pair, the handlers that outlive a pair switch, the error
// state of a failed file, and the words of the captions. The tests share ONE loaded page and run in
// file order: each starts from where the one before left it.
// Run: node --test tests/hl_dashboard_page/page_dom.test.mjs
import { test } from 'node:test';
import assert from 'node:assert/strict';
import { createRequire } from 'node:module';
import { fileURLToPath } from 'node:url';
import path from 'node:path';

const require = createRequire(import.meta.url);
const here = path.dirname(fileURLToPath(import.meta.url));

// ---- the stand-in browser ---------------------------------------------------------------------
class El {
  constructor(tag) {
    this.tag = tag; this.children = []; this.parentNode = null; this.attrs = {}; this.listeners = {};
    this._text = ''; this.hidden = false; this.value = ''; this.title = ''; this.style = {};
    const cls = new Set();
    this.classList = { add: (c) => cls.add(c), remove: (c) => cls.delete(c), contains: (c) => cls.has(c), toggle: (c) => cls.add(c) };
    Object.defineProperty(this, 'className', { get: () => [...cls].join(' '), set: (v) => { cls.clear(); String(v).split(/\s+/).filter(Boolean).forEach((c) => cls.add(c)); } });
  }
  get firstChild() { return this.children[0] || null; }
  get nextSibling() { const i = this.parentNode ? this.parentNode.children.indexOf(this) : -1; return i >= 0 ? this.parentNode.children[i + 1] || null : null; }
  appendChild(c) { c.parentNode = this; this.children.push(c); if (this.tag === 'select' && !this.value && c.value) this.value = c.value; return c; }
  removeChild(c) { const i = this.children.indexOf(c); if (i >= 0) this.children.splice(i, 1); c.parentNode = null; return c; }
  insertBefore(c, ref) { c.parentNode = this; const i = ref ? this.children.indexOf(ref) : -1; if (i < 0) this.children.push(c); else this.children.splice(i, 0, c); return c; }
  remove() { if (this.parentNode) this.parentNode.removeChild(this); }
  get textContent() { return this._text + this.children.map((c) => (c.nodeType === 3 ? c.data : c.textContent)).join(''); }
  set textContent(v) { this._text = String(v); this.children = []; }
  setAttribute(k, v) { this.attrs[k] = String(v); }
  getAttribute(k) { return k in this.attrs ? this.attrs[k] : null; }
  addEventListener(n, f) { (this.listeners[n] = this.listeners[n] || []).push(f); }
  on(n, f) { (this.plotly = this.plotly || {})[n] = f; }
  querySelector() { return null; }
  querySelectorAll() { return []; }
}
const find = (root, pred) => {
  if (pred(root)) return root;
  for (const c of root.children || []) { const r = find(c, pred); if (r) return r; }
  return null;
};

const memo = new Map();
const errors = [];
const realError = console.error;
console.error = (...a) => { errors.push(a.map(String).join(' ')); };
const document = {
  readyState: 'complete', body: new El('body'), documentElement: new El('html'),
  createElement: (t) => new El(t),
  createTextNode: (d) => ({ nodeType: 3, data: d }),
  querySelector: (sel) => { if (!memo.has(sel)) memo.set(sel, new El(sel === '#hl-pair' ? 'select' : 'div')); return memo.get(sel); },
  querySelectorAll: () => [],
  addEventListener() {},
};
const reacts = [];       // every Plotly.react: { id, traces, layout }
const relayouts = [];    // every Plotly.relayout: { id, patch }
const idOf = (el) => [...memo.entries()].find(([, v]) => v === el)?.[0];
const Plotly = {
  react(div, traces, layout) { div.data = traces; reacts.push({ id: idOf(div), traces, layout }); },
  relayout(div, patch) { relayouts.push({ id: idOf(div), patch }); },
  restyle() {}, Plots: { resize() {} },
};
globalThis.MutationObserver = class { observe() {} };
globalThis.window = { location: { search: '', href: 'https://johngavin.github.io/historical/hyperliquid-data.html' },
                      getComputedStyle: () => ({ color: '#ddd', backgroundColor: '#111' }), Plotly, addEventListener() {} };
globalThis.document = document;

// ---- the files the page reads ------------------------------------------------------------------
const pair = (n) => ({ id: '@' + n, key: String(n), pair: 'P' + n + '/USDC', status: 'PASS', n_depeg_real: 1, n_depeg_error: 0 });
const summary = (n) => ({ id: '@' + n, med_dev_bps: 1, p99_dev_bps: 2, share_out: 0.25, first_bar: '2026-03-01', last_bar: '2026-03-20',
                          n_traded_days: 20, finest_grain: '15m', finest_start: '2026-03-01T00:00:00Z', vol_est_recent: 5, vol_est_median_day: 5, liq_med_bps: 1 });
const series1d = (n, day, vol) => ({ id: '@' + n, grain: '1d', t: [day], dev_close_bps: [1], dev_max_bps: [2], traded: [true], vol_est_quote: [vol], range_bps: [1] });
const bar = Date.parse('2026-03-20T00:00:00Z');
const TRADES = 250;
const FILES = {
  'facts.json': { data_through: '2026-03-20', default_window_months: 3, peg_limit_bps: 50, peg_clip_bps: 300, summary_window_days: 90,
                  quality_run_id: '1', judged_at: 'x', built_at: 'x', build_run_id: 'r', build_code_revision: 'c', source_revision: 's',
                  trade_collection_started__1: '2026-03-01', trade_collection_started__2: '2026-03-01' },
  'members.json': { judged: [pair(1), pair(2)], not_judged: [] },
  'peg_summary.json': [summary(1), summary(2)],
  'grain_windows.json': { pairs: [{ id: '@1', grains: [{ grain: '1d', start: '2026-03-01', max_span_days: null }], }, { id: '@2', grains: [{ grain: '1d', start: '2026-03-01', max_span_days: null }] }] },
  'quality.json': [{ id: '@1', level: 'market', check: 'Q7', role: 'report', scope: 'spot', grain: '15m/1h/1d', comparison: '', status: 'PASS', n_problem: 0, reason: '' },
                   { id: '@2', level: 'market', check: 'Q7', role: 'report', scope: 'spot', grain: '15m/1h/1d', comparison: '', status: 'PASS', n_problem: 0, reason: '' },
                   { id: '', level: 'table', check: 'GATE', role: 'gate', scope: 'spot_15m', grain: '15m', comparison: '', status: 'FAIL', n_problem: null, reason: 'the gate withheld the table' }],
  'schema.json': [], 'hover.json': { checks: {}, terms: {} },
  'depeg_days.json': [{ id: '@1', day: '2026-03-19', max_dev_bps: 70, class: 'real_depeg', grains: '15m,1h' },
                      { id: '@2', day: '2026-03-20', max_dev_bps: 70, class: 'real_depeg', grains: '15m,1h' }],
  'peg_1_1d.json': series1d(1, '2026-03-19', 5), 'peg_2_1d.json': series1d(2, '2026-03-20', 1000),
  'peg_2_15m.json': { id: '@2', grain: '15m', t: ['2026-03-20T00:00:00Z'], dev_close_bps: [1], dev_max_bps: [70], traded: [true], vol_est_quote: [1],
                      range_bps: [1], n_trades: [TRADES], collected: [TRADES], n_missing: [0], state: ['complete'] },
  'liq_1.json': { id: '@1', t: ['2026-03-19'], med: [1], p90: [2], n: [3] }, 'liq_2.json': { id: '@2', t: ['2026-03-20'], med: [1], p90: [2], n: [3] },
  'trades_2_2026-03.json': { id: '@2', month: '2026-03', time: Array.from({ length: TRADES }, (_, i) => bar + i * 1000),
                             tid: Array.from({ length: TRADES }, (_, i) => String(1e13 + i)), px: Array(TRADES).fill(1), sz: Array(TRADES).fill(2), side: Array(TRADES).fill('B') },
};
const BROKEN = new Set(['peg_1_15m.json']);                 // listed in the manifest, answers HTTP 503
const listed = [...Object.keys(FILES), ...BROKEN].map((name) => ({ name }));
FILES['manifest.json'] = { files: listed };
const hold = {};                                            // file name -> { promise, resolve }: a slow answer
globalThis.fetch = (url) => {
  const name = String(url).slice(String(url).lastIndexOf('/') + 1);
  return (hold[name] ? hold[name].promise : Promise.resolve()).then(() => {
    if (BROKEN.has(name)) return { ok: false, status: 503 };
    if (!(name in FILES)) return { ok: false, status: 404 };
    return { ok: true, json: () => Promise.resolve(JSON.parse(JSON.stringify(FILES[name]))) };
  });
};
const tick = () => new Promise((r) => setTimeout(r, 5));
const settle = async () => { for (let i = 0; i < 12; i++) await tick(); };
const defer = () => { let resolve; const promise = new Promise((r) => { resolve = r; }); return { promise, resolve }; };
const lastReact = (id) => reacts.filter((r) => r.id === id).pop();
const select = async (id) => { const sel = document.querySelector('#hl-pair'); sel.value = id; sel.listeners.change.forEach((f) => f()); await settle(); };

// ---- the tests ---------------------------------------------------------------------------------
test('M6: the answer for a pair that was left behind never overwrites the pair now selected', async () => {
  hold['peg_1_1d.json'] = defer();                           // pair 1's chart file is slow
  require(process.env.HL_PAGE_JS || path.join(here, '..', '..', 'docs', 'hyperliquid-data.js'));   // HL_PAGE_JS: another copy, to show a test fails on it
  await settle();
  const sel = document.querySelector('#hl-pair');
  assert.equal(sel.value, '@1');
  assert.equal(reacts.filter((r) => r.id === '#peg-plot').length, 0, 'pair 1 is still loading');
  await select('@2');
  assert.deepEqual(lastReact('#peg-plot').traces[0].x, ['2026-03-20'], 'pair 2 is drawn');
  const cap = document.querySelector('#cap-peg').textContent;
  hold['peg_1_1d.json'].resolve();                           // the late answer for pair 1
  await settle();
  assert.deepEqual(lastReact('#peg-plot').traces[0].x, ['2026-03-20'], 'the chart still shows pair 2');
  assert.equal(document.querySelector('#cap-peg').textContent, cap, 'and so does its caption');
});

test('M8: the zoom handler of a time plot fits the pair now shown, not the first pair drawn', async () => {
  const vol = document.querySelector('#vol-plot');
  assert.ok(vol.plotly && vol.plotly.plotly_relayout, 'the handler is bound once');
  await select('@1');                                        // pair 1: one day of volume 5; pair 2 had 1000
  relayouts.length = 0;
  vol.plotly.plotly_relayout({ 'xaxis.range[0]': '2026-03-01', 'xaxis.range[1]': '2026-03-25' });
  const patch = relayouts.filter((r) => r.id === '#vol-plot').pop().patch;
  assert.ok(patch['yaxis.range'][1] < 100, 'the range holds volume 5, not 1000: ' + JSON.stringify(patch['yaxis.range']));
});

test('M7: pair 1 has a flagged day but its 15-minute file fails: the row says error, the console has the cause', async () => {
  const body = document.querySelector('#depeg-table tbody');
  const tr = body.children[0];
  assert.match(tr.textContent, /error/);
  assert.doesNotMatch(tr.textContent, /no bars/);
  assert.ok(errors.some((e) => /peg_1_15m\.json/.test(e) && /503/.test(e)), errors.join(' | '));
});

test('M1: a table-only check row (a failing gate) is in the whole-table card, not in any pair\'s rows, counts or caption', async () => {
  for (const id of ['@1', '@2']) {
    await select(id);
    const own = document.querySelector('#q-table tbody').children.map((r) => r.textContent);
    assert.ok(own.length > 0 && !own.some((t) => /GATE/.test(t)), id + ': ' + own.join(' | '));
    const whole = document.querySelector('#q-whole-table tbody').children.map((r) => r.textContent);
    assert.ok(whole.some((t) => /GATE/.test(t) && /FAIL/.test(t) && /withheld/.test(t)), id + ': ' + whole.join(' | '));
    const m = Object.fromEntries(document.querySelector('#q-metrics tbody').children.map((r) => [r.children[0].textContent, r.children[1].textContent]));
    assert.equal(m['Check rows FAIL'], '0', id + ' counts no whole-table FAIL');
    assert.doesNotMatch(document.querySelector('#cap-quality').textContent, /\d+ failing row/);
  }
  await select('@1');                                        // leave pair 1 selected, as the tests below expect
});

test('roborev 19644: a whole-table GATE FAIL is named in the whole-table card caption, counted 1, and not in the pair caption', async () => {
  await select('@1');
  const cap = document.querySelector('#cap-quality-whole').textContent;
  assert.match(cap, /1 FAIL \(GATE on spot_15m\)/, cap);
  assert.match(cap, /of 1 whole-table rows/, cap);
  assert.doesNotMatch(document.querySelector('#cap-quality').textContent, /GATE/);
});

test('roborev 19648: the whole-table caption defines shown and does not claim every stored result', async () => {
  await select('@1');
  const cap = document.querySelector('#cap-quality-whole').textContent;
  assert.match(cap, /shown = listed, never decides/, cap);
  assert.doesNotMatch(cap, /Every whole-table check result/, cap);
});

test('L6: the share of days beyond the limit is labelled with the whole history it is computed over', async () => {
  const cap = document.querySelector('#cap-peg').textContent;
  const label = document.querySelector('#peg-metrics tbody').children.map((r) => r.children[0].textContent).find((t) => /beyond the limit/.test(t));
  assert.match(label, /whole history/);
  assert.match(cap, /of all 20 traded days/);
  assert.doesNotMatch(cap, /last 90 days; 25/);
});

test('L4: the legend sits below the plot, clear of the title and the toolbar', async () => {
  const lay = lastReact('#peg-plot').layout;
  assert.equal(lay.legend.orientation, 'h');
  assert.ok(lay.legend.y < 0, 'legend.y is ' + lay.legend.y);
});

test('L2: a trade table of more rows than it draws says how many it draws', async () => {
  await select('@2');
  const row = document.querySelector('#depeg-table tbody').children[0];
  row.listeners.click[0]();                                  // open the day
  await settle();
  const detail = row.parentNode.children[1];
  const barRow = find(detail, (e) => e.tag === 'tr' && /hl-row/.test(e.className));
  assert.ok(barRow, 'the bars of the day are listed');
  barRow.listeners.click[0]();                               // open the bar
  await settle();
  const trades = barRow.parentNode.children[barRow.parentNode.children.indexOf(barRow) + 1];
  const heading = find(trades, (e) => /hl-level/.test(e.className)).textContent;
  const drawn = find(trades, (e) => e.tag === 'tbody').children.length;
  assert.equal(drawn, 200);
  assert.match(heading, new RegExp(drawn + ' of ' + TRADES + ' shown'));
});

test.after(() => { console.error = realError; });
