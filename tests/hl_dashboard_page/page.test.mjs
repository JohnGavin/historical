// Pure functions of docs/hyperliquid-data.js (Refs #1099). No network, no DOM: the file is loaded as a
// module by node, where only its exported functions run. Run: node --test tests/hl_dashboard_page/page.test.mjs
import { test } from 'node:test';
import assert from 'node:assert/strict';
import { createRequire } from 'node:module';
import { fileURLToPath } from 'node:url';
import path from 'node:path';

const require = createRequire(import.meta.url);
const here = path.dirname(fileURLToPath(import.meta.url));
const P = require(path.join(here, '..', '..', 'docs', 'hyperliquid-data.js'));

const WINDOWS = { id: '@1', grains: [
  { grain: '1d', start: '2025-05-05', max_span_days: null },
  { grain: '1h', start: '2026-04-01T00:00:00Z', max_span_days: 120 },
  { grain: '15m', start: '2026-10-01T00:00:00Z', max_span_days: 21 }] };

test('grainFor picks daily before the hourly file starts, hourly inside it, 15-minute for a short recent window', () => {
  assert.equal(P.grainFor({ start: '2026-03-01', end: '2026-03-15' }, WINDOWS), '1d');
  assert.equal(P.grainFor({ start: '2026-05-01', end: '2026-05-15' }, WINDOWS), '1h');
  assert.equal(P.grainFor({ start: '2026-11-01', end: '2026-11-10' }, WINDOWS), '15m');
});

test('grainFor: a window wider than a grain allows falls to the next coarser one, and the widest to daily', () => {
  assert.equal(P.grainFor({ start: '2026-11-01', end: '2026-12-20' }, WINDOWS), '1h');     // 49 days: too wide for 15m
  assert.equal(P.grainFor({ start: '2026-05-01', end: '2026-12-20' }, WINDOWS), '1d');     // 233 days: too wide for 1h
  assert.equal(P.grainFor({ start: '2026-11-01', end: '2026-11-10' }, { grains: [] }), '1d');
});

test('a fact with no value prints MISSING FACT and, in strict mode, throws', () => {
  const mk = (k) => ({ k, textContent: '', classList: { list: [], add(c) { this.list.push(c); } }, getAttribute: () => k });
  const els = [mk('n_pairs'), mk('no_such_key'), mk('empty_key')];
  const root = { querySelectorAll: () => els };
  const missing = P.fillFacts(root, { n_pairs: 5, empty_key: '' }, false);
  assert.equal(els[0].textContent, '5');
  assert.equal(els[1].textContent, 'MISSING FACT: no_such_key');
  assert.equal(els[2].textContent, 'MISSING FACT: empty_key');
  assert.deepEqual(missing, ['no_such_key', 'empty_key']);
  assert.ok(els[1].classList.list.includes('hl-fact-missing'));
  assert.throws(() => P.fillFacts(root, { n_pairs: 5 }, true), /MISSING FACT: no_such_key/);
  assert.doesNotThrow(() => P.fillFacts({ querySelectorAll: () => [els[0]] }, { n_pairs: 0 }, true));   // zero is a value
});

// A stand-in element: `closest(selector)` answers for the selectors the element and its ancestors declare.
const node = (declared, parent) => ({
  declared, parent,
  closest(sel) {
    const parts = sel.split(',').map((s) => s.trim());
    for (let n = this; n; n = n.parent) if (n.declared.some((d) => parts.includes(d))) return n;
    return null;
  },
});

test('shouldMaximise is false inside every element with a job of its own, true on the card body and caption', () => {
  const body = node(['.hl-card-body']);
  const caption = node(['.hl-caption'], node(['.hl-card-body']));
  assert.equal(P.shouldMaximise(node([], body)), true);
  assert.equal(P.shouldMaximise(caption), true);
  const excluded = P.NO_MAX.split(',').map((s) => s.trim());
  assert.ok(excluded.length >= 8);
  for (const sel of excluded) {
    const inner = node([], node([sel], body));
    assert.equal(P.shouldMaximise(inner), false, `inside ${sel}`);
  }
  for (const sel of ['.modebar', '[class*="rangeslider"]', 'tr', 'summary', 'details', 'a', 'button:not(.hl-max)', 'input', 'select']) {
    assert.ok(excluded.includes(sel), `${sel} is excluded`);
  }
  assert.equal(P.shouldMaximise(node(['.hl-max'], body)), true);    // the maximise button itself is not in the excluded list
  assert.equal(P.shouldMaximise(node([])), false);                  // outside any card
  assert.equal(P.shouldMaximise(null), false);
});

const S15 = {
  t: ['2026-03-19T10:00:00Z', '2026-03-20T00:00:00Z', '2026-03-20T00:15:00Z', '2026-03-20T00:30:00Z', '2026-03-21T00:00:00Z'],
  n_trades: [4, 5, 2, 0, 3], collected: [null, 3, 2, 0, 3], n_missing: [null, 2, 0, 0, 0],
  state: ['not collected', 'incomplete', 'complete', 'no trades', 'complete'], dev_max_bps: [1, 62, 5, 0, 1], range_bps: [0, 0, 0, 0, 0],
};
const DEPEG = [
  { id: '@1', day: '2026-03-10', max_dev_bps: 62, class: 'real_depeg', grains: '15m,1h' },
  { id: '@1', day: '2026-03-20', max_dev_bps: 70, class: 'real_depeg', grains: '15m,1h' },
  { id: '@1', day: '2026-03-21', max_dev_bps: 55, class: 'real_depeg', grains: '15m,1h' },
  { id: '@1', day: '2026-03-25', max_dev_bps: 90, class: 'real_depeg', grains: '15m,1h' },
  { id: '@1', day: '2026-01-05', max_dev_bps: 99, class: 'real_depeg', grains: '1h,1d' },
];
const WIN = { start: '2026-03-01', end: '2026-03-22' };

test('drilldown: a day outside the zoom is excluded, rows are worst first, and each label says what the collector held', () => {
  const rows = P.dayRows(DEPEG, WIN, S15, '2026-03-19');
  assert.deepEqual(rows.map((r) => r.day), ['2026-03-20', '2026-03-10', '2026-03-21']);      // 01-05 and 03-25 are outside the window
  const [d20, d10, d21] = rows;
  assert.equal(d20.state, 'incomplete');
  assert.equal(d20.n_missing, 2);
  assert.equal(d20.label, '2 missing');
  assert.equal(d20.n_trades, 7);                  // 5 + 2 + 0 in the covered bars of the day
  assert.equal(d10.state, 'not collected');
  assert.equal(d10.label, 'not collected: trade collection started 2026-03-19');
  assert.equal(d21.state, 'complete');
});

test('drilldown: no trades, no bars, and a pair whose collection never started are labelled, not left blank', () => {
  const quiet = { t: ['2026-03-20T00:00:00Z'], n_trades: [0], collected: [0], n_missing: [0], state: ['no trades'] };
  assert.equal(P.dayRows([DEPEG[1]], WIN, quiet, '2026-03-19')[0].state, 'no trades');
  assert.equal(P.dayRows([DEPEG[1]], WIN, { t: [] }, '2026-03-19')[0].state, 'no bars');
  const never = P.dayRows([DEPEG[1]], WIN, S15, 'not started')[0];
  assert.equal(never.state, 'not collected');
  assert.match(never.label, /has not started/);
  assert.equal(P.dayRows([], WIN, S15, '2026-03-19').length, 0);
});

test('barRows gives the bars of one UTC day; tradeRows gives the trades of one bar, in time order', () => {
  assert.deepEqual(P.barRows(S15, '2026-03-20').map((b) => b.t.slice(11, 16)), ['00:00', '00:15', '00:30']);
  const a = Date.parse('2026-03-20T00:00:00Z');
  const file = { time: [a + 400000, a + 120000, a + 900000, a - 1], tid: ['3', '1', '4', '0'], px: [1, 1, 1, 1], sz: [1, 2, 3, 4], side: ['B', 'A', 'B', 'A'] };
  const rows = P.tradeRows([file], '2026-03-20T00:00:00Z');
  assert.deepEqual(rows.map((r) => r.tid), ['1', '3']);                    // the trade at the next bar's open and the one before are out
});

test('?data= is refused unless it stays on the page origin', () => {
  const href = 'https://johngavin.github.io/historical/hyperliquid-data.html';
  assert.equal(P.resolveBase('', href).base, P.HL_DEFAULT_BASE);
  for (const bad of ['https://evil.example/', '//evil.example/', '/\\evil.example/', 'javascript:alert(1)', 'data:text/plain,x', 'http://johngavin.github.io.evil.example/']) {
    const r = P.resolveBase('?data=' + encodeURIComponent(bad), href);
    assert.equal(r.base, P.HL_DEFAULT_BASE, bad);
    assert.ok(r.error, `${bad} is reported`);
  }
  const ok = P.resolveBase('?data=./out/', href);
  assert.equal(ok.base, 'https://johngavin.github.io/historical/out/');
  assert.equal(ok.error, null);
  assert.equal(P.resolveBase('?data=out', href).base, 'https://johngavin.github.io/historical/out/');
});

test('the peg chart clips at the limit of the axis and keeps the true value of an outlier for its hover', () => {
  const c = P.clipSeries(['a', 'b', 'c', 'd'], [10, 400, -700, null], 300);
  assert.deepEqual(c.y, [10, null, null, null]);
  assert.deepEqual(c.edgeX, ['b', 'c']);
  assert.deepEqual(c.edgeY, [300, -300]);
  assert.deepEqual(c.edgeActual, [400, -700]);
  const r = P.fitRange([{ x: ['2026-03-01', '2026-03-02'], y: [10, 20] }], '2026-03-01', '2026-03-02', 50, 300);
  assert.ok(r[0] < -50 && r[1] > 50 && r[1] <= 300);                       // holds the limit lines, stays inside the clip
  const wide = P.fitRange([{ x: ['2026-03-01'], y: [5000] }], '2026-03-01', '2026-03-02', 50, 300);
  assert.equal(wide[1], 300);
});

// ---- fixes for the review findings on PR #1301 (roborev jobs 19630, 19632, 19633, 19639, 19640) ----

test('H3: a day with some bars the collector did not cover is partial, never "all trades collected"', () => {
  const s = {
    t: ['2026-03-20T00:00:00Z', '2026-03-20T00:15:00Z', '2026-03-20T00:30:00Z'],
    n_trades: [5, 2, 3], collected: [null, 2, 3], n_missing: [null, 0, 0],
    state: ['not collected', 'complete', 'complete'], dev_max_bps: [1, 1, 1], range_bps: [0, 0, 0],
  };
  const [d] = P.dayRows([DEPEG[1]], WIN, s, '2026-03-19');
  assert.equal(d.state, 'partial');
  assert.match(d.label, /1 of 3 bars/);
  assert.notEqual(d.label, 'all trades collected');
  assert.equal(d.n_trades, 5);                       // only the covered bars are summed
  // every bar covered: unchanged
  const full = { ...s, collected: [3, 2, 3], state: ['complete', 'complete', 'complete'], n_missing: [0, 0, 0] };
  assert.equal(P.dayRows([DEPEG[1]], WIN, full, '2026-03-19')[0].label, 'all trades collected');
  // an incomplete day that is also partly uncovered says both
  const inc = { ...s, state: ['not collected', 'incomplete', 'complete'], n_missing: [null, 1, 0] };
  const di = P.dayRows([DEPEG[1]], WIN, inc, '2026-03-19')[0];
  assert.equal(di.state, 'incomplete');
  assert.match(di.label, /1 missing/);
  assert.match(di.label, /1 of 3 bars/);
});

test('M7: when the 15-minute file cannot be loaded a flagged day says so, it does not say "no bars"', () => {
  const rows = P.dayRows([DEPEG[1]], WIN, null, '2026-03-19', new Error('HTTP 503'));
  assert.equal(rows[0].state, 'error');
  assert.match(rows[0].label, /HTTP 503/);
  assert.equal(P.dayRows([DEPEG[1]], WIN, null, '2026-03-19')[0].state, 'no bars');   // no error given: unchanged
  // a day before the collector started needs no bars, so a failed load does not matter there
  assert.equal(P.dayRows([DEPEG[0]], WIN, null, '2026-03-19', new Error('x'))[0].state, 'not collected');
});

test('L5: a dragged window keeps its time of day, and the default window holds the whole newest day', () => {
  const w = P.rangeOf({ 'xaxis.range[0]': '2026-12-01 06:00:00', 'xaxis.range[1]': '2026-12-20 23:45:30.5' });
  assert.equal(w.start, '2026-12-01 06:00:00');
  assert.equal(w.end, '2026-12-20 23:45:30.5');
  assert.equal(P.rangeOf({}), null);
  const d = P.defaultWindowOf('2026-12-20', 3);
  assert.equal(d.start, '2026-09-20');
  assert.ok(Date.parse(d.end) >= Date.parse('2026-12-20T23:45:00Z'), d.end);      // the 23:45 bar of the last day is inside
  assert.ok(Date.parse(d.end) < Date.parse('2026-12-21T01:00:00Z'), d.end);       // and not a day more
  // the vertical fit reads the whole last day too, whatever the window's time of day
  const r = P.fitRange([{ x: ['2026-12-20T23:45:00Z'], y: [200] }], '2026-12-01', '2026-12-20 12:00:00', 50, 300);
  assert.ok(r[1] > 200, 'the last day is in the fitted range');
});
