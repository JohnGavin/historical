// The Hyperliquid stablecoin data page (docs/hyperliquid-data.qmd; Refs #1099).
// It reads JSON files that R/hl_dashboard/_targets.R wrote and .github/workflows/hl-dashboard.yml
// published to Hugging Face, listed in manifest.json. Nothing is computed from a typed number:
// every number in the prose is a <span data-fact="key"> filled from facts.json, and a key with no
// value prints "MISSING FACT: key" and logs an error.
// The pure functions (no DOM, no network) are exported for tests/hl_dashboard_page/page.test.mjs.
(function () {
  'use strict';

  var HL_DEFAULT_BASE = 'https://huggingface.co/datasets/JohnGavin/finance-data/resolve/main/hyperliquid/dashboard/stablecoins/';
  var GRAIN_WORD = { '1d': 'daily', '1h': 'hourly', '15m': '15-minute' };
  var BAR_SECONDS = { '15m': 900 }; // the one grain whose bars open to trades
  var MAX_TRADE_ROWS = 200;         // rows of one bar's trade table; the heading says how many of the bar's trades these are

  // ---- pure functions -------------------------------------------------------------------------

  // `?data=` may point the page at another copy of the files, but only on the page's own origin
  // (a relative path, for a local test). Anything else, including //host, /\host and javascript:,
  // is refused and the default (Hugging Face) is used; `error` says so.
  function resolveBase(search, href) {
    var m = /[?&]data=([^&]*)/.exec(search || '');
    if (!m) return { base: HL_DEFAULT_BASE, error: null };
    var raw;
    try { raw = decodeURIComponent(m[1]); } catch (e) { return { base: HL_DEFAULT_BASE, error: '?data= is not valid text' }; }
    var u;
    try { u = new URL(raw, href); } catch (e) { return { base: HL_DEFAULT_BASE, error: '?data= is not a valid address' }; }
    var here = new URL(href);
    if (u.origin !== here.origin || (u.protocol !== 'http:' && u.protocol !== 'https:' && u.protocol !== 'file:')) {
      return { base: HL_DEFAULT_BASE, error: '?data= must be a path on this site; ' + u.origin + ' was refused' };
    }
    var p = u.href;
    return { base: p.charAt(p.length - 1) === '/' ? p : p + '/', error: null };
  }

  function day10(s) { return String(s).slice(0, 10); }
  function spanDays(a, b) { return (Date.parse(day10(b) + 'T00:00:00Z') - Date.parse(day10(a) + 'T00:00:00Z')) / 86400000; }

  // The grain to draw for a window {start, end}. `windows` is one pair's entry of grain_windows.json
  // ({grains: [{grain, start, max_span_days}]}): the finest grain whose range holds the window's start and
  // whose widest span is not exceeded; else daily.
  function grainFor(win, windows) {
    var order = ['15m', '1h'];
    for (var i = 0; i < order.length; i++) {
      var g = (windows.grains || []).filter(function (x) { return x.grain === order[i]; })[0];
      if (!g || !g.start || g.max_span_days == null) continue;
      if (day10(win.start) >= day10(g.start) && spanDays(win.start, win.end) <= g.max_span_days) return order[i];
    }
    return '1d';
  }

  // Fills every [data-fact] under `root`. A missing, null or empty value prints MISSING FACT and logs;
  // `strict` also throws, so a test (or a build step) cannot pass over it.
  function fillFacts(root, facts, strict) {
    var missing = [];
    root.querySelectorAll('[data-fact]').forEach(function (el) {
      var k = el.getAttribute('data-fact');
      var v = facts && Object.prototype.hasOwnProperty.call(facts, k) ? facts[k] : null;
      if (v === null || v === undefined || v === '') {
        el.textContent = 'MISSING FACT: ' + k;
        if (el.classList) el.classList.add('hl-fact-missing');
        missing.push(k);
        if (typeof console !== 'undefined') console.error('MISSING FACT: ' + k);
      } else {
        el.textContent = String(v);
      }
    });
    if (strict && missing.length > 0) throw new Error('MISSING FACT: ' + missing.join(', '));
    return missing;
  }

  // The peg chart's points beyond +-clip bps are drawn at the edge, as marks, and hover gives the true value.
  function clipSeries(t, y, clip) {
    var out = { x: [], y: [], edgeX: [], edgeY: [], edgeActual: [] };
    for (var i = 0; i < t.length; i++) {
      var v = y[i];
      if (v === null || v === undefined) { out.x.push(t[i]); out.y.push(null); continue; }
      if (Math.abs(v) > clip) {
        out.x.push(t[i]); out.y.push(null);
        out.edgeX.push(t[i]); out.edgeY.push(v > 0 ? clip : -clip); out.edgeActual.push(v);
      } else { out.x.push(t[i]); out.y.push(v); }
    }
    return out;
  }

  // The vertical range for a window: what the data in it spans, widened to hold +-limit, capped at +-clip.
  function fitRange(series, x0, x1, limit, clip) {
    var lo = Infinity, hi = -Infinity, d0 = day10(x0), d1 = day10(x1);   // whole days, whatever time of day the window has
    series.forEach(function (s) {
      for (var i = 0; i < s.x.length; i++) {
        var v = s.y[i];
        if (v === null || v === undefined || day10(s.x[i]) < d0 || day10(s.x[i]) > d1) continue;
        if (v < lo) lo = v;
        if (v > hi) hi = v;
      }
    });
    if (!isFinite(lo)) { lo = -limit; hi = limit; }
    lo = Math.min(lo, -limit); hi = Math.max(hi, limit);
    var pad = (hi - lo) * 0.08;
    return [Math.max(-clip, lo - pad), Math.min(clip, hi + pad)];
  }

  function monthsBack(lastDay, months) {
    var d = new Date(day10(lastDay) + 'T00:00:00Z');
    d.setUTCMonth(d.getUTCMonth() - months);
    return d.toISOString().slice(0, 10);
  }

  // The window the page opens with: `months` back from the last day, to the end of that last day, so the
  // bars of the newest day are inside it.
  function defaultWindowOf(dataThrough, months) {
    return { start: monthsBack(dataThrough, months), end: day10(dataThrough) + 'T23:59:59Z' };
  }

  // A dragged window from Plotly's relayout event, keeping the time of day (the axis must not be cut at
  // midnight: the newest day's bars would fall off the edge). Callers that need days use day10().
  function rangeOf(ev) {
    var a = ev['xaxis.range[0]'], b = ev['xaxis.range[1]']; // data-fixed="plotly relayout event key"
    if (a === undefined && ev['xaxis.range']) { a = ev['xaxis.range'][0]; b = ev['xaxis.range'][1]; }
    return a === undefined || b === undefined ? null : { start: String(a), end: String(b) };
  }

  function columnsToRows(s, names) {
    var rows = [];
    for (var i = 0; i < s.t.length; i++) {
      var r = {};
      names.forEach(function (n) { r[n] = s[n] ? s[n][i] : null; });
      r.t = s.t[i];
      rows.push(r);
    }
    return rows;
  }

  // The 15-minute bars of one UTC day from the pair's 15-minute series (column arrays).
  function barRows(series15, day) {
    if (!series15 || !series15.t) return [];
    return columnsToRows(series15, ['n_trades', 'collected', 'n_missing', 'state', 'dev_max_bps', 'range_bps'])
      .filter(function (r) { return day10(r.t) === day; });
  }

  // Level 2 of the drilldown: the days of `depeg` (rows of depeg_days.json for one pair) inside the window,
  // worst first, each with what the collector held of its 15-minute bars. `start` is the pair's collection
  // start fact (a date, or "not started"). `loadError` is the error of loading the 15-minute file, if it failed:
  // a day that needs its bars then says so instead of "no bars". A day in which the collector covered only some
  // of the bars is "partial" (or says so next to "incomplete"), never "all trades collected".
  function dayRows(depeg, win, series15, start, loadError) {
    var inside = depeg.filter(function (r) { return r.day >= day10(win.start) && r.day <= day10(win.end); });
    inside.sort(function (a, b) { return b.max_dev_bps - a.max_dev_bps; });
    return inside.map(function (r) {
      var row = { day: r.day, max_dev_bps: r.max_dev_bps, cls: r.class, grains: r.grains,
                  n_bars: 0, n_trades: null, collected: null, n_missing: null, state: '', label: '' };
      if (!start || start === 'not started') {
        row.state = 'not collected'; row.label = 'trade collection has not started for this pair';
        return row;
      }
      if (r.day < start) {
        row.state = 'not collected'; row.label = 'not collected: trade collection started ' + start;
        return row;
      }
      if (loadError) {
        row.state = 'error'; row.label = 'the bars of the finest grain could not be loaded: ' + (loadError.message || loadError);
        return row;
      }
      var bars = barRows(series15, r.day);
      row.n_bars = bars.length;
      if (bars.length === 0) { row.state = 'no bars'; row.label = 'no bars of this grain for this day'; return row; }
      var held = bars.filter(function (b) { return b.state !== 'not collected'; });
      var uncovered = bars.length - held.length;
      var note = uncovered + ' of ' + bars.length + ' bars not covered by the collector';
      var sum = function (k) { return held.reduce(function (a, b) { return a + (b[k] || 0); }, 0); };
      row.n_trades = sum('n_trades'); row.collected = sum('collected'); row.n_missing = sum('n_missing');
      if (held.length === 0) { row.state = 'not collected'; row.label = 'the collector did not cover these bars'; }
      else if (held.some(function (b) { return b.state === 'incomplete'; })) { row.state = 'incomplete'; row.label = row.n_missing + ' missing'; }
      else if (held.some(function (b) { return b.state === 'excess'; })) { row.state = 'excess'; row.label = 'more trades than the bars count'; }
      else if (row.n_trades === 0) { row.state = 'no trades'; row.label = 'no trades in the bars'; }
      else { row.state = 'complete'; row.label = 'all trades collected'; }
      if (uncovered > 0 && held.length > 0) {
        if (row.state === 'complete' || row.state === 'no trades') { row.label = note + '; the rest: ' + row.label; row.state = 'partial'; }
        else row.label += '; ' + note;
      }
      return row;
    });
  }

  // Level 4: the trades of one bar, from the pair's trade files (column arrays; time in milliseconds).
  function tradeRows(files, barStartIso, seconds) {
    var a = Date.parse(barStartIso), b = a + (seconds || BAR_SECONDS['15m']) * 1000, out = [];
    (files || []).forEach(function (f) {
      for (var i = 0; i < f.time.length; i++) {
        if (f.time[i] >= a && f.time[i] < b) out.push({ time: f.time[i], tid: f.tid[i], px: f.px[i], sz: f.sz[i], side: f.side[i] });
      }
    });
    out.sort(function (p, q) { return p.time - q.time; });
    return out;
  }

  // A click on the card's body or caption may maximise it; a click on anything that has a job of its own
  // (the plot's toolbar and slider, a table row, a summary, a link, a control) never does.
  var NO_MAX = '.modebar, .js-plotly-plot, [class*="rangeslider"], tr, summary, details, a, button:not(.hl-max), input, select, textarea, label';
  function shouldMaximise(target) {
    if (!target || typeof target.closest !== 'function') return false;
    if (target.closest(NO_MAX)) return false;
    return !!target.closest('.hl-card-body, .hl-caption');
  }

  var pure = { HL_DEFAULT_BASE: HL_DEFAULT_BASE, resolveBase: resolveBase, grainFor: grainFor, fillFacts: fillFacts,
               clipSeries: clipSeries, fitRange: fitRange, monthsBack: monthsBack, barRows: barRows, dayRows: dayRows,
               rangeOf: rangeOf, defaultWindowOf: defaultWindowOf,
               tradeRows: tradeRows, shouldMaximise: shouldMaximise, spanDays: spanDays, NO_MAX: NO_MAX };
  if (typeof module !== 'undefined' && module.exports) module.exports = pure;
  if (typeof window === 'undefined' || typeof document === 'undefined') return;
  window.HL_PAGE = pure;

  // ---- the page -------------------------------------------------------------------------------
  var $ = function (s, r) { return (r || document).querySelector(s); };
  var $$ = function (s, r) { return Array.prototype.slice.call((r || document).querySelectorAll(s)); };
  function el(tag, cls, text) {
    var e = document.createElement(tag);
    if (cls) e.className = cls;
    if (text !== undefined && text !== null) e.textContent = String(text);
    return e;
  }
  function cell(text, cls, title) {
    var c = el('td', cls, text === null || text === undefined ? '' : text);
    if (title) c.title = title;
    return c;
  }
  function row(cells, cls) { var r = el('tr', cls); cells.forEach(function (c) { r.appendChild(c); }); return r; }
  function clear(node) { while (node.firstChild) node.removeChild(node.firstChild); return node; }
  function n0(v) { return v === null || v === undefined ? 'n/a' : Number(v).toLocaleString('en-GB', { maximumFractionDigits: 0 }); }
  function n1(v) { return v === null || v === undefined ? 'n/a' : Number(v).toLocaleString('en-GB', { maximumFractionDigits: 1 }); }
  function pct(v) { return v === null || v === undefined ? 'n/a' : (100 * v).toFixed(1) + '%'; }

  var S = { base: null, manifest: {}, cache: {}, facts: null, members: null, summary: null, windows: null,
            quality: null, depeg: null, schema: null, hover: null, pair: null, window: null, plots: [],
            gen: 0 };   // counts the pair switches: an answer for an older pair is dropped

  function fail(msg, err) {
    console.error(msg, err || '');
    var box = $('#hl-error');
    if (box) { box.textContent = msg; box.hidden = false; }
  }

  // Only files the manifest lists are read; a name it does not list is an error, never a guess.
  function getJson(name) {
    if (S.cache[name]) return S.cache[name];
    var ent = S.manifest[name];
    if (!ent) return Promise.reject(new Error(name + ' is not listed in manifest.json'));
    S.cache[name] = fetch(S.base + name, { cache: 'no-cache' }).then(function (r) {
      if (!r.ok) throw new Error(name + ': HTTP ' + r.status);
      return r.json();
    });
    S.cache[name].catch(function () { delete S.cache[name]; });
    return S.cache[name];
  }

  function glossTerm(key, text) {
    var s = el('span', 'hl-term', text || key);
    s.setAttribute('data-term', key);
    return s;
  }
  function armTips(root) {
    if (!window.tippy || !S.hover) return;
    $$('.hl-term', root).forEach(function (t) {
      var tip = S.hover.terms[t.getAttribute('data-term')];
      if (tip && !t._tip) { t._tip = true; window.tippy(t, { content: tip, allowHTML: false }); }
    });
  }

  // 7-item caption: description, variables and units, labels, findings, source, see also, glossary.
  // `c` maps each to a string or an array of strings and glossary-term nodes.
  function caption(id, c) {
    var box = clear($('#' + id));
    [['Figure.', c.what], ['Variables and units:', c.vars], ['Labels:', c.labels], ['Findings:', c.concl],
     ['Source:', c.source], ['See also:', c.see], ['Glossary:', c.gloss]].forEach(function (p) {
      box.appendChild(el('b', null, p[0] + ' '));
      [].concat(p[1]).forEach(function (x) { box.appendChild(typeof x === 'string' ? document.createTextNode(x) : x); });
      box.appendChild(document.createTextNode(' '));
    });
    armTips(box);
  }
  function metric(id, rows) {
    var b = clear($('#' + id + ' tbody'));
    rows.forEach(function (r) { b.appendChild(row([cell(r[0]), cell(r[1], 'num')])); });
  }

  // ---- plotting ----
  function theme() {
    var cs = window.getComputedStyle(document.body);
    var dark = (document.documentElement.getAttribute('data-bs-theme') || 'dark') === 'dark';
    return { fg: cs.color, bg: cs.backgroundColor, grid: dark ? 'rgba(255,255,255,0.15)' : 'rgba(0,0,0,0.15)',
             a: dark ? '#6cb4ff' : '#1f5fa6', b: dark ? '#ffb454' : '#a85a00', c: dark ? '#ff6b6b' : '#b00020' };
  }
  function layout(o) {
    var t = theme();
    return { paper_bgcolor: t.bg, plot_bgcolor: t.bg, font: { color: t.fg }, margin: { t: 30, r: 20, b: 110, l: 70 },
             showlegend: true, legend: { orientation: 'h', yanchor: 'top', y: -0.42 },
             xaxis: { type: 'date', gridcolor: t.grid, rangeslider: { visible: true, thickness: 0.08 }, range: o.xrange },
             yaxis: { title: { text: o.ytitle }, gridcolor: t.grid, zerolinecolor: t.grid, range: o.yrange },
             shapes: o.shapes || [] };
  }
  function restyleAll() {
    var t = theme();
    S.plots.forEach(function (p) {
      if (!p.data || !window.Plotly) return;
      window.Plotly.relayout(p, { paper_bgcolor: t.bg, plot_bgcolor: t.bg, 'font.color': t.fg,
                                  'xaxis.gridcolor': t.grid, 'yaxis.gridcolor': t.grid, 'yaxis.zerolinecolor': t.grid });
      window.Plotly.restyle(p, { 'line.color': [t.a, t.b, t.c], 'marker.color': [t.a, t.b, t.c] });
    });
  }
  new MutationObserver(restyleAll).observe(document.documentElement, { attributes: true, attributeFilter: ['data-bs-theme'] });
  new MutationObserver(restyleAll).observe(document.body, { attributes: true, attributeFilter: ['class'] });

  function track(div) { if (S.plots.indexOf(div) < 0) S.plots.push(div); }

  // ---- tabs ----
  function currentWindows() { return S.windows.pairs.filter(function (p) { return p.id === S.pair.id; })[0]; }
  function defaultWindow() { return defaultWindowOf(S.facts.data_through, S.facts.default_window_months); }
  function seriesName(grain) { return 'peg_' + S.pair.key + '_' + grain + '.json'; }

  function renderQuality() {
    // this pair's market rows; the table-level rows (a gate, a freshness check) hold for every pair and
    // are drawn apart, in the whole-table card, and left out of this pair's counts and caption
    var rows = S.quality.filter(function (r) { return r.id === S.pair.id && r.level !== 'table'; });
    var whole = S.quality.filter(function (r) { return r.level === 'table'; });
    var cnt = {};
    rows.forEach(function (r) { cnt[r.status] = (cnt[r.status] || 0) + 1; });
    metric('q-metrics', [
      ['Q7 peg verdict', S.pair.status],
      ['Days more than the peg limit from the peg', n0(S.pair.n_depeg_real + S.pair.n_depeg_error)],
      ['Check rows FAIL', n0(cnt.FAIL || 0)], ['Check rows INDETERMINATE', n0(cnt.INDETERMINATE || 0)],
      ['Check rows NOT RUN', n0(cnt['NOT RUN'] || 0)], ['Check rows PASS', n0(cnt.PASS || 0)],
      ['Check rows that decide nothing (role shown)', n0(rows.filter(function (r) { return r.role === 'shown'; }).length)]]);
    var b = clear($('#q-table tbody'));
    rows.forEach(function (r) {
      var help = S.hover.checks[r.check] || r.check;
      b.appendChild(row([cell(r.check, '', help), cell(r.scope), cell(r.grain), cell(r.comparison), cell(r.status, 'st-' + r.status.replace(' ', '_')),
                         cell(r.n_problem === null ? '' : r.n_problem, 'num'), cell(r.reason)]));
    });
    var wb = clear($('#q-whole-table tbody'));
    whole.forEach(function (r) {
      var help = S.hover.checks[r.check] || r.check;
      wb.appendChild(row([cell(r.check, '', help), cell(r.scope), cell(r.grain), cell(r.comparison), cell(r.status, 'st-' + r.status.replace(' ', '_')),
                          cell(r.n_problem === null ? '' : r.n_problem, 'num'), cell(r.reason)]));
    });
    var wbad = function (st) { return whole.filter(function (r) { return r.status === st; }).map(function (r) { return r.check + ' on ' + r.scope; }); };
    var wfail = wbad('FAIL'), windet = wbad('INDETERMINATE'), wnot = wbad('NOT RUN');
    var wpart = function (label, a) { return a.length ? n0(a.length) + ' ' + label + ' (' + a.join(', ') + ')' : ''; };
    var wparts = [wpart('FAIL', wfail), wpart('INDETERMINATE', windet), wpart('NOT RUN', wnot)].filter(function (x) { return x; });
    caption('cap-quality-whole', {
      what: 'The spot-table checks that have no per-market rows (such as gates and the exempted-bars count), worst first, from the weekly run. Each one holds for every pair and is counted here, never in a pair\'s rows above.',
      vars: 'one row per check and table; Problems counts what the check flagged; no units.',
      labels: 'FAIL = a problem was found; INDETERMINATE = the check could not decide (the reason says why); NOT RUN = it did not run, which is never a pass; shown = listed, never decides.',
      concl: whole.length === 0 ? 'no whole-table check result was stored.' :
             wparts.length ? wparts.join('; ') + ', of ' + n0(whole.length) + ' whole-table rows. Read the reason, not only the status.' :
             'none of the ' + n0(whole.length) + ' whole-table rows failed, was indeterminate or did not run.',
      source: ['quality_results.parquet on Hugging Face, weekly run ', S.facts.quality_run_id, ', judged ', S.facts.judged_at, ' UTC.'],
      see: 'the card above for this pair\'s own rows.',
      gloss: [glossTerm('indeterminate', 'INDETERMINATE'), ' is a third outcome: the check could not be answered.']
    });
    var fails = rows.filter(function (r) { return r.status === 'FAIL'; }).map(function (r) { return r.check + ' on ' + r.scope; });
    caption('cap-quality', {
      what: 'Every check result the weekly run stored for this pair, worst first (FAIL, INDETERMINATE, NOT RUN, shown, PASS). Checks that apply to a whole table, not one pair, are in the next card and are not counted here.',
      vars: 'one row per check, table and comparison; Problems counts what the check flagged; no units.',
      labels: 'FAIL = a problem was found; INDETERMINATE = the check could not decide (the reason says why); NOT RUN = it did not run, which is never a pass; shown = listed, never decides. Hover a check for what it tests.',
      concl: fails.length ? fails.length + ' failing row(s): ' + fails.join(', ') + '. Read the reason, not only the status.' : 'no failing row for this pair.',
      source: ['quality_results.parquet on Hugging Face, weekly run ', S.facts.quality_run_id, ', judged ', S.facts.judged_at, ' UTC (these results come from that earlier run, not from this page\'s build).'],
      see: 'the Peg tab for the distance from the peg; the Schema tab for the columns of each table.',
      gloss: [glossTerm('indeterminate', 'INDETERMINATE'), ' is a third outcome: the check could not be answered.']
    });
  }

  var pegState = { grain: null, busy: false };
  function drawPeg(grain, s, xrange) {
    var div = $('#peg-plot'), t = theme(), clip = S.facts.peg_clip_bps, lim = S.facts.peg_limit_bps;
    var c1 = clipSeries(s.t, s.dev_close_bps, clip), c2 = clipSeries(s.t, s.dev_max_bps, clip);
    var line = function (y) { return { type: 'line', xref: 'paper', x0: 0, x1: 1, yref: 'y', y0: y, y1: y, line: { color: t.fg, width: 1, dash: 'dash' } }; };
    var edgeX = c1.edgeX.concat(c2.edgeX), edgeY = c1.edgeY.concat(c2.edgeY), edgeA = c1.edgeActual.concat(c2.edgeActual);
    var traces = [
      { x: c1.x, y: c1.y, name: 'Close vs peg (bps)', mode: 'lines', type: 'scatter', line: { color: t.a, width: 1.6 },
        hovertemplate: '%{x}: %{y:,.1f} bps<extra>close</extra>' },
      { x: c2.x, y: c2.y, name: 'Worst of high and low (bps)', mode: 'markers', type: 'scatter', marker: { color: t.b, size: 4 },
        hovertemplate: '%{x}: %{y:,.1f} bps<extra>worst of high and low</extra>' },
      { x: edgeX, y: edgeY, customdata: edgeA, name: 'Beyond the chart (marked at the edge)', mode: 'markers', type: 'scatter',
        marker: { color: t.c, size: 7, symbol: 'x' }, hovertemplate: '%{x}: %{customdata:,.1f} bps (off the chart)<extra>outlier</extra>' }];
    var x0 = day10(xrange.start), x1 = day10(xrange.end);
    var lay = layout({ xrange: [xrange.start, xrange.end], ytitle: 'Distance from the peg (bps)', shapes: [line(lim), line(-lim)],
                       yrange: fitRange([{ x: c1.x, y: c1.y }, { x: c2.x, y: c2.y }], x0, x1, lim, clip) });
    window.Plotly.react(div, traces, lay, { responsive: true, displaylogo: false, scrollZoom: true });
    track(div);
    pegState.grain = grain;
    $('#peg-grain').textContent = 'Window ' + x0 + ' to ' + x1 + ': drawing ' + GRAIN_WORD[grain] + ' bars.';
    if (!div._hlBound) {
      div._hlBound = true;
      div.on('plotly_relayout', function (ev) {
        var w = rangeOf(ev);
        if (!w || pegState.busy) return;
        S.window = w;
        onWindow(w);
      });
    }
  }
  function onWindow(w) {
    var g = grainFor(w, currentWindows()), gen = S.gen;
    pegState.busy = true;
    getJson(seriesName(g)).then(function (s) {
      if (gen !== S.gen) return;                       // the pair changed while this file was loading
      if (g !== pegState.grain) drawPeg(g, s, w);
      else {
        var div = $('#peg-plot');
        var c1 = clipSeries(s.t, s.dev_close_bps, S.facts.peg_clip_bps), c2 = clipSeries(s.t, s.dev_max_bps, S.facts.peg_clip_bps);
        window.Plotly.relayout(div, { 'yaxis.range': fitRange([{ x: c1.x, y: c1.y }, { x: c2.x, y: c2.y }], w.start, w.end, S.facts.peg_limit_bps, S.facts.peg_clip_bps) });
        $('#peg-grain').textContent = 'Window ' + day10(w.start) + ' to ' + day10(w.end) + ': drawing ' + GRAIN_WORD[g] + ' bars.';
      }
      renderDepeg(gen);
    }).catch(function (e) { fail('Could not load ' + seriesName(g) + ': ' + e.message, e); })
      .then(function () { pegState.busy = false; });
  }

  function renderPeg(gen) {
    var sm = S.summary.filter(function (r) { return r.id === S.pair.id; })[0];
    var days = S.facts.summary_window_days;
    metric('peg-metrics', [
      ['Median distance from the peg, last ' + days + ' days (bps)', n1(sm.med_dev_bps)],
      ['99th percentile distance, last ' + days + ' days (bps)', n1(sm.p99_dev_bps)],
      ['Traded days beyond the limit of ' + S.facts.peg_limit_bps + ' bps (whole history)', pct(sm.share_out)],
      ['First and last daily bar', sm.first_bar + ' to ' + sm.last_bar],
      ['Finest grain and where it starts', GRAIN_WORD[sm.finest_grain] + ', from ' + day10(sm.finest_start)]]);
    S.window = defaultWindow();
    var g = grainFor(S.window, currentWindows());
    return getJson(seriesName(g)).then(function (s) {
      if (gen !== S.gen) return;                       // another pair was chosen meanwhile: draw nothing
      drawPeg(g, s, S.window);
      caption('cap-peg', {
        what: 'How far each close, and the worst point inside each bar, sat from the peg. The slider starts at the last ' + S.facts.default_window_months + ' months; dragging it re-fits the vertical scale and swaps to finer bars when the window is narrow enough.',
        vars: ['x = time (UTC); y = distance from the peg in ', glossTerm('bps'), ' (positive = above); dashed lines = the +-' + S.facts.peg_limit_bps + ' bps limit of check Q7; the vertical range stops at +-' + S.facts.peg_clip_bps + ' bps.'],
        labels: 'line = close; dots = worst of the high and low; red crosses = points beyond the chart, drawn at its edge (hover shows the true value); only bars with trades are drawn.',
        concl: 'median distance ' + n1(sm.med_dev_bps) + ' bps and 99th percentile ' + n1(sm.p99_dev_bps) + ' bps over the last ' + days + ' days; over the whole history, ' + pct(sm.share_out) + ' of all ' + n0(sm.n_traded_days) + ' traded days were beyond the limit.',
        source: 'spot_daily, spot_hourly and spot_15m on Hugging Face, data through ' + S.facts.data_through + '; the limit is HLQ_PEG_LIMIT_BPS in R/hl_quality.R.',
        see: 'the Depeg days tab for the days beyond the limit; the Quality tab for the Q7 verdict.',
        gloss: [glossTerm('bps'), ', ', glossTerm('peg'), '.']
      });
    });
  }

  function expandRow(tr, build) {
    if (tr._detail) { tr._detail.remove(); tr._detail = null; return; }
    var d = el('tr', 'hl-detail'), c = el('td'); c.colSpan = tr.children.length;
    build(c);
    d.appendChild(c);
    tr.parentNode.insertBefore(d, tr.nextSibling);
    tr._detail = d;
  }
  function bigId(v) { return String(v); }
  function ts(ms) { return new Date(ms).toISOString().slice(11, 23); }

  // Level 4: the trades of one bar.
  function tradesOf(bar, c) {
    var month = bar.t.slice(0, 7);
    var name = 'trades_' + S.pair.key + '_' + month + '.json';
    if (!S.manifest[name]) { c.appendChild(el('em', null, 'no trade file for ' + month + ' in the manifest: no trade of this pair was collected that month')); return; }
    c.appendChild(el('em', null, 'loading trades ...'));
    getJson(name).then(function (f) {
      var rows = tradeRows([f], bar.t);
      clear(c);
      var drawn = Math.min(rows.length, MAX_TRADE_ROWS);
      c.appendChild(el('div', 'hl-level', 'Trades in the ' + bar.t.slice(11, 16) + ' bar (' + drawn + ' of ' + rows.length + ' shown; ' + bar.n_trades + ' counted, ' + (bar.collected === null ? 'n/a' : bar.collected) + ' collected)'));
      var t = el('table', 'hl-table');
      var hd = el('thead'); hd.appendChild(row(['Time (UTC)', 'Trade id', 'Price', 'Size', 'Side'].map(function (h) { return el('th', null, h); }))); t.appendChild(hd);
      var tb = el('tbody');
      rows.slice(0, MAX_TRADE_ROWS).forEach(function (r) { tb.appendChild(row([cell(ts(r.time)), cell(bigId(r.tid)), cell(r.px, 'num'), cell(r.sz, 'num'), cell(r.side === 'B' ? 'B (buy)' : 'A (sell)')])); });
      t.appendChild(tb); c.appendChild(t);
    }).catch(function (e) { clear(c); c.appendChild(el('em', null, 'could not load ' + name + ': ' + e.message)); });
  }
  // Level 3: the 15-minute bars of one day.
  function barsOf(day, c) {
    c.appendChild(el('em', null, 'loading bars ...'));
    getJson(seriesName('15m')).then(function (s) {
      var bars = barRows(s, day.day).filter(function (b) { return b.n_trades > 0 || b.state === 'incomplete'; });
      clear(c);
      c.appendChild(el('div', 'hl-level', GRAIN_WORD['15m'] + ' bars of ' + day.day + ' with trades (' + bars.length + '); click a bar for its trades'));
      var t = el('table', 'hl-table');
      var hd = el('thead'); hd.appendChild(row(['Bar (UTC)', 'Worst distance (bps)', 'Trades in bar', 'Collected', 'Missing', 'State'].map(function (h) { return el('th', null, h); }))); t.appendChild(hd);
      var tb = el('tbody');
      bars.forEach(function (b) {
        var tr = row([cell(b.t.slice(11, 16)), cell(n1(b.dev_max_bps), 'num'), cell(n0(b.n_trades), 'num'), cell(b.collected === null ? 'n/a' : n0(b.collected), 'num'),
                      cell(b.n_missing === null ? 'n/a' : n0(b.n_missing), 'num'), cell(b.state, 'st-' + String(b.state).replace(' ', '_'))], 'hl-row');
        tr.addEventListener('click', function () { expandRow(tr, function (cc) { tradesOf(b, cc); }); });
        tb.appendChild(tr);
      });
      t.appendChild(tb); c.appendChild(t);
    }).catch(function (e) { clear(c); c.appendChild(el('em', null, 'could not load the bars: ' + e.message)); });
  }

  function renderDepeg(gen) {
    if (gen === undefined) gen = S.gen;
    var all = S.depeg.filter(function (r) { return r.id === S.pair.id; });
    var real = all.filter(function (r) { return r.class === 'real_depeg'; }).length;
    var start = S.facts['trade_collection_started__' + S.pair.key];
    var loadError = null, name15 = seriesName('15m');
    return getJson(name15).catch(function (e) {
      loadError = e;                                   // shown on the flagged days, not read as "no bars"
      console.error('Could not load ' + name15 + ': ' + e.message, e);
      return null;
    }).then(function (s15) {
      if (gen !== S.gen) return;
      var rows = dayRows(all, S.window, s15, start, loadError);
      metric('depeg-metrics', [
        ['Days flagged as a real depeg (all time)', n0(real)], ['Days flagged as a data error (all time)', n0(all.length - real)],
        ['Worst distance on any flagged day (bps)', all.length ? n1(Math.max.apply(null, all.map(function (r) { return r.max_dev_bps; }))) : 'none'],
        ['Trade collection started', start],
        ['Days shown (inside the Peg tab\'s window ' + day10(S.window.start) + ' to ' + day10(S.window.end) + ')', n0(rows.length) + ' of ' + n0(all.length)]]);
      var b = clear($('#depeg-table tbody'));
      if (rows.length === 0) b.appendChild(row([cell('no flagged day inside this window (Q7 ' + S.pair.status + ')'), cell(''), cell(''), cell(''), cell(''), cell('')]));
      rows.forEach(function (r) {
        var tr = row([cell(r.day), cell(r.grains), cell(n1(r.max_dev_bps), 'num'), cell(r.cls), cell(r.state, 'st-' + r.state.replace(' ', '_')), cell(r.label)], 'hl-row');
        tr.addEventListener('click', function () {
          expandRow(tr, function (c) {
            if (r.state === 'not collected' || r.state === 'no bars' || r.state === 'error') c.appendChild(el('em', null, r.label));
            else barsOf(r, c);
          });
        });
        b.appendChild(tr);
      });
      caption('cap-depeg', {
        what: 'The days inside the Peg tab\'s window on which this pair traded more than the limit from the peg, worst first. A row opens to the ' + GRAIN_WORD['15m'] + ' bars of that day, and a bar to its trades.',
        vars: ['Day = UTC date; Grains out = the bar sizes beyond the limit; deviation in ', glossTerm('bps'), ' of the worst bar; State compares the trades the bars count with the trades the collector stored.'],
        labels: 'real_depeg = the move shows in every grain that covers the day; data_error = in some only. complete = every counted trade was collected; incomplete = some are missing (the number is shown); partial = the collector covered only some of the day\'s bars; not collected = the day is before the collector started; error = the bars could not be loaded.',
        concl: real + ' real-depeg day(s) and ' + (all.length - real) + ' data-error day(s) for this pair in all; ' + rows.length + ' inside the window.',
        source: 'depeg_day rows of quality_results.parquet (run ' + S.facts.quality_run_id + '), the ' + GRAIN_WORD['15m'] + ' bars, and the trade files under spot_trades.',
        see: 'the Peg tab, whose slider sets the window shown here; the Quality tab for the Q8 verdict on the trades.',
        gloss: [glossTerm('bps'), ', ', glossTerm('peg'), '.']
      });
    });
  }

  function timePlot(div, series, ytitle, xr) {
    var t = theme();
    var traces = series.map(function (s, i) {
      return { x: s.x, y: s.y, name: s.name, mode: s.mode || 'lines', type: 'scatter', line: { color: i === 0 ? t.a : t.b, width: 1.6 },
               marker: { color: i === 0 ? t.a : t.b, size: 4 }, hovertemplate: '%{x}: %{y:,.1f}<extra>' + s.name + '</extra>' };
    });
    var fit = function (a, b) { var r = fitRange(series, a, b, 0, Infinity); return [Math.max(0, r[0]), r[1]]; };
    var node = $('#' + div);
    node._hlFit = fit;                                 // the handler below is bound once: it must read the series drawn NOW
    window.Plotly.react(node, traces, layout({ xrange: [xr.start, xr.end], ytitle: ytitle, yrange: fit(xr.start, xr.end) }),
                        { responsive: true, displaylogo: false, scrollZoom: true });
    track(node);
    if (!node._hlBound) {
      node._hlBound = true;
      node.on('plotly_relayout', function (ev) {
        var w = rangeOf(ev);
        if (w) window.Plotly.relayout(node, { 'yaxis.range': node._hlFit(w.start, w.end) });
      });
    }
  }

  function renderVolume(gen) {
    var sm = S.summary.filter(function (r) { return r.id === S.pair.id; })[0];
    return getJson(seriesName('1d')).then(function (s) {
      if (gen !== S.gen) return;
      metric('vol-metrics', [['Estimated volume, last ' + S.facts.summary_window_days + ' days (quote token)', n0(sm.vol_est_recent)],
                              ['Median day with trades, whole history (quote token)', n0(sm.vol_est_median_day)],
                              ['Days with trades', n0(sm.n_traded_days)]]);
      timePlot('vol-plot', [{ name: 'Estimated volume per day', x: s.t, y: s.vol_est_quote }], 'Estimated volume per day (quote token)', defaultWindow());
      caption('cap-volume', {
        what: 'An estimate of the value traded each day: base-token volume times the closing price.',
        vars: ['x = day (UTC); y = estimated volume in the quote token, which is about one US dollar (', glossTerm('usdc'), ').'],
        labels: ['Estimate: the true value sums size times price over every trade, which a daily bar does not carry; the close stands in for every trade price. ', glossTerm('estimate', 'What is estimated?')],
        concl: 'about ' + n0(sm.vol_est_recent) + ' in the last ' + S.facts.summary_window_days + ' days for this pair, on ' + n0(sm.n_traded_days) + ' days with trades in total.',
        source: 'spot_daily on Hugging Face, columns volume_base and close, data through ' + S.facts.data_through + '.',
        see: 'the Liquidity proxy tab for price movement inside a bar.',
        gloss: [glossTerm('estimate'), ', ', glossTerm('usdc'), '.']
      });
    });
  }

  function renderLiq(gen) {
    var sm = S.summary.filter(function (r) { return r.id === S.pair.id; })[0];
    return getJson('liq_' + S.pair.key + '.json').then(function (l) {
      if (gen !== S.gen) return;
      metric('liq-metrics', [['Median ' + GRAIN_WORD['15m'] + ' high-low, last ' + S.facts.summary_window_days + ' days (bps)', n1(sm.liq_med_bps)],
                             ['Days drawn (from ' + day10(sm.finest_start) + ')', n0(l.t.length)]]);
      timePlot('liq-plot', [{ name: 'Median range (bps)', x: l.t, y: l.med, mode: 'lines+markers' }, { name: '90th percentile range (bps)', x: l.t, y: l.p90, mode: 'markers' }],
               'High minus low as a share of the close (bps)', defaultWindow());
      caption('cap-liq', {
        what: ['How far the price moved inside an ordinary ', GRAIN_WORD['15m'], ' bar, as a stand-in for how thin the market is. It is a ', glossTerm('proxy', 'proxy'), ', not a quoted spread.'],
        vars: ['x = day (UTC); y = (high minus low) divided by close, in ', glossTerm('bps'), ', per traded bar; one dot per day for the median and for the 90th percentile.'],
        labels: 'line and dots = median; dots only = 90th percentile; days without traded bars are missing, not zero.',
        concl: 'median bar range ' + n1(sm.liq_med_bps) + ' bps over the last ' + S.facts.summary_window_days + ' days' + (sm.liq_med_bps === 0 ? '; a median of zero means most bars did not move at all' : '') + '.',
        source: 'spot_15m on Hugging Face (starts ' + day10(sm.finest_start) + '), data through ' + S.facts.data_through + '.',
        see: 'the Peg tab; the bars of one day open on the Depeg days tab.',
        gloss: [glossTerm('bps'), ', ', glossTerm('proxy'), '.']
      });
    });
  }

  function renderSchema() {
    var tables = [];
    S.schema.forEach(function (r) { if (tables.indexOf(r.table) < 0) tables.push(r.table); });
    var sb = clear($('#schema-summary tbody')), det = clear($('#schema-details'));
    tables.forEach(function (tb) {
      var cols = S.schema.filter(function (r) { return r.table === tb; });
      var withNull = cols.filter(function (c) { return c.n_null > 0; });
      var worst = Math.max.apply(null, cols.map(function (c) { return c.share_missing || 0; }));
      var c0 = cols[0];
      if (c0.position === 0) {
        sb.appendChild(row([cell(tb), cell(''), cell(''), cell(''), cell(''), cell(c0.reason), cell('')]));
        return;
      }
      sb.appendChild(row([cell(tb), cell(cols.length, 'num'), cell(n0(c0.n_rows), 'num'), cell(c0.first_bar), cell(c0.last_bar), cell(withNull.length, 'num'), cell(pct(worst), 'num')]));
      var d = el('details'); d.appendChild(el('summary', null, 'Columns of ' + tb + ' (' + cols.length + ')'));
      var t = el('table', 'hl-table');
      var hd = el('thead'); hd.appendChild(row(['#', 'Column', 'Type', 'Missing', 'Missing share'].map(function (h) { return el('th', null, h); }))); t.appendChild(hd);
      var tbd = el('tbody');
      cols.forEach(function (c) { tbd.appendChild(row([cell(c.position, 'num'), cell(c.column), cell(c.type), cell(n0(c.n_null), 'num'), cell(pct(c.share_missing), 'num')])); });
      t.appendChild(tbd); d.appendChild(t); det.appendChild(d);
    });
    var bad = S.schema.filter(function (c) { return c.n_null > 0; });
    caption('cap-schema', {
      what: 'For each table this page draws on: its columns, rows, the period it covers and how much is missing.',
      vars: 'Rows and columns are counts; Missing share = missing values divided by rows; first and last bar are UTC dates.',
      labels: 'the bar tables come from the weekly quality run; spot_trades is computed from every trade day file of this build. Missing = empty in the file, never replaced by zero.',
      concl: bad.length ? bad.length + ' column(s) have missing values: ' + bad.slice(0, 6).map(function (c) { return c.table + '.' + c.column; }).join(', ') + (bad.length > 6 ? ', and more.' : '.') : 'no column has a missing value.',
      source: 'table_column rows of quality_results.parquet (bar tables) and the trade day files under spot_trades.',
      see: 'the Quality tab for the checks run on these tables.',
      gloss: 'a column with no missing value is not a promise that its values are right: the checks of the Quality tab test that.'
    });
  }

  function renderNotJudged() {
    var b = clear($('#hl-notjudged-table tbody'));
    S.members.not_judged.forEach(function (r) { b.appendChild(row([cell(r.id), cell(r.pair), cell(r.status), cell(r.reason)])); });
  }

  function renderPair() {
    var id = $('#hl-pair').value;
    S.pair = S.members.judged.filter(function (m) { return m.id === id; })[0];
    var gen = ++S.gen;                                 // every later step checks it: a slow answer for a pair left behind is dropped
    $$('.hl-pair-name').forEach(function (e) { e.textContent = S.pair.pair + ' (' + S.pair.id + ')'; });
    renderQuality();
    return renderPeg(gen).then(function () { return gen === S.gen ? renderDepeg(gen) : null; })
      .then(function () { return gen === S.gen ? Promise.all([renderVolume(gen), renderLiq(gen)]) : null; })
      .catch(function (e) { if (gen === S.gen) fail('Could not draw the page: ' + e.message, e); });
  }

  // ---- maximise: the button on each card, or a double click on its body; Escape or the button closes it ----
  function setMax(card, on) {
    $$('.hl-maximised').forEach(function (c) { c.classList.remove('hl-maximised'); });
    document.body.classList.toggle('hl-noscroll', on);
    if (on) card.classList.add('hl-maximised');
    setTimeout(function () { $$('.hl-plot', card).forEach(function (p) { if (p.data && window.Plotly) window.Plotly.Plots.resize(p); }); }, 60);
  }
  document.addEventListener('click', function (e) {
    var btn = e.target.closest ? e.target.closest('.hl-max') : null;
    if (!btn) return;
    var card = btn.closest('.hl-card');
    setMax(card, !card.classList.contains('hl-maximised'));
  });
  document.addEventListener('dblclick', function (e) {
    if (!shouldMaximise(e.target)) return;
    var card = e.target.closest('.hl-card');
    if (card && !card.classList.contains('hl-maximised')) setMax(card, true);
  });
  document.addEventListener('keydown', function (e) {
    if (e.key === 'Escape') { var c = $('.hl-maximised'); if (c) setMax(c, false); }
  });
  document.addEventListener('shown.bs.tab', function () {
    S.plots.forEach(function (p) { if (p.data && p.offsetParent && window.Plotly) window.Plotly.Plots.resize(p); });
  });

  function init() {
    var rb = resolveBase(window.location.search, window.location.href);
    S.base = rb.base;
    if (rb.error) fail(rb.error);
    if (typeof window.Plotly === 'undefined') console.error('Plotly did not load (the CDN script failed or its integrity hash did not match)');
    fetch(S.base + 'manifest.json', { cache: 'no-cache' }).then(function (r) {
      if (!r.ok) throw new Error('manifest.json: HTTP ' + r.status);
      return r.json();
    }).then(function (man) {
      (man.files || []).forEach(function (f) { S.manifest[f.name] = f; });
      return Promise.all(['facts', 'members', 'peg_summary', 'grain_windows', 'quality', 'depeg_days', 'schema', 'hover'].map(function (k) { return getJson(k + '.json'); }));
    }).then(function (p) {
      S.facts = p[0]; S.members = p[1]; S.summary = p[2]; S.windows = p[3]; S.quality = p[4]; S.depeg = p[5]; S.schema = p[6]; S.hover = p[7];
      fillFacts(document, S.facts, false);
      var sel = $('#hl-pair');
      S.members.judged.forEach(function (m) {
        var o = el('option', null, m.pair + ' (' + m.id + ', Q7 ' + m.status + ')');
        o.value = m.id; sel.appendChild(o);
      });
      sel.addEventListener('change', renderPair);
      renderNotJudged(); renderSchema();
      $('#hl-build-info').textContent = 'Built ' + S.facts.built_at + ' UTC by run ' + S.facts.build_run_id + ' (code ' + S.facts.build_code_revision + ', data revision ' + S.facts.source_revision + '); files read from ' + S.base;
      return renderPair();
    }).catch(function (e) {
      fail('The data files could not be loaded, so no number is shown: ' + e.message + '. Nothing below is a zero; it is missing.', e);
    });
  }
  if (document.readyState === 'loading') document.addEventListener('DOMContentLoaded', init); else init();
})();
