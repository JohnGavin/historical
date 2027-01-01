// The site navigation of docs/vignette-shared.js (HD_SITE_NAV), run against a small stand-in for the
// browser (Refs #1099). The page opens on index.html, the address then changes to #datasets, and the
// menu entry for the Datasets page (and the Data menu that holds it) must show as the current one.
// Run: node --test tests/hl_dashboard_page/nav.test.mjs
import { test } from 'node:test';
import assert from 'node:assert/strict';
import { createRequire } from 'node:module';
import { fileURLToPath } from 'node:url';
import path from 'node:path';

const require = createRequire(import.meta.url);
const here = path.dirname(fileURLToPath(import.meta.url));

class El {
  constructor(tag) {
    this.tag = tag; this.children = []; this.parentNode = null; this.attrs = {}; this.listeners = {};
    this._text = ''; this.style = { setProperty() {} }; this.offsetHeight = 40; this.open = false;
    const cls = new Set();
    this.classList = { add: (c) => cls.add(c), remove: (c) => cls.delete(c), contains: (c) => cls.has(c),
                       toggle: (c, on) => { if (on === undefined ? !cls.has(c) : on) cls.add(c); else cls.delete(c); } };
    Object.defineProperty(this, 'className', { get: () => [...cls].join(' '), set: (v) => { cls.clear(); String(v).split(/\s+/).filter(Boolean).forEach((c) => cls.add(c)); } });
  }
  appendChild(c) { c.parentNode = this; this.children.push(c); return c; }
  insertBefore(c) { c.parentNode = this; this.children.unshift(c); return c; }
  get firstChild() { return this.children[0] || null; }
  get textContent() { return this._text; }
  set textContent(v) { this._text = String(v); }
  setAttribute(k, v) { this.attrs[k] = String(v); }
  getAttribute(k) { return k in this.attrs ? this.attrs[k] : null; }
  removeAttribute(k) { delete this.attrs[k]; }
  set href(v) { this.attrs.href = String(v); }
  get href() { return this.attrs.href; }
  addEventListener(n, f) { (this.listeners[n] = this.listeners[n] || []).push(f); }
  // tag, .class and [attr] compounds, comma separated: all the page asks of a list
  querySelectorAll(sel) {
    const tests = sel.split(',').map((s) => {
      const m = /^\s*([a-z]*)((?:\.[\w-]+)*)(?:\[(\w+)\])?\s*$/.exec(s);
      return (e) => (!m[1] || e.tag === m[1]) && m[2].split('.').filter(Boolean).every((c) => e.classList.contains(c)) && (!m[3] || !!e[m[3]] || m[3] in e.attrs);
    });
    const out = [];
    const walk = (e) => { e.children.forEach((c) => { if (tests.some((t) => t(c))) out.push(c); walk(c); }); };
    walk(this);
    return out;
  }
  querySelector(sel) { return this.querySelectorAll(sel)[0] || null; }
}

const real = globalThis.setTimeout;
globalThis.setTimeout = (f, ms) => { const t = real(f, ms); if (t.unref) t.unref(); return t; };
const winListeners = {};
const docListeners = {};
const body = new El('body');
globalThis.localStorage = { getItem: () => null, setItem() {} };
globalThis.MutationObserver = class { observe() {} disconnect() {} };
globalThis.document = {
  body, documentElement: new El('html'), createElement: (t) => new El(t),
  querySelector: (sel) => (sel === '.hd-sitenav' ? body.querySelector('.hd-sitenav') : null),
  querySelectorAll: () => [],
  addEventListener: (n, f) => { (docListeners[n] = docListeners[n] || []).push(f); },
};
globalThis.window = { MutationObserver: globalThis.MutationObserver, location: { pathname: '/historical/index.html', hash: '' },
                      addEventListener: (n, f) => { (winListeners[n] = winListeners[n] || []).push(f); } };
require(path.join(here, '..', '..', 'docs', 'vignette-shared.js'));

const linkTo = (href) => body.querySelectorAll('a').find((a) => a.getAttribute('href') === href);
const groupSummary = (label) => body.querySelectorAll('summary').find((s) => s.textContent === label);
const current = (el) => el.classList.contains('hd-current');

test('L1: moving to #datasets highlights Datasets and its Data menu, and moving away takes both off again', () => {
  docListeners.DOMContentLoaded.forEach((f) => f());
  assert.ok(linkTo('index.html'), 'the bar was built');
  assert.equal(current(linkTo('index.html')), true, 'on index.html, Overview is current');
  assert.equal(current(linkTo('index.html#datasets')), false);
  assert.equal(current(groupSummary('Data')), false);
  window.location.hash = '#datasets';
  winListeners.hashchange.forEach((f) => f());
  assert.equal(current(linkTo('index.html#datasets')), true, 'Datasets is current');
  assert.equal(linkTo('index.html#datasets').getAttribute('aria-current'), 'page');
  assert.equal(current(groupSummary('Data')), true, 'the Data menu that holds it is current');
  assert.equal(current(linkTo('index.html')), false, 'Overview no longer is');
  window.location.hash = '';
  winListeners.hashchange.forEach((f) => f());
  assert.equal(current(linkTo('index.html#datasets')), false);
  assert.equal(linkTo('index.html#datasets').getAttribute('aria-current'), null);
  assert.equal(current(groupSummary('Data')), false);
  assert.equal(current(linkTo('index.html')), true);
});
