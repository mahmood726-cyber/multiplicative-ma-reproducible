// Node harness: runs an allmeta page (multiplicative-ma or multiplicative-nma) exactly as the page loads it:
// every <script> of index.html in document order (src files read from the app root, inline scripts verbatim)
// in one VM context per configuration, with a minimal simulated document holding the page's element ids.
// Each configuration: set the textarea (and selects), dispatch the page's own click handler on #btn-run,
// capture (a) the full-precision objects returned by the engine entry points (wrapped AFTER the page loaded them;
// the wrapper returns the engine's own object unchanged) and (b) the rendered text of the result elements.
//   node run_app.js <appRoot> <page: multiplicative-ma|multiplicative-nma> <corpus.json> <out.json>
'use strict';
const fs = require('fs'), path = require('path'), vm = require('vm');
const [appRoot, page, corpusFile, outFile] = process.argv.slice(2);
if (!outFile) { console.error('usage: node run_app.js <appRoot> <page> <corpus.json> <out.json>'); process.exit(2); }
const pageDir = path.join(appRoot, page);
const html = fs.readFileSync(path.join(pageDir, 'index.html'), 'utf8');

// ---- scripts in document order ----
const scripts = [];
for (const m of html.matchAll(/<script(?:\s+src="([^"]+)")?\s*>([\s\S]*?)<\/script>/g)) {
  if (m[1]) { const f = path.resolve(pageDir, m[1]); scripts.push({ name: path.relative(appRoot, f).replace(/\\/g, '/'), code: fs.readFileSync(f, 'utf8') }); }
  else scripts.push({ name: page + '/index.html#inline', code: m[2] });
}

// ---- minimal DOM ----
const decode = s => s.replace(/&nbsp;/g, ' ').replace(/&lt;/g, '<').replace(/&gt;/g, '>').replace(/&quot;/g, '"').replace(/&#39;/g, "'").replace(/&amp;/g, '&');
// Only real tags are removed: as in the HTML parser, "<" not followed by a letter or "/" (e.g. the page's "< 2") is text.
const strip = s => decode(String(s).replace(/<\/?[A-Za-z][^>]*>/g, ''));
class El {
  constructor(tag, id) { this.tagName = tag.toUpperCase(); this.id = id || ''; this._html = ''; this._val = ''; this.listeners = {};
    this.attrs = {}; this.dataset = {}; this.style = {}; this.options = []; this.parentNode = { insertBefore() {}, appendChild() {} }; }
  get value() { if (this.tagName === 'SELECT') { const o = this.options.find(o => o.selected) || this.options[0]; return o ? o.value : ''; } return this._val; }
  set value(v) { if (this.tagName === 'SELECT') { let hit = false; this.options.forEach(o => { o.selected = !hit && o.value === String(v); if (o.selected) hit = true; }); if (!hit && this.options.length) this.options.forEach(o => o.selected = false), this._none = true; else this._none = false; } else this._val = String(v); }
  get innerHTML() { return this._html; }
  set innerHTML(h) { this._html = String(h); if (this.tagName === 'SELECT' && this._html === '') { this.options = []; this._none = false; } }
  get textContent() { return this.tagName === 'OPTION' ? this._text : strip(this._html); }
  set textContent(t) { if (this.tagName === 'OPTION') this._text = String(t); else this._html = String(t).replace(/&/g, '&amp;').replace(/</g, '&lt;').replace(/>/g, '&gt;'); }
  appendChild(c) { if (this.tagName === 'SELECT' && c.tagName === 'OPTION') this.options.push(c); return c; }
  insertBefore(c) { return c; }
  addEventListener(t, f) { (this.listeners[t] = this.listeners[t] || []).push(f); }
  dispatch(t) { (this.listeners[t] || []).forEach(f => f.call(this, { type: t, target: this })); }
  setAttribute(k, v) { this.attrs[k] = String(v); }
  getAttribute(k) { return Object.prototype.hasOwnProperty.call(this.attrs, k) ? this.attrs[k] : null; }
  removeAttribute(k) { delete this.attrs[k]; }
  closest() { return null; }
}
function makeDocument() {
  const byId = {};
  for (const m of html.matchAll(/<(\w+)\b[^>]*\bid="([^"]+)"[^>]*>/g)) byId[m[2]] = new El(m[1], m[2]);
  for (const m of html.matchAll(/<select\b[^>]*\bid="([^"]+)"[^>]*>([\s\S]*?)<\/select>/g)) {
    for (const o of m[2].matchAll(/<option value="([^"]*)">([^<]*)<\/option>/g)) { const e = new El('option'); e.value = o[1]; e._val = o[1]; e._text = o[2]; byId[m[1]].options.push(e); }
  }
  for (const e of Object.values(byId)) if (e.tagName === 'OPTION') { /* none */ }
  return { readyState: 'complete', byId,
    getElementById: id => byId[id] || null,
    createElement: t => { const e = new El(t); if (e.tagName === 'OPTION') { Object.defineProperty(e, 'value', { get() { return this._val; }, set(v) { this._val = String(v); } }); } return e; },
    querySelectorAll: () => [], querySelector: () => null, addEventListener() {} };
}

function load() {
  const document = makeDocument();
  const ctx = { document, console: { log() {}, warn() {}, error: (...a) => process.stderr.write(a.join(' ') + '\n') }, Math, JSON, Number, String, Array, Object, Error, isFinite, parseFloat };
  ctx.window = ctx; ctx.self = ctx;
  vm.createContext(ctx);
  ctx.window = vm.runInContext('this', ctx);
  for (const s of scripts) vm.runInContext(s.code, ctx, { filename: s.name });
  return ctx;
}

const plain = v => (typeof v === 'number' ? (Number.isFinite(v) ? v : (Number.isNaN(v) ? 'NaN' : (v > 0 ? 'Inf' : '-Inf'))) :
  Array.isArray(v) ? v.map(plain) : (v && typeof v === 'object') ? Object.fromEntries(Object.entries(v).map(([k, x]) => [k, plain(x)])) : v);

function spy(ctx, calls) {
  const wrap = (obj, name, label) => { if (!obj || typeof obj[name] !== 'function') return; const orig = obj[name];
    obj[name] = function () { const args = Array.from(arguments).map(a => JSON.parse(JSON.stringify(plain(a)))); const r = orig.apply(this, arguments);
      calls.push({ fn: label, args, ret: r == null ? null : JSON.parse(JSON.stringify(plain(r))) }); return r; }; };
  wrap(ctx.AlmUWLS, 'uwls', 'uwls');
  wrap(ctx.AlmMaCore, 'pool', 'pool');
  wrap(ctx.AlmMultiplicativeNMA, 'fit', 'nmafit');
}

function rowsText(h) { // table rows -> array of cell texts
  return [...String(h).matchAll(/<tr[^>]*>([\s\S]*?)<\/tr>/g)].map(r => [...r[1].matchAll(/<td[^>]*>([\s\S]*?)<\/td>/g)].map(c => strip(c[1]).trim()));
}

const corpus = JSON.parse(fs.readFileSync(corpusFile, 'utf8'));
const configs = page === 'multiplicative-ma' ? corpus.pairwise : corpus.nma;
const out = { page, appRoot: path.relative(process.cwd(), path.resolve(appRoot)).replace(/\\/g, '/'), scripts: scripts.map(s => s.name), node: process.version, configs: {} };
for (const c of configs) {
  const ctx = load(); const d = ctx.document; const calls = [];
  spy(ctx, calls);
  d.getElementById('data').value = c.text;
  if (c.scale) d.getElementById('scale').value = c.scale;
  if (page === 'multiplicative-nma') {
    // First render with the new data so the reference options are rebuilt by the page itself, then pick the reference.
    d.getElementById('data').dispatch('input');
    if (c.reference != null) { d.getElementById('reference').value = c.reference; d.getElementById('reference').dispatch('change'); }
  }
  calls.length = 0;
  d.getElementById('btn-run').dispatch('click');
  const g = id => d.getElementById(id);
  const rec = { calls, out_rows: rowsText(g('out').innerHTML), out_text: g('out').textContent };
  if (page === 'multiplicative-ma') rec.interp = g('interp').textContent;
  else { rec.stats = g('stats').textContent; rec.verdict = g('verdict').textContent; rec.forest_len = g('forest').innerHTML.length;
    rec.reference_options = g('reference').options.map(o => o.value); rec.reference_value = g('reference').value; }
  out.configs[c.id] = rec;
}
fs.writeFileSync(outFile, JSON.stringify(out));
console.log(`captured ${Object.keys(out.configs).length} configurations from ${page} at ${path.resolve(appRoot)}`);
