// Figure capture from the REAL page in headless Microsoft Edge via the DevTools protocol (no third-party modules).
//   node capture.js <appRoot> <corpus.json> <outDir>
// Figure 1: multiplicative-ma with metadat dat.assink2016 entered exactly as in the validation corpus.
// Figure 2: multiplicative-nma with the netmeta Senn2013 two-arm subnetwork (reference "plac"), as in the corpus.
// Only #hub-back (floating hub link) is hidden. Device scale factor 3. Writes PNGs and capture-log.json (page text).
'use strict';
const fs = require('fs'), path = require('path'), { spawn } = require('child_process');
const [appRoot, corpusFile, outDir] = process.argv.slice(2);
const EDGE = 'C:\\Program Files (x86)\\Microsoft\\Edge\\Application\\msedge.exe';
const PORT = 9333, PROFILE = path.resolve(outDir, 'edge-profile');
fs.mkdirSync(PROFILE, { recursive: true });
const corpus = JSON.parse(fs.readFileSync(corpusFile, 'utf8'));
const pw = corpus.pairwise.find(c => c.id === 'metadat::dat.assink2016');
const nm = corpus.nma.find(c => c.id === 'netmeta::Senn2013::two-arm::ref=plac');
const sleep = ms => new Promise(r => setTimeout(r, ms));
const edge = spawn(EDGE, ['--headless=new', `--remote-debugging-port=${PORT}`, `--user-data-dir=${PROFILE}`, '--no-first-run',
  '--disable-extensions', '--hide-scrollbars', '--window-size=1400,1000', 'about:blank'], { stdio: 'ignore' });
let ws, seq = 0; const pending = new Map();
function send(method, params = {}) { const id = ++seq; ws.send(JSON.stringify({ id, method, params }));
  return new Promise((res, rej) => pending.set(id, { res, rej })); }
async function evalJS(expr) { const r = await send('Runtime.evaluate', { expression: expr, awaitPromise: true, returnByValue: true });
  if (r.exceptionDetails) throw new Error(JSON.stringify(r.exceptionDetails)); return r.result.value; }
async function shot(file, width) {
  const h = await evalJS('Math.ceil(document.documentElement.scrollHeight)');
  await send('Emulation.setDeviceMetricsOverride', { width, height: h, deviceScaleFactor: 3, mobile: false });
  await sleep(400);
  const r = await send('Page.captureScreenshot', { format: 'png', captureBeyondViewport: true, clip: { x: 0, y: 0, width, height: h, scale: 1 } });
  fs.writeFileSync(file, Buffer.from(r.data, 'base64'));
}
async function open(url) { await send('Page.navigate', { url }); for (let i = 0; i < 50; i++) { await sleep(200);
  if (await evalJS('document.readyState') === 'complete') break; } await sleep(300); }
(async () => {
  let list;
  for (let i = 0; i < 50 && !list; i++) { await sleep(300); try { list = await (await fetch(`http://127.0.0.1:${PORT}/json/list`)).json(); } catch (e) {} }
  const target = list.find(t => t.type === 'page');
  ws = new WebSocket(target.webSocketDebuggerUrl);
  await new Promise(r => ws.addEventListener('open', r));
  ws.addEventListener('message', ev => { const m = JSON.parse(ev.data); if (m.id && pending.has(m.id)) { const p = pending.get(m.id); pending.delete(m.id); m.error ? p.rej(new Error(m.error.message)) : p.res(m.result); } });
  await send('Page.enable'); await send('Runtime.enable');
  await send('Emulation.setEmulatedMedia', { features: [{ name: 'prefers-color-scheme', value: 'light' }] });
  const log = { edge: (await send('Browser.getVersion')).product, captured: new Date().toISOString(), figures: {} };
  const url = p => 'file:///' + path.resolve(appRoot, p).replace(/\\/g, '/');
  // Figure 1
  await open(url('multiplicative-ma/index.html'));
  log.figures.fig1 = await evalJS(`(() => { document.getElementById('hub-back').style.display = 'none';
    const d = document.getElementById('data'); d.value = ${JSON.stringify(pw.text)}; document.getElementById('btn-run').click();
    return { rows: [...document.querySelectorAll('#out tr')].map(tr => [...tr.cells].map(c => c.textContent.trim())), interp: document.getElementById('interp').textContent }; })()`);
  await shot(path.join(outDir, 'fig1-multiplicative-ma.png'), 1400);
  // Figure 2
  await open(url('multiplicative-nma/index.html'));
  log.figures.fig2 = await evalJS(`(() => { document.getElementById('hub-back').style.display = 'none';
    const d = document.getElementById('data'); d.value = ${JSON.stringify(nm.text)}; d.dispatchEvent(new Event('input'));
    const s = document.getElementById('reference'); s.value = ${JSON.stringify(nm.reference)}; s.dispatchEvent(new Event('change'));
    document.getElementById('btn-run').click();
    return { rows: [...document.querySelectorAll('#out tr')].map(tr => [...tr.cells].map(c => c.textContent.trim())),
             stats: document.getElementById('stats').textContent, verdict: document.getElementById('verdict').textContent }; })()`);
  await shot(path.join(outDir, 'fig2-multiplicative-nma.png'), 1400);
  fs.writeFileSync(path.join(outDir, 'capture-log.json'), JSON.stringify(log, null, 1) + '\n');
  console.log('captured with', log.edge);
  await send('Browser.close').catch(() => {});
  setTimeout(() => process.exit(0), 500);
})().catch(e => { console.error(e); try { edge.kill(); } catch (x) {} process.exit(1); });
