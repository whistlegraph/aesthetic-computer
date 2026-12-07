// 👀 A look at the no-signal screen, in pictures (no-signal.mjs). A local rax
// stands behind a door that serves its pages but, while shut, refuses its
// sockets and its health: a page that loaded and finds no server. Pictures at
// 0.5, 2 and 5 seconds; the door opens and there is a picture every 60 ms
// through the cut into the world; then a second page starts with the door open
// and must never show the screen.
//   node rax/test/look-no-signal-browser.mjs <out-dir>
//   LOOK_QUERY='debug&gl': the WebGL 2 card; LOOK_REDUCED=1: motion reduced;
//   LOOK_SOFT=1: no card at all, so the canvas renderer;
//   LOOK_OFFLINE=1: the browser itself is offline for a while;
//   LOOK_BEFORE=1: the page as it was before the screen (the rule never shows it)
import { once } from 'node:events';
import { existsSync } from 'node:fs';
import { mkdtemp, mkdir, rm } from 'node:fs/promises';
import http from 'node:http';
import net from 'node:net';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { setTimeout as delay } from 'node:timers/promises';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';

const out = process.argv[2];
if (!out) { console.error('look-no-signal-browser.mjs <out-dir>'); process.exit(1); }
await mkdir(out, { recursive: true });
const dir = await mkdtemp(join(tmpdir(), 'rax-look-'));
const app = createRaxServer({ guests: true, stateDir: dir, listHandles: async () => ['jeffrey'],
  verifyIdentity: async (token) => ({ handle: token, sub: `account:${token}` }) });
await app.ready;
app.server.listen(0, '127.0.0.1');
await once(app.server, 'listening');
const upstream = app.server.address().port;
// The door: pages always, sockets and health only while open.
let open = false;
const door = http.createServer((req, res) => {
  if (!open && /^\/health/.test(req.url)) return void req.socket.destroy();
  const to = http.request({ host: '127.0.0.1', port: upstream, path: req.url, method: req.method, headers: req.headers }, (from) => { res.writeHead(from.statusCode, from.headers); from.pipe(res); });
  to.on('error', () => res.destroy());
  req.pipe(to);
});
door.on('upgrade', (req, socket, head) => {
  if (!open) return void socket.destroy();
  const to = net.connect(upstream, '127.0.0.1', () => {
    to.write(`${req.method} ${req.url} HTTP/1.1\r\n${Object.entries(req.headers).map(([k, v]) => `${k}: ${v}`).join('\r\n')}\r\n\r\n`);
    if (head.length) to.write(head);
    socket.pipe(to); to.pipe(socket);
  });
  to.on('error', () => socket.destroy()); socket.on('error', () => to.destroy());
});
door.listen(0, '127.0.0.1');
await once(door, 'listening');
const port = door.address().port;
const browser = await chromium.launch({ ...(existsSync('/Applications/Google Chrome.app') ? { channel: 'chrome' } : {}), headless: true, args: process.env.LOOK_SOFT ? ['--disable-gpu', '--disable-3d-apis', '--mute-audio'] : ['--enable-unsafe-webgpu', '--mute-audio'] });
try {
  const errors = [];
  const context = await browser.newContext({ viewport: { width: 960, height: 600 }, ...(process.env.LOOK_REDUCED ? { reducedMotion: 'reduce' } : {}) });
  const start = async () => {
    const page = await context.newPage();
    page.on('pageerror', (e) => errors.push(e.message));
    page.on('console', (m) => { if (process.env.LOOK_LOG) console.error(m.type(), m.text().slice(0, 400)); if (m.type() === 'error' && !/ERR_CONNECTION_REFUSED|ERR_EMPTY_RESPONSE|ERR_INTERNET_DISCONNECTED|WebSocket connection|Failed to load resource|Failed to fetch/.test(m.text())) errors.push(m.text().slice(0, 600)); });
    await page.addInitScript(() => { window.acTOKEN = 'jeffrey'; window.sawNoSignal = 0; setInterval(() => { if (document.querySelector('canvas')?.dataset.signal === 'none') window.sawNoSignal++; }, 16); });
    if (process.env.LOOK_BEFORE) await page.route('**/no-signal.mjs*', async (route) => {
      const body = await (await fetch(`http://127.0.0.1:${upstream}/no-signal.mjs`)).text();
      await route.fulfill({ contentType: 'text/javascript', body: body.replace('if (!wanted) return', 'return { since: null, shown: false, cutAt: null }; if (!wanted) return') });
    });
    const began = Date.now();
    await page.goto(`http://127.0.0.1:${port}/?${process.env.LOOK_QUERY || 'debug'}`, { waitUntil: 'commit' });
    return { page, began };
  };
  const shot = (page, name) => page.screenshot({ path: join(out, `${name}.png`) });
  const report = {};
  {
    const { page, began } = await start();
    for (const [name, at] of [['01-none-0.5s', 500], ['02-none-2s', 2000], ['03-none-5s', 5000]]) {
      await delay(Math.max(0, began + at - Date.now()));
      await shot(page, name);
    }
    for (let n = 0; n < 8; n++) { await shot(page, `03-storm-${n}`); await delay(110); } // (eight in a second: a storm is in some of them)
    report.signalAt5s = await page.evaluate(() => document.querySelector('canvas')?.dataset.signal);
    if (process.env.LOOK_OFFLINE) {
      await context.setOffline(true); await delay(1500); await shot(page, '04-offline');
      await context.setOffline(false);
    }
    await page.keyboard.press('Escape'); await delay(120); await shot(page, '05-escape-once'); // (the first Escape frees the mouse; the second would leave for the prompt)
    await delay(9000 - Math.min(9000, Date.now() - began)); await shot(page, '06-none-9s');
    open = true;
    const opened = Date.now();
    let found = null;
    for (let n = 0; n < 150; n++) {
      const signal = await page.evaluate(() => document.querySelector('canvas')?.dataset.signal);
      if (signal === 'found' && found === null) found = n;
      if (found !== null && n - found < 8) await shot(page, `07-cut-${String(n - found).padStart(2, '0')}`);
      if (found !== null && n - found >= 8) break;
      if (found === null) await delay(60);
    }
    report.foundAfterMs = Date.now() - opened;
    await delay(2500); await shot(page, '08-world');
    report.state = await page.evaluate(() => { const s = window.rax?.state(); return s && { connected: s.connected, seated: s.you?.seated }; });
    report.engine = await page.evaluate(() => document.querySelector('canvas')?.dataset.engine);
    await page.close();
  }
  {
    // A usual start, the door open: the screen is never up.
    const { page, began } = await start();
    for (let n = 0; n < 8; n++) { await delay(Math.max(0, began + 250 * (n + 1) - Date.now())); await shot(page, `09-usual-${String(n).padStart(2, '0')}`); }
    await delay(2000);
    report.usualSawNoSignal = await page.evaluate(() => window.sawNoSignal);
    report.usualState = await page.evaluate(() => { const s = window.rax?.state(); return s && { connected: s.connected, seated: s.you?.seated }; });
    await shot(page, '10-usual-settled');
  }
  console.log(JSON.stringify({ ...report, errors: [...new Set(errors)].slice(0, 8) }, null, 1));
} finally {
  await browser.close();
  door.close();
  await app.close().catch(() => {});
  await rm(dir, { recursive: true, force: true }).catch(() => {});
}
