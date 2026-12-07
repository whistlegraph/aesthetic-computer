// 👀 A look at the wrist through a shutdown, in pictures: a local rax, one
// signed-in body with its wrist up on the scores tab, the pointer moved off
// the middle and the lens closed a little; then the server is closed under
// it. A picture before, at 0.1, 0.4, 1, 3 and 6 seconds gone (the pointer is
// moved again while it is gone), then the server comes back on the same port
// and there are pictures of the way back in. What the page says of its wrist
// (raxDebug: wristOpen, wristTab, wristPage, wristPoint, wristZoom,
// wristSkizz) is printed for each.
//   node rax/test/look-radio-shutdown-browser.mjs <out-dir>
//   LOOK_RELOAD=1: the page is loaded again as the server returns, as a release does; LOOK_REDUCED=1: motion reduced; LOOK_QUERY='debug&gl': the WebGL 2 card
import { once } from 'node:events';
import { existsSync } from 'node:fs';
import { mkdtemp, mkdir, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { setTimeout as delay } from 'node:timers/promises';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';

const out = process.argv[2];
if (!out) { console.error('look-radio-shutdown-browser.mjs <out-dir>'); process.exit(1); }
await mkdir(out, { recursive: true });
const dir = await mkdtemp(join(tmpdir(), 'rax-look-'));
const serve = async (port = 0) => {
  const app = createRaxServer({ guests: true, stateDir: dir, listHandles: async () => ['jeffrey'],
    verifyIdentity: async (token) => ({ handle: token, sub: `account:${token}` }) });
  await app.ready;
  app.server.listen(port, '127.0.0.1');
  await once(app.server, 'listening');
  return app;
};
let app = await serve();
const port = app.server.address().port;
const browser = await chromium.launch({ ...(existsSync('/Applications/Google Chrome.app') ? { channel: 'chrome' } : {}), headless: true, args: ['--enable-unsafe-webgpu', '--mute-audio'] });
try {
  const errors = [];
  const page = await (await browser.newContext({ viewport: { width: 960, height: 600 }, ...(process.env.LOOK_REDUCED ? { reducedMotion: 'reduce' } : {}) })).newPage();
  page.on('pageerror', (e) => errors.push(e.message));
  page.on('console', (m) => { if (process.env.LOOK_LOG) console.error(m.type(), m.text().slice(0, 400)); if (m.type() === 'error' && !/ERR_CONNECTION_REFUSED|WebSocket connection|Failed to load resource|Failed to fetch/.test(m.text())) errors.push(m.text().slice(0, 600)); });
  await page.addInitScript(() => { window.acTOKEN = 'jeffrey'; });
  // (The page keeps its own account of the face's signal, a line each tenth of a second: pictures are too slow to time a one-second burst by. Kept over a reload.)
  await page.addInitScript(() => {
    const kept = () => { try { return JSON.parse(sessionStorage.getItem('look-trace') || '[]'); } catch { return []; } };
    const trace = kept(); let last = 0;
    const tick = () => {
      const d = window.raxDebug?.(), now = Date.now();
      if (d && now - last >= 100) { last = now; trace.push([now, d.wristOpen ? 1 : 0, Math.round((d.wristSkizz || 0) * 100)]); try { sessionStorage.setItem('look-trace', JSON.stringify(trace)); } catch {} }
      requestAnimationFrame(tick);
    };
    requestAnimationFrame(tick);
  });
  await page.goto(`http://127.0.0.1:${port}/?${process.env.LOOK_QUERY || 'debug'}`);
  const state = () => page.evaluate(() => window.rax?.state()).catch(() => null);
  const seated = async (ms) => { for (const end = Date.now() + ms; Date.now() < end; await delay(100)) { const s = await state(); if (s?.connected && s.you.seated && s.you.x !== null) return true; } return false; };
  const began = Date.now();
  let beat = Date.now(); const late = []; // (this process is the server too: where its own loop stalled, the page hears nothing and that is not the page's doing)
  const pulse = setInterval(() => { const now = Date.now(); if (now - beat > 600) late.push(`${beat - began}+${now - beat}`); beat = now; }, 100); pulse.unref();
  const round = (n) => (Number.isFinite(n) ? Math.round(n * 1000) / 1000 : n);
  const wrist = async () => {
    const d = await page.evaluate(() => window.raxDebug?.()).catch(() => null), y = (await state())?.you;
    const fps = await page.evaluate(() => new Promise((done) => { let n = 0; const from = performance.now(), tick = () => { n++; if (performance.now() - from >= 250) done(Math.round(n * 4)); else requestAnimationFrame(tick); }; requestAnimationFrame(tick); })).catch(() => null);
    return d && { at: Date.now() - began, fps, open: d.wristOpen, tab: d.wristTab, page: d.wristPage, x: round(d.wristPoint?.x), y: round(d.wristPoint?.y), zoom: round(d.wristZoom), skizz: round(d.wristSkizz), yaw: round(y?.yaw), pitch: round(y?.pitch), locked: d.locked };
  };
  const shot = async (name) => { await page.screenshot({ path: join(out, `${name}.png`) }); };
  // The pointer walked to a place on the face, by the mouse, a little at a time.
  let mouse = { x: 480, y: 300 };
  const pointTo = async (x, y) => {
    for (let n = 0; n < 60; n++) {
      const w = await wrist(), dx = x - w.x, dy = y - w.y;
      if (Math.hypot(dx, dy) < 0.04) return true;
      mouse = { x: Math.max(40, Math.min(920, mouse.x + Math.sign(dx) * Math.min(24, Math.abs(dx) * 120))), y: Math.max(40, Math.min(560, mouse.y - Math.sign(dy) * Math.min(24, Math.abs(dy) * 80))) };
      await page.mouse.move(mouse.x, mouse.y);
      await delay(40);
    }
    return false;
  };
  await seated(20000);
  await page.mouse.click(480, 300); // (the first click: sound and the mouse)
  await page.evaluate(() => window.rax.walkTo({ x: 2.5, z: -2 }, { within: 0.3, seconds: 10 })).catch(() => {});
  await page.evaluate(() => window.rax.look({ yaw: 130, pitch: 12 }));
  await delay(800);
  await page.keyboard.press('Tab'); // (the wrist, on its radio)
  await delay(900);
  await shot('00-radio');
  const said = { radio: await wrist() };
  said.onScores = await pointTo(0.5, -0.7); // (the scores tab, the second of two along the foot)
  await page.mouse.down(); await page.mouse.up();
  await delay(200);
  said.offMiddle = await pointTo(-0.45, 0.35);
  await page.mouse.wheel(0, 100); // (the lens, closed a little by the scroll)
  await delay(1500);
  await shot('01-before');
  said.before = await wrist();
  await app.close();
  const gone = Date.now(); said.goneAt = gone - began;
  for (const [name, at] of [['02-gone-0.1s', 100], ['03-gone-0.4s', 400], ['04-gone-1s', 1000], ['05-gone-3s', 3000], ['06-gone-6s', 6000]]) {
    await delay(Math.max(0, gone + at - Date.now()));
    await shot(name);
    said[name] = await wrist();
    if (at === 1000) said.movedWhileGone = await pointTo(0.3, 0.5);
  }
  said.kept = await page.evaluate(() => sessionStorage.getItem('rax-look'));
  app = await serve(port);
  said.servedAt = Date.now() - began;
  if (process.env.LOOK_RELOAD) { await page.reload(); said.keptOverLoad = await page.evaluate(() => sessionStorage.getItem('rax-look')); }
  // (the way back in: pictures one after another, as fast as they come, for twelve seconds)
  for (let n = 0, from = Date.now(); n < 40 && Date.now() - from < 12000; n++) await shot(`07-return-${String(n).padStart(2, '0')}-${Date.now() - began}`);
  said.reseated = await seated(30000);
  await delay(2500); await shot('08-back-settled');
  said.settled = await wrist();
  // (the account, from a second before the room went: [ms, wrist up, signal lost in hundredths], a line only where either changed)
  const trace = (await page.evaluate(() => JSON.parse(sessionStorage.getItem('look-trace') || '[]'))).map(([t, up, k]) => [t - began, up, k]).filter(([t]) => t > said.goneAt - 1000);
  said.trace = trace.filter((row, i) => !i || row[1] !== trace[i - 1][1] || row[2] !== trace[i - 1][2]).map((row) => row.join(' ')).join(' | ');
  said.serverStalls = late.join(' ');
  console.log(JSON.stringify({ engine: await page.evaluate(() => document.querySelector('canvas')?.dataset.engine), errors: [...new Set(errors)].slice(0, 8), said }, null, 1));
} finally {
  await browser.close();
  await app.close().catch(() => {});
  await rm(dir, { recursive: true, force: true }).catch(() => {});
}
