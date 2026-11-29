// 🪂 A fall off the roof, measured: a local rax, one body, run off the east edge, and where the page shows it every frame until it stands again.
//   node rax/test/fall-browser.mjs [lag-ms]
// Prints the frames where the fall did not go on as the one before it did (a step back up, or a stop), which is what a stutter is.
// (`lag-ms`: every message either way is held that long, as a far room's would be.)
import { once } from 'node:events';
import { existsSync } from 'node:fs';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { setTimeout as delay } from 'node:timers/promises';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';

const lag = Number(process.argv[2] || 0);
const dir = await mkdtemp(join(tmpdir(), 'rax-fall-'));
const app = createRaxServer({ guests: true, stateDir: dir, listHandles: async () => ['jeffrey'], verifyIdentity: async (token) => ({ handle: token, sub: `account:${token}` }) });
await app.ready;
app.server.listen(0, '127.0.0.1');
await once(app.server, 'listening');
const browser = await chromium.launch({ ...(existsSync('/Applications/Google Chrome.app') ? { channel: 'chrome' } : {}), headless: true, args: ['--enable-unsafe-webgpu'] });
try {
  const page = await (await browser.newContext({ viewport: { width: 960, height: 600 } })).newPage();
  await page.addInitScript((lag) => {
    window.acTOKEN = 'jeffrey';
    if (!lag) return;
    // (Held `lag` and up to as much again, never out of order: a wire that comes in bursts, as a real one does.)
    const Real = window.WebSocket, later = (last) => { const at = Math.max(last.at + 1, performance.now() + lag * (1 + Math.random())); last.at = at; return at - performance.now(); };
    window.WebSocket = class extends Real {
      send(data) { this._out ||= { at: 0 }; setTimeout(() => { try { super.send(data); } catch {} }, later(this._out)); }
      set onmessage(f) { this._in ||= { at: 0 }; super.onmessage = (e) => setTimeout(() => f(e), later(this._in)); }
      addEventListener(type, f, o) { this._in ||= { at: 0 }; super.addEventListener(type, type === 'message' ? (e) => setTimeout(() => f(e), later(this._in)) : f, o); }
    };
  }, lag);
  await page.goto(`http://127.0.0.1:${app.server.address().port}/?debug`);
  const state = () => page.evaluate(() => window.rax?.state());
  for (const end = Date.now() + 20000; Date.now() < end; await delay(100)) { const s = await state(); if (s?.connected && s.you.seated && s.you.x !== null) break; }
  await page.mouse.click(480, 300);
  await delay(500);
  const frames = await page.evaluate(async () => {
    window.rax.look({ yaw: 90 });
    void window.rax.move({ fwd: 1, seconds: 4 });
    const out = [];
    await new Promise((done) => {
      const t0 = performance.now();
      const tick = () => { const y = window.rax.state().you, shown = window.raxShown; out.push([Math.round(performance.now() - t0), shown ? shown[0] : y.x, shown ? shown[1] : y.y, y.alive]); if (performance.now() - t0 < 9000) requestAnimationFrame(tick); else done(); };
      requestAnimationFrame(tick);
    });
    return out;
  });
  const falling = frames.filter((f, i) => i && f[2] < -0.5 && f[2] > -117 && f[3] !== false);
  let bad = [];
  for (let i = 2; i < falling.length; i++) {
    const [t0, , y0] = falling[i - 2], [t1, , y1] = falling[i - 1], [t2, , y2] = falling[i];
    const v1 = (y1 - y0) / Math.max(1, t1 - t0), v2 = (y2 - y1) / Math.max(1, t2 - t1);
    if (y2 > y1 + 0.001 || (v1 < -0.005 && v2 > v1 * 0.4)) bad.push({ at: t2, y: y2, was: +(v1 * 1000).toFixed(1), now: +(v2 * 1000).toFixed(1) });
  }
  // (How long each frame took while it fell, against how long they took before it went over the edge.)
  const gaps = (list) => list.slice(1).map((f, i) => f[0] - list[i][0]), before = gaps(frames.filter((f) => f[2] > 1.5 && f[0] < 2000)), during = gaps(falling);
  const worst = (g) => [...g].sort((a, b) => b - a).slice(0, 6), mean = (g) => +(g.reduce((a, b) => a + b, 0) / Math.max(1, g.length)).toFixed(1);
  console.log(JSON.stringify({ frameMs: { before: { mean: mean(before), worst: worst(before) }, falling: { mean: mean(during), worst: worst(during) } } }));
  console.log(JSON.stringify({ lag, frames: frames.length, falling: falling.length, seconds: falling.length ? (falling.at(-1)[0] - falling[0][0]) / 1000 : 0, stutters: bad.length, first: bad.slice(0, 12), end: frames.at(-1) }));
} finally { await browser.close(); await app.close(); await rm(dir, { recursive: true, force: true }); }
process.exit(0);
