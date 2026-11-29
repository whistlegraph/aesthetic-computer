// 🎞️ The replay of a fall, measured: a local rax over a wire held and bunched as a far one is, a body run off the roof, and where the replay puts it every frame while it lies.
//   node rax/test/replay-browser.mjs [lag-ms]
// Prints how evenly it falls in the replay: frames where it did not move, and where it moved more than twice or less than half what it did the frame before.
import { once } from 'node:events';
import { existsSync } from 'node:fs';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { setTimeout as delay } from 'node:timers/promises';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';
const lag = Number(process.argv[2] || 0);
const dir = await mkdtemp(join(tmpdir(), 'rax-replay-'));
const app = createRaxServer({ guests: true, stateDir: dir, listHandles: async () => ['jeffrey'], verifyIdentity: async (token) => ({ handle: token, sub: `account:${token}` }) });
await app.ready; app.server.listen(0, '127.0.0.1'); await once(app.server, 'listening');
const browser = await chromium.launch({ ...(existsSync('/Applications/Google Chrome.app') ? { channel: 'chrome' } : {}), headless: true, args: ['--enable-unsafe-webgpu'] });
try {
  const page = await (await browser.newContext({ viewport: { width: 960, height: 600 } })).newPage();
  await page.addInitScript((lag) => {
    window.acTOKEN = 'jeffrey';
    if (!lag) return;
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
  await page.mouse.click(480, 300); await delay(400);
  void page.evaluate(() => { window.rax.look({ yaw: 90 }); return window.rax.move({ fwd: 1, seconds: 3 }); }).catch(() => {});
  for (const end = Date.now() + 9000; Date.now() < end; await delay(100)) { if ((await state())?.you?.alive === false) break; }
  console.log('DBG0', JSON.stringify(await page.evaluate(() => window.raxReplayDbg)));
  const frames = await page.evaluate(async () => { const out = []; await new Promise((done) => { const t0 = performance.now(); const tick = () => { const r = window.raxReplayAt, v = window.raxReplayView; out.push([Math.round(performance.now() - t0), r ? +r[0].toFixed(2) : null, r ? +r[2].toFixed(2) : null, v ? +v.toFixed(2) : null]); if (performance.now() - t0 < 7000) requestAnimationFrame(tick); else done(); }; requestAnimationFrame(tick); }); return out; });
  console.log('DBG', JSON.stringify(await page.evaluate(() => window.raxReplayDbg)));
  const shown = frames.filter((f) => f[1] !== null);
  let stalls = 0, lurches = 0, n = 0; const steps = [];
  for (let i = 1; i < shown.length; i++) { const a = shown[i - 1], b = shown[i]; if (b[1] <= a[1] || b[2] > -1 || b[2] < -112) { steps.push(null); continue; } steps.push(+(a[2] - b[2]).toFixed(2)); }
  for (let i = 1; i < steps.length; i++) { if (steps[i] === null || steps[i - 1] === null) continue; n++; if (steps[i] < 0.02) stalls++; else if (steps[i] > 2.2 * steps[i - 1] || steps[i] < 0.45 * steps[i - 1]) lurches++; }
  console.log(JSON.stringify({ lag, replayFrames: shown.length, compared: n, stalls, lurches, steps: steps.filter((s) => s !== null).slice(0, 40), view: shown.slice(0, 12).map((f) => f[3]) }));
} finally { await browser.close(); await app.close(); await rm(dir, { recursive: true, force: true }); }
process.exit(0);
