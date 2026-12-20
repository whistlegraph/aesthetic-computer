// 🖱️ The mouse heard, in a headless Chrome against a local rax: wild synthetic mouse moves, clicks, drags and double clicks,
// while every AudioParam write is watched for a value that is not finite (one would silence the Mac).
//   node rax/test/mouse-sound-browser.mjs
import { once } from 'node:events';
import { existsSync, readFileSync } from 'node:fs';
import { mkdtemp } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { setTimeout as delay } from 'node:timers/promises';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';
import { raxballVoice } from '../raxball-voice.mjs';

const dir = await mkdtemp(join(tmpdir(), 'rax-mouse-'));
const mp3 = readFileSync(new URL('../voice/clips/1-21f76cac.mp3',import.meta.url)).toString('base64');
const ballVoice = raxballVoice(async () => ({ mp3, starts:[0] }));
const app = createRaxServer({ ballVoice, guests: true, stateDir: dir, listHandles: async () => ['jeffrey'],
  verifyIdentity: async (token) => ({ handle: token, sub: `account:${token}` }) });
await app.ready;
app.server.listen(0, '127.0.0.1');
await once(app.server, 'listening');
const browser = await chromium.launch({ ...(existsSync('/Applications/Google Chrome.app') ? { channel: 'chrome' } : {}), headless: true, args: ['--mute-audio', '--autoplay-policy=no-user-gesture-required'] });
let failed = false;
try {
  const errors = [];
  const page = await (await browser.newContext({ viewport: { width: 960, height: 600 } })).newPage();
  page.on('pageerror', (e) => errors.push(e.message));
  const served = {};
  page.on('response', (r) => { const u = new URL(r.url()); if (r.status() >= 400 && !/places\/index.json|boot.mjs/.test(u.pathname)) errors.push(r.status() + ' ' + u.pathname); if (/mouse-sound/.test(u.pathname)) served.mouseSound = r.status(); });
  page.on('console', (m) => { if (m.type() === 'error' && !/Failed to load resource/.test(m.text())) errors.push(m.text().slice(0, 400)); });
  await page.addInitScript(() => {
    window.acTOKEN = 'jeffrey';
    const w = window.__params = { writes: 0, bad: [] };
    for (const name of ['setTargetAtTime', 'setValueAtTime', 'linearRampToValueAtTime', 'exponentialRampToValueAtTime']) {
      const real = AudioParam.prototype[name];
      AudioParam.prototype[name] = function (v, ...rest) {
        w.writes++;
        if (!Number.isFinite(v) || rest.some(x => !Number.isFinite(x))) w.bad.push(name + ' ' + v + ' ' + rest.join(','));
        return real.call(this, v, ...rest);
      };
    }
    const desc = Object.getOwnPropertyDescriptor(AudioParam.prototype, 'value');
    Object.defineProperty(AudioParam.prototype, 'value', { ...desc, set(v) { w.writes++; if (!Number.isFinite(v)) w.bad.push('value ' + v); desc.set.call(this, v); } });
    // Headless Chrome can also acquire real pointer lock on the first click.
    // Explicitly release it for the synthetic free-cursor drag.
    const lockDesc = Object.getOwnPropertyDescriptor(Document.prototype, 'pointerLockElement');
    Object.defineProperty(Document.prototype, 'pointerLockElement', { get() {
      return window.__lock == null ? lockDesc.get.call(this) : window.__lock ? document.querySelector('canvas') : null;
    } });
  });
  await page.goto(`http://127.0.0.1:${app.server.address().port}/?debug`);
  for (const end = Date.now() + 20000; Date.now() < end; await delay(100)) { const s = await page.evaluate(() => window.rax?.state()); if (s?.connected && s.you.seated && s.you.x !== null) break; }
  await page.mouse.click(480, 300);
  await delay(500);
  const before = await page.evaluate(() => ({ writes: window.__params.writes }));
  const result = await page.evaluate(async () => {
    const sleep = ms => new Promise(r => setTimeout(r, ms));
    const fire = (type, init) => document.dispatchEvent(new MouseEvent(type, { bubbles: true, ...init }));
    window.__lock = true;
    // look: slow, fast, absurd, a jump, then still
    for (let i = 0; i < 60; i++) { fire('mousemove', { movementX: 3 * Math.sin(i), movementY: 1 }); await sleep(8); }
    for (let i = 0; i < 60; i++) { fire('mousemove', { movementX: 180, movementY: -90 }); await sleep(4); }
    for (const m of [1e9, -1e12, 5000, Number.MAX_VALUE, 1e-300]) fire('mousemove', { movementX: m, movementY: m });
    for (let i = 0; i < 200; i++) fire('mousemove', { movementX: 399, movementY: 399 }); // (all in one tick)
    await sleep(120);
    const m = window.raxMouseSound, peak = { on: m.on, look: m.nodes?.look.g.gain.value, lookHz: m.nodes?.look.f.frequency.value };
    await sleep(200);
    fire('mousedown', { button: 0 }); fire('mouseup', { button: 0 });
    fire('mousedown', { button: 2, buttons: 2 }); fire('mouseup', { button: 2 });
    window.__lock = false;
    // drag on the free cursor, then a double click
    fire('mousedown', { button: 0, buttons: 1 });
    for (let i = 0; i < 80; i++) { fire('mousemove', { buttons: 1, movementX: (i % 20) - 10, movementY: 6 }); await sleep(5); }
    fire('mouseup', { button: 0 });
    fire('mousedown', { button: 0 }); fire('mouseup', { button: 0 }); fire('mousedown', { button: 0 }); fire('mouseup', { button: 0 });
    fire('dblclick', { button: 0 });
    const dragPeak = m.nodes?.drag.g.gain.value;
    await sleep(1500); // (still: the held sounds fall to nothing and the tick stops)
    const rest = { look: m.nodes?.look.g.gain.value, drag: m.nodes?.drag.g.gain.value, ticking: !!m.timer };
    window.raxMouseSounds = false; fire('mousemove', { movementX: 50, movementY: 0 }); const offOn = m.on; window.raxMouseSounds = undefined;
    return { peak, dragPeak, rest, offOn, ready: m.sfx.ready, writes: window.__params.writes, bad: window.__params.bad, running: window.raxAudioState?.() };
  });
  const state = await page.evaluate(() => ({ ctx: [...document.querySelectorAll('canvas')].length }));
  console.log('param writes during the run:', result.writes - before.writes, 'not finite:', result.bad.length, result.bad.slice(0, 5));
  console.log('ready:', result.ready, 'look while turning:', result.peak, 'drag while dragging:', result.dragPeak, 'after a rest:', result.rest, 'on with raxMouseSounds=false:', result.offOn);
  console.log('mouse-sound.mjs served:', served.mouseSound);
  console.log('page errors:', errors.length ? errors : 'none', state);
  failed = !result.ready || !(result.peak.look > 0) || !(result.dragPeak > 0) || result.rest.look > 1e-4 || result.rest.ticking || result.offOn || result.bad.length > 0 || errors.length > 0 || result.writes - before.writes === 0;
} finally {
  await browser.close();
  app.close?.();
  app.server.close();
}
console.log(failed ? 'FAIL' : 'PASS');
process.exit(failed ? 1 : 0);
