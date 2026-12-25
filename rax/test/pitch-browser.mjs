// ⚾ The pitch, frame by frame: from the side, from behind and through the eye. RAX_CAPTURE=dir.
import { once } from 'node:events';
import { mkdir, mkdtemp } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import puppeteer from 'puppeteer';
import { createRaxServer } from '../server.mjs';
import { STAGE, HZ } from '../world.mjs';
import { SNOW } from '../snowball.mjs';

const out = process.env.RAX_CAPTURE; await mkdir(out, { recursive: true });
// (The geyser and what it leaves go by the room's clock: near the end of a round here, a little before a blast.)
if (process.env.RAX_VIEW === 'geyser') { const real = Date.now, on = 1450000 - real() % 1800000; Date.now = () => real() + on; }
const app = createRaxServer({ stateDir: await mkdtemp(join(tmpdir(), 'pitch-')), guests: true, keeper: 'host', listHandles: async () => [],
  verifyIdentity: async token => ({ handle: token, sub: 'test:' + token }), resolveHandleColors: async () => null });
await app.ready; app.server.listen(0, '127.0.0.1'); await once(app.server, 'listening');
const base = 'http://127.0.0.1:' + app.server.address().port, wait = ms => new Promise(r => setTimeout(r, ms));
await fetch(base + '/raxbowl/mode', { method: 'POST', body: JSON.stringify({ mode: 'holiday', hours: 1 }), headers: { authorization: 'Bearer host', 'content-type': 'application/json' } });
const browser = await puppeteer.launch({ headless: 'new', executablePath: '/Applications/Google Chrome.app/Contents/MacOS/Google Chrome',
  args: ['--enable-unsafe-webgpu', '--ignore-gpu-blocklist', '--use-angle=metal', '--disable-background-timer-throttling', '--disable-renderer-backgrounding', '--disable-backgrounding-occluded-windows'] });
try {
  const enter = async name => {
    const page = await (await browser.createBrowserContext()).newPage();
    page.on('pageerror', e => console.error(e.stack));
    await page.setViewport({ width: 640, height: 480 });
    await page.emulateMediaFeatures([{ name: 'prefers-reduced-motion', value: 'no-preference' }]);
    await page.evaluateOnNewDocument(n => { window.acTOKEN = n; window.RTCPeerConnection = undefined; }, name);
    await page.goto(base + '/~holiday?debug&sun=.42');
    await page.waitForFunction(() => window.raxDebug?.().seat >= 0 && raxDebug().player && raxDebug().bowlMode === 'holiday', { timeout: 40000 });
    return page;
  };
  const a = await enter('rose'), b = await enter('ice'), m = app.rooms.get(STAGE).match;
  const sa = await a.evaluate(() => raxDebug().seat), sb = await b.evaluate(() => raxDebug().seat);
  const put = (seat, x, z) => { const p = m.seats[seat].player; delete p.skyEntry; delete m.seats[seat].entryUntil; Object.assign(p, { x, z, y: 1.7, vx: 0, vy: 0, vz: 0, onGround: true }); };
  await a.bringToFront(); await a.keyboard.press('KeyF'); await b.bringToFront(); await b.keyboard.press('KeyF'); await wait(1500);
  page0: if (process.env.RAX_VIEW === 'snow') {
    // The snow itself: made, held, and what it does to stone, to a body and to a face.
    for (const p of [a, b]) p.on('console', m => { if (/error|snow/i.test(m.text())) console.log(m.text().slice(0, 600)); });
    const near = async (page, wheel) => { await page.bringToFront(); await page.mouse.move(320, 240); for (let k = 0; k < 12; k++) { await page.mouse.wheel({ deltaY: wheel }); await wait(25); } };
    await near(b, -400); await near(a, -400);
    put(sa, 0, -6); put(sb, 5, 5); await a.evaluate(() => rax.look({ yaw: 120, pitch: -12 })); await wait(300);
    let n = 0; const shot = async (page, name) => page.screenshot({ path: join(out, 'snow' + String(n++).padStart(2, '0') + '.png') });
    await a.keyboard.press('KeyF', { delay: 40 }); await wait(250); await shot(a); await wait(250); await shot(a); await wait(1200); await shot(a);
    const toss = async (page, ms = 600) => { await page.keyboard.down('KeyF'); await wait(ms); await page.keyboard.up('KeyF'); };
    const f = m.snowFight, throwAt = (from, to, owner = sb) => { const d = [to[0]-from[0], to[1]-from[1], to[2]-from[2]], t = Math.hypot(...d) / 24;
      f.balls.push({ id: ++m.eventId, owner, born: m.tick, x: from[0], y: from[1], z: from[2], vx: d[0]/t, vy: d[1]/t + SNOW.gravity*t/2, vz: d[2]/t }); };
    // At the bank, the court and the mast, close to; then a chest and a face.
    delete m.seats[sa].snowball; m.snowFight.hand = () => {};
    put(sa, 1.1, -10.6); await a.evaluate(() => rax.look({ yaw: 196, pitch: -4 })); await wait(300);
    throwAt([-.8, 1.9, -7], [.2, 1.7, -13.2]); await wait(330); await shot(a); await wait(1300); await shot(a);
    put(sa, 0, -8.2); await a.evaluate(() => rax.look({ yaw: 0, pitch: -42 })); throwAt([-1.5, 1.9, -9], [0, 0, -7]); await wait(1300); await shot(a);
    put(sa, 0, -1.4); await a.evaluate(() => rax.look({ yaw: 0, pitch: 0 })); put(sa, -.7, -1.2); await a.evaluate(() => rax.look({ yaw: 30, pitch: 0 })); await wait(200); throwAt([-1.6, 1.9, -3], [0, 1.6, 0]); await wait(1300); await shot(a);
    put(sa, 0, -5.4); put(sb, 0, -7); await a.evaluate(() => rax.look({ yaw: 180, pitch: -10 })); await b.evaluate(() => rax.look({ yaw: 0, pitch: 0 })); await wait(300);
    const back = async () => { for (let k = 0; k < 8; k++) { put(sb, 0, -7); await wait(40); } };
    throwAt([1.1, 1.7, -5], [0, 1.15, -7], sa); await wait(200); await back(); await wait(700); await shot(a);
    throwAt([1.1, 1.7, -5], [0, 1.66, -7], sa); await wait(200); await back(); await wait(700); await shot(a);
    console.log('fps', await a.evaluate(async () => { let n = 0, t0 = performance.now(); while (performance.now() - t0 < 1500) { await new Promise(requestAnimationFrame); n++; } return Math.round(n / 1.5); }), 'card', await a.evaluate(() => document.querySelector('#game').raxStats?.backend));
    await browser.close(); process.exit(0);
  }
  // ⛲ The geyser, what it leaves, and snow on the glass.
  if (process.env.RAX_VIEW === 'geyser') {
    for (const p of [a, b]) p.on('console', m => { if (/error|snow|WebGL/i.test(m.text())) console.log(m.text().slice(0, 600)); });
    m.snowFight.hand = () => {}; for (const s of [sa, sb]) delete m.seats[s].snowball;
    let n = 0; const shot = async label => { await b.screenshot({ path: join(out, 'gey' + String(n++).padStart(2, '0') + '.png') }); console.log(n - 1, label); };
    await b.setViewport({ width: 960, height: 600 }); await b.bringToFront(); await b.mouse.move(480, 300); for (let k = 0; k < 12; k++) { await b.mouse.wheel({ deltaY: -400 }); await wait(20); }
    put(sa, 2.5, -3); put(sb, 0, -9.5); await b.evaluate(() => rax.look({ yaw: 0, pitch: 18 })); await wait(600);
    const next = () => 30000 - Date.now() % 30000; await wait(next() - 700); await shot('before'); await wait(next());
    for (const t of [350, 800, 1700, 3000, 5000, 8000]) { await wait(Math.max(0, t - Date.now() % 30000)); await shot('blast at ' + Date.now() % 30000); }
    await b.evaluate(() => rax.look({ yaw: 0, pitch: -8 })); await wait(300); await shot('gathered');
    put(sb, 0, -7); put(sa, 0, -5); await b.evaluate(() => rax.look({ yaw: 0, pitch: 0 })); await wait(400);
    const f = m.snowFight, to = [0, 1.66, -7], from = [.9, 1.7, -3]; { const d = to.map((v, i) => v - from[i]), t = Math.hypot(...d) / 24; f.balls.push({ id: ++m.eventId, owner: sa, born: m.tick, x: from[0], y: from[1], z: from[2], vx: d[0]/t, vy: d[1]/t + SNOW.gravity*t/2, vz: d[2]/t }); }
    await wait(480); await shot('on the glass'); await wait(1500); await shot('slipping'); await wait(1400); await shot('thinning');
    await wait(Math.min(next(), 20000)); console.log(JSON.stringify(await b.evaluate(async () => { document.querySelector('canvas').raxStats.snow.report(); await new Promise(r => setTimeout(r, 3500)); return { ...document.querySelector('canvas').raxStats.snow.now, fps: raxFrames(150).fps }; })));
    await browser.close(); process.exit(0);
  }
  // ⏱️ What the snow costs the card and the page (snow-sim.mjs SnowTally), a scene at a time.
  if (process.env.RAX_VIEW === 'cost') {
    m.snowFight.hand = () => {}; for (const s of [sa, sb]) delete m.seats[s].snowball;
    await a.setViewport({ width: 1280, height: 800 }); await b.goto('about:blank'); await a.bringToFront(); await a.mouse.move(640, 400); for (let k = 0; k < 12; k++) { await a.mouse.wheel({ deltaY: -400 }); await wait(20); }
    const f = m.snowFight, throwAt = (from, to) => { const d = [to[0]-from[0], to[1]-from[1], to[2]-from[2]], t = Math.hypot(...d) / 24;
      f.balls.push({ id: ++m.eventId, owner: sb, born: m.tick, x: from[0], y: from[1], z: from[2], vx: d[0]/t, vy: d[1]/t + SNOW.gravity*t/2, vz: d[2]/t }); };
    // (The page empties the tally for its own pace rows: the bench keeps it to itself.)
    await a.evaluate(() => { const t = document.querySelector('canvas').raxStats.snow; t.take = t.report; t.report = () => null; });
    const cost = async (label, ms = 4000) => { const during = label.startsWith('fight') ? setInterval(() => { for (let k = 0; k < 2; k++) { const w = Math.random() * 6.28; throwAt([0, 2, 0], [13 * Math.sin(w), 1.4, 13 * Math.cos(w)]); } }, 250) : 0;
      if (during) await wait(2000);
      await a.evaluate(() => { document.querySelector('canvas').raxStats.snow.take(); }); await wait(ms);
      console.log(label.padEnd(22), JSON.stringify(await a.evaluate(() => { const s = document.querySelector('canvas').raxStats, f = raxFrames(120); return { ...s.snow.take(), q: s.qualityLevel, frames: f, sections: s.sectionMs?.map?.(v => +v.toFixed(1)), present: s.presentMs, gpu: s.gpu }; }))); clearInterval(during); };
    put(sa, 0, -8); await a.evaluate(() => rax.look({ yaw: 0, pitch: -12 })); await wait(3000); await cost('still, court');
    await a.evaluate(() => rax.look({ yaw: 0, pitch: -60 })); await wait(300); await cost('looking at the snow');
    put(sa, -6, -4); await a.evaluate(() => rax.look({ yaw: 40, pitch: -12 })); await a.keyboard.down('KeyW'); await a.keyboard.down('KeyD'); await cost('running'); await a.keyboard.up('KeyW'); await a.keyboard.up('KeyD');
    put(sa, 0, -8); m.seats[sa].snowball = { phase: 2, at: m.tick, pull: 0 }; await wait(1500); await cost('holding a ball'); delete m.seats[sa].snowball;
    put(sa, 0, -8); await a.evaluate(() => rax.look({ yaw: 0, pitch: -8 })); await a.evaluate(() => raxStatsPanel(true)); await cost('fight, 8 a second'); await a.screenshot({ path: join(out, 'panel.png') }); await a.evaluate(() => raxStatsPanel(false));
    await a.evaluate(() => { const c = document.querySelector('canvas').raxStats.snow; c.off = true; }); await wait(1500); await cost('fight, sim off');
    await browser.close(); process.exit(0);
  }
  // 👣 What bodies do to the lying snow, and the frozen sea round it (snowbed.mjs).
  if (process.env.RAX_VIEW === 'bed') {
    for (const p of [a, b]) { p.on('console', m => { if (/error|snow|WebGL/i.test(m.text())) console.log(m.text().slice(0, 600)); }); await p.setViewport({ width: 960, height: 600 }); }
    m.snowFight.hand = () => {}; for (const s of [sa, sb]) delete m.seats[s].snowball;
    let n = 0; const shot = async (page, label) => { await page.screenshot({ path: join(out, 'bed' + String(n++).padStart(2, '0') + '.png') }); console.log(n - 1, label, JSON.stringify(await page.evaluate(() => { const p = raxDebug().player; return [p.x, p.y, p.z, p.onGround, !!p.swimming].map(v => typeof v === 'number' ? +v.toFixed(2) : v); }))); };
    const look = (page, yaw, pitch) => page.evaluate((yaw, pitch) => rax.look({ yaw, pitch }), yaw, pitch);
    const wheel = async (page, by, times = 12) => { await page.bringToFront(); await page.mouse.move(480, 300); for (let k = 0; k < times; k++) { await page.mouse.wheel({ deltaY: by }); await wait(20); } };
    const fps = page => page.evaluate(async () => { let n = 0, t0 = performance.now(); while (performance.now() - t0 < 1200) { await new Promise(requestAnimationFrame); n++; } return Math.round(n / 1.2); });
    put(sb, 9, 9); await wheel(a, -400); put(sa, -6, -3); await look(a, 90, -24); await wait(900); await shot(a, 'fresh');
    await a.keyboard.down('KeyW'); await wait(800); await a.keyboard.up('KeyW'); await wait(500);
    await look(a, 270, -38); await wait(300); await shot(a, 'my prints');
    await wheel(a, 400, 2); put(sa, -7, 3); await look(a, 100, -14); await wait(400);
    await a.keyboard.down('KeyW'); await wait(750); await shot(a, 'running'); await wait(130); await shot(a, 'running'); await a.keyboard.up('KeyW');
    put(sb, .3, 5.4); await wheel(b, -400); await look(b, 180, -22); put(sa, -4.5, 3.6); await look(a, 90, 0); await wait(300);
    await a.keyboard.down('KeyW'); await wait(330); for (let k = 0; k < 6; k++) { await shot(b, 'a run past'); } await a.keyboard.up('KeyW');
    put(sa, -5, -6); await look(a, 60, -20); await wait(400); await a.keyboard.press('Space', { delay: 60 }); await wait(260); await a.keyboard.press('Space', { delay: 60 }); for (let k = 0; k < 40 && !m.seats[sa].player.onGround; k++) await wait(30); await wait(150); await shot(a, 'landing');
    await wheel(a, -400); put(sa, 0, -5); await look(a, 180, -6); await wait(500); await shot(a, 'bank');
    { const p = m.seats[sa].player; Object.assign(p, { x: 0, z: -15.2, y: 7, vx: 0, vz: 0, vy: 0 }); } await look(a, 250, -22); await wait(1200); await shot(a, 'walkway');
    await look(a, 180, -8); await wait(300); await shot(a, 'sea from the rail'); console.log('fps', await fps(a));
    { const p = m.seats[sa].player; Object.assign(p, { x: 0, z: -24, y: 4, vx: 0, vz: 0, vy: 0 }); } await look(a, 200, -12); await wait(1500); await shot(a, 'on the ice');
    await wheel(a, 400, 2); await look(a, 20, -2); await a.keyboard.down('KeyW'); await wait(500); await a.keyboard.up('KeyW'); await shot(a, 'the raft from the ice');
    await a.keyboard.press('Space', { delay: 60 }); await wait(250); await shot(a, 'leap');
    put(sa, -3, 0); put(sb, 0, -7); await wheel(b, -400); await look(b, 20, -12); await wait(500); await shot(b, 'court'); console.log('fps', await fps(b), await a.evaluate(() => raxStats?.gpu?.backend ?? raxDebug().backend ?? document.querySelector('canvas')?.dataset?.renderer));
    await browser.close(); process.exit(0);
  }
  // The room is held at one moment of the throw while each picture is taken.
  const fight = m.snowFight; fight.step = () => {};
  const lag = Number(process.env.RAX_LAG || .1); // the picture's clock behind the room's
  let hand = null; const step = m.step.bind(m);
  m.step = (...n) => { const r = step(...n); const s = m.seats[sa]; if (s) { if (hand) s.snowball = { phase: hand.phase, at: m.tick - Math.round((hand.t + lag) * HZ), pull: 1 }; else delete s.snowball; } return r; };
  put(sa, 0, -6); await a.evaluate(() => rax.look({ yaw: 0, pitch: 0 }));
  const moments = [[2, 0], [3, .2], [3, .42], [3, .65], [4, .05], [4, .1], [4, .14], [4, .16], [4, .2], [4, .26], [4, .42], [4, .62]];
  const views = process.env.RAX_VIEW ? [process.env.RAX_VIEW] : ['side', 'eye', 'front'];
  for (const view of views) {
    const page = view === 'eye' ? a : b; await page.bringToFront();
    await page.mouse.move(320, 240); for (let k = 0; k < 12; k++) { await page.mouse.wheel({ deltaY: -400 }); await wait(30); } // into its own eye
    if (view === 'side') { put(sb, -2.5, -5.7); await b.evaluate(() => rax.look({ yaw: 97, pitch: -14 })); }
    if (view === 'front') { put(sb, .5, -2.6); await b.evaluate(() => rax.look({ yaw: 188, pitch: -8 })); }
    let n = 0;
    for (const [phase, t] of moments) { hand = { phase, t }; await wait(260); await page.screenshot({ path: join(out, view + String(n++).padStart(2, '0') + '.png') }); }
  }
} finally { await browser.close(); app.server.close(); process.exit(0); }
