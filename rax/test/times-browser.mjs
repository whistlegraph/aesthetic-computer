// ✖️ Times Tower in a real page: the origin in its `times` mode. A body walks the ice,
// steps on to the start tramp and the camera goes overhead; the keys steer to the first
// pad, typed answers carry the body up, a touch is a place on the cloth; a wrong pad
// gibs it, the lens closes, and it goes through the Gib Shop and back to the bottom of
// its floor; over the edge it falls to the ice and walks again.
// RAX_CAPTURE=dir keeps the pictures. Runs in puppeteer (Chrome on the card).
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { mkdir, mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import puppeteer from 'puppeteer';
import { createRaxServer } from '../server.mjs';
import { STAGE, CFG, direction } from '../world.mjs';
import { GIB_ROOM } from '../partitions.mjs';
import { throughShopExit } from '../gib-place.mjs';
import { COURT, centre, level, padAt } from '../times.mjs';

const dir = await mkdtemp(join(tmpdir(), 'times-')), out = process.env.RAX_CAPTURE;
const app = createRaxServer({ stateDir: dir, guests: true, keeper: 'host', listHandles: async () => [],
  verifyIdentity: async token => ({ handle: token, sub: 'test:' + token }), resolveHandleColors: async () => null });
const wait = ms => new Promise(r => setTimeout(r, ms));
let browser;
try {
  if (out) await mkdir(out, { recursive: true });
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  const base = 'http://127.0.0.1:' + app.server.address().port;
  const set = async body => { const r = await fetch(base + '/raxbowl/mode', { method: 'POST', body: JSON.stringify(body), headers: { authorization: 'Bearer host', 'content-type': 'application/json' } }); assert.equal(r.status, 200, await r.clone().text()); return r.json(); };
  assert.equal((await set({ mode: 'times' })).mode, 'times');
  browser = await puppeteer.launch({ headless: 'new', executablePath: process.env.CHROME || '/Applications/Google Chrome.app/Contents/MacOS/Google Chrome',
    args: ['--enable-unsafe-webgpu', '--ignore-gpu-blocklist', '--use-angle=metal', '--mute-audio', '--disable-background-timer-throttling', '--disable-renderer-backgrounding', '--disable-backgrounding-occluded-windows'] });
  const errors = [];
  const context = await browser.createBrowserContext(), page = await context.newPage();
  const speech = [];
  page.on('response', response => {
    if (new URL(response.url()).pathname.includes('/voice/clips/')) {
      if (!response.ok()) errors.push('voice clip HTTP ' + response.status());
      speech.push(response.url());
    }
  });
  await page.setViewport({ width: 1120, height: 630 });
  page.on('pageerror', e => { errors.push(e.message); console.error(e.stack); });
  page.on('console', m => { if (/validation error|parsing WGSL|shader.*failed/i.test(m.text())) errors.push(m.text().slice(0, 400)); });
  await page.emulateMediaFeatures([{ name: 'prefers-reduced-motion', value: 'no-preference' }]);
  await page.evaluateOnNewDocument(n => { window.acTOKEN = n; window.RTCPeerConnection = undefined; }, 'rose');
  await page.goto(base + '/~times?debug&sun=.42');
  await page.waitForFunction(() => window.raxDebug?.().seat >= 0 && raxDebug().bowlMode === 'times', { timeout: 40000 });
  let m = app.rooms.get(STAGE).match;
  let seat = await page.evaluate(() => raxDebug().seat);
  const body = () => m.seats[seat].player, run = () => body().times;
  const snap = async name => { if (out) await page.screenshot({ path: join(out, name + '.png') }); };
  const until = async (done, what, most = 20000) => { for (const t0 = Date.now(); Date.now() - t0 < most; await wait(30)) if (done()) return; assert.fail(what + ': ' + JSON.stringify(run() || body())); };
  assert.ok(m.times && m.focusedBowl === 'ice', 'the room has the tower on its ice');
  await page.bringToFront();
  await until(() => body().alive && body().onGround && !body().skyEntry, 'standing on the ice');
  assert.ok(!run() && !(await page.evaluate(() => raxDebug().times)), 'nobody starts in the tower');
  await wait(800); await snap('ice-start');
  assert.equal(speech.length, 0, 'the tower speaker stays idle on the ice');

  // 🚶 Walk on to the start tramp: in the tower from there, and the camera goes overhead.
  {
    const c = centre(0), yaw = await page.evaluate(() => raxDebug().player.yaw), d = direction(yaw);
    Object.assign(body(), { x: c.x - d.x * (COURT.net + 3), z: c.z - d.z * (COURT.net + 3), vx: 0, vz: 0 });
    await wait(900); await snap('walking');
    // 🖱️ The tower lets go of a mouse held for looking, and that is not Escape (2026-12-28: the first bounce went to the prompt).
    // No browser here will hold a mouse, so the lock's end is said to the page as it would hear it. There is no prompt
    // to go to either: asked for one, the page takes the keys back to its canvas, and that is what is looked for.
    const escaped = async () => {
      await page.evaluate(() => { document.activeElement?.blur?.(); document.dispatchEvent(new Event('pointerlockchange')); });
      await wait(400);
      return page.evaluate(() => document.activeElement === document.querySelector('#game'));
    };
    assert.ok(await escaped(), 'on the ice the end of the lock is Escape');
    await page.keyboard.down('KeyW');
    await until(() => run(), 'walked on to the start', 8000);
    await page.keyboard.up('KeyW');
    await page.waitForFunction(() => raxDebug().times, { timeout: 5000 });
    // The first bounce starts at the rim. Keep moving inwards now that
    // the keys follow the overhead camera instead of the player's yaw.
    const inward = Math.abs(d.z) >= Math.abs(d.x) ? d.z > 0 ? 'ArrowDown' : 'ArrowUp' : d.x > 0 ? 'ArrowRight' : 'ArrowLeft';
    await page.keyboard.down(inward);
    await wait(250);
    await page.keyboard.up(inward);
    await page.waitForFunction(() => raxDebug().towerCall === 'Times Tower! Land on X!', { timeout: 3500 });
    for (const [name, ms] of [['rising-1', 120], ['rising-2', 300], ['rising-3', 350]]) { await wait(ms); await snap(name); }
    await wait(300);
    assert.ok(!(await escaped()), 'in the tower it is not: nobody is sent to the prompt');
  }
  assert.equal(await page.evaluate(() => raxDebug().third), false, 'no drone was chosen: the overhead camera is the tower\'s own');
  await wait(1500); await snap('start');
  await until(() => run()?.said?.kind === 'count', 'a bounce is counted on the start');
  assert.ok(await page.evaluate(() => !raxDebug().wristEquipped && raxDebug().ownHeadDrawn), 'the tower shows the head without a wrist camera');
  assert.ok(speech.some(url => url.includes('times-tower-')), 'the recorded welcome loaded');

  // ⌨️ The keys steer by the screen: to the pad that sets off.
  const go = padAt(0, 1), held = new Set();
  const hold = async (key, on) => { if (on === held.has(key)) return; on ? held.add(key) : held.delete(key); await page.keyboard[on ? 'down' : 'up'](key); };
  for (const t0 = Date.now(); run().n === 0; await wait(25)) {
    assert.ok(Date.now() - t0 < 25000, 'the keys never reached the pad: ' + JSON.stringify([body().x, body().z, go]));
    const dx = go.x - body().x, dz = go.z - body().z;
    await hold('ArrowRight', dx > 0.5); await hold('ArrowLeft', dx < -0.5); await hold('ArrowDown', dz > 0.5); await hold('ArrowUp', dz < -0.5);
  }
  for (const key of [...held]) await hold(key, false);
  assert.equal(run().said.kind, 'go');
  console.log('off the start at', body().x.toFixed(1), body().z.toFixed(1), 'asked', run().ask.line, run().ask.answers.join(' '));
  const factors = ['','one','two','three','four','five','six','seven','eight','nine','ten','eleven','twelve'];
  const question = () => run().ask.line.split('×').map(n => factors[n]).join(' times ');
  const hear = words => page.waitForFunction(text => raxDebug().towerCall === text, { timeout: 1700 }, words);
  await until(() => !run().press && body().vy > 0, 'thrown toward the first tramp');
  await hear(question()); // a screenshot can take longer than the rest of the call
  await page.keyboard.press('KeyK');
  assert.ok(await page.evaluate(() => !raxDebug().announcer && !raxDebug().towerCall), 'K stops the voice');
  await wait(700); await snap('asked');
  assert.ok(await page.evaluate(() => raxDebug().ownHeadDrawn), 'the head stays on in flight');

  // 🔢 A typed number goes to the pad it is on.
  for (let k = 0; k < 4; k++) {
    const from = run().n, ask = run().ask, calls = run().calls;
    await until(() => !run().press && run().fall == null, 'in the air');
    if (k === 1) {
      assert.equal(await page.evaluate(() => raxDebug().towerCall), null, 'next question stays muted');
      await page.keyboard.press('KeyK');
      await hear(question());
    }
    for (const digit of String(ask.n)) await page.keyboard.press('Digit' + digit, { delay: 40 });
    const typed = await page.evaluate(() => raxDebug().times);
    assert.equal(typed.typed, String(ask.n));
    const at = padAt(from, ask.right);
    assert.ok(Math.hypot(typed.to[0] - at.x, typed.to[1] - at.z) < 1e-6, 'the typed answer is a place to land');
    if (k === 1) { await until(() => body().vy < -6 && body().y - CFG.eyeHeight - level(from) < 7, 'coming down'); await snap('closing'); }
    if (k === 2) { await until(() => run().press?.ticks > 6, 'deep in the cloth'); await snap('cloth'); }
    await until(() => run().calls > calls, 'landed');
    assert.equal(run().said.kind, 'right', JSON.stringify(run().said));
    assert.equal(run().n, from + 1);
    if (k === 1) {
      // The room has dealt the next question by the time the voice
      // confirms the one we just answered. Listen for both, in order.
      await hear('the answer is ' + factors[ask.n]);
      await hear(question());
    }
  }
  await snap('landed');
  console.log('up to tramp', run().n, 'streak', run().streak, 'at height', body().y.toFixed(1));
  const mine = await page.evaluate(() => raxDebug().times);
  assert.ok(Math.abs(mine.n - run().n) <= 1 && mine.seed === run().seed, 'the page flies the same run');

  // 👆 A touch is a place on the cloth: right of the middle is +x, lower down is +z.
  await until(() => !run().press && run().fall == null && body().y - CFG.eyeHeight > level(run().n) + 6, 'over the tramp ahead');
  const touch = async (x, y) => { await page.mouse.move(x, y); await page.mouse.down(); const to = await page.evaluate(() => raxDebug().times.to); await page.mouse.up(); return to; };
  const middle = await touch(560, 315), right = await touch(760, 315), low = await touch(560, 470);
  await page.keyboard.press('Backspace'); // (the touches are spent: nothing typed is waiting either)
  assert.ok(middle && right && low, 'each touch found the cloth');
  console.log('touches', JSON.stringify([middle, right, low].map(p => p.map(v => +v.toFixed(1)))));
  assert.ok(right[0] > middle[0] + 0.5 && Math.abs(right[1] - middle[1]) < 3, 'across the screen is across the tower');
  assert.ok(low[1] > middle[1] + 0.5 && Math.abs(low[0] - middle[0]) < 3, 'down the screen is toward the viewer');
  assert.equal(await page.evaluate(() => document.pointerLockElement), null, 'the pointer stays a pointer');

  // 👇 Held on the right pad: found from two touches (the screen never turns, so pixels are metres at some scale), then kept there to the landing.
  {
    const from = run().n, ask = run().ask, calls = run().calls, pad = padAt(from, ask.right);
    const here = await touch(560, 315), there = await touch(710, 315), scale = 150 / (there[0] - here[0]);
    let x = 560 + (pad.x - here[0]) * scale, y = 315 + (pad.z - here[1]) * scale;
    await page.mouse.move(x, y); await page.mouse.down();
    for (let k = 0; k < 3; k++) { // (the camera goes on moving: a drag brings the place back under the finger)
      const to = await page.evaluate(() => raxDebug().times.to);
      x += (pad.x - to[0]) * scale; y += (pad.z - to[1]) * scale;
      await page.mouse.move(x, y, { steps: 3 }); await wait(60);
    }
    const held = await page.evaluate(() => raxDebug().times.to);
    assert.ok(Math.hypot(held[0] - pad.x, held[1] - pad.z) < 1.5, 'the finger is on the pad: ' + JSON.stringify([held, pad]));
    await until(() => run().calls > calls, 'landed where the finger is');
    await page.mouse.up();
    assert.equal(run().said.kind, 'right', 'a held touch carries the body to its pad');
    await snap('touched');
  }

  // 💥 A wrong answer: the pad is a gib pad. The body comes apart on it and the lens closes on what is left;
  // then it is in the Gib Shop, and out of the shop's far end it is back over the bottom of its floor.
  {
    await until(() => !run().press && run().fall == null && body().vy > 0, 'in the air');
    const ask = run().ask, wrong = ask.answers.find(n => n !== ask.n), calls = run().calls;
    for (const digit of String(wrong)) await page.keyboard.press('Digit' + digit, { delay: 40 });
    await until(() => run().calls > calls, 'landed on the wrong pad');
    assert.equal(run().said.kind, 'miss'); assert.equal(run().n, 1); assert.equal(run().streak, 0);
    assert.ok(!body().alive && body().gibbed, 'out on the pad');
    await wait(350); await snap('wrong');
    assert.equal(await page.evaluate(() => raxDebug().towerCall), 'the answer is ' + factors[ask.n], 'a miss names the answer');
    await wait(1300); await snap('gibbed');
    await wait(1500); await snap('closed');
    const shopper = () => app.rooms.get(GIB_ROOM)?.match.seats.find(s => s?.player?.alive)?.player;
    await until(() => shopper(), 'taken to the Gib Shop', 8000);
    await page.waitForFunction(() => !raxDebug().times, { timeout: 8000 });
    await wait(2500); await snap('shop');
    assert.equal(await page.evaluate(() => raxDebug().towerCall), null, 'no stale speech in the shop');
    let z = null;
    for (let k = -40; k <= 40 && z === null; k += 0.25) if (throughShopExit({ alive: true, onGround: true, x: 0, z: k })) z = k + 0.5;
    assert.ok(z !== null, 'the shop has a way out');
    Object.assign(shopper(), { x: 0, z, vx: 0, vz: 0 });
    await page.waitForFunction(() => raxDebug().times?.n === 1 && !raxDebug().times.press && raxDebug().times.fall == null, { timeout: 25000 });
    m = app.rooms.get(STAGE).match; // (the origin was shut while its one visitor shopped: this is the room it came back to)
    seat = await page.evaluate(() => raxDebug().seat);
    assert.ok(body().alive && Math.hypot(body().x - centre(1).x, body().z - centre(1).z) < 3 && body().health === 100 && run().n === 1, 'back over the bottom of its floor: ' + JSON.stringify(run()));
    await wait(500); await snap('back');
    assert.ok(await page.evaluate(() => raxDebug().ownHeadDrawn), 'head returns with the player');
    await until(() => run().said?.kind === 'again', 'the first landing back is free');
  }

  // 🧊 Over the edge: all the way down to the ice, and an ordinary body there.
  {
    await until(() => !run().press && body().vy > 0, 'in the air');
    await page.keyboard.down('ArrowRight');
    await until(() => !run() || run().fall != null, 'over the edge', 15000);
    await wait(250); await snap('falling');
    await until(() => !run(), 'down on the ice', 15000);
    await page.keyboard.up('ArrowRight');
    for (const [name, ms] of [['down-1', 150], ['down-2', 300], ['down-3', 300]]) { await wait(ms); await snap(name); }
    await page.waitForFunction(() => !raxDebug().times, { timeout: 5000 });
    assert.ok(body().alive && body().onGround && Math.abs(body().y - CFG.eyeHeight) < 0.2 && body().health === 100);
    await wait(1200); await snap('fell');
    assert.ok(await page.evaluate(() => !raxDebug().ownHeadDrawn && !raxDebug().towerCall), 'back in first person on the ice');
    const before = { x: body().x, z: body().z };
    await page.keyboard.down('KeyW'); await wait(1000); await page.keyboard.up('KeyW');
    assert.ok(!run() && Math.hypot(body().x - before.x, body().z - before.z) > 1, 'walking as anywhere');
  }
  console.log('frame', JSON.stringify(await page.evaluate(async () => { let n = 0, t0 = performance.now(); while (performance.now() - t0 < 3000) { await new Promise(requestAnimationFrame); n++; }
    return { fps: Math.round(n / 3), tris: document.querySelector('#game').raxStats?.triangles, backend: document.querySelector('#game').raxStats?.backend }; })));

  // 🧊 The tower comes down: the same body stands on the ice, and walks.
  await set({ mode: 'ice' });
  await page.waitForFunction(() => raxDebug().bowlMode === 'ice' && !raxDebug().times, { timeout: 15000 });
  await wait(1500); await snap('ice');
  assert.ok(!body().times && Math.abs(body().y - CFG.eyeHeight) < 0.2, 'standing on the ice');
  const before = { x: body().x, z: body().z };
  await page.keyboard.down('KeyW'); await wait(1200); await page.keyboard.up('KeyW');
  assert.ok(Math.hypot(body().x - before.x, body().z - before.z) > 1, 'and walking as before');
  await set({ mode: 'times' });
  await page.waitForFunction(() => raxDebug().bowlMode === 'times' && !raxDebug().times, { timeout: 15000 });
  assert.deepEqual(errors, []);
  console.log('times tower: ok');
} finally {
  await browser?.close();
  await app.close();
  await rm(dir, { recursive: true, force: true });
}
