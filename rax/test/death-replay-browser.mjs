import { once } from 'node:events';
import assert from 'node:assert/strict';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';
import { STAGE } from '../world.mjs';

const dir = await mkdtemp(join(tmpdir(), 'rax-watch-'));
const room = createRaxServer({ stateDir: dir, guests: true, verifyIdentity: async t => ({ handle: t, sub: 'account:' + t }) });
await room.ready;
room.server.listen(0, '127.0.0.1');
await once(room.server, 'listening');
const browser = await chromium.launch({ headless: process.platform !== 'darwin', channel: 'chrome', args: ['--enable-unsafe-webgpu'] });
try {
  const page = await browser.newPage({ viewport: { width: 640, height: 400 }, deviceScaleFactor: 2 });
  page.setDefaultTimeout(25000);
  page.on('pageerror', e => console.error(e.message));
  let exporters = 0;
  page.on('worker', worker => { if (worker.url().includes('/demo-camera.mjs')) exporters++; });
  await page.addInitScript(() => {
    localStorage.setItem('rax-stats', '1');
    window.acTOKEN = 'wrist-test';
    navigator.mediaDevices.getUserMedia = async () => { throw new DOMException('Test microphone', 'NotAllowedError'); };
    window.gameCopies = window.gpuReadbacks = 0;
    const map = GPUBuffer.prototype.mapAsync;
    GPUBuffer.prototype.mapAsync = function(...args) { window.gpuReadbacks++; return map.apply(this, args); };
    const draw = CanvasRenderingContext2D.prototype.drawImage;
    CanvasRenderingContext2D.prototype.drawImage = function(source, ...args) {
      if (source.id === 'game') window.gameCopies++;
      return draw.call(this, source, ...args);
    };
  });
  await page.goto('http://127.0.0.1:' + room.server.address().port + '/?debug&smooth=0');
  await page.waitForFunction(() => window.raxDebug?.().player && document.querySelector('#game').dataset.engine === 'webgpu');
  await page.bringToFront();
  await page.mouse.click(320, 200);
  await page.evaluate(() => dispatchEvent(new CustomEvent('ac:caption', { detail: { text: 'mic check' } })));
  const layout = () => page.evaluate(() => {
    const canvas = document.querySelector('#game');
    const region = id => canvas.raxStats.hudRegions.find(r => r.id === id);
    return { grid: canvas.raxStats.grid, backing: [canvas.width, canvas.height], portrait: region('avatar'), handle: region('handle'), stats: region('profile-stats'), mic: region('profile-mic') };
  });
  await page.waitForFunction(() => document.querySelector('#game').raxStats?.hudRegions?.some(r => r.id === 'profile-stats'));
  const lowered = await layout();
  assert.equal(lowered.mic, undefined, 'the wrist-test account cannot open a microphone meter or inject a caption');
  // Releasing during the lift cancels it. A completed lift latches.
  await page.keyboard.down('r');
  await page.waitForTimeout(180);
  await page.keyboard.up('r');
  await page.waitForTimeout(550);
  assert.equal(await page.evaluate(() => raxDebug().wristOpen), false);
  await page.keyboard.down('r');
  await page.waitForFunction(() => raxDebug().wristBounds);
  await page.keyboard.up('r');
  const facing = await page.evaluate(() => [raxDebug().yaw, raxDebug().pitch]);
  await page.keyboard.down('ArrowRight');
  await page.keyboard.down('ArrowUp');
  await page.waitForFunction(([yaw, pitch]) => raxDebug().wristOpen && Math.abs(raxDebug().yaw - yaw) > 3 && raxDebug().pitch > pitch + 3, facing);
  await page.keyboard.up('ArrowRight');
  await page.keyboard.up('ArrowUp');
  const raised = await layout();
  assert.equal(raised.mic, undefined);
  assert.deepEqual(raised.grid, lowered.grid, 'raising the wrist preserves the selected display density');
  assert.ok(raised.backing[0] > lowered.backing[0], 'the GPU resolves the wrist more finely');
  for (const block of ['portrait', 'handle', 'stats']) {
    assert.deepEqual([raised[block].w, raised[block].h], [lowered[block].w, lowered[block].h], block + ' keeps its dimensions');
  }
  assert.deepEqual(raised.handle, lowered.handle, 'the handle stays at the prompt anchor');
  assert.deepEqual(raised.portrait, lowered.portrait, 'the portrait stays beside the handle when the wrist opens');
  assert.ok(raised.portrait.x < raised.handle.x);
  assert.ok(raised.stats.y + raised.stats.h <= raised.handle.y);
  await page.keyboard.press('r');
  await page.waitForFunction(() => !raxDebug().wristOpen && !raxDebug().wristBounds);
  assert.deepEqual(await layout(), lowered);
  await page.keyboard.press('Escape');
  await page.waitForFunction(() => document.documentElement.classList.contains('free-cursor'));
  const startYaw = await page.evaluate(() => raxDebug().yaw);
  await page.mouse.move(260, 180);
  await page.mouse.down();
  await page.mouse.move(350, 180, { steps: 6 });
  await page.mouse.up();
  await page.waitForFunction(yaw => Math.abs(raxDebug().yaw - yaw) > 3 && !raxDebug().locked, startYaw);
  // Chromium enforces a cooldown after a user exits pointer lock.
  await page.waitForTimeout(1500);
  const sight = await page.evaluate(() => raxDebug().sight);
  assert.ok(sight, 'the free cursor displays the sight that recaptures the mouse');
  await page.mouse.dblclick(sight.x, sight.y);
  await page.waitForFunction(() => raxDebug().locked && !document.documentElement.classList.contains('free-cursor'));
  await page.waitForFunction(() => {
    const regions = document.querySelector('#game').raxStats.hudRegions;
    return document.querySelector('#game').raxStats.input === 'keys' && !regions.some(r => r.id === 'tap-controls');
  });
  // A remote drone enters the sights, moves while locked, then leaves the room.
  const observer = [...room.rooms.get(STAGE).clients.keys()][0];
  const aim = await page.evaluate(() => {
    const { origin: eye, forward: ray } = raxDebug();
    return { x: eye.x + 4 * ray.x, y: eye.y + 4 * ray.y, z: eye.z + 4 * ray.z };
  });
  const drone = ['test-eye', 'vemi', aim.x, aim.y, aim.z, 0];
  const bodyAt = await page.evaluate(() => raxDebug().player);
  const overhead = ['overhead', 'overhead', bodyAt.x, bodyAt.y + 1, bodyAt.z, 0];
  let peers = [drone, overhead];
  const publish = () => observer.send(JSON.stringify({ type: 'beyond', people: [], drones: peers }));
  const broadcast = setInterval(publish, 60);
  try {
    publish();
    await page.waitForFunction(() => raxDebug().focus === 'eye:test-eye');
    // Chromium automation sends a trusted key but does not maintain an OS Caps Lock LED.
    await page.evaluate(() => {
      const read = KeyboardEvent.prototype.getModifierState;
      window.testCaps = true;
      KeyboardEvent.prototype.getModifierState = function (key) {
        return key === 'CapsLock' ? window.testCaps : read.call(this, key);
      };
    });
    await page.keyboard.press('CapsLock');
    await page.waitForFunction(() => raxDebug().keyboardLockEnabled && !!raxDebug().lock);
    assert(!String(await page.evaluate(() => raxDebug().lock)).startsWith('eye:'), 'automatic tracking leaves peer drones for deliberate selection');
    await page.evaluate(() => { window.testCaps = false; });
    await page.keyboard.press('CapsLock');
    await page.waitForFunction(() => !raxDebug().keyboardLockEnabled);
    peers = [drone];
    publish();
    await page.evaluate(() => {
      const pad = { index: 0, id: 'Xbox Controller', connected: true, mapping: 'standard', axes: [0, 0, 0, 0],
        buttons: Array.from({ length: 17 }, () => ({ value: 0, pressed: false })) };
      Object.defineProperty(navigator, 'getGamepads', { value: () => [pad], configurable: true });
      window.holdTarget = down => Object.assign(pad.buttons[5], { pressed: down, value: Number(down) });
    });
    await page.waitForTimeout(100);
    await page.evaluate(() => holdTarget(true));
    await page.waitForFunction(() => raxDebug().lock === 'eye:test-eye');
    await page.evaluate(() => holdTarget(false));
    await page.waitForTimeout(250);
    const before = await page.evaluate(() => raxDebug().pitch);
    drone[3] += 1.2;
    await page.waitForFunction(pitch => raxDebug().pitch > pitch + 4, before);
  } finally { clearInterval(broadcast); }
  observer.send(JSON.stringify({ type: 'beyond', people: [], drones: [] }));
  await page.waitForFunction(() => raxDebug().lock !== 'eye:test-eye');
  await page.evaluate(() => { delete navigator.getGamepads; });
  await page.keyboard.press('Backquote');
  const levels = await page.evaluate(async () => {
    const { FrameQuality } = await import('./lens-host.mjs');
    const q = new FrameQuality(), levels = [];
    let t = 0;
    const frames = (n, gap, draw, gpu, active = true) => {
      for (let i = 0; i < n; i++) q.sample(t += gap, active, draw, gpu);
      levels.push(q.level);
    };
    frames(180, 1000/30, 3, 5); // refresh-capped, inexpensive frames
    frames(1, 190, 90, 50);    // one join hitch
    frames(150, 25, 13, 17);   // sustained misses at 40 fps
    frames(120, 250, 40, 30, false);
    frames(1800, 1000/60, 4, 5);
    return levels;
  });
  assert.deepEqual(levels, [0, 0, 3, 3, 0]);
  await page.waitForFunction(() => window.raxSfx?.limiter?.port && raxSfx.audio.state === 'running');
  await page.waitForTimeout(3300);
  await page.evaluate(() => raxSfx.shot());
  const seat = await page.evaluate(() => raxDebug().seat);
  assert.equal(await page.evaluate(() => window.gameCopies), 0);
  assert.equal(await page.evaluate(() => window.gpuReadbacks), 0);
  assert.equal(exporters, 0);
  let uploaded, release;
  const gate = new Promise(resolve => { release = resolve; });
  await page.route('**/presigned-upload-url/zip/**', route => route.fulfill({
    json: { uploadURL: 'https://aesthetic.computer/test-death.zip', slug: 'account:wrist-test/test-death.zip' },
  }));
  await page.route('**/test-death.zip', async route => {
    uploaded = route.request().postDataBuffer();
    await gate;
    await route.fulfill({ status: 200, body: '' });
  });
  let posts = 0;
  await page.route('**/api/track-tape', route => {
    posts++;
    assert.equal(route.request().headers().authorization, 'Bearer wrist-test');
    assert.equal(route.request().postDataJSON().metadata.source, 'rax-demo');
    return route.fulfill({ json: { code: 'test-death' } });
  });
  // Switch from captured mouse to the touch surface before the death replay.
  if (!await page.evaluate(() => raxDebug().freeCursor)) await page.keyboard.press('Escape');
  await page.waitForFunction(() => raxDebug().freeCursor && !raxDebug().locked);
  room.rooms.get(STAGE).match.damage(seat, 1000, -1);
  await page.waitForFunction(() => !raxDebug().alive && !raxDebug().wristBounds);
  await page.waitForFunction(() => raxDebug().alive && raxDebug().wristBounds && raxDebug().wristVideo?.frame && window.raxReplayAt);
  assert.deepEqual(await page.evaluate(() => [raxDebug().canvas.w, raxDebug().canvas.h]), raised.backing);
  assert.equal(await page.locator('iframe[title="Scrubbable death replay"], [aria-label="Death replay"]').count(), 0);
  assert.equal(posts, 0);
  const touch = await page.context().newCDPSession(page);
  const finger = async (type, x, y) => {
    const r = await page.evaluate(() => raxDebug().wristBounds);
    await touch.send('Input.dispatchTouchEvent', { type, touchPoints: type === 'touchEnd' ? [] : [{ x: r.x + x*r.w, y: r.y + y*r.h }] });
  };
  await page.waitForFunction(() => raxDebug().alive && raxDebug().wristBounds);
  await finger('touchStart', .35, .925);
  await finger('touchMove', .59, .925);
  await page.waitForFunction(() => raxDebug().wristVideo.rate === 0 && raxDebug().wristVideo.progress > .52);
  await finger('touchEnd');
  await finger('touchStart', .8, .45);
  await finger('touchMove', .4, .45);
  await finger('touchMove', .16, .45);
  await finger('touchEnd');
  await page.waitForFunction(() => raxDebug().wristVideo.rate < -.05 && raxSfx.clipPlay?.rate < 0);
  assert.equal(posts, 0);
  release();
  await page.waitForFunction(() => raxDebug().wristVideo?.code === 'test-death');
  assert.equal(posts, 1);
  assert.equal(exporters, 1);
  assert.equal(uploaded.toString('ascii', 0, 2), 'PK');
  assert.equal(await page.evaluate(() => window.gameCopies), 0);
  if (process.env.RAX_WRIST_SCREENSHOT) await page.screenshot({ path: process.env.RAX_WRIST_SCREENSHOT });
  await finger('touchStart', .5, .45);
  await finger('touchEnd');
  await page.waitForFunction(() => raxDebug().wristVideo?.rate === 0);
  await finger('touchStart', .5, .45);
  await finger('touchEnd');
  await page.waitForFunction(() => raxDebug().wristVideo?.rate > 0);
  await page.keyboard.press('Escape');
  await page.waitForFunction(() => !raxDebug().wristOpen);
  // A standalone Rax root serves the game. Escape from cursor mode must exit that origin.
  await page.route('https://aesthetic.computer/prompt', route => route.fulfill({ contentType: 'text/html', body: '<title>prompt</title>' }));
  await page.waitForTimeout(500);
  await page.keyboard.press('Escape');
  await page.waitForURL('https://aesthetic.computer/prompt');
  console.log('Death stayed in 3D. The wrist video paused, sought, scratched in reverse, posted once and returned to play.');
} finally {
  await browser.close();
  await room.close();
  await rm(dir, { recursive: true, force: true });
}
