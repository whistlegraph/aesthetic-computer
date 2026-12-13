// node rax/test/ghost-phone-browser.mjs
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { existsSync } from 'node:fs';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { chromium } from 'playwright';
import { PNG } from 'pngjs';
import WebSocket from 'ws';
import { createRaxServer } from '../server.mjs';
import { PROTOCOL, STAGE } from '../world.mjs';

const palette = [0xff2171, 0xfd2e24, 0xff9933, 0xedff1f, 0x22ff11, 0x35deeb, 0x516eff, 0xcf25eb];
const dir = await mkdtemp(join(tmpdir(), 'rax-ghost-phone-'));
const app = createRaxServer({
  guests: false, oneRoom: true, stateDir: dir, listHandles: async () => ['jeffrey'],
  verifyIdentity: async token => ({ handle: token, sub: 'test:' + token }),
  resolveHandleColors: async () => palette.map(c => ({ r: c >> 16, g: c >> 8 & 255, b: c & 255 })),
});
let browser, peer;
try {
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  const host = '127.0.0.1:' + app.server.address().port;
  browser = await chromium.launch({
    channel: existsSync('/Applications/Google Chrome.app') || existsSync('/usr/bin/google-chrome') ? 'chrome' : undefined,
    args: ['--enable-unsafe-webgpu', '--enable-unsafe-swiftshader'],
  });
  const page = await browser.newPage({ viewport: { width: 390, height: 844 }, hasTouch: true, isMobile: true });
  const errors = [];
  page.on('pageerror', e => errors.push(e.message));
  const looks = [];
  page.on('websocket', socket => socket.on('framesent', ({ payload }) => {
    if (typeof payload === 'string' && payload.includes('"type":"look"')) looks.push(payload);
  }));
  await page.goto('http://' + host + '/?debug&room=' + STAGE);
  const orbit = async () => {
    await page.waitForFunction(() => window.raxDebug?.().watchOnly && raxDebug().ghostOf < 0);
    const start = await page.evaluate(() => raxDebug().eye);
    await page.touchscreen.tap(195, 422);
    await page.waitForFunction(from => {
      const { eye, focus, lock, watchOnly, ghostOf } = raxDebug();
      return watchOnly && ghostOf < 0 && !focus && !lock && eye.y > 3 && Math.hypot(eye.x - from.x, eye.z - from.z) > .5;
    }, start);
  };
  await orbit();
  peer = new WebSocket('ws://' + host + '/play?room=' + STAGE + '&protocol=' + PROTOCOL + '&stay=1&account=1');
  await once(peer, 'open');
  peer.send(JSON.stringify({ type: 'identity' }));
  peer.send(JSON.stringify({ type: 'account', accessToken: 'jeffrey' }));

  await page.waitForFunction(() => window.raxDebug?.().ghostOf >= 0);
  const state = () => page.evaluate(() => {
    const { ghostOf, focus, lock } = raxDebug();
    return { ghostOf, focus, lock };
  });
  const before = await state();
  assert.equal(before.focus, null, 'the camera should not offer to watch its own subject');
  await page.touchscreen.tap(195, 422);
  await page.evaluate(() => new Promise(resolve => requestAnimationFrame(() => requestAnimationFrame(resolve))));
  assert.deepEqual(await state(), { ghostOf: before.ghostOf, focus: null, lock: null });

  // Read the name strip left to right. The neutral "+ " must not shift the saved colors.
  const { width, height, data } = PNG.sync.read(await page.screenshot());
  const seen = new Set();
  for (let x = 0; x < width; x++) for (let y = height - 36; y < height; y++) {
    const color = data.readUInt32BE((y * width + x) * 4) >>> 8;
    if (palette.includes(color)) seen.add(color);
  }
  assert.deepEqual([...seen], palette, 'all eight colors of @jeffrey in order');
  peer.terminate();
  await orbit();
  assert.deepEqual(looks, [], 'a guest never publishes a spectator drone');
  assert.deepEqual(errors, []);
  console.log('Guest orbits, follows the player without targeting, sees handle colors, then resumes orbit.');
} finally {
  peer?.terminate();
  await browser?.close();
  await app.close();
  await rm(dir, { recursive: true, force: true });
}
