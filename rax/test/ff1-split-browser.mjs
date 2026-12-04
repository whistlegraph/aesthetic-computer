// Two ordinary game clients, each reading its own physical controller slot.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { existsSync } from 'node:fs';
import { createServer } from 'node:http';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';

const app = createRaxServer({guests: true});
await app.ready;
const player = createServer((_req, res) => {
  res.setHeader('Content-Type', 'text/html');
  res.end(`<iframe allow="gamepad" width="960" height="540" src="http://127.0.0.1:${app.server.address().port}/"></iframe>`);
});
let browser;
try {
  for (const server of [app.server, player]) {
    server.listen(0, '127.0.0.1');
    await once(server, 'listening');
  }
  browser = await chromium.launch({
    ...(existsSync('/Applications/Google Chrome.app') ? {channel: 'chrome'} : {}),
    args: [`--host-resolver-rules=MAP 127.0.0.1:8080 127.0.0.1:${player.address().port}`],
  });
  const page = await browser.newPage();
  const errors = [];
  page.on('pageerror', error => errors.push(error.message));
  await page.addInitScript(() => {
    window.pulses = [];
    window.gpuContexts = 0;
    const getContext = HTMLCanvasElement.prototype.getContext;
    HTMLCanvasElement.prototype.getContext = function(type, ...args) {
      if (type === 'webgpu') window.gpuContexts++;
      return getContext.call(this, type, ...args);
    };
    window.testPad = index => ({
      connected: true, id: 'Xbox Wireless Controller', index, mapping: 'standard',
      vibrationActuator: { effects: ['dual-rumble'], async playEffect(kind, effect) {
        window.pulses.push({ index, duration: effect.duration }); return 'complete';
      } },
      axes: [0, 0, 0, 0], buttons: Array.from({length: 17}, () => ({pressed: false, value: 0})),
    });
    window.pads = [null, window.testPad(1)];
    Object.defineProperty(navigator, 'getGamepads', {value: () => window.pads});
  });
  await page.goto('http://127.0.0.1:8080/');
  const first = page.frames().find(f => f.parentFrame());
  await first.waitForFunction(() => window.rax?.state().you.seated && localStorage.getItem('rax-owner'));
  assert.equal(await first.locator('#game').evaluate(c => c.width), 640);
  const owner = await first.evaluate(() => localStorage.getItem('rax-owner'));
  assert.equal(first.childFrames().length, 0);
  // A lower-numbered slot joining later must not take the running player's view.
  await first.evaluate(() => { window.pads[0] = window.testPad(0); });
  await first.locator('iframe[data-rax-second-pad="0"]').waitFor();
  const second = first.childFrames()[0];
  await second.waitForFunction(() => window.rax?.state().you.seated && localStorage.getItem('rax:player2:rax-owner'));
  assert.notEqual(owner, await second.evaluate(() => localStorage.getItem('rax:player2:rax-owner')));
  assert.equal(await first.locator('#game').evaluate(c => c.clientWidth), 480);
  assert.equal(await second.locator('#game').evaluate(c => c.clientWidth), 480);
  assert.equal(await first.evaluate(() => window.gpuContexts), 1);
  assert.equal(await second.evaluate(() => window.gpuContexts), 0);
  assert.equal(await first.locator('[data-rax-display]').count(), 1);
  await second.waitForFunction(() => document.body.style.background && document.querySelector('#game').raxStats?.backend);
  assert.equal(await second.evaluate(() => getComputedStyle(document.body).backgroundColor), 'rgba(0, 0, 0, 0)');
  const bar = first.locator('canvas[data-rax-status]');
  await bar.waitFor();
  assert.equal(await bar.evaluate(c => c.clientWidth), 960);
  assert.equal(await second.locator('canvas[data-rax-status]').count(), 0);
  // Both sticks on player two's pad toggle both views and produce one chart.
  await first.evaluate(() => { for (const b of [10, 11]) window.pads[0].buttons[b] = {pressed: true, value: 1}; });
  const regions = () => document.querySelector('#game').raxStats?.hudRegions?.map(r => r.id);
  await second.waitForFunction(() => document.querySelector('#game').raxStats?.hudRegions?.some(r => r.id === 'debug-chart'));
  await first.waitForFunction(() => Array.isArray(document.querySelector('#game')?.raxStats?.hudRegions));
  assert.ok((await first.evaluate(regions)).every(id => id !== 'debug-chart' && id !== 'clock'));
  assert.ok(!(await second.evaluate(regions)).includes('clock'));
  await first.evaluate(() => { for (const b of [10, 11]) window.pads[0].buttons[b] = {pressed: false, value: 0}; });
  for (const [frame, index] of [[first, 1], [second, 0]]) {
    for (const [action, duration] of [['shot', 85], ['zoom', 40], ['jump', 95], ['speed', 145]]) {
      assert.deepEqual(await frame.evaluate(kind => window.rax.rumble(kind), action), { ok: true });
      assert.deepEqual(await first.evaluate(() => window.pulses.at(-1)), { index, duration });
    }
  }
  const match = app.rooms.get(await first.evaluate(() => window.rax.state().room)).match;
  const two = match.seats.findLastIndex(Boolean);
  match.phase = 'playing';
  match.damage(two, 100, 0);
  match.seats[two].player.respawnAt = match.tick + 600;
  await first.waitForFunction(() => window.pulses.some(p => p.index === 0 && p.duration === 650));
  assert.equal(await first.locator('#game').evaluate(c => c.clientWidth), 480);
  assert.ok(await first.evaluate(() => window.pulses.some(p => p.index === 0 && p.duration === 650)));
  match.seats[two].player.respawnAt = match.tick;
  assert.equal(await second.locator('#game').evaluate(c => c.clientWidth), 480);
  const yaw = frame => frame.evaluate(() => window.rax.state().you.yaw);
  const [firstYaw, secondYaw] = await Promise.all([yaw(first), yaw(second)]);
  await first.evaluate(() => { window.pads[0].axes[2] = 0.8; });
  await second.waitForFunction(y => Math.abs(window.rax.state().you.yaw - y) > 5, secondYaw);
  assert.equal(await yaw(first), firstYaw);
  await first.evaluate(() => { window.pads[0].axes[2] = 0; window.pads[1].axes[2] = -0.8; });
  await first.waitForFunction(y => Math.abs(window.rax.state().you.yaw - y) > 5, firstYaw);
  await first.evaluate(() => { window.pads[2] = window.testPad(2); });
  const thirdFrame = first.locator('iframe[data-rax-seat="2"]');
  await thirdFrame.waitFor();
  const third = first.childFrames().find(frame => frame !== second);
  await third.waitForFunction(() => window.rax?.state().you.seated);
  assert.equal(await third.evaluate(() => window.gpuContexts), 0);
  assert.notEqual(await third.evaluate(() => localStorage.getItem('rax:player3:rax-owner')), owner);
  assert.equal(await second.locator('#game').evaluate(c => c.clientHeight), 270);
  assert.equal(await third.locator('#game').evaluate(c => c.clientHeight), 270);
  assert.equal(await third.evaluate(() => window.rax.rumble('jump').ok), true);
  assert.equal(await first.evaluate(() => window.pulses.at(-1).index), 2);
  await first.evaluate(() => { window.pads[2] = null; });
  await thirdFrame.waitFor({state:'detached'});
  await second.waitForFunction(() => document.querySelector('#game').clientHeight === 540);
  await first.evaluate(() => { window.pads[1] = null; });
  await second.waitForFunction(() => document.getElementById('game').clientWidth === 960);
  assert.equal(await second.evaluate(() => window.rax.state().you.seated), true);
  assert.equal(await bar.isVisible(), true);
  await first.evaluate(() => { window.pads[1] = window.testPad(1); });
  await second.waitForFunction(() => document.getElementById('game').clientWidth === 480);
  await first.evaluate(() => { window.pads[0] = null; });
  await first.locator('iframe[data-rax-second-pad]').waitFor({state: 'detached'});
  assert.equal(await first.locator('#game').evaluate(c => c.clientWidth), 960);
  assert.equal(await first.evaluate(() => localStorage.getItem('rax-owner')), owner);
  await page.goto(`http://127.0.0.1:${app.server.address().port}/`);
  await page.evaluate(() => { window.pads[0] = window.testPad(0); });
  await page.waitForFunction(() => window.rax?.state().you.seated);
  assert.equal(page.frames().length, 1);
  // The native FF1 player opens the boot artwork directly, with a fresh profile.
  const tv = await browser.newPage({ viewport: { width: 3840, height: 2160 } });
  await tv.goto(`http://127.0.0.1:${app.server.address().port}/?console=ff1`);
  await tv.waitForFunction(() => window.rax?.state().connected);
  const dimensions = c => [c.width, c.height];
  assert.deepEqual(await tv.locator('#game').evaluate(dimensions), [640, 360]);
  await tv.evaluate(() => localStorage.setItem('ac-density', '5'));
  await tv.reload();
  await tv.waitForFunction(() => window.rax?.state().connected);
  assert.deepEqual(await tv.locator('#game').evaluate(dimensions), [768, 432]);
  await tv.close();
  assert.deepEqual(errors, []);
  console.log('FF1 split, independent controls and identities, unplug, and ordinary single view passed.');
} finally {
  await browser?.close();
  player.close();
  await app.close();
}
