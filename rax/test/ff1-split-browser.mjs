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
  await checkRaster(first, { css: [960, 540], grid: [480, 270] });
  const owner = await first.evaluate(() => localStorage.getItem('rax-owner'));
  // Embedded games may already have their own frame before a second pad joins.
  assert.equal(await first.locator('iframe[data-rax-seat]').count(), 0);
  // A lower-numbered slot joining later must not take the running player's view.
  await first.evaluate(() => { window.pads[0] = window.testPad(0); });
  const secondPane = first.locator('iframe[data-rax-second-pad="0"]');
  await secondPane.waitFor();
  const second = await (await secondPane.elementHandle()).contentFrame();
  await second.waitForFunction(() => window.rax?.state().you.seated && localStorage.getItem('rax:player2:rax-owner'));
  assert.notEqual(owner, await second.evaluate(() => localStorage.getItem('rax:player2:rax-owner')));
  assert.equal(await first.locator('#game').evaluate(c => c.clientWidth), 480);
  assert.equal(await second.locator('#game').evaluate(c => c.clientWidth), 480);
  assert.equal(await first.evaluate(() => window.gpuContexts), 1);
  assert.equal(await second.evaluate(() => window.gpuContexts), 0);
  assert.equal(await first.locator('[data-rax-display]').count(), 1);
  await second.waitForFunction(() => document.body.style.background && document.querySelector('#game').raxStats?.backend);
  assert.equal(await second.evaluate(() => getComputedStyle(document.body).backgroundColor), 'rgba(0, 0, 0, 0)');
  assert.equal(await first.locator('canvas[data-rax-status]').count(), 0);
  assert.equal(await second.locator('#rax-tv-status-description').count(), 0);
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
  // The second player can steer on the first drop. Miss the entrance.
  const fallen=match.seats[two];
  assert.equal(fallen.player.midlife.kind,'air');
  const life=fallen.player.life;
  await first.evaluate(() => { window.pads[0].axes[0] = -.85; });
  for(let n=0;n<100 && !(fallen.player.midlife?.x<-.5);n++) await page.waitForTimeout(30);
  assert.ok(fallen.player.midlife.x<-.5);
  assert.equal(fallen.player.midlife.phase,'fall');
  await first.evaluate(() => { window.pads[0].axes[0] = 0; });
  assert.equal(await second.evaluate(() => document.querySelector('#game').raxStats.deathWristRise),0);
  match.seats[two].player.respawnAt = match.tick;
  assert.equal(await second.locator('#game').evaluate(c => c.clientWidth), 480);
  // Free look resumes without dismissing a wrist replay or pressing B.
  await second.waitForFunction(() => window.rax.state().you.health > 0);
  assert.equal(fallen.player.life,life+1);
  assert.equal(await second.evaluate(() => document.querySelector('#game').raxStats.deathWristRise),0);
  assert.equal(await second.locator('#gib-offer').isVisible(),false);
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
  const third = await (await thirdFrame.elementHandle()).contentFrame();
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
  await second.waitForFunction(() => {
    const game = document.getElementById('game');
    return game?.clientWidth === 960 && window.rax?.state().you.seated &&
      game.raxStats?.hudRegions?.some(r => r.id === 'ff1-status');
  });
  await first.evaluate(() => { window.pads[1] = window.testPad(1); });
  await second.waitForFunction(() => document.getElementById('game').clientWidth === 480);
  await first.evaluate(() => { window.pads[0] = null; });
  await first.locator('iframe[data-rax-second-pad]').waitFor({state: 'detached'});
  assert.equal(await first.locator('#game').evaluate(c => c.clientWidth), 960);
  assert.equal(await first.evaluate(() => localStorage.getItem('rax-owner')), owner);
  await page.goto(`http://127.0.0.1:${app.server.address().port}/`);
  await page.evaluate(() => { window.pads[0] = window.testPad(0); });
  await page.waitForFunction(() => window.rax?.state().you.seated);
  assert.equal(await page.locator('iframe[data-rax-seat]').count(), 0);
  // The native FF1 player opens the boot artwork directly, with a fresh profile.
  const tv = await browser.newPage({ viewport: { width: 3840, height: 2160 } });
  tv.on('pageerror', error => errors.push(error.message));
  await tv.goto(`http://127.0.0.1:${app.server.address().port}/?console=ff1`);
  await tv.waitForFunction(() => window.rax?.state().connected).catch(error => { throw new Error([error.message, ...errors].join(' | ')); });
  await checkRaster(tv, { css: [3840, 2160], grid: [640, 360] });
  await tv.evaluate(() => localStorage.setItem('ac-density', '5'));
  await tv.reload();
  await tv.waitForFunction(() => window.rax?.state().connected).catch(error => { throw new Error([error.message, ...errors].join(' | ')); });
  await checkRaster(tv, { css: [3840, 2160], grid: [768, 432] });
  // Give the renderer back before testing the first context. Disposing
  // a second incognito context here can terminate the browser on macOS.
  await tv.goto('about:blank');
  await page.bringToFront();
  await nativePads(page, app.server.address().port);
  await idleSeats(page);
  assert.deepEqual(errors, []);
  console.log('FF1 split controls, profiles, unplug, idle countdown and rejoin passed.');
} finally {
  await browser?.close();
  player.close();
  await app.close();
}

// The CSS viewport, logical HUD grid and renderer backing store are different measurements.
async function checkRaster(frame, {css, grid}) {
  await frame.waitForFunction(() => document.querySelector('#game')?.raxStats?.grid?.width > 1);
  const measured = await frame.locator('#game').evaluate(c => ({
    css: [c.clientWidth, c.clientHeight],
    grid: [c.raxStats.grid.width, c.raxStats.grid.height],
    backing: [c.width, c.height],
    dpr: devicePixelRatio,
    backend: c.raxStats.backend,
  }));
  assert.equal(measured.dpr, 1);
  assert.deepEqual(measured.css, css);
  const expected = measured.backend === 'canvas2d' ? [480, 270] : grid;
  assert.deepEqual(measured.grid, expected);
  assert.deepEqual(measured.backing, measured.grid, 'FF1 presents one backing pixel per logical grid pixel');
}

async function nativePads(page, port) {
  await page.setViewportSize({ width: 960, height: 540 });
  await page.goto('http://127.0.0.1:' + port + '/?console=ff1');
  async function verify(slots, boxes) {
    await page.waitForFunction(({slots, boxes}) => {
      const status = document.querySelector('#rax-tv-status-description')?.textContent || '';
      if (window.raxLocalSlots?.join() !== slots.join()) return false;
      if (!slots.every(seat => status.includes('P' + (seat + 1) + ' Xbox'))) return false;
      if (status.includes('add a pad to splitscreen') !== (slots.length < 3)) return false;
      const panes = [document.querySelector('#game'), ...document.querySelectorAll('iframe[data-rax-seat]')];
      return panes.length === boxes.length && boxes.every(([width, height], i) =>
        panes[i].clientWidth === width && panes[i].clientHeight === height);
    }, {slots, boxes}, {timeout: 6000});
  }
  await verify([0], [[960, 540]]);
  await page.evaluate(() => { window.pads[0] = window.testPad(0); });
  await verify([0, 1], [[480, 540], [480, 540]]);
  await page.evaluate(() => { window.pads[2] = window.testPad(2); });
  await verify([0, 1, 2], [[480, 540], [480, 270], [480, 270]]);
  await page.evaluate(() => { window.pads[2] = null; });
  await verify([0, 1], [[480, 540], [480, 540]]);
  await page.evaluate(() => { window.pads[0] = null; });
  await verify([0], [[960, 540]]);
  await page.evaluate(() => { window.pads[1] = null; });
  await verify([], [[960, 540]]);
}

async function idleSeats(page) {
  const home = createRaxServer({ guests: false });
  await home.ready;
  try {
    home.server.listen(0, '127.0.0.1');
    await once(home.server, 'listening');
    const url = new URL('http://127.0.0.1:' + home.server.address().port + '/?console=ff1');
    const profiles = [];
    for (const handle of ['idle_one', 'idle_two']) {
      const { owner, token } = await home.store.identity();
      const grant = await home.store.rememberTV(owner, { sub: 'test-' + handle, handle });
      profiles.push({ token, grant });
    }
    await page.addInitScript(({ origin, profiles }) => {
      if (location.origin !== origin) return;
      // TV grants are accepted only on Rax's secure first-party socket. Present that URL
      // to the client while the synthetic grants and every packet stay on loopback.
      const nativeURL = Object.getOwnPropertyDescriptor(WebSocket.prototype, 'url').get;
      Object.defineProperty(WebSocket.prototype, 'url', { get() {
        const url = new URL(nativeURL.call(this));
        return url.host === location.host ? 'wss://rax.ac' + url.pathname + url.search : url.href;
      } });
      if (localStorage.getItem('rax-owner')) return;
      for (const [i, { token, grant }] of profiles.entries()) {
        const prefix = i ? 'rax:player2:' : '';
        localStorage.setItem(prefix + 'rax-owner', token);
        localStorage.setItem(prefix + 'rax:tv-grant', grant);
      }
    }, { origin: url.origin, profiles });
    // 🪑 The room's own rule lets a seat go (net.mjs SEAT_IDLE_MS): the test sets back the room's
    // record of the seat's last input and, by ?debug, the page's own copy of it, as if the time had gone.
    const quiet = async (frame, handle, ms) => {
      for (const room of home.rooms.values()) for (const r of room.sessions.values())
        if (r.handle === handle && r.seat >= 0) r.lastSeatInputAt = Date.now() - ms;
      await frame.evaluate(ms => window.raxSeatQuiet(ms), ms);
    };
    await page.goto(url.href + '&debug');
    await page.waitForFunction(() => window.rax?.state().you.handle === 'idle_one' && window.rax.state().you.seated);
    await page.evaluate(() => { window.pads[0] = window.testPad(0); });
    const pane = page.locator('iframe[data-rax-second-pad="0"]');
    await pane.waitFor();
    const second = await (await pane.elementHandle()).contentFrame();
    await second.waitForFunction(() => window.rax?.state().you.handle === 'idle_two' && window.rax.state().you.seated);
    const warning = second.getByRole('status').filter({hasText: 'Move your stick to stay'});
    // A still pad is not warned at thirty seconds, as the FF1's own rule had it: only in the room's last ten.
    await quiet(second, 'idle_two', 60000);
    await page.waitForFunction(() => window.raxSeatActive?.[1] && window.raxIdleSeconds[1] === 0);
    assert.equal(await warning.count(), 0);
    await quiet(second, 'idle_two', 170500);
    await warning.filter({hasText: /Move your stick to stay · (10|9|8)s/}).waitFor();
    // The stick is the room's sign of a hand: the countdown goes, and the room has its time afresh.
    await page.evaluate(() => { window.pads[0].axes[0] = 0.7; });
    await warning.waitFor({ state: 'hidden' });
    await page.evaluate(() => { window.pads[0].axes[0] = 0; });
    const fresh = () => [...home.rooms.values()].flatMap(room => [...room.sessions.values()]).find(r => r.handle === 'idle_two' && r.seat >= 0);
    assert.ok(Date.now() - fresh().lastSeatInputAt < 5000);
    // The room lets the seat go, and its half closes then.
    await quiet(second, 'idle_two', 181000);
    await pane.waitFor({ state: 'detached' });
    assert.equal(await page.locator('#game').evaluate(c => c.clientWidth), await page.evaluate(() => innerWidth));
    await page.waitForFunction(() => window.raxIdleSeconds[0] === 0 && window.rax.state().you.seated);
    assert.deepEqual(await page.evaluate(() => window.raxLocalSlots), [0]);
    await page.evaluate(() => { window.pads[0].buttons[0] = { pressed: true, value: 1 }; });
    await pane.waitFor();
    const rejoined = await (await pane.elementHandle()).contentFrame();
    await rejoined.waitForFunction(() => window.rax?.state().you.handle === 'idle_two' && window.rax.state().you.seated);
    assert.deepEqual(await page.evaluate(() => window.raxLocalSlots), [0, 1]);
    assert.equal(await page.evaluate(() => localStorage.getItem('rax:player2:rax-owner')), profiles[1].token);
    // The primary client keeps the display alive when its own player leaves.
    await quiet(page, 'idle_one', 181000);
    await page.waitForFunction(() => !window.rax.state().you.seated && window.raxLocalSlots.join() === '1');
    assert.equal(await rejoined.locator('#game').evaluate(c => c.clientWidth), await page.evaluate(() => innerWidth));
    await page.evaluate(() => { window.pads[1].buttons[0] = { pressed: true, value: 1 }; });
    await page.waitForFunction(() => window.rax.state().you.handle === 'idle_one' && window.rax.state().you.seated);
    assert.deepEqual(await page.evaluate(() => window.raxLocalSlots), [0, 1]);
  } finally { await home.close(); }
}
