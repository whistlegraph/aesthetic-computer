// node rax/test/drone-warp-browser.mjs
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { existsSync } from 'node:fs';
import { chromium } from 'playwright';
import WebSocket from 'ws';
import { createRaxServer } from '../server.mjs';
import { PROTOCOL } from '../world.mjs';

const app = createRaxServer({ guests: true, oneRoom: true, listHandles: async () => [] });
await app.ready;
app.server.listen(0, '127.0.0.1');
await once(app.server, 'listening');
const host = '127.0.0.1:' + app.server.address().port;
const browser = await chromium.launch({ ...(existsSync('/Applications/Google Chrome.app') ? { channel: 'chrome' } : {}), args: ['--enable-unsafe-webgpu'] });
const peer = new WebSocket('ws://' + host + '/play?room=origin&watch=1&protocol=' + PROTOCOL);
const target = { type: 'look', x: 0, y: 12, z: 1, yaw: 90, pitch: 15 };
let heartbeat;
try {
  await once(peer, 'open');
  const room = app.rooms.get('origin');
  const pilot = [...room.sessions.values()][0];
  Object.assign(pilot, {handle:'peer', drone:true, seatExpired:true});
  const publish = () => { if (peer.readyState === WebSocket.OPEN) peer.send(JSON.stringify(target)); };
  heartbeat = setInterval(publish, 75);
  const page = await browser.newPage({ viewport: { width: 640, height: 400 } });
  const errors = [];
  page.on('pageerror', e => errors.push(e.message));
  await page.addInitScript(() => {
    const buttons = Array.from({ length: 17 }, () => ({ pressed: false, value: 0 }));
    const pad = { id: 'test-controller', mapping: 'standard', index: 0, connected: true, axes: [0, 0, 0, 0], buttons };
    Object.defineProperty(navigator, 'getGamepads', { value: () => [pad] });
    window.setButton = (i, down) => Object.assign(buttons[i], { pressed: down, value: Number(down) });
  });
  // Isolate the warp landing from live wind drift.
  await page.route('**/weather', route => route.fulfill({status:204}));
  await page.goto('http://' + host + '/?debug=1');
  await page.waitForFunction(() => window.rax?.state().connected && window.raxDebug().seat >= 0);
  const member = [...room.sessions.values()].find(m => m !== pilot);
  Object.assign(member, {handle:'pilot', drone:true, seatExpired:true});
  room.assign();
  await page.waitForFunction(() => raxDebug().seat < 0 && !raxDebug().watchOnly);
  const aim = async () => {
    await page.waitForFunction(({ x, y }) => {
      window.raxLook({ x, y, z: -8, yaw: 0, pitch: 0 });
      return window.raxDebug().focus?.startsWith('eye:');
    }, target, { timeout: 10000 });
  };
  await aim();
  await page.evaluate(() => window.setButton(5, true));
  await page.waitForTimeout(250);
  assert.equal(await page.evaluate(()=>raxDebug().lock),null);
  await page.evaluate(() => window.setButton(5, false));
  await aim();
  await page.evaluate(() => window.setButton(1, true));
  target.z += 2;
  publish();
  await page.waitForFunction(() => window.raxDebug().warpPeer?.startsWith('eye:'));
  await page.evaluate(() => window.setButton(1, false));
  await page.waitForFunction(({ x, y, z, yaw, pitch }) => {
    const d = window.raxDebug();
    return d.eye && Math.hypot(d.eye.x - (x - 1.6), d.eye.y - y, d.eye.z - z) < .28 &&
      Math.abs(d.yaw - yaw) < 1 && Math.abs(d.pitch - pitch) < 1;
  }, target, { timeout: 4500 });
  const sessions = [...app.rooms.get('origin').sessions.values()];
  assert.ok(sessions.every(m => m.seat < 0));
  assert.ok(sessions.some(m => m.look?.x === target.x && m.look?.z === target.z));
  await page.waitForTimeout(750);
  await aim();
  await page.waitForFunction(() => window.raxDebug().warpHint === 1);
  await page.exposeFunction("leaveDuringWarp", () => peer.close());
  await page.evaluate(({x,y}) => window.raxLook({x,y,z:-8,yaw:18,pitch:0}), target);
  // Press B on the first frame of the short retained hint. A round trip
  // through Playwright can miss that window on a software renderer.
  await page.waitForFunction(() => {
    if (raxDebug().focus || !raxDebug().warpHint) return false;
    for (const type of ['keydown', 'keyup'])
      document.dispatchEvent(new KeyboardEvent(type,{key:'b',code:'KeyB',bubbles:true}));
    window.departingPeer = raxDebug().warpPeer;
    void window.leaveDuringWarp();
    return true;
  });
  assert.match(await page.evaluate(() => window.departingPeer), /^eye:/);
  await page.waitForFunction(() => window.rax.state().said.some(m => m.text === 'Drone is no longer in reach.'), null, { timeout: 4000 });
  const eye = await page.evaluate(() => window.raxDebug().eye);
  assert.ok(Math.hypot(eye.x - target.x, eye.y - target.y, eye.z + 8) < .4);
  assert.deepEqual(errors, []);
  await page.waitForFunction(() => !window.raxDebug().focus?.startsWith('eye:'));
  await page.keyboard.press('b');
  await page.waitForFunction(() => Math.abs(window.raxDebug().eye?.y - 2.1) < .1);
  console.log('B warps the requesting drone to the moving peer’s heading; losing the peer cancels in place.');
} finally {
  clearInterval(heartbeat);
  peer.terminate();
  await browser.close();
  await app.close();
}
