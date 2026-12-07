// Exercise the shared RB release through a real focused drone client.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { existsSync } from 'node:fs';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { chromium } from 'playwright';
import WebSocket from 'ws';
import { createRaxServer } from '../server.mjs';
import { BalloonDispenser } from '../balloons.mjs';
import { PROTOCOL, STAGE } from '../world.mjs';

const dir = await mkdtemp(join(tmpdir(), 'rax-drone-pad-'));
const app = createRaxServer({ stateDir: dir, guests: false, listHandles: async () => [] });
let browser, visitor, beacon;
try {
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  browser = await chromium.launch(existsSync('/Applications/Google Chrome.app') ? { channel: 'chrome' } : {});
  const page = await browser.newPage({ viewport: { width: 640, height: 360 } });
  page.on('pageerror', err => console.error(err));
  await page.addInitScript(() => {
    const pad = { id: 'Xbox Wireless Controller', connected: true, index: 0, mapping: 'standard',
      buttons: Array.from({ length: 17 }, () => ({ value: 0, pressed: false })), axes: [0, 0, 0, 0] };
    Object.defineProperty(navigator, 'getGamepads', { value: () => [pad] });
    window.pressPad = (index, pressed) => { pad.buttons[index] = { value: Number(pressed), pressed }; };
  });
  await page.goto(`http://127.0.0.1:${app.server.address().port}/?room=${STAGE}&debug`);
  await page.waitForFunction(() => window.rax?.state().connected && window.raxDebug?.().seat === -1 && window.raxDebug().tick > 5);
  const match = app.rooms.get(STAGE).match;
  const set = (index, pressed) => page.evaluate(async ([button, down]) => {
    window.pressPad(button, down);
    await new Promise(done => requestAnimationFrame(() => requestAnimationFrame(done)));
  }, [index, pressed]);
  await page.evaluate(() => raxLook({ x: 7, y: 20, z: -70, yaw: 180, pitch: 0 }));
  await page.waitForFunction(() => !raxDebug().lock && raxDebug().eye.z < -60);
  await set(5, true);
  assert.equal(await page.evaluate(() => localStorage.getItem('rax:pad-lock')), null);
  await set(5, false);
  await page.waitForFunction(() => localStorage.getItem('rax:pad-lock') === 'on' && window.raxDebug().lock);
  assert(await page.evaluate(() => !raxDebug().nearing && !raxDebug().dock && raxDebug().eye.z < -55), 'tracking a distant target leaves the drone in place');
  const locked = await page.evaluate(() => window.raxDebug().lock);
  await set(2, true);
  await set(2, false);
  assert.equal(await page.evaluate(() => window.raxDebug().lock), locked);
  await set(5, true);
  await set(5, false);
  await page.waitForFunction(() => localStorage.getItem('rax:pad-lock') === 'off' && !window.raxDebug().lock);
  // Another spectator hovers beside the first. A deliberate hold can select
  // its drone even with auto-lock off, and the release keeps that manual lock.
  visitor = new WebSocket(`ws://127.0.0.1:${app.server.address().port}/play?room=${STAGE}&protocol=${PROTOCOL}&watch=1`);
  await once(visitor, 'open');
  const eye = await page.evaluate(() => window.raxDebug().eye);
  const position = JSON.stringify({type: 'look', ...eye, y: eye.y + 1.4, yaw: 0});
  beacon = setInterval(() => visitor.send(position), 120);
  await set(5, true);
  await page.waitForFunction(() => window.raxDebug().lock?.startsWith('eye:'));
  await set(5, false);
  assert.equal(await page.evaluate(() => localStorage.getItem('rax:pad-lock')), 'off');
  assert.match(await page.evaluate(() => window.raxDebug().lock), /^eye:/);
  await set(5, true);
  await set(5, false);
  await page.waitForFunction(() => localStorage.getItem('rax:pad-lock') === 'on' && raxDebug().lock?.startsWith('eye:'));
  clearInterval(beacon);
  visitor.terminate();
  await page.waitForFunction(() => raxDebug().lock && !raxDebug().lock.startsWith('eye:'));
  await set(5, true);
  await set(5, false);
  await page.waitForFunction(() => !window.raxDebug().lock);

  // A live player takes priority over the board directly underneath the drone.
  const board = match.snapshot().bikes.find(row => row[5] < 0);
  const [boardId, bx, by, bz] = board;
  await page.evaluate(p => raxLook(p), { x: bx, y: by + 2, z: bz, yaw: 0, pitch: 0 });
  await set(5, true);
  await set(5, false);
  await page.waitForFunction(id => raxDebug().lock === id, boardId);
  const other = match.join();
  Object.assign(match.seats[other].player, { x: bx + 5, y: by + 2, z: bz });
  await page.waitForFunction(i => raxDebug().lock === 'seat:' + i, other);
  match.leave(other);
  await page.waitForFunction(id => raxDebug().lock === id, boardId);
  await set(5, true);
  await set(5, false);

  // Give the pilot a clear approach. From this point the physical RT samples
  // drive the ordinary flight simulation, look packets and server collision.
  match.balloons ??= new BalloonDispenser();
  await page.waitForFunction(tick => window.raxDebug().tick > tick + 180, match.tick);
  const target = match.balloons.balls.find(b => b.tethered) || match.balloons.balls[0];
  const pose = { x: target.x, y: target.y + target.vy * 0.65, z: target.z - 6, yaw: 0, pitch: 0 };
  await page.evaluate(p => window.raxLook(p), pose);
  await set(7, true);
  const deadline = Date.now() + 4000;
  while (!match.events.some(e => e.type === 'balloonpop' && e.balloon === target.id) && Date.now() < deadline)
    await new Promise(resolve => setTimeout(resolve, 20));
  await set(7, false);
  assert(match.events.some(e => e.type === 'balloonpop' && e.balloon === target.id),
    'the flying browser drone pops its target with RT');
  console.log('Drone RB acquired and released a stage target, held another drone, and RT popped the balloon on contact.');
} finally {
  clearInterval(beacon);
  visitor?.terminate();
  await browser?.close();
  await app.close();
  await rm(dir, { recursive: true, force: true });
}
