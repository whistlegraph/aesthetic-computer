// Exercise real input handling, local sound and the room's copy of the jump.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { setTimeout as delay } from 'node:timers/promises';
import { chromium } from 'playwright';
import { phoneInput } from './phone-input.mjs';
import { createRaxServer } from '../server.mjs';
import { playButtons, touchButtons } from '../touch.mjs';

const stateDir = await mkdtemp(join(tmpdir(), 'rax-double-jump-'));
const app = createRaxServer({ stateDir, guests: true, debugClock: 'film', listHandles: async () => [] });
let browser;
try {
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  browser = await chromium.launch({ args: ['--enable-unsafe-swiftshader'] });
  const viewport = { width: 480, height: 300 };
  const page = await browser.newPage({ viewport, ...phoneInput });
  page.setDefaultTimeout(30000);
  const errors = [];
  page.on('pageerror', e => errors.push(e.message));
  await page.addInitScript(() => {
    localStorage.setItem('ac:fps-hud', '1');
    localStorage.setItem('rax:debug-until', String(Date.now() + 180000));
    const pad = window.pad = { id: 'Xbox Wireless Controller', mapping: 'standard', connected: true,
      index: 0, axes: [0,0,0,0], buttons: Array.from({ length: 17 }, () => ({ pressed: false, value: 0 })) };
    Object.defineProperty(navigator, 'getGamepads', { value: () => [pad] });
  });
  const room = 'double-jump';
  await page.goto('http://127.0.0.1:' + app.server.address().port + '/?debug&grain=0&room=' + room);
  await page.waitForFunction(() => window.raxDebug?.().player && raxDebug().seat >= 0);
  const match = app.rooms.get(room).match;
  const index = await page.evaluate(() => raxDebug().seat);
  const seat = match.seats[index];
  const until = async (condition, label) => {
    const start = match.tick;
    for (let i = 0; i < 1250; i++) {
      if (condition(seat.player)) return;
      await delay(20);
    }
    const { y, vy, onGround, airJump, skyEntry, alive } = seat.player;
    assert.fail(label + ' ' + JSON.stringify({ y, vy, onGround, airJump, skyEntry, alive, start,
      tick: match.tick, phase: match.phase, sameSeat: match.seats[index] === seat, moves: seat.moves, errors }));
  };
  await page.keyboard.press('Shift+Backslash');
  await page.waitForFunction(() => raxDebug().simulationRate === .5);
  await page.evaluate(() => {
    window.cues = [];
    for (const name of ['jump', 'doubleJump']) {
      const play = raxSfx[name].bind(raxSfx);
      raxSfx[name] = (...args) => { cues.push(name); play(...args); };
    }
  });
  const check = async label => {
    await until(p => p.airJump === false && p.vy > 0, label + ' second jump');
    await until(p => p.onGround, label + ' landing');
    assert.deepEqual(await page.evaluate(() => cues.splice(0)), ['jump', 'doubleJump'], label);
    console.log(label, 'passed');
  };
  await until(p => p.onGround, 'spawn');
  await page.evaluate(() => {
    for (const type of ['keydown', 'keyup', 'keydown', 'keyup'])
      document.dispatchEvent(new KeyboardEvent(type, { key: ' ', code: 'Space', bubbles: true }));
  });
  await check('two Space taps in one frame');
  const button = down => page.evaluate(pressed => {
    pad.buttons[0] = { pressed, value: Number(pressed) };
  }, down);
  await button(true);
  await until(p => p.airJump && p.vy > 0, 'A on the ground');
  await button(false);
  await until(p => p.airJump && p.vy < 0, 'falling');
  await button(true);
  await check('Xbox A while falling, held through landing');
  await button(false);
  const jump = touchButtons('play', viewport.width, viewport.height, { context: playButtons({ body: true }) })[0];
  const tap = () => page.touchscreen.tap(jump.x + jump.w/2, jump.y + jump.h/2);
  await tap();
  await until(p => p.airJump && p.vy > 0, 'touch takeoff');
  await tap();
  await check('touch while rising');
  assert.deepEqual(errors, []);
} finally {
  await browser?.close();
  await app.close();
  await rm(stateDir, { recursive: true, force: true });
}
