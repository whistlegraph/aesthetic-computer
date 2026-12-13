// node rax/test/player-lock-browser.mjs
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { existsSync } from 'node:fs';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { chromium } from 'playwright';
import WebSocket from 'ws';
import { createRaxServer } from '../server.mjs';
import { bowlMirror, GLASS_STANDS } from '../glass.mjs';
import { PROTOCOL, STAGE } from '../world.mjs';

const dir = await mkdtemp(join(tmpdir(), 'rax-player-lock-'));
const app = createRaxServer({ guests: true, stateDir: dir, listHandles: async () => [] });
let browser, peer;
try {
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  const host = '127.0.0.1:' + app.server.address().port;
  browser = await chromium.launch({ channel: existsSync('/Applications/Google Chrome.app') || existsSync('/usr/bin/google-chrome') ? 'chrome' : undefined });
  const page = await browser.newPage({ viewport: { width: 640, height: 400 } });
  page.setDefaultTimeout(10000);
  await page.addInitScript(() => {
    const NativeSocket = window.WebSocket;
    window.WebSocket = class extends NativeSocket {
      constructor(...args) {
        super(...args);
        this.addEventListener('message', event => {
          const msg = JSON.parse(event.data);
          if (msg.type === 'snapshot') window.wingSnapshot = msg;
        });
      }
    };
    const read = KeyboardEvent.prototype.getModifierState;
    KeyboardEvent.prototype.getModifierState = function (key) {
      return key === 'CapsLock' ? !!window.testCaps : read.call(this, key);
    };
  });
  const errors = [];
  page.on('pageerror', e => errors.push(e.message));
  await page.goto('http://' + host + '/?debug');
  await page.waitForFunction(() => window.raxDebug?.().player);
  const match = app.rooms.get(STAGE).match;
  const localSeat = await page.evaluate(() => raxDebug().seat);
  const caps = async enabled => {
    await page.evaluate(value => { window.testCaps = value; }, enabled);
    await page.keyboard.press('CapsLock');
    await page.waitForFunction(value => raxDebug().keyboardLockEnabled === value, enabled);
  };
  if (!GLASS_STANDS) {
    // Stand by the old pane. Neither the nearby list nor nearest-target lock should find it.
    const p = match.seats[localSeat].player;
    Object.assign(p, { x:bowlMirror.x, z:bowlMirror.z-.6, yaw:0, vx:0, vz:0 });
    p.life++;
    await page.waitForFunction(z => Math.abs(raxDebug().player.z-z) < .12, p.z);
    assert.equal(await page.evaluate(id => rax.state().nearby.some(o => o.id === id), bowlMirror.id), false);
    await caps(true);
    await page.evaluate(() => new Promise(resolve => requestAnimationFrame(() => requestAnimationFrame(resolve))));
    assert.notEqual(await page.evaluate(() => raxDebug().lock), bowlMirror.id);
    await caps(false);
  }
  // A second body stands two metres in front of this one.
  peer = new WebSocket('ws://' + host + '/play?protocol=' + PROTOCOL + '&room=' + STAGE);
  let peerSeat;
  peer.on('message', payload => {
    const msg = JSON.parse(payload);
    if (msg.type === 'welcome') peerSeat = msg.seat;
  });
  while (peerSeat === undefined) await once(peer, 'message');
  assert(peerSeat >= 0 && peerSeat !== localSeat);
  const body = match.seats[localSeat].player, other = match.seats[peerSeat].player;
  const rad = body.yaw * Math.PI / 180;
  Object.assign(other, { x: body.x + Math.sin(rad) * 2, z: body.z + Math.cos(rad) * 2, y: body.y, vx: 0, vz: 0 });
  const id = 'seat:' + peerSeat;
  await caps(true);
  // The nearest-thing lock may start on a nearer object; ] steps round to the body.
  for (let i = 0; i < 40 && await page.evaluate(() => raxDebug().lock) !== id; i++) {
    await page.keyboard.press(']');
    await page.waitForTimeout(60);
  }
  assert.equal(await page.evaluate(() => raxDebug().lock), id);
  assert.notEqual(await page.evaluate(() => raxDebug().lock), 'seat:' + localSeat);
  peer.close();
  await once(peer, 'close');
  await page.waitForFunction(id => raxDebug().lock !== id, id);
  assert.deepEqual(errors, []);
  console.log('A body locks on to another body in the room, never to itself, and lets go when that body leaves.');
} finally {
  peer?.terminate();
  await browser?.close();
  await app.close();
  await rm(dir, { recursive: true, force: true });
}
