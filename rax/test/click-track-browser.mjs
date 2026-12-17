// node rax/test/click-track-browser.mjs
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { existsSync } from 'node:fs';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { chromium } from 'playwright';
import WebSocket from 'ws';
import { houseSmg } from '../armory.mjs';
import { createRaxServer } from '../server.mjs';
import { PROTOCOL, STAGE } from '../world.mjs';

const dir = await mkdtemp(join(tmpdir(), 'rax-click-track-'));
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
  // A second body stands two metres in front of this one.
  peer = new WebSocket('ws://' + host + '/play?protocol=' + PROTOCOL + '&room=' + STAGE);
  let peerSeat;
  peer.on('message', payload => {
    const msg = JSON.parse(payload);
    if (msg.type === 'welcome') peerSeat = msg.seat;
  });
  peer.on('open', () => peer.send(JSON.stringify({type:'identity'})));
  while (peerSeat === undefined) await once(peer, 'message');
  assert(peerSeat >= 0 && peerSeat !== localSeat);
  const body = match.seats[localSeat].player, other = match.seats[peerSeat].player;
  const rad = body.yaw * Math.PI / 180;
  Object.assign(other, { x: body.x + Math.sin(rad) * 2, z: body.z + Math.cos(rad) * 2, y: body.y, vx: 0, vz: 0 });
  // The mouse is taken by a click, as in play.
  await page.mouse.click(320, 200);
  await page.waitForFunction(() => !!document.pointerLockElement);
  const state = () => page.evaluate(() => ({ lock: raxDebug().lock, click: raxDebug().clickLockMode, caps: raxDebug().keyboardLockEnabled }));
  const middle = async () => { await page.mouse.down({ button: 'middle' }); await page.mouse.up({ button: 'middle' }); await page.waitForTimeout(80); };
  // Empty hands leave the camera alone, even with another player in reach.
  assert.equal(await page.evaluate(() => rax.state().you.holding), null);
  await page.mouse.click(320, 200);
  assert.deepEqual(await state(), { lock: null, click: false, caps: false });
  await middle();
  assert.deepEqual(await state(), { lock: null, click: false, caps: false });
  await caps(true);
  assert.equal((await state()).lock, null);
  await middle();
  assert.equal((await state()).caps, true);
  await caps(false);

  // Middle click and Tab can track the other player once armed.
  // The default bare bowl has no rack.
  match.setObjects([...match.tapeObjects, houseSmg({id:'test-gun',x:8,z:8})]);
  const gun = match.items.get('test-gun');
  gun.holder = localSeat;
  await page.waitForFunction(id=>raxDebug().holding===id,gun.id);
  await middle();
  await page.waitForFunction(id=>raxDebug().lock===id,'seat:'+peerSeat);
  assert.equal((await state()).click,true);
  await page.keyboard.press('Tab');
  await page.waitForFunction(()=>!raxDebug().lock && !raxDebug().clickLockMode);
  gun.holder = -1;

  // Expire the seat so the server doesn't give the drone an idle body to mirror.
  const room = app.rooms.get(STAGE);
  const member = [...room.sessions.values()].find(m => m.seat === localSeat);
  Object.assign(member, { handle: 'pilot', drone: true, seatExpired: true });
  room.assign();
  await page.waitForFunction(() => raxDebug().seat < 0 && !raxDebug().watchOnly);
  await page.mouse.click(320, 200);
  assert.equal((await state()).click,false);
  await middle();
  assert.deepEqual(await state(), {lock:null, click:false, caps:false});
  assert.deepEqual(errors, []);
  console.log('Only an armed player can click to track another player.');
} finally {
  peer?.terminate();
  await browser?.close();
  await app.close();
  await rm(dir, { recursive: true, force: true });
}
