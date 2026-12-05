// node rax/test/equipped-wings-lock-browser.mjs
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { existsSync } from 'node:fs';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { chromium } from 'playwright';
import WebSocket from 'ws';
import { createRaxServer } from '../server.mjs';
import { PROTOCOL, STAGE } from '../world.mjs';

const id = 'house-wings-stage';
const dir = await mkdtemp(join(tmpdir(), 'rax-worn-lock-'));
const app = createRaxServer({ guests: true, stateDir: dir, listHandles: async () => [] });
let browser, peer;
try {
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  const host = '127.0.0.1:' + app.server.address().port;
  browser = await chromium.launch({ channel: existsSync('/Applications/Google Chrome.app') ? 'chrome' : undefined });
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
  const bag = match.items.get(id);
  const caps = async enabled => {
    await page.evaluate(value => { window.testCaps = value; }, enabled);
    await page.keyboard.press('CapsLock');
    await page.waitForFunction(value => raxDebug().keyboardLockEnabled === value, enabled);
  };
  const waitForLock = () => page.waitForFunction(id => raxDebug().lock === id, id);
  async function seeWorn(wearer) {
    await expectSnapshot(wearer);
    await page.waitForFunction(id => raxDebug().lock !== id, id);
    await caps(false);
    await caps(true);
    await page.waitForFunction(id => raxDebug().lock && raxDebug().lock !== id, id);
    assert.equal(bag.wearer, wearer);
  }
  async function expectSnapshot(wearer) {
    await page.waitForFunction(({ id, wearer }) => {
      const item = window.wingSnapshot?.items.find(item => item.id === id);
      return item?.wearer === wearer && raxDebug().tick >= window.wingSnapshot.tick;
    }, { id, wearer });
  }
  async function standNearBag() {
    const body = match.seats[localSeat].player;
    Object.assign(body, { x: bag.x, z: bag.z - 1.5, yaw: 0, pitch: 0, vx: 0, vz: 0 });
    body.life++;
    await page.waitForFunction(z => Math.abs(raxDebug().player.z - z) < .05, body.z);
  }
  await standNearBag();
  await caps(true);
  await waitForLock();

  // A second seat walks over the very bag already selected by this browser.
  peer = new WebSocket('ws://' + host + '/play?protocol=' + PROTOCOL + '&room=' + STAGE);
  let peerSeat;
  peer.on('message', payload => {
    const msg = JSON.parse(payload);
    if (msg.type === 'welcome') peerSeat = msg.seat;
  });
  while (peerSeat === undefined) await once(peer, 'message');
  assert(peerSeat >= 0 && peerSeat !== localSeat);
  const other = match.seats[peerSeat].player;
  Object.assign(other, { x: bag.x, z: bag.z, yaw: 180 });
  await seeWorn(peerSeat);
  peer.send(JSON.stringify({ type: 'input', commands: [{ seq: 1, yaw: 180, pitch: 0, fwd: 0, right: 0, buttons: 0, drop: true }] }));
  await expectSnapshot(-1);
  peer.close();
  await once(peer, 'close');
  await page.waitForFunction(id => window.wingSnapshot.items.find(item => item.id === id)?.y < .1, id);
  await standNearBag();
  await caps(false);
  await caps(true);
  await waitForLock();
  await page.evaluate(() => raxLook({ yaw: 0, pitch: 0 }));

  // Walk into the loose pack using ordinary local input, then drop it with Q.
  await page.keyboard.down('w');
  try { await expectSnapshot(localSeat); } finally { await page.keyboard.up('w'); }
  await seeWorn(localSeat);
  await page.keyboard.press('q');
  await expectSnapshot(-1);
  await waitForLock();
  assert.deepEqual(errors, []);
  console.log('Loose wings lock, equipping clears and prevents lock for either wearer, and dropping restores lock.');
} finally {
  peer?.terminate();
  await browser?.close();
  await app.close();
  await rm(dir, { recursive: true, force: true });
}
