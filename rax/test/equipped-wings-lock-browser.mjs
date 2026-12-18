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
import { BARE_STAGE, CFG, PROTOCOL, STAGE } from '../world.mjs';

const dir = await mkdtemp(join(tmpdir(), 'rax-worn-lock-'));
const app = createRaxServer({ guests: true, stateDir: dir, listHandles: async () => [] });
let browser, peer;
try {
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  const host = '127.0.0.1:' + app.server.address().port;
  const channel = process.env.RAX_CHROME_CHANNEL || (existsSync('/Applications/Google Chrome.app') ? 'chrome' : undefined);
  const args=channel && process.platform==='linux' ? ['--enable-gpu','--use-angle=gl'] : [];
  browser = await chromium.launch({channel,args});
  const page = await browser.newPage({ viewport: { width: 640, height: 400 } });
  page.setDefaultTimeout(10000);
  await page.addInitScript(bare => {
    if (!bare) globalThis.process={env:{RAX_FULL_STAGE:'1'}};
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
  }, BARE_STAGE);
  const errors = [];
  page.on('pageerror', e => errors.push(e.message));
  await page.goto('http://' + host + '/?debug&gl=1');
  await page.waitForFunction(() => window.raxDebug?.().player && raxDebug().seat>=0);
  const match = app.rooms.get(STAGE).match;
  const localSeat = await page.evaluate(() => raxDebug().seat);
  // The public bowl gets loose wings from a completed climb. The full
  // rooftop still has the original house bag. Test both on dry ground.
  match.now = () => Date.UTC(2026,11,13)+60000;
  const id = BARE_STAGE ? 'obby-wings-'+match.tick : 'house-wings-stage';
  if (BARE_STAGE) match.setLoot([id]);
  const bag = match.items.get(id);
  if (BARE_STAGE) Object.assign(bag,{x:4,y:0,z:-4});
  const grounded = {y:CFG.eyeHeight, vx:0, vy:0, vz:0, skyEntry:false, onGround:true};
  const caps = async enabled => {
    await page.evaluate(value => { window.testCaps = value; }, enabled);
    await page.keyboard.press('CapsLock');
    await page.waitForFunction(value => raxDebug().keyboardLockEnabled === value, enabled);
  };
  const checkBag = async () => {
    await page.evaluate(()=>new Promise(done=>requestAnimationFrame(()=>requestAnimationFrame(done))));
    assert.notEqual(await page.evaluate(()=>raxDebug().lock),id);
  };
  async function seeWorn(wearer) {
    await expectSnapshot(wearer);
    await page.waitForFunction(id => raxDebug().lock !== id, id);
    await caps(false);
    await caps(true);
    await checkBag();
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
    Object.assign(body, { ...grounded, x: bag.x, z: bag.z - 1.5, yaw: 0, pitch: 0 });
    body.life++;
    await page.waitForFunction(z => Math.abs(raxDebug().player.z - z) < .05, body.z);
  }
  await standNearBag();
  await caps(true);
  await checkBag();

  // A second seat walks over the loose bag.
  peer = new WebSocket('ws://' + host + '/play?protocol=' + PROTOCOL + '&room=' + STAGE);
  let peerSeat;
  peer.on('message', payload => {
    const msg = JSON.parse(payload);
    if (msg.type === 'welcome') peerSeat = msg.seat;
  });
  while (peerSeat === undefined) await once(peer, 'message');
  assert(peerSeat >= 0 && peerSeat !== localSeat,JSON.stringify({peerSeat,localSeat,room:await page.evaluate(()=>raxDebug().room)}));
  const other = match.seats[peerSeat].player;
  Object.assign(other, { ...grounded, x: bag.x, z: bag.z, yaw: 180 });
  if (BARE_STAGE) {
    await expectSnapshot(-1);
    peer.send(JSON.stringify({type:'wings-take',in:STAGE}));
  }
  await seeWorn(peerSeat);
  peer.send(JSON.stringify({ type: 'input', commands: [{ seq: 1, yaw: 180, pitch: 0, fwd: 0, right: 0, buttons: 0, drop: true }] }));
  await expectSnapshot(-1);
  peer.close();
  await once(peer, 'close');
  await page.waitForFunction(id => window.wingSnapshot.items.find(item => item.id === id)?.y < .1, id);
  await standNearBag();
  await caps(false);
  await caps(true);
  await checkBag();
  await page.evaluate(() => raxLook({ yaw: 0, pitch: 0 }));

  // The quest drop needs a deliberate pickup. The rooftop rack still
  // lets players walk into its pack.
  if (BARE_STAGE) {
    await expectSnapshot(-1);
    await page.keyboard.press('f');
  } else {
    await page.keyboard.down('w');
    try { await expectSnapshot(localSeat); } finally { await page.keyboard.up('w'); }
  }
  await seeWorn(localSeat);
  await page.keyboard.press('x');
  await expectSnapshot(-1);
  await checkBag();
  assert.deepEqual(errors, []);
  console.log('Wings stay outside combat targeting when loose, worn or dropped.');
} finally {
  peer?.terminate();
  await browser?.close();
  await app.close();
  await rm(dir, { recursive: true, force: true });
}
