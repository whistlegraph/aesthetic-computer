import assert from 'node:assert/strict';
import { once } from 'node:events';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';
import { PROTOCOL, STAGE } from '../world.mjs';
import WebSocket from 'ws';
import { readFace } from '../wrist-share.mjs';

const stateDir = await mkdtemp(join(tmpdir(), 'rax-shared-wrist-'));
process.env.RAX_BOWL_WRIST='attached';
const app = createRaxServer({ stateDir, guests: true, listHandles: async () => [] });
let browser;
try {
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  browser = await chromium.launch({
    channel: 'chrome',
    headless: true,
    args: [
      '--disable-background-timer-throttling',
      '--disable-renderer-backgrounding',
      '--disable-backgrounding-occluded-windows',
    ],
  });
  const errors = [];
  const enter = async () => {
    const page = await browser.newPage({ viewport: { width: 640, height: 360 } });
    page.setDefaultTimeout(45000);
    page.on('pageerror', (e) => {
      errors.push(e.message);
      console.error(e.message);
    });
    await page.addInitScript(() => localStorage.setItem('rax-stats', '1'));
    await page.goto('http://127.0.0.1:' + app.server.address().port + '/?debug&smooth=0');
    await page
      .waitForFunction(() => window.raxDebug?.().alive)
      .catch(async (e) => {
        console.error(
          await page.evaluate(() => ({
            body: document.body.innerText.slice(0, 300),
            hud: document.querySelector('#game')?.dataset.engine,
            state: window.raxDebug?.()?.seat,
          })),
        );
        throw e;
      });
    return page;
  };
  const own = await enter(),
    seat = await own.evaluate(() => raxDebug().seat),
    room = app.rooms.get(STAGE);
  const displays = (page, tab, shared) =>
    page.waitForFunction(
      ({ seat, tab, shared }) =>
        document
          .querySelector('#game')
          ?.raxStats?.wristDisplays?.some(
            (f) => f.seat === seat && f.tab === tab && f.shared === shared && f.cols >= 16,
          ),
      { seat, tab, shared },
    );
  await own.keyboard.press('v');
  await own.waitForFunction(() => raxDebug().third);
  await own.keyboard.press('$');
  await own.waitForFunction(() => raxDebug().wristTab === 'history');
  await displays(own, 'history', false);
  await own.keyboard.press('Tab');
  // The third-person camera is the watch itself. Dock it before observing the worn face.
  await own.keyboard.press('v');
  await own.waitForFunction(() => !raxDebug().third);
  const observer = await enter();
  await observer.evaluate(
    (p) => {
      const me = raxDebug().player;
      raxLook({ yaw: (Math.atan2(p.x - me.x, p.z - me.z) * 180) / Math.PI, pitch: 0 });
    },
    await own.evaluate(() => raxDebug().player),
  );
  await displays(observer, 'history', true);
  const record = [...room.sessions.values()].find((m) => m.seat === seat);
  assert.equal(record.wristFace.tab, 'history');
  assert(readFace(record.wristFace.image));
  if (process.env.RAX_SHARED_WRIST_CAPTURE)
    await observer.screenshot({ path: process.env.RAX_SHARED_WRIST_CAPTURE });
  const late=new WebSocket('ws://127.0.0.1:'+app.server.address().port+'/play?watch=1&room='+STAGE+'&protocol='+PROTOCOL);
  try {
    const latest=await new Promise((resolve,reject)=>{
      const timer=setTimeout(()=>reject(Error('late watcher received no wrist')),8000);
      late.on('message',bytes=>{
        const m=JSON.parse(bytes);
        if(m.type==='wrist-face' && m.seat===seat){clearTimeout(timer);resolve(m);}
      });
    });
    assert.equal(latest.tab,'history'); assert.equal(latest.image,record.wristFace.image);
  } finally {late.close();}
  await own.keyboard.press('Tab');
  await own.waitForFunction(() => raxDebug().wristOpen && raxDebug().wristTab === 'history');
  await displays(observer, 'history', true);
  await own.keyboard.press('Tab');
  await own.bringToFront();
  await own.waitForTimeout(2200);
  room.match.damage(seat, 1000, -1);
  // Leave enough frames to sample the teaching motion on a background-throttled CI renderer.
  room.match.seats[seat].player.respawnAt=room.match.tick+240;
  await own.waitForFunction(
    () =>
      !raxDebug().alive &&
      raxDebug().wristOpen &&
      document.querySelector('#game').raxStats.deathWristRise > 0,
  );
  await own.waitForFunction(() => raxDebug().alive && raxDebug().wristVideo?.frame);
  await own.keyboard.press('w');
  assert(await own.evaluate(() => raxDebug().wristOpen));
  await displays(observer, 'replay', true);
  const frames = new Set();
  for (let i = 0; i < 12 && frames.size < 3; i++) {
    await own.waitForTimeout(450);
    const face = readFace(record.wristFace.image);
    // Above the transport controls: count actual moving picture pixels separately.
    frames.add(Buffer.from(face.pixels.subarray(64 * 4 * 6, 64 * 4 * 28)).toString('base64'));
  }
  assert(frames.size >= 2, 'recorded scene changes within the shared picture');
  await own.keyboard.press('Tab');
  await own.waitForFunction(
    () => !raxDebug().wristOpen && document.querySelector('#game').raxStats.deathWristRise === 0,
  );
  assert(await own.evaluate(() => raxDebug().third));
  assert.deepEqual(errors, []);
  console.log(
    'Third-person app, two-client worn screen, late observer, tab change and moving replay frames verified.',
  );
} finally {
  await browser?.close();
  await app.close();
  await rm(stateDir, { recursive: true, force: true });
}
