// node rax/test/fungus-room-browser.mjs
// Press the picture from deep water, then use the paper-rimmed window home.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { mkdir, mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { chromium } from 'playwright';
import { phoneInput } from './phone-input.mjs';
import { createRaxServer } from '../server.mjs';
import { STAGE, eyeHeightOf } from '../world.mjs';
import { atDrawingStone } from '../fungus-stone.mjs';
import { FUNGUS_ROOM, FUNGUS_ADDRESS } from '../fungus-room.mjs';

const stateDir = await mkdtemp(join(tmpdir(), 'rax-picture-'));
const capture = process.env.ART_CAPTURE, touch = !!process.env.RAX_TOUCH;
// Start at high tide. The welcome packet, simulation and rendered water
// must all use the same clock for the swim from spawn.
const clock = Date.now, shift = Date.UTC(2026,11,13,0,0,12) - clock();
Date.now = () => clock() + shift;
const app = createRaxServer({ stateDir, guests:false, defaultBowlMode:'open',
  listHandles:async () => ['rose'], resolveHandleColors:async () => null,
  verifyIdentity:async token => ({handle:token, sub:'test:'+token}) });
const errors = [];
let browser;
try {
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  const base = 'http://127.0.0.1:' + app.server.address().port;
  browser = await chromium.launch({args:['--disable-webgl']});
  const viewport = touch ? {width:390, height:744} : {width:960, height:540};
  const page = await browser.newPage({viewport, ...(touch && phoneInput)});
  page.on('pageerror', e => errors.push(e.message));
  await page.route('**/*', r => r.request().url().startsWith(base) ? r.continue() : r.abort());
  await page.addInitScript(() => { window.acTOKEN = 'rose'; window.RTCPeerConnection = undefined; });
  const snap = async name => {
    if (!capture) return;
    await mkdir(capture, {recursive:true});
    await page.screenshot({path:join(capture, name+'.png')});
  };
  const seated = room => page.waitForFunction(id => window.raxDebug?.().room === id &&
    raxDebug().seat >= 0 && raxDebug().alive && rax.state().connected, room);
  const hint = visible => page.waitForFunction(show => {
    const regions = document.querySelector('#game').raxStats?.hudRegions;
    return regions && regions.some(r => r.id === 'drawing-hint') === show;
  }, visible);
  await page.goto(base + '/~fungushead-door?debug&grain=0&lens=0');
  await seated(STAGE);
  await page.evaluate(() => document.querySelector('#game').setAttribute('data-inspect-hud',''));
  const match = app.rooms.get(STAGE).match, seat = await page.evaluate(() => raxDebug().seat);
  await hint(true);
  await page.waitForFunction(() => !raxDebug().walkingToPoint);
  await page.evaluate(() => rax.look({yaw:180, pitch:0}));
  await hint(false);
  assert.ok((await page.evaluate(() => rax.look('drawing-stone'))).ok);
  await hint(true);
  // Over the flat court, wait for the swimmer's feet to clear the old
  // one-metre ground check. Read the current body after the approach.
  await page.waitForFunction(height => raxDebug().player.y > height, eyeHeightOf(match.seats[seat].player) + 1.5);
  const p = match.seats[seat].player;
  assert.ok(p.swimming && atDrawingStone(p));
  await snap('picture');
  if (touch) await page.touchscreen.tap(viewport.width/2, viewport.height/2);
  else await page.mouse.click(viewport.width/2, viewport.height/2);
  await seated(FUNGUS_ROOM);
  await page.waitForFunction(()=>!document.querySelector('#game').raxStats?.windowStep);
  await hint(false);
  assert.ok(new URL(page.url()).pathname.endsWith('~'+FUNGUS_ADDRESS));
  assert.equal(app.rooms.get(FUNGUS_ROOM).match.mission.name, 'drawings');
  await snap('arrived');
  await page.evaluate(() => rax.look({yaw:180, pitch:0}));
  await hint(true);
  await page.waitForFunction(()=>document.querySelector('#game').raxStats?.roomWindow?.back);
  await snap('home-window');
  await page.keyboard.down('KeyW');
  await page.waitForTimeout(750);
  await page.keyboard.up('KeyW');
  assert.equal(await page.evaluate(()=>rax.state().room),FUNGUS_ROOM);
  await hint(true);
  if (touch) await page.touchscreen.tap(viewport.width/2,viewport.height/2);
  else await page.keyboard.press('KeyF');
  await seated(STAGE);
  assert.deepEqual(errors, []);
  console.log('Fungushead picture, flooded approach, ' + (touch ? 'tap' : 'click') + ', deliberate return passed');
} finally {
  await browser?.close();
  await app.close();
  Date.now = clock;
  await rm(stateDir, {recursive:true, force:true});
}
