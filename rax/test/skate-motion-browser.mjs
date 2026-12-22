// node rax/test/skate-motion-browser.mjs
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { chromium } from 'playwright';
import { phoneInput } from './phone-input.mjs';
import { createRaxServer } from '../server.mjs';
import { playButtons, touchButtons } from '../touch.mjs';
import { CFG, STAGE } from '../world.mjs';

const stateDir = await mkdtemp(join(tmpdir(), 'rax-skate-motion-'));
const app = createRaxServer({ stateDir, guests: true, debugClock: 'film', listHandles: async () => [] });
let browser;
try {
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  browser = await chromium.launch();
  const xbox = process.env.RAX_SKATE_INPUT === 'xbox';
  const glass = process.env.RAX_SKATE_INPUT === 'touch';
  const page = await browser.newPage({ viewport: { width: 800, height: 500 }, ...(glass && phoneInput) });
  const errors = [];
  const coast = [];
  let riding = false;
  page.on('websocket', socket => socket.on('framereceived', ({ payload }) => {
    if (typeof payload !== 'string' || !payload.includes('"bikes"')) return;
    const row = JSON.parse(payload).bikes?.find(b => b[0] === 'skateboard-1');
    if (!row) return;
    if (row[5] >= 0) riding = true;
    else if (riding) coast.push(row[3]);
  }));
  page.on('pageerror', e => { errors.push(e.message); console.error(e.message); });
  await page.addInitScript(() => {
    sessionStorage.setItem('ac-density', '2.5');
    localStorage.setItem('ac:fps-hud', '1');
    localStorage.setItem('rax:debug-until', String(Date.now() + 180000));
  });
  if (xbox) await page.addInitScript(() => {
    const pad = window.pad = {id:'Xbox Wireless Controller',mapping:'standard',connected:true,index:0,
      axes:[0,0,0,0],buttons:Array.from({length:17},()=>({pressed:false,value:0}))};
    Object.defineProperty(navigator,'getGamepads',{value:()=>[pad]});
  });
  await page.goto('http://127.0.0.1:' + app.server.address().port + '/?debug&grain=0');
  page.setDefaultTimeout(30000);
  await page.waitForFunction(() => window.raxDebug?.().player && raxDebug().seat >= 0);
  for (const rate of [.5, .25]) {
    await page.keyboard.press('Shift+Backslash');
    await page.waitForFunction(rate => raxDebug().simulationRate === rate, rate);
  }
  if (!await page.evaluate(() => raxDebug().third)) await page.keyboard.press('v');
  const seat = await page.evaluate(() => raxDebug().seat);
  const match = app.rooms.get(STAGE).match;
  // This test supplies its own board on the otherwise empty launch court.
  const home = { x:2.2, y:CFG.eyeHeight, z:-1.2, yaw:0 };
  const board = { id:'skateboard-1', ...home, home, rider:-1, vy:0, lidAt:-999 };
  match.bikes.push(board);
  const player = match.seats[seat].player;
  Object.assign(player, { x: board.x, y: board.y, z: board.z - 1, yaw: 0, pitch: -18,
    vx: 0, vy: 0, vz: 0, onGround: true, life: player.life + 1 });
  await page.waitForFunction(z => Math.abs(raxDebug().player.z - z) < .1, board.z - 1);
  const capture = async name => {
    if (process.env.RAX_SKATE_CAPTURE) await page.screenshot({path:join(process.env.RAX_SKATE_CAPTURE, name + '.png')});
  };
  const waitRoom = async predicate => {
    for (let i = 0; i < 540; i++) {
      if (predicate(match.seats[seat].player)) return;
      await page.waitForTimeout(50);
    }
    const {x,y,z,vy,bike,onGround} = match.seats[seat].player;
    assert.fail('Room did not reach ' + predicate + ' ' + JSON.stringify({x,y,z,vy,bike,onGround,rider:board.rider}));
  };
  await page.keyboard.press('b');
  await page.waitForFunction(() => document.querySelector('#game').raxStats?.rideHint === null);
  assert.equal(board.rider, -1);
  await capture('parked');
  await page.keyboard.down('Alt');
  await page.keyboard.down('w');
  await page.waitForFunction(() => raxDebug().hop?.board && raxDebug().hop.forecast?.points.length > 1);
  await page.keyboard.up('w');
  await page.keyboard.up('Alt');
  await waitRoom(() => board.rider === seat);
  await page.waitForTimeout(270); // A deliberate brake, outside the W–S flick window.
  await page.keyboard.down('s');
  await page.waitForFunction(() => raxDebug().hop?.forecast?.points.at(-1)?.foot[2] < raxDebug().player.z - 1);
  await waitRoom(p => p.monowheel?.speed < -2);
  await page.keyboard.up('s');
  await capture('reverse');
  await page.waitForTimeout(270);
  const tapCap = async name => {
    const cap = await page.waitForFunction(name => raxDebug().touchButtons.find(b => b.name === name), name);
    const {x,y,w,h} = await cap.jsonValue();
    await page.touchscreen.tap(x+w/2, y+h/2);
  };
  if (glass) {
    // Change from keyboard to touch on the duck button. A ground tap would steer the board.
    const duck = touchButtons('play',800,500,{context:playButtons({body:true,skate:true})}).find(b => b.name === 'duck');
    await page.touchscreen.tap(duck.x+duck.w/2, duck.y+duck.h/2);
    await tapCap('ollie');
  } else if (xbox) {
    await page.evaluate(() => pad.buttons[0] = {pressed:true,value:1});
  } else await page.evaluate(() => {
    // Both taps can fit inside a single slow software-rendered frame.
    for (const type of ['keydown', 'keyup', 'keydown', 'keyup'])
      document.dispatchEvent(new KeyboardEvent(type, { key: 's', code: 'KeyS', bubbles: true }));
  });
  await page.waitForFunction(() => raxDebug().hop?.board && raxDebug().hop.forecast?.landing);
  await waitRoom(p => board.rider === seat && p.monowheel && !p.onGround);
  if (xbox) await page.evaluate(() => pad.buttons[0] = {pressed:false,value:0});
  await capture('ollie');
  await waitRoom(p => p.onGround && board.rider === seat);
  await page.waitForFunction(() => raxDebug().hop?.board && !raxDebug().hop.takeoff);
  if (glass) await tapCap('jump off');
  else if (xbox) await page.evaluate(()=>pad.buttons[10]={pressed:true,value:1});
  else await page.keyboard.down('Space');
  await page.waitForFunction(() => raxDebug().hop?.forecast?.landing && !raxDebug().hop.board);
  await waitRoom(p => board.rider === -1 && !p.bike && !p.onGround && p.vy > 0);
  await capture('jump-off');
  if (xbox) await page.evaluate(()=>pad.buttons[10]={pressed:false,value:0});
  else if (!glass) await page.keyboard.up('Space');
  await waitRoom(p => p.onGround && !p.bike);
  assert.ok(coast.length > 1 && coast.at(-1) < coast[0] - .25,
    'the browser sees the empty board keep rolling in reverse: ' + coast);
  if (glass) await tapCap('jump');
  else if (xbox) await page.evaluate(()=>pad.buttons[11]={pressed:true,value:1});
  else await page.keyboard.press('Space');
  await page.waitForFunction(() => raxDebug().hop?.forecast?.landing && !raxDebug().hop.board);
  if (xbox) {
    await waitRoom(p => !p.onGround && p.vy > 0);
    await page.evaluate(()=>pad.buttons[11]={pressed:false,value:0});
    await waitRoom(p => p.onGround);
    // A single L3 click while steering, without a second directional flick.
    await page.evaluate(()=>{ pad.axes[0]=1; pad.buttons[10]={pressed:true,value:1}; });
    await waitRoom(p => !p.onGround && p.vy > 0 && Math.hypot(p.vx,p.vz) > CFG.runSpeed);
    await page.evaluate(()=>{ pad.axes[0]=0; pad.buttons[10]={pressed:false,value:0}; });
    console.log('R3 jumped and L3 dashed on foot.');
  }
  await capture('hop');
  await page.keyboard.press('Backquote');
  await page.waitForFunction(() => !raxDebug().hop);
  assert.deepEqual(errors, []);
  console.log('Walk-on, reverse,', xbox ? 'Xbox A ollie, L3' : glass ? 'touch ollie, jump off' : 'S–S ollie, Space', 'jump-off, empty board coasting and bunny hop passed in Chromium.');
} finally {
  await browser?.close();
  await app.close();
  await rm(stateDir, { recursive: true, force: true });
}
