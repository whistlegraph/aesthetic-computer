// node rax/test/display-controls-browser.mjs
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { chromium } from 'playwright';
import { phoneInput } from './phone-input.mjs';
import { createRaxServer } from '../server.mjs';
import { CFG } from '../world.mjs';
import { CAR_PAD } from '../elevator.mjs';

const stateDir = await mkdtemp(join(tmpdir(), 'rax-display-'));
const app = createRaxServer({ stateDir, guests: true, oneRoom: false, listHandles: async () => [] });
let browser, page;
try {
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  browser = await chromium.launch();
  page = await browser.newPage({ userAgent:phoneInput.userAgent, viewport: { width: 640, height: 400 } });
  page.setDefaultTimeout(20000);
  const errors = [];
  page.on('pageerror', e => { errors.push(e.message); console.error(e.message); });
  await page.addInitScript(() => {
    sessionStorage.setItem('ac-density', '2.5');
    localStorage.setItem('rax:debug-until', String(Date.now() + 180000));
    const pad = window.pad = { id: 'Xbox Wireless Controller', mapping: 'standard', connected: true, index: 0,
      axes: [0,0,0,0], buttons: Array.from({length:17}, () => ({ pressed:false, value:0 })) };
    Object.defineProperty(navigator, 'getGamepads', { value: () => pad.connected ? [pad] : [] });
  });
  // Keep taps to one frame, even on a slow software GPU.
  const press = i => page.evaluate(async i => {
    pad.buttons[i] = {pressed:true,value:1};
    await new Promise(requestAnimationFrame);
    pad.buttons[i] = {pressed:false,value:0};
    await new Promise(requestAnimationFrame);
  },i);
  await page.goto('http://127.0.0.1:' + app.server.address().port + '/?room=lobby&debug&grain=0');
  await page.waitForFunction(() => window.raxDebug?.().player && raxDebug().seat >= 0);
  const seat = await page.evaluate(() => raxDebug().seat);
  const player = app.rooms.get('lobby').match.seats[seat].player;
  const {x,y,z,yaw} = CAR_PAD;
  const pitch = Math.atan2(y - CFG.eyeHeight, 2) * 180 / Math.PI;
  Object.assign(player, { x, y:CFG.eyeHeight, z:z-2, yaw, pitch,
    vx:0, vy:0, vz:0, onGround:true, life:player.life+1 });
  const aim = () => page.waitForFunction(pose => {
    raxLook(pose);
    return raxDebug().focus === 'panel:car-pad';
  }, {yaw,pitch});
  const docked = () => page.waitForFunction(() => raxDebug().dock?.id === 'panel:car-pad' && raxDebug().dock.t === 1);
  const zoom = factor => page.waitForFunction(n => {
    const {fov,dock} = raxDebug();
    return dock && Math.abs(fov / dock.to.zoom - n) < .05;
  }, factor);
  await page.waitForFunction(z => Math.abs(raxDebug().player.z - z) < .01, z-2);
  await aim();
  await press(5);
  await docked();
  await press(15);
  await page.keyboard.press('[');
  assert.equal(await page.evaluate(() => raxDebug().dock?.id), 'panel:car-pad');
  assert.equal(await page.evaluate(() => raxDebug().lock), null);
  await press(10);
  await zoom(2);
  await press(10);
  await zoom(1);
  await press(1);
  await page.waitForFunction(() => !raxDebug().dock);
  console.log('Xbox RB entered the lift keypad, L3 zoomed both ways and B left.');
  // Read the authoritative pose after each input, including pad-to-key handoff.
  const waitDuck = async wanted => {
    const state = () => app.rooms.get('lobby').match.seats[seat].player;
    for (let i=0; i<100; i++) {
      const target = wanted ? CFG.crouchEyeHeight : CFG.eyeHeight;
      if (Math.abs(state().y-target)<.01 && !state().sitting && !state().prone) return;
      await page.waitForTimeout(100);
    }
    assert.fail('Expected duck='+wanted+', got '+JSON.stringify({
      eyeHeight:state().y,sitting:state().sitting,prone:state().prone,onGround:state().onGround
    }));
  };
  // Space taps apart to avoid the lie-flat trick.
  for (const wanted of [true,false,true]) {
    await page.waitForTimeout(500);
    await press(1);
    await waitDuck(wanted);
  }
  await page.waitForTimeout(500);
  await page.keyboard.down('Shift');
  await waitDuck(true);
  await page.keyboard.up('Shift');
  await waitDuck(false);
  console.log('B toggled duck. Releasing Shift stood up after a pad crouch.');
  await page.evaluate(() => pad.connected = false);
  // Switch the same live player to touch without changing the first-person camera.
  const cdp = await page.context().newCDPSession(page);
  await cdp.send('Emulation.setTouchEmulationEnabled', { enabled:true });
  const touch = async (x,y) => {
    await cdp.send('Input.dispatchTouchEvent', {type:'touchStart', touchPoints:[{x,y}]});
    await cdp.send('Input.dispatchTouchEvent', {type:'touchEnd', touchPoints:[]});
  };
  const tap = async name => {
    const cap = await page.waitForFunction(name => raxDebug().touchButtons.find(b => b.name === name), name);
    const {x,y,w,h} = await cap.jsonValue();
    await touch(x+w/2,y+h/2);
  };
  for (const size of [{width:390,height:844}, {width:1024,height:768}]) {
    await page.setViewportSize(size);
    // Switch to touch without tapping the keypad under the crosshair.
    await touch(size.width*.18, size.height*.35);
    await aim();
    await tap('focus');
    await docked();
    await tap('2x');
    await zoom(2);
    await tap('1x');
    await zoom(1);
    await tap('back');
    await page.waitForFunction(() => !raxDebug().dock);
    const duck = await page.waitForFunction(() => raxDebug().touchButtons.find(b => b.name === 'duck'));
    const {x,y,w,h} = await duck.jsonValue();
    assert.equal(w,h);
    const capture = async name=>{
      if (process.env.RAX_TOUCH_CAPTURE) await page.screenshot({path:join(process.env.RAX_TOUCH_CAPTURE,size.width+'-'+name+'.png')});
    };
    await capture('idle');
    // Start in the new upper portion of the square, above the old hit area.
    await cdp.send('Input.dispatchTouchEvent', {type:'touchStart', touchPoints:[{x:x+w/2,y:y+5}]});
    await waitDuck(true);
    await capture('duck');
    await cdp.send('Input.dispatchTouchEvent', {type:'touchEnd', touchPoints:[]});
    await waitDuck(false);
    const body = () => app.rooms.get('lobby').match.seats[seat].player;
    const waitPose = async test => {
      for (let i=0;i<80;i++) {
        if (test(body())) return;
        await page.waitForTimeout(50);
      }
      assert.fail('Did not reach '+test);
    };
    await waitPose(p=>!p.postureWindow);
    // Deliver both taps within the 17-tick window even on a software GPU.
    const start = {type:'touchStart',touchPoints:[{x:x+w/2,y:y+h/2}]};
    const end = {type:'touchEnd',touchPoints:[]};
    await Promise.all([start,end,start,end].map(e=>cdp.send('Input.dispatchTouchEvent',e)));
    await waitPose(p=>p.prone && !p.postureWindow);
    await capture('prone');
    await touch(x+w/2,y+h/2);
    await waitDuck(false);
    console.log('Touch focus, zoom, back, duck, prone and stand passed at', size);
  }
  assert.deepEqual(errors, []);
} catch (error) {
  console.error(await page?.evaluate(() => {
    const {player,focus,lock,panels,dock,fov,pointerSource,touchButtons,origin,forward} = window.raxDebug?.() || {};
    return {origin,forward,tracking:localStorage.getItem('rax:pad-lock'),xyz:[player?.x,player?.y,player?.z],focus,lock,panels,dock:dock?.id,fov,pointerSource,touchButtons};
  }));
  throw error;
} finally {
  await browser?.close();
  await app.close();
  await rm(stateDir, { recursive:true, force:true });
}
