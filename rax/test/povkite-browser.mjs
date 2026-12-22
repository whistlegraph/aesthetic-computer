// Exercise the real guest socket, body camera and input paths in Origin.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';
import { STAGE, FOCUSED_BOWL } from '../world.mjs';
import { tide } from '../bowl-ship.mjs';
import { POVKITE } from '../povkite.mjs';

// The open bowl is dry at this time. The focused bowl holds water.
const focused = process.env.RAX_BOWL_MODE === FOCUSED_BOWL;
const clock = Date.now, shift = Math.round(1000 * (90 - tide(clock() / 1000).age));
Date.now = () => clock() + shift;
const stateDir = await mkdtemp(join(tmpdir(), 'rax-povkite-'));
const app = createRaxServer({ stateDir, guests:false, guestPlay:true, defaultBowlMode:focused ? FOCUSED_BOWL : 'open',
  listHandles:async () => [], resolveHandleColors:async () => null });
const errors = [];
let browser;
try {
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  const base = 'http://127.0.0.1:' + app.server.address().port;
  const channel = process.env.RAX_CHROME_CHANNEL || undefined;
  const gl = !!channel || !!process.env.RAX_GL;
  const args = !gl ? ['--disable-webgl'] : channel && process.platform === 'linux'
    ? ['--enable-gpu','--use-angle=gl','--ignore-gpu-blocklist'] : ['--enable-unsafe-swiftshader'];
  browser = await chromium.launch({ channel, args });
  const guest = async (phone = false) => {
    const page = await browser.newPage({ hasTouch:phone, isMobile:phone, reducedMotion:phone ? 'reduce' : 'no-preference',
      viewport:phone ? {width:390, height:844} : {width:680, height:420} });
    page.setDefaultTimeout(20000);
    page.on('pageerror', e => { errors.push(e.message); console.error(e.stack); });
    // The frame guard catches render errors before they become page errors.
    page.on('console', m => { if (m.type()==='error' && m.text().includes('rax frame')) errors.push(m.text()); });
    await page.route('**/*', r => r.request().url().startsWith(base) ? r.continue() : r.abort());
    await page.addInitScript(() => {
      window.RTCPeerConnection = undefined;
      window.mediaRequests = 0;
      navigator.mediaDevices.getUserMedia = async () => { window.mediaRequests++; throw Error('unexpected hardware request'); };
      window.pad = { id:'Standard Gamepad', index:0, connected:true, mapping:'standard', axes:[0,0,0,0],
        buttons:Array.from({length:17}, () => ({pressed:false, value:0})) };
      Object.defineProperty(navigator, 'getGamepads', { value:() => window.padOn ? [window.pad] : [] });
    });
    await page.goto(base + '/?debug&lens=0&grain=0' + (gl ? '&gl=1' : ''));
    await page.waitForFunction(() => window.raxDebug?.().povkite);
    assert.deepEqual(await page.evaluate(() => {
      const d = raxDebug();
      return [d.third, d.deviceProgress, d.boomLength];
    }), [true, 1, POVKITE.near], 'the first body frame comes from the airborne kite');
    const seat = await page.evaluate(() => raxDebug().seat);
    const room = app.rooms.get(STAGE);
    assert.equal(room.match.focusedBowl, focused);
    const body = room.match.seats[seat];
    assert.ok(body.trial);
    for (let i=0; i<120 && body.player.skyEntry; i++) await page.waitForTimeout(50);
    assert.ok(!body.player.skyEntry);
    const owner = [...room.sessions.values()].find(m => m.seat === seat);
    const view = async out => {
      await page.waitForFunction(out => {
        const d = raxDebug();
        return d.third === out && d.deviceProgress === Number(out);
      }, out);
      assert.deepEqual(await page.evaluate(() => {
        const d = raxDebug();
        return [d.seat, d.wristEquipped, d.wristOpen, d.droneView, window.mediaRequests];
      }), [seat, false, false, false, 0]);
      if (out) {
        await page.waitForFunction(() => document.querySelector('#game').raxStats.wristRange > 1);
        assert.ok(await page.evaluate(() => {
          const { origin:o, player:p } = raxDebug();
          return Math.hypot(o.x-p.x, o.y-p.y, o.z-p.z) > 1;
        }), 'the active lens moved off the head');
      }
      for (let i=0; i<50 && !!owner.device !== out; i++) await page.waitForTimeout(30);
      assert.equal(!!owner.device, out);
      if (out) assert.equal(owner.device.kite, true);
      assert.deepEqual(room.match.devices, []);
    };
    await view(true);
    const nearRemote = await page.evaluate(() => raxDebug().rc?.near != null);
    assert.match(await page.locator('#game').getAttribute('aria-label'), nearRemote ? /RC remote nearby/ : /Pocket POVkite/);
    const respawn = async out => {
      const x = body.player.x > 0 ? -1 : 1;
      body.player = { ...room.match.fresh(seat, body.player.life + 1), x };
      await page.waitForFunction(x => Math.abs(raxDebug().player.x-x)<.05, x);
      await view(out);
    };
    return { page, view, respawn };
  };

  const { page, view, respawn } = await guest();
  await page.mouse.click(340,210);
  await page.waitForFunction(() => raxDebug().locked);
  await page.evaluate(() => raxLook({yaw:0, pitch:-8}));
  // Observe the rendered horizon, independent of yaw and pitch.
  await page.evaluate(() => {
    window.kiteRoll = () => {
      const {forward:f, up} = raxDebug();
      return (f.x*up[2] - f.z*up[0]) / Math.hypot(f.x, f.z);
    };
  });
  const start = await page.evaluate(() => ({roll:kiteRoll(), x:raxDebug().origin.x}));
  await page.waitForFunction(p => Math.abs(kiteRoll()-p.roll) > .004 &&
    Math.abs(raxDebug().origin.x-p.x) > .025, start);
  assert.deepEqual(await page.evaluate(() => [raxDebug().yaw,raxDebug().pitch]), [0,-8]);
  const rightClick = async out => {
    await page.mouse.down({button:'right'});
    await page.waitForFunction(() => raxDebug().fov > 2.35);
    assert.equal(await page.evaluate(async () => (await import('./sound-sight.mjs')).sightOpen()), out);
    if (out) assert.ok(await page.evaluate(() => Math.abs(kiteRoll()) < .0001));
    await view(out);
    await page.mouse.up({button:'right'});
    await page.waitForFunction(() => raxDebug().fov === 1);
    assert.equal(await page.evaluate(async () => (await import('./sound-sight.mjs')).sightOpen()), false);
    assert.deepEqual(errors, []);
  };
  await rightClick(true);
  await page.keyboard.press('KeyQ');
  await page.keyboard.press('Tab');
  await page.waitForTimeout(200);
  await view(true);
  await page.mouse.wheel(0,-48);
  await view(false);
  await rightClick(false);
  await respawn(false);
  console.log('Third-person entry and right-click zoom in both views passed.');
  await page.mouse.wheel(0,48);
  await view(true);
  await respawn(true);
  assert.equal(await page.evaluate(() => raxDebug().boomLength), POVKITE.near);
  const z = await page.evaluate(() => raxDebug().player.z);
  await page.keyboard.down('KeyW');
  await page.waitForFunction(z => raxDebug().player.z > z + .4, z);
  await page.keyboard.up('KeyW');
  await view(true);
  await page.mouse.wheel(0,120);
  await page.waitForFunction(near => raxDebug().boomLength > near + .5, POVKITE.near);
  await page.mouse.wheel(0,-48);
  await page.waitForFunction(near => Math.abs(raxDebug().boomLength - near) < .001, POVKITE.near);
  await view(true);
  await page.mouse.wheel(0,-120);
  await view(false);
  // Reverse in mid-launch. It must come all the way back without taking a seat.
  await page.mouse.wheel(0,100);
  await page.waitForFunction(() => raxDebug().deviceProgress > .2);
  await page.mouse.wheel(0,-100);
  await view(false);
  console.log('Guest wheel launch, string, recall and reversal passed.');

  const stick = (held,y) => page.evaluate(([held,y]) => {
    window.padOn = true;
    window.pad.axes[1] = y;
    window.pad.buttons[3] = {pressed:held, value:Number(held)};
  }, [held,y]);
  await stick(false,0);
  await page.waitForTimeout(300);
  await stick(true,1);
  await page.waitForFunction(() => raxDebug().third);
  await stick(false,0);
  await view(true);
  await stick(true,-1);
  await page.waitForFunction(() => !raxDebug().third);
  await stick(false,0);
  await view(false);
  await page.close();
  console.log('Y and left stick launch and recall passed.');

  const phone = await guest(true);
  assert.ok(await phone.page.evaluate(() => {
    const {forward:f, up} = raxDebug();
    return Math.abs(f.x*up[2] - f.z*up[0]) < .0001;
  }), 'Reduce Motion holds the horizon level');
  const cdp = await phone.page.context().newCDPSession(phone.page);
  const pinch = async out => {
    const points = d => [{id:1, x:285-d, y:350}, {id:2, x:285+d, y:350}];
    const send = (type, touchPoints) => cdp.send('Input.dispatchTouchEvent', {type,touchPoints});
    await send('touchStart', points(out ? 70 : 36));
    await send('touchMove', points(out ? 36 : 70));
    await phone.page.waitForFunction(out => raxDebug().third === out, out);
    assert.equal(await phone.page.evaluate(() => raxDebug().deviceProgress), Number(out));
    await send('touchEnd', []);
    await phone.view(out);
  };
  await pinch(false);
  await pinch(true);
  await pinch(false);
  console.log('Touch pinch and spread with reduced motion passed.');
  assert.deepEqual(errors, []);
} finally {
  await browser?.close();
  await app.close();
  Date.now = clock;
  await rm(stateDir, {recursive:true, force:true});
}
