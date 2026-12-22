// node rax/test/ghost-phone-browser.mjs
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { existsSync } from 'node:fs';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { chromium } from 'playwright';
import { phoneInput } from './phone-input.mjs';
import { PNG } from 'pngjs';
import WebSocket from 'ws';
import { createRaxServer } from '../server.mjs';
import { guestShot } from '../flyover.mjs';
import { PROTOCOL, STAGE } from '../world.mjs';

const palette = [0xff2171, 0xfd2e24, 0xff9933, 0xedff1f, 0x22ff11, 0x35deeb, 0x516eff, 0xcf25eb];
const dir = await mkdtemp(join(tmpdir(), 'rax-ghost-phone-'));
const app = createRaxServer({
  // This fixture exercises the spectator-only mode on a phone.
  guests: false, guestPlay: false, oneRoom: true, stateDir: dir, listHandles: async () => ['jeffrey', 'testpeer'],
  verifyIdentity: async token => ({ handle: token, sub: 'test:' + token }),
  resolveHandleColors: async () => palette.map(c => ({ r: c >> 16, g: c >> 8 & 255, b: c & 255 })),
});
let browser, peer, second;
try {
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  const host = '127.0.0.1:' + app.server.address().port;
  const channel = process.env.RAX_CHROME_CHANNEL;
  browser = await chromium.launch({
    channel: channel || (existsSync('/Applications/Google Chrome.app') || existsSync('/usr/bin/google-chrome') ? 'chrome' : undefined),
    args: ['--enable-unsafe-webgpu', '--enable-unsafe-swiftshader',
      ...(channel && process.platform==='linux' ? ['--enable-gpu','--use-angle=gl'] : [])],
  });
  const page = await browser.newPage({ viewport: { width: 390, height: 844 }, ...phoneInput, isMobile: true });
  const errors = [];
  page.on('pageerror', e => errors.push(e.message));
  const looks = [];
  page.on('websocket', socket => socket.on('framesent', ({ payload }) => {
    if (typeof payload === 'string' && payload.includes('"type":"look"')) looks.push(payload);
  }));
  await page.goto('http://' + host + '/?debug&room=' + STAGE);
  const cursor = page.locator('img[src="./precise.svg"]');
  const tapEye = async () => {
    const [eye] = await page.evaluate(()=>raxDebug().touchButtons);
    assert.equal(eye.name, 'hop');
    await page.touchscreen.tap(eye.x + eye.w/2, eye.y + eye.h/2);
  };
  const orbit = async () => {
    await page.waitForFunction(() => window.raxDebug?.().watchOnly && raxDebug().ghostOf < 0);
    await page.waitForFunction(() => raxDebug().guestMode === 'orbit' && raxDebug().eye.y > 3);
    const start = await page.evaluate(() => raxDebug().eye);
    assert.equal(await cursor.boundingBox(), null, 'no centered spectator cursor on touch');
    // A keyboard shortcut may have hidden the touch controls. Touch the scene to return.
    await page.touchscreen.tap(195, 422);
    await page.waitForFunction(() => raxDebug().guestMode === 'overview' && !raxDebug().guestHopping && raxDebug().eye.y > 20);
    await tapEye();
    await page.waitForFunction(from => {
      const { eye, focus, lock, watchOnly, ghostOf } = raxDebug();
      return !raxDebug().guestHopping && watchOnly && ghostOf < 0 && !focus && !lock && raxDebug().guestMode === 'orbit' &&
        eye.y > 3 && Math.hypot(eye.x - from.x, eye.z - from.z) > .5;
    }, start);
  };
  await orbit();
  await page.setViewportSize({width:1024,height:768});
  await page.waitForFunction(()=>document.querySelector('#game').clientWidth===1024);
  assert.equal(await cursor.boundingBox(), null, 'the iPad view stays clear');
  await page.mouse.move(250,190);
  await cursor.waitFor({state:'visible'});
  assert.deepEqual(await cursor.boundingBox(),{x:238,y:178,width:24,height:24});
  await page.touchscreen.tap(512,384);
  await page.waitForFunction(()=>raxDebug().guestMode==='overview');
  await cursor.waitFor({state:'hidden'});
  if (process.env.RAX_EYE_CAPTURE) await page.screenshot({path:process.env.RAX_EYE_CAPTURE+'-tablet.png'});
  await tapEye();
  await page.waitForFunction(()=>raxDebug().guestMode==='orbit' && !raxDebug().guestHopping);
  await page.setViewportSize({width:390,height:844});
  const cdp = await page.context().newCDPSession(page);
  const touch = (type, ...xs) => cdp.send('Input.dispatchTouchEvent', {
    type, touchPoints: xs.map((x, id) => ({ x, y: 422, id })),
  });
  for (const gesture of ['drag', 'pinch', 'cancel']) {
    await touch('touchStart', 150);
    if (gesture === 'drag') await touch('touchMove', 245);
    if (gesture === 'pinch') await touch('touchStart', 150, 245);
    await touch(gesture === 'cancel' ? 'touchCancel' : 'touchEnd');
    await page.evaluate(() => new Promise(resolve => requestAnimationFrame(() => requestAnimationFrame(resolve))));
    assert.equal(await page.evaluate(() => raxDebug().guestMode), 'orbit', gesture + ' does not change view');
  }
  peer = new WebSocket('ws://' + host + '/play?room=' + STAGE + '&protocol=' + PROTOCOL + '&stay=1&account=1');
  let shared;
  peer.on('message', raw => {
    const msg = JSON.parse(raw);
    if (msg.type === 'presence') shared = msg.members.find(m => !m.handle)?.guestView;
  });
  await once(peer, 'open');
  peer.send(JSON.stringify({ type: 'identity' }));
  peer.send(JSON.stringify({ type: 'account', accessToken: 'jeffrey' }));

  await page.waitForFunction(() => window.raxDebug?.().ghostOf >= 0);
  const state = () => page.evaluate(() => {
    const { ghostOf, focus, lock } = raxDebug();
    return { ghostOf, focus, lock };
  });
  const before = await state();
  assert.equal(before.focus, null, 'the camera should not offer to watch its own subject');
  const checkShot = async (mode, subject = before.ghostOf) => {
    await page.waitForFunction(([mode,subject]) => raxDebug().guestMode === mode && raxDebug().ghostOf === subject && !raxDebug().guestHopping, [mode,subject], { timeout: 5000 });
    for (let i = 0; i < 100 && (shared?.mode !== mode || shared?.subject !== subject); i++)
      await page.waitForTimeout(50);
    assert.equal(await cursor.boundingBox(), null, mode+' stays clear on touch');
    assert.deepEqual(shared, { mode, subject }, 'the player is told which camera to draw');
    assert.deepEqual(await state(), { ghostOf: subject, focus: null, lock: null });
  };
  await checkShot('orbit');
  const pinch = async (start, end, zoom) => {
    await touch('touchStart', 100);
    await touch('touchStart', 100, start);
    await touch('touchMove', 100, end);
    await touch('touchEnd');
    await page.waitForFunction(z=>Math.abs(raxDebug().eyeZoom-z)<.01,zoom,{timeout:5000});
    for (let i=0; i<100 && (shared?.zoom ?? 1)!==zoom; i++) await page.waitForTimeout(50);
    assert.equal(shared.zoom ?? 1, zoom);
    assert.equal(await page.evaluate(()=>raxDebug().guestMode), 'orbit');
  };
  await pinch(200,300,2);
  if (process.env.RAX_EYE_CAPTURE) await page.screenshot({ path: process.env.RAX_EYE_CAPTURE + '-zoom.png' });
  await pinch(300,200,1);
  if (process.env.RAX_EYE_CAPTURE) await page.screenshot({ path: process.env.RAX_EYE_CAPTURE + '-touch.png' });
  await tapEye();
  await checkShot('chase');

  // Read the name strip left to right. The neutral "+ " must not shift the saved colors.
  const { width, height, data } = PNG.sync.read(await page.screenshot());
  const seen = new Set(), avatar = new Set();
  for (let x = 0; x < width; x++) for (let y = height - 36; y < height; y++) {
    const color = data.readUInt32BE((y * width + x) * 4) >>> 8;
    if (x < 40) avatar.add(color);
    if (palette.includes(color)) seen.add(color);
  }
  for (const ink of [0xffdf45, 0xffa60a, 0x31f1e2, 0x0a0920])
    assert.ok(avatar.has(ink), 'gold shell, turquoise iris and pupil at the left of the guest name');
  assert.deepEqual([...seen], palette, 'all eight colors of @jeffrey in order');

  // Aim from the player at the guest's shared camera. Check the room event,
  // the actual pink drops on the glass, and that changing shots clears them.
  const match=app.rooms.get(STAGE).match;
  const body=match.seats[before.ghostOf].player;
  const eye=guestShot('chase',body,match.now()/1000,match.half);
  match.spray({},body,{x:eye.x,y:eye.y,z:eye.z,air:true});
  await page.waitForFunction(()=>document.querySelector('#game').raxStats.lensPaint);
  const coated=PNG.sync.read(await page.screenshot({path:process.env.RAX_LENS_CAPTURE}));
  let pink=0;
  for (let i=0;i<coated.data.length;i+=4) {
    const [r,g,b]=coated.data.subarray(i,i+3);
    if (r>165 && r>g+90 && b>g+35) pink++;
  }
  assert.ok(pink>500,'pink splatter on the guest camera');
  const lens = guestShot('chase',match.seats[before.ghostOf].player,match.now()/1000,match.half);
  match.railShot({...lens,y:lens.y+1},{x:0,y:-1,z:0},before.ghostOf);
  // Keep the outage visible while software-rendered Chrome reads the pixels.
  // camera-hit.test checks the exact duration on the simulation clock.
  const key = 'chase' + before.ghostOf;
  assert.ok(match.offlineEyes.get(key) > match.tick);
  match.offlineEyes.set(key,Infinity);
  await page.waitForFunction(()=>document.querySelector('#game').raxStats.lostLens,null,{timeout:5000});
  const cut = PNG.sync.read(await page.screenshot({path:process.env.RAX_STATIC_CAPTURE}));
  let dark = 0;
  for (let i=0;i<cut.data.length;i+=4)
    if (cut.data[i]<65 && cut.data[i+1]<95 && cut.data[i+2]<125) dark++;
  assert.ok(dark>cut.width*cut.height*.8,'the guest sees static instead of the bowl');
  match.offlineEyes.set(key,match.tick+1);
  await page.waitForFunction(()=>!document.querySelector('#game').raxStats.lostLens,null,{timeout:5000});
  assert.equal(await page.evaluate(()=>document.querySelector('#game').raxStats.lensPaint),false);
  await checkShot('chase');
  second = new WebSocket(peer.url);
  await once(second, 'open');
  second.send(JSON.stringify({ type: 'identity' }));
  second.send(JSON.stringify({ type: 'account', accessToken: 'testpeer' }));
  await page.waitForFunction(() => window.raxOthersShown?.filter(Boolean).length === 2);
  const next = await page.evaluate(current => raxOthersShown.findIndex((p, i) => p && i !== current), before.ghostOf);
  await tapEye();
  await checkShot('chase', next);
  await page.waitForFunction(()=>!document.querySelector('#game').raxStats.lensPaint);
  await tapEye();
  await checkShot('overview', next);
  assert.ok((await page.evaluate(() => raxDebug().eye.y)) > 20);
  await page.keyboard.press('v');
  await checkShot('orbit');
  second.terminate();
  peer.terminate();
  await orbit();
  assert.deepEqual(looks, [], 'a guest never publishes a spectator drone');
  assert.deepEqual(errors, []);
  console.log('Guest cycles through two players and overview, sees handle colors, then resumes orbit.');
} finally {
  second?.terminate();
  peer?.terminate();
  await browser?.close();
  await app.close();
  await rm(dir, { recursive: true, force: true });
}
