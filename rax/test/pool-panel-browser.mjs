// Run directly with node so the server uses the same bare bowl as the browser.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { chromium } from 'playwright';
import WebSocket from 'ws';
import { createRaxServer } from '../server.mjs';
import { PROTOCOL, STAGE } from '../world.mjs';
import { POOL_PANEL, POOL_SPEAKER } from '../bowl-walk.mjs';

const stateDir = await mkdtemp(join(tmpdir(),'rax-pool-'));
const app = createRaxServer({ stateDir, guests:false, listHandles:async () => [] });
const sockets = [], errors = [];
let browser;
try {
  await app.ready;
  app.server.listen(0,'127.0.0.1');
  await once(app.server,'listening');
  const host = '127.0.0.1:' + app.server.address().port;
  function observer() {
    const ws = new WebSocket(`ws://${host}/play?room=${STAGE}&protocol=${PROTOCOL}&watch=1`);
    sockets.push(ws);
    const events = [];
    const ready = new Promise(resolve => ws.on('message', raw => {
      const e = JSON.parse(raw);
      if (e.type === 'panels') resolve(e.towerStation);
      if (e.type === 'tower-station') events.push(e.towerStation);
    }));
    return { ready, events, send: data => ws.send(JSON.stringify(data)) };
  }
  const other = observer();
  assert.equal(await other.ready, 'off');
  other.send({ type:'look', x:-10, y:POOL_PANEL.y, z:0, yaw:90 });
  other.send({ type:'tower-station', station:'ac' });
  browser = await chromium.launch({ channel:process.env.RAX_CHROME_CHANNEL || undefined,
    args:['--autoplay-policy=no-user-gesture-required','--enable-unsafe-swiftshader'] });
  const page = await browser.newPage({viewport:{width:720,height:480}});
  page.on('pageerror', e => errors.push(e.message));
  // Only the film server normally supplies this module. Keep the test
  // camera under raxLook control instead of entering spectator orbit.
  await page.route('**/film/stage.mjs*', route => route.fulfill({
    contentType:'application/javascript', body:'export const stage = () => ({camera(){},frame(){}});'
  }));
  await page.route('**/radio-now/*', route => route.fulfill({json:{title:'Test'}}));
  await page.route('**/radio-stream.mjs*', route => route.fulfill({
    contentType:'application/javascript',
    body:`export async function mixTimedMP3(audio, url, signal, emit) {
      const buffer = audio.createBuffer(1, audio.sampleRate * 10, audio.sampleRate);
      const samples = buffer.getChannelData(0);
      for (let i=0; i<samples.length; i++) samples[i] = .4*Math.sin(2*Math.PI*173*i/audio.sampleRate);
      emit(buffer, 0, buffer.duration, Date.now()+90);
    }`,
  }));
  await page.route(/\/prompt:noglaze(\?[^/]*)?$/, route => route.fulfill({contentType:'text/html',body:'<body>Prompt</body>'}));
  await page.goto('http://' + host + '/?debug&film&gl=1&room=' + STAGE);
  await page.waitForFunction(() => window.raxDebug?.().tick > 5 && raxDebug().panels.includes('pool-panel'));
  const {x,y,z} = POOL_PANEL;
  if (process.env.ART_CAPTURE) {
    const side = await page.evaluate(({x,y,z}) =>
      setInterval(() => raxLook({x:x-2.4,y,z:z-1,yaw:90,pitch:0}),16), {x,y,z});
    await page.waitForTimeout(850);
    await page.screenshot({path:process.env.ART_CAPTURE+'.stone.png'});
    await page.evaluate(id=>clearInterval(id),side);
  }
  await page.evaluate(({x,y,z}) => {
    raxSfx.wake();
    setInterval(() => raxLook({x:x-2,y:y+.195,z:z-.27,yaw:90,pitch:0}), 16);
  }, {x,y,z});
  await page.waitForFunction(() => raxDebug().focus === 'panel:pool-panel');
  const near = () => [...app.rooms.get(STAGE).sessions.values()].some(m =>
    m.look && Math.abs(m.look.x - (POOL_PANEL.x-2)) < .1);
  for (let i=0; !near() && i<100; i++) await page.waitForTimeout(100);
  assert.ok(near(), 'room received the drone position at the wall');
  assert.equal(await page.evaluate(()=>raxDebug().poolSurface),'stone');
  await page.keyboard.press('Enter');
  await page.waitForFunction(()=>raxDebug().poolSurface === 'radio');
  assert.deepEqual(other.events, [],'first press only wakes the stone');
  if (process.env.ART_CAPTURE) await page.screenshot({path:process.env.ART_CAPTURE+'.radio.png'});
  await page.keyboard.press('Enter');
  await page.waitForFunction(() => raxSfx.radios?.get('tower')?.channel.id === 'kpbj' && raxSfx.towerWave()?.some(v => v > .2));
  assert.deepEqual(other.events, ['kpbj']);
  assert.equal(await observer().ready, 'kpbj');
  const origin = await page.evaluate(() => {
    const pan = raxSfx.radios.get('tower').pan;
    return [pan.positionX.value, pan.positionY.value, pan.positionZ.value];
  });
  for (const [i,axis] of ['x','y','z'].entries()) assert.ok(Math.abs(origin[i]-POOL_SPEAKER[axis]) < .001);
  await page.keyboard.press('f');
  await page.waitForFunction(() => raxDebug().dock?.id === 'panel:pool-panel' && raxDebug().dock.t === 1);
  if (process.env.ART_CAPTURE) await page.screenshot({path:process.env.ART_CAPTURE+'.dock.png'});
  // Tap the announcer switch on the docked glass with a station playing.
  for (const value of ['0','100']) {
    await page.mouse.click(300,266,{delay:80});
    await page.waitForFunction(v=>localStorage.getItem('rax:tramp-voice-volume')===v,value);
    assert.equal(await page.evaluate(()=>raxSfx.radios.get('tower').channel.id),'kpbj');
    assert.deepEqual(other.events,['kpbj']);
  }
  other.send({ type:'look', x:POOL_PANEL.x-2, y:POOL_PANEL.y, z:0, yaw:90 });
  other.send({ type:'tower-station', station:'off' });
  await page.waitForFunction(() => !raxSfx.radios.has('tower'));
  // Browsers may report Escape as a key, a pointer unlock, or both.
  for (const key of [true,false]) {
    await page.evaluate(async () => {
      const canvas = document.querySelector('#game');
      if (document.pointerLockElement === canvas) return;
      try { await canvas.requestPointerLock(); }
      catch (error) {
        // Headless Chrome can reject capture. Exercise the same DOM events.
        if (error.name !== 'WrongDocumentError') throw error;
        let lock = null;
        const set = value => {
          lock = value;
          document.dispatchEvent(new Event('pointerlockchange'));
        };
        Object.defineProperty(document,'pointerLockElement',{get:()=>lock});
        document.exitPointerLock = () => set(null);
        canvas.requestPointerLock = async () => set(canvas);
        await canvas.requestPointerLock();
      }
    });
    await page.waitForFunction(() => raxDebug().locked);
    if (key) await page.keyboard.press('Escape');
    await page.evaluate(() => document.exitPointerLock());
    await page.waitForFunction(() => !raxDebug().locked && !raxDebug().dock);
    await page.waitForTimeout(150);
    assert.ok(await page.evaluate(() => raxDebug().sheetOpen && !raxDebug().blueprint),
      'leaving a screen stays in Rax');
    if (key) {
      await page.waitForFunction(() => raxDebug().focus === 'panel:pool-panel');
      await page.keyboard.press('f');
      await page.waitForFunction(() => raxDebug().dock?.t === 1);
    }
  }
  await page.keyboard.press('Escape');
  await page.waitForFunction(() => raxDebug().blueprint);
  assert.deepEqual(errors,[]);
  console.log('Pool Panel aim, dock, shared tuning, speaker position and shutdown passed.');
} finally {
  for (const ws of sockets) ws.close();
  await browser?.close();
  await app.close();
  await rm(stateDir,{recursive:true,force:true});
}
