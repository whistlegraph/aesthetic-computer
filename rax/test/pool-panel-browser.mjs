// Run directly with node so the server uses the same bare bowl as the browser.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { chromium } from 'playwright';
import WebSocket from 'ws';
import { PNG } from 'pngjs';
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
  // One public slide, with a different colour in each corner.
  const url = 'https://aesthetic.computer/media/paintings/abc.png';
  const art = new PNG({ width:4, height:3 });
  for (let y=0; y<3; y++) for (let x=0; x<4; x++)
    art.data.set([x<2 ? 255 : 0, x>=2 ? 255 : 0, y===2 ? 255 : 0, 255], 4*(4*y+x));
  const headers = { 'Access-Control-Allow-Origin':'*' };
  let reads = 0;
  await page.route('**/api/mime?board=**', route =>
    route.fulfill({headers,json:{threads:[{op:{media:{kind:'painting',code:'abc'}}}]}}));
  await page.route(url, route => {
    reads++;
    return route.fulfill({headers,contentType:'image/png',body:PNG.sync.write(art)});
  });
  await page.route('**/prompt', route => route.fulfill({contentType:'text/html',body:'<body>Prompt</body>'}));
  await page.goto('http://' + host + '/?debug&film&gl=1&room=' + STAGE);
  await page.waitForFunction(() => window.raxDebug?.().tick > 5 && raxDebug().panels.includes('pool-panel'));
  const look = await page.evaluate(() =>
    setInterval(() => raxLook({x:0,y:1.7,z:0,yaw:180,pitch:2}), 16));
  // The gallery must be legible from the bowl floor, upright and unmirrored.
  const corners = [[341,222,255,0,0], [379,222,0,255,0], [341,258,255,0,255], [379,258,0,255,255]];
  let visible = false;
  for (let i=0; !visible && i<12; i++) {
    await page.waitForTimeout(200);
    const shot = PNG.sync.read(await page.screenshot());
    visible = corners.every(([x,y,...rgb]) => rgb.every((c,k) =>
      Math.abs(shot.data[(y*shot.width+x)*4+k] - c) < 80));
  }
  if (process.env.ART_CAPTURE) await page.screenshot({path:process.env.ART_CAPTURE});
  assert.ok(visible, 'public Mime on the bank opposite the mirror');
  assert.equal(await page.evaluate(() => raxDebug().focus), null);
  await page.evaluate(id => clearInterval(id), look);
  if (process.env.ART_CAPTURE) {
    const side = await page.evaluate(({x,y,z}) =>
      setInterval(() => raxLook({x:x-2.4,y,z:z-1,yaw:90,pitch:0}),16), POOL_PANEL);
    await page.waitForTimeout(850);
    await page.screenshot({path:process.env.ART_CAPTURE+'.stone.png'});
    await page.evaluate(id=>clearInterval(id),side);
  }
  await page.evaluate(({x,y,z,w}) => {
    raxSfx.wake();
    setInterval(() => raxLook({x:x-2,y,z:z+w/4,yaw:90,pitch:0}), 16);
  }, POOL_PANEL);
  await page.waitForFunction(() => raxDebug().focus === 'panel:pool-panel');
  const near = () => [...app.rooms.get(STAGE).sessions.values()].some(m =>
    m.look && Math.abs(m.look.x - (POOL_PANEL.x-2)) < .1);
  for (let i=0; !near() && i<100; i++) await page.waitForTimeout(100);
  assert.ok(near(), 'room received the drone position at the wall');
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
  other.send({ type:'look', x:POOL_PANEL.x-2, y:POOL_PANEL.y, z:0, yaw:90 });
  other.send({ type:'tower-station', station:'off' });
  await page.waitForFunction(() => !raxSfx.radios.has('tower'));
  assert.equal(reads,1,'the billboard and wall share one painting download');
  // The green centre matches the TV exactly. Only the bank mural
  // should show the red margins of a portrait or panoramic painting.
  for (const [width,height] of [[8,12],[16,6]]) {
    const probe = 'https://aesthetic.computer/media/paintings/test'+width+'.png';
    const img = new PNG({width,height});
    for (let y=0; y<height; y++) for (let x=0; x<width; x++) {
      const centre = Math.abs(x+.5-width/2)<4 && Math.abs(y+.5-height/2)<3;
      img.data.set(centre ? [0,255,0,255] : [255,0,0,255], 4*(width*y+x));
    }
    await page.route(probe, route => route.fulfill({headers,contentType:'image/png',body:PNG.sync.write(img)}));
    const result = await page.evaluate(async ({probe,cols,rows}) => {
      const {poolSlides,poolPiece} = await import('./pieces/pool-panel.mjs');
      const slides = poolSlides(async () => [probe]);
      let bank;
      for (let i=0; i<80 && !bank; i++) {
        bank = slides(0,cols,rows);
        if (!bank) await new Promise(resolve => setTimeout(resolve,25));
      }
      if (!bank) throw Error('Missing test slide');
      const pixels = new Uint8ClampedArray(bank.length);
      poolPiece({clock:()=>0}, slides).paint({screen:{width:cols,height:rows,pixels}});
      return { full:pixels.every((v,i) => v===[0,255,0,255][i%4]),
        margins:bank.some((v,i) => i%4===0 && v===255) };
    }, {probe,...POOL_PANEL});
    assert.deepEqual(result, {full:true,margins:true}, probe);
  }
  // Browsers may report Escape as a key, a pointer unlock, or both.
  for (const key of [true,false]) {
    await page.evaluate(() => document.querySelector('#game').requestPointerLock());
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
  console.log('Stone gallery, Pool Panel aim, dock, shared tuning, speaker position and shutdown passed.');
} finally {
  for (const ws of sockets) ws.close();
  await browser?.close();
  await app.close();
  await rm(stateDir,{recursive:true,force:true});
}
