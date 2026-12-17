// node rax/test/rejoin-browser.mjs
// Set RAX_BOWL_WRIST=attached to keep the wrist open through the same outage.
// Exercise the real client before and after the process holding its socket exits.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { setTimeout as delay } from 'node:timers/promises';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';
import { CFG, STAGE } from '../world.mjs';
import { WALK } from '../bowl-walk.mjs';
import { BowlPaintStore } from '../bowl-paint-store.mjs';

const stateDir = await mkdtemp(join(tmpdir(),'rax-rejoin-browser-'));
let app, browser, port = 0;
const errors = [];
const match = () => app.rooms.get(STAGE).match;
const body = () => match().seats.find(Boolean)?.player;
async function start() {
  app = createRaxServer({stateDir, guests:false, oneRoom:true,
    listHandles:async()=>[], resolveHandleColors:async()=>null,
    verifyIdentity:async token=>{
      match().now = () => Date.UTC(2026,11,13,0,0,59);
      // Hold the seat open long enough to see the interim camera.
      await delay(400);
      return {handle:token,sub:'test/'+token};
    }});
  await app.ready;
  app.server.listen(port,'127.0.0.1');
  await once(app.server,'listening');
  port = app.server.address().port;
}

try {
  const paint = new BowlPaintStore(stateDir);
  await paint.load();
  for (let x=0; x<1024; x+=32) paint.map.pixel(x,512,0xff3311,240);
  paint.map.finish();
  await paint.save();
  await start();
  browser = await chromium.launch({args:['--disable-webgl']});
  const page = await browser.newPage({viewport:{width:520,height:328}});
  page.on('pageerror',e=>errors.push(e.message));
  const requests = [], restored = [];
  page.on('request', req=>{if (req.url().includes('/bowl-paint/')) requests.push(req.url());});
  page.on('websocket', ws=>ws.on('framesent',({payload})=>{
    if (typeof payload !== 'string' || !payload.startsWith('{"type":"bowl-')) return;
    const message = JSON.parse(payload);
    if (message.type === 'bowl-restored') restored.push(message.snapshot);
    if (message.type === 'bowl-resume') errors.push('paint needed socket repair');
  }));
  page.setDefaultTimeout(20000);
  await page.addInitScript(()=>{
    Object.defineProperty(navigator,'gpu',{value:undefined});
    window.acTOKEN = 'testpilot';
    window.raxCamLog = [];
    window.poses = [];
    window.WebSocket = class extends WebSocket {
      constructor(...args) {
        super(...args);
        if (!new URL(this.url).pathname.endsWith('/play')) return;
        this.addEventListener('message', ({data})=>{
          if (typeof data !== 'string' || !data.startsWith('{"type":"snapshot"')) return;
          const p = JSON.parse(data).players.find(Boolean);
          if (p) poses.push([p.x,p.y,p.z,p.skyEntry]);
        });
      }
    };
  });
  const target = [0,WALK.y+CFG.eyeHeight,-15.4];
  const stable = () => page.waitForFunction(([x,y,z])=>{
    const p = window.raxDebug?.().player;
    return p && Math.hypot(p.x-x,p.y-y,p.z-z)<.005 && window.raxShown &&
      Math.hypot(raxShown[0]-x,raxShown[1]-y,raxShown[2]-z)<.02 && poses.length>5;
  },target);
  const facing = () => page.evaluate(()=>[raxDebug().yaw,raxDebug().pitch]);
  const verify = async label => {
    await stable();
    const frames = await page.evaluate(()=>({cameras:raxCamLog.map(r=>r[5]).filter(Number.isFinite),poses}));
    assert.ok(frames.poses.every(([x,y,z,sky])=>!sky && Math.hypot(x-target[0],y-target[1],z-target[2])<.005),
      label+' got a wrong body '+JSON.stringify(frames.poses.slice(0,3)));
    const high = Math.max(...frames.cameras), low = Math.min(...frames.cameras);
    assert.ok(frames.cameras.length && high <= target[1]+.15 && low >= target[1]-.15, label+' camera heights '+frames.cameras.slice(0,40));
    assert.deepEqual(await facing(),look);
    await page.waitForFunction(n=>document.querySelector('#game')?.raxStats?.pigment===n, paint.map.tiles.size);
    assert.deepEqual(requests,[],label+' re-downloaded verified paint');
    assert.deepEqual(errors,[]);
    console.log(label, frames.poses.length, 'positions', target, 'camera', low.toFixed(3), high.toFixed(3), 'look', look);
  };
  await page.goto('http://127.0.0.1:'+port+'/?debug&grain=0');
  await page.waitForFunction(()=>window.poses?.some(p=>p[3]) && !poses.at(-1)[3] && window.raxDebug?.().player?.y < 3);
  assert.ok(!body().skyEntry);
  Object.assign(body(),{x:target[0],y:target[1],z:target[2],onGround:true,vx:0,vy:0,vz:0});
  await stable();
  await page.evaluate(()=>raxLook({yaw:137,pitch:-21}));
  await page.waitForFunction(()=>raxDebug().player?.yaw===137);
  const look = await facing();
  assert.equal(restored.length,1);
  assert.ok(requests.length>1,'a first visit downloads the surface');
  requests.length = 0;
  console.log('new arrival dropped, moved to the walkway');
  await page.reload();
  await verify('reload');
  const wrist = process.env.RAX_BOWL_WRIST==='attached';
  const raised = () => page.waitForFunction(()=>raxDebug().wristOpen && raxDebug().wristTab==='xyz');
  if (wrist) {
    await page.keyboard.press('Tab');
    await raised();
  }
  await page.evaluate(()=>{ raxCamLog.length=0; poses.length=0; });
  await app.announceShutdown(150);
  await app.close();
  app = null;
  await start();
  for (let i=0; i<300 && !app.rooms.get(STAGE)?.match.count; i++) await delay(50);
  assert.equal(app.rooms.get(STAGE)?.match.count,1);
  await page.waitForFunction(n=>window.poses?.length>n+5,await page.evaluate(()=>poses.length));
  await verify('server restart');
  if (wrist) await raised();
  // This tab has the new server's paint in memory. Its IndexedDB record
  // still belongs to the previous process when another player paints.
  match().bowlPaint.pixel(512,512,0x123456,255);
  match().bowlPaint.finish();
  await page.reload();
  await stable();
  assert.equal(requests.length,1);
  assert.match(requests.pop(),/\/since\/1\/2$/);
  await verify('first edit after restart');
  if (wrist) await raised();
  assert.equal(restored.length,4);
  assert.equal(restored[0],restored[1]);
  assert.notEqual(restored[1],restored[2],'the paint addresses changed with the server');
  assert.equal(restored[2].split('/')[2],restored[3].split('/')[2]);
  await page.reload();
  await verify('reload after patch');
  assert.equal(restored[3],restored[4]);
  // The open tab can get the live wash, but the disk copy is still dry.
  match().bowlPaint.weather();
  match().bowlPaint.weather();
  await page.reload();
  await verify('two missed waves');
  assert.ok(restored[5]?.endsWith('/4'));
  // The server still holds the pre-wave checkpoint. A later visitor
  // with the weathered version can fetch a patch against revision four.
  match().bowlPaint.pixel(512,512,0x33bb99,255);
  match().bowlPaint.finish();
  await page.reload();
  await stable();
  assert.equal(requests.length,1);
  assert.match(requests.pop(),/\/since\/4\/5$/);
  await verify('one edit after the waves');
  assert.ok(restored[6]?.endsWith('/5'));
  if (wrist) {
    await raised();
    console.log('Wrist view stayed on the XYZ tab');
  }
  console.log('No paint downloads on reload, reconnect or missed waves, one patch per edit');
} finally {
  await browser?.close();
  await app?.close();
  await rm(stateDir,{recursive:true,force:true});
}
