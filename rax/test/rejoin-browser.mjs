// node rax/test/rejoin-browser.mjs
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
  await start();
  browser = await chromium.launch({args:['--disable-webgl']});
  const page = await browser.newPage({viewport:{width:520,height:328}});
  page.on('pageerror',e=>errors.push(e.message));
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
    assert.deepEqual(errors,[]);
    console.log(label, frames.poses.length, 'positions', target, 'camera', low.toFixed(3), high.toFixed(3), 'look', look);
  };
  await page.goto('http://127.0.0.1:'+port+'/?debug&grain=0');
  await page.waitForFunction(()=>window.poses?.some(p=>p[3]) && !poses.at(-1)[3] && window.raxDebug?.().player?.y < 3);
  assert.ok(!body().skyEntry);
  Object.assign(body(),{x:target[0],y:target[1],z:target[2],onGround:true,vx:0,vy:0,vz:0});
  await stable();
  const look = await facing();
  console.log('new arrival dropped, moved to the walkway');
  await page.reload();
  await verify('reload');
  await page.evaluate(()=>{ raxCamLog.length=0; poses.length=0; });
  await app.announceShutdown(150);
  await app.close();
  app = null;
  await start();
  for (let i=0; i<300 && !app.rooms.get(STAGE)?.match.count; i++) await delay(50);
  assert.equal(app.rooms.get(STAGE)?.match.count,1);
  await page.waitForFunction(n=>window.poses?.length>n+5,await page.evaluate(()=>poses.length));
  await verify('server restart');
  await page.reload();
  await verify('reload after restart');
} finally {
  await browser?.close();
  await app?.close();
  await rm(stateDir,{recursive:true,force:true});
}
