// Use the real client, server and prediction clock for the last part
// of a drain, then jump through the returned trampoline.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';
import { STAGE, CFG } from '../world.mjs';
import { SKYLIGHT, WASH_END, tide } from '../bowl-ship.mjs';

const dir=await mkdtemp(join(tmpdir(),'rax-skylight-'));
const clock=Date.now;
const epoch=Date.UTC(2026,11,13);
const start=clock();
Date.now=()=>epoch+(SKYLIGHT.start-11)*1000+clock()-start;
const app=createRaxServer({stateDir:dir,guests:true,defaultBowlMode:'open',listHandles:async()=>['swimmer'],
  ballVoice:{get:async()=>null}, verifyIdentity:async token=>({handle:token,sub:'test:'+token})});
let browser;
try {
  await app.ready;
  app.server.listen(0,'127.0.0.1');
  await once(app.server,'listening');
  browser=await chromium.launch({args:['--disable-webgl']});
  const page=await browser.newPage({viewport:{width:720,height:450}});
  const errors=[];
  page.on('pageerror',e=>errors.push(e.message));
  await page.route('**/*',route=>route.request().url().startsWith('http://127.0.0.1:') ? route.continue() : route.abort());
  await page.addInitScript(()=>{ window.acTOKEN='swimmer'; window.RTCPeerConnection=undefined; });
  await page.goto('http://127.0.0.1:'+app.server.address().port+'/?debug&grain=0&lens=0');
  await page.waitForFunction(()=>window.raxDebug?.().seat>=0 && raxDebug().player);
  const seat=await page.evaluate(()=>raxDebug().seat);
  const m=app.rooms.get(STAGE).match;
  const player=()=>m.seats[seat].player;
  await page.exposeFunction('serverMat',()=>!!player().trampoline);
  await page.exposeFunction('drained',()=>tide(m.now()/1000).age>WASH_END);
  await page.evaluate(()=>raxLook({yaw:0,pitch:0}));
  const shot=async name=>{
    if (process.env.RAX_SKYLIGHT_CAPTURE) await page.screenshot({path:join(process.env.RAX_SKYLIGHT_CAPTURE,name+'.png')});
  };
  Object.assign(player(),{x:0,y:CFG.eyeHeight,z:0,vx:0,vy:0,vz:0,yaw:0,pitch:0,
    onGround:true,skyEntry:false,life:player().life+1});
  await page.waitForFunction(()=>serverMat());
  assert.ok(tide(m.now()/1000).age<SKYLIGHT.start);
  await page.waitForFunction(()=>raxDebug().player.y < -1.65);
  assert.ok(player().swimming && !player().seaTicks);
  await page.waitForFunction(()=>document.querySelector('#game').ariaLabel?.includes('circle of light'));
  await shot('inside');
  await page.keyboard.down('Shift');
  await page.waitForFunction(()=>raxDebug().player.y < -2.7);
  await page.keyboard.up('Shift');
  await page.keyboard.down('KeyW');
  await page.waitForFunction(()=>Math.hypot(raxDebug().player.x,raxDebug().player.z)>4.4);
  await page.keyboard.up('KeyW');
  await shot('outside');
  await page.keyboard.press('Space');
  await page.keyboard.down('KeyS');
  await page.waitForFunction(()=>Math.hypot(raxDebug().player.x,raxDebug().player.z)<1.5);
  await page.keyboard.up('KeyS');
  await page.waitForFunction(()=>drained());
  assert.ok(player().alive && player().skylight && player().swimming);
  await shot('closed');
  await page.keyboard.press('Space');
  await page.waitForFunction(()=>raxDebug().player.y>2.5);
  await page.waitForFunction(()=>serverMat());
  assert.ok(player().alive && !player().skylight && !player().swimming);
  await shot('back');
  assert.deepEqual(errors,[]);
  console.log('Entered on the drain, dived, swam back and jumped onto the returned mat.');
} finally {
  await browser?.close();
  await app.close();
  Date.now=clock;
  await rm(dir,{recursive:true,force:true});
}
