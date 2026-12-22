// Y and a $code should work on the public water even when Aesel is offline.
import assert from 'node:assert/strict';
import {once} from 'node:events';
import {mkdtemp, rm} from 'node:fs/promises';
import {tmpdir} from 'node:os';
import {join} from 'node:path';
import {chromium} from 'playwright';
import {createRaxServer} from '../server.mjs';
import {STAGE,FOCUSED_BOWL} from '../world.mjs';
import {tide,voyage,bowlSurface} from '../bowl-ship.mjs';
const clock=Date.now, shift=Math.round(1000*(67-tide(clock()/1000).age));
Date.now=()=>clock()+shift;
const dir=await mkdtemp(join(tmpdir(),'rax-studio-'));
const app=createRaxServer({guests:true,keeper:'host',stateDir:dir,defaultBowlMode:FOCUSED_BOWL,listHandles:async()=>[],
  verifyIdentity:async handle=>({handle,sub:'test:'+handle}),resolveHandleColors:async()=>null});
let browser;
try {
  await app.ready;
  app.server.listen(0,'127.0.0.1');
  await once(app.server,'listening');
  const base='http://127.0.0.1:'+app.server.address().port;
  browser=await chromium.launch({args:['--disable-webgl']});
  const capture=process.env.ART_CAPTURE, page=await browser.newPage({viewport:{width:840,height:520}});
  const errors=[];
  const snap=async name=>{if(capture) await page.screenshot({path:join(capture,'studio-'+name+'.png')});};
  page.on('pageerror',e=>{errors.push(e.message);console.error(e.stack);});
  await page.addInitScript(()=>{window.acTOKEN='rose';window.RTCPeerConnection=undefined;});
  page.on('console',e=>{if(e.type()==='error') console.log(e.text().slice(0,350));});
  page.setDefaultTimeout(10000);
  await page.route('**/*',r=>r.request().url().startsWith(base) ? r.continue() : r.abort());
  await page.goto(base+'/?debug&grain=0&lens=0');
  await page.waitForFunction(()=>window.raxDebug?.().seat>=0 && raxDebug().player);
  const m=app.rooms.get(STAGE).match;
  const id=await page.evaluate(()=>raxDebug().seat), seat=m.seats[id];
  const y=bowlSurface(voyage(m.now()/1000,true).wash,0,-8.8)+.48;
  Object.assign(seat.player,{x:0,z:-8.8,y,yaw:0,pitch:0,skyEntry:false,vx:0,vy:0,vz:0,onGround:false,swimming:true});
  await page.waitForFunction(()=>raxDebug().player.z<-8);
  await page.evaluate(()=>rax.look({yaw:0,pitch:-9}));
  await page.waitForTimeout(350);
  await snap('entry');
  await page.keyboard.press('KeyY');
  await page.waitForFunction(()=>document.querySelector('#game').raxStats?.radial?.items?.includes('$berz'));
  await snap('menu');
  await page.keyboard.type('$berz');
  await page.keyboard.press('Enter');
  await page.waitForFunction(()=>rax.state().nearby.some(s=>s.name.includes('$berz')));
  await page.waitForTimeout(600);
  await snap('creation');
  m.bowlPaint.line({x:0,z:0},{x:1,z:1},.5,0xff3377,255);
  await page.waitForFunction(()=>document.querySelector('#game').raxStats?.pigment>0);
  const clear=await fetch(base+'/raxbowl/clear-paint',{method:'POST',body:JSON.stringify({action:'clear-paint'}),
    headers:{authorization:'Bearer host','content-type':'application/json'}});
  assert.equal(clear.status,200);
  await page.waitForFunction(()=>document.querySelector('#game').raxStats?.clearingPaint);
  await page.waitForTimeout(450);
  await snap('clear');
  await page.waitForFunction(()=>{const s=document.querySelector('#game').raxStats;return !s?.clearingPaint && s?.pigment===0;});
  assert.equal(seat,m.seats[id]);
  assert.deepEqual(errors,[]);
  console.log('Y, custom $code, live paint clear and same seat passed');
} finally {
  await browser?.close();
  await app.close();
  await rm(dir,{recursive:true,force:true});
}
