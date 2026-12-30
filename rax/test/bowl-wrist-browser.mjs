// Launch with the real client, then exercise the optional equipment in the same room.
import { scrollCamera } from './camera-wheel.mjs';
import assert from 'node:assert/strict';
import {once} from 'node:events';
import {mkdtemp,rm} from 'node:fs/promises';
import {tmpdir} from 'node:os';
import {join} from 'node:path';
import {chromium} from 'playwright';
import {createRaxServer} from '../server.mjs';
import {STAGE} from '../world.mjs';

const stateDir=await mkdtemp(join(tmpdir(),'rax-wrist-'));
delete process.env.RAX_BOWL_WRIST;
const app=createRaxServer({enableRC:true, stateDir,guests:true,listHandles:async()=>['tester'],
  verifyIdentity:async token=>({handle:token,sub:'account:'+token})});
let browser;
try {
  await app.ready;
  app.server.listen(0,'127.0.0.1');
  await once(app.server,'listening');
  const channel=process.env.RAX_CHROME_CHANNEL || undefined;
  browser=await chromium.launch({channel,args:channel && process.platform==='linux'
    ? ['--enable-gpu','--use-angle=gl','--ignore-gpu-blocklist'] : ['--enable-unsafe-swiftshader']});
  const page=await browser.newPage({viewport:{width:640,height:400}});
  const errors=[];
  page.on('pageerror',e=>errors.push(e.message));
  await page.addInitScript(()=>{ window.acTOKEN='tester'; });
  await page.goto('http://127.0.0.1:'+app.server.address().port+'/?debug&gl=1');
  const wait=fn=>page.waitForFunction(fn,null,{timeout:45000});
  await wait(()=>window.raxDebug?.()?.seat>=0 && window.rax?.state().you.x!=null);
  const seat=await page.evaluate(()=>window.raxDebug().seat);
  const match=app.rooms.get(STAGE).match;
  assert.equal(match.wristMode,'pickup');
  match.now=()=>Date.UTC(2026,11,13,0,1,30);
  await wait(()=>raxDebug().povkite && raxDebug().third && raxDebug().deviceProgress===1);
  assert.ok([...app.rooms.get(STAGE).sessions.values()].some(m=>m.seat===seat && m.handle==='tester'));
  await page.mouse.click(320,200);
  const first=async()=>{
    await page.waitForTimeout(450);
    const values=await page.evaluate(()=>{
      const d=window.raxDebug();
      return [d.seat,d.wristEquipped,d.third,d.wristOpen,d.deviceProgress];
    });
    assert.deepEqual(values,[seat,false,false,false,0]);
  };
  await page.mouse.wheel(0,-120);
  await wait(()=>!raxDebug().third && !raxDebug().deviceProgress);
  await page.keyboard.press('KeyV');
  await page.mouse.wheel(0,-120);
  await wait(()=>window.raxDebug().fov>1.1);
  await first();
  await page.mouse.wheel(0,120);
  await wait(()=>window.raxDebug().fov<1.02);
  await first();
  console.log('Wheel up zooms in and wheel down returns to the eye.');
  await page.keyboard.press('Tab');
  await first();
  console.log('V, zoom and Tab leave the empty wrist alone.');
  const flyKite=async()=>{
    await page.mouse.wheel(0,100);
    await wait(()=>raxDebug().povkite && raxDebug().third && raxDebug().deviceProgress===1);
    assert.equal(await page.evaluate(()=>raxDebug().wristOpen),false);
    assert.deepEqual(match.devices,[]);
  };
  await flyKite();
  assert.ok(!match.items.has('bowl-wrist'));
  const random=match.random;
  match.random=()=>0;
  match.washWrist(10);
  match.random=random;
  match.driftAshore(8);
  const item=match.items.get('bowl-wrist');
  const p=match.seats[seat].player;
  await page.evaluate(()=>{
    window.fitCues=[];
    const device=raxSfx.device.bind(raxSfx);
    raxSfx.device=(cue,...args)=>{fitCues.push(cue); device(cue,...args);};
  });
  Object.assign(item,{x:p.x,z:p.z,y:0});
  await wait(()=>window.raxDebug().wristEquipped);
  assert.equal(item.wearer,seat);
  await wait(()=>!raxDebug().third && !raxDebug().povkite && !raxDebug().deviceProgress);
  if(process.env.PAX_CAPTURE) {
    for (const n of [8,18,28]) {
      await page.waitForFunction(n=>(raxDebug().tabFit || 55)>=n,n);
      await page.screenshot({path:process.env.PAX_CAPTURE+'fit'+n+'.png'});
    }
  }
  await wait(()=>!raxDebug().tabFit);
  const {takeoffCards}=await import('../device.mjs');
  assert.deepEqual(await page.evaluate(()=>fitCues.slice(0,4)),takeoffCards.slice(0,4).map(card=>card.cue));
  await page.keyboard.press('Tab');
  await wait(()=>window.raxDebug().wristOpen);
  await page.keyboard.press('Tab');
  await wait(()=>!window.raxDebug().wristOpen);
  // Stand beside a remote. Y takes it without switching view. X drops
  // the remote first, then the wrist even with that remote still in reach.
  const car=match.rc.cars[0];
  Object.assign(match.seats[seat].player,{x:car.rx*1.2,z:car.rz*1.2,vx:0,vz:0});
  await wait(()=>raxDebug().rc?.near===0);
  for (const key of ['KeyV','KeyY']) {
    await page.keyboard.press(key);
    await page.waitForTimeout(400);
    assert.equal(await page.evaluate(()=>raxDebug().third),false);
  }
  await wait(()=>raxDebug().rc?.remote===0);
  await page.keyboard.press('KeyX');
  await wait(()=>raxDebug().rc?.near===0 && raxDebug().wristEquipped);
  await scrollCamera(page);
  await wait(()=>raxDebug().third && raxDebug().deviceProgress>.9);
  await scrollCamera(page, false);
  await wait(()=>!raxDebug().third && raxDebug().deviceProgress<.01);
  await scrollCamera(page);
  await wait(()=>raxDebug().third && raxDebug().deviceProgress>.9);
  await page.keyboard.down('KeyX');
  await wait(()=>window.raxDebug().paxPull>5);
  if(process.env.PAX_CAPTURE) {
    for (const n of [15,26,37]) {
      await page.waitForFunction(n=>(raxDebug().paxPull || 55)>=n,n);
      await page.screenshot({path:process.env.PAX_CAPTURE+n+'.png'});
    }
  }
  await wait(()=>!window.raxDebug().wristEquipped);
  await page.keyboard.up('KeyX');
  await first();
  assert.equal(item.wearer,-1);
  await flyKite();
  await page.mouse.wheel(0,-100);
  await wait(()=>!raxDebug().deviceProgress);
  await first();
  assert.deepEqual(errors,[]);
  console.log('Pickup stows the kite and enables the wrist. After X the kite flies again.');
} finally {
  await browser?.close();
  await app.close();
  await rm(stateDir,{recursive:true,force:true});
}
