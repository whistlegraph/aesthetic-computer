// A physical controller, its moving LCD, chase, boost, jump, return, release.
import assert from 'node:assert/strict';
import {once} from 'node:events';
import {setTimeout as delay} from 'node:timers/promises';
import {join} from 'node:path';
import {chromium} from 'playwright';
import { phoneInput } from './phone-input.mjs';
import {createRaxServer} from '../server.mjs';
import {STAGE,FOCUSED_BOWL,CFG} from '../world.mjs';
import {tide, voyage} from '../bowl-ship.mjs';
import {rcBed} from '../rc-cars.mjs';
const open=process.env.RAX_BOWL_MODE==='open';
const clock=Date.now, shift=Math.round(1000*(90-tide(clock()/1000).age));
Date.now=()=>clock()+shift;
const gl=!!process.env.RAX_GL, phone=!!process.env.RAX_PHONE;
const guest=open && !phone;
const app=createRaxServer({guests:false,guestPlay:true,keeper:'host',defaultBowlMode:open?'open':FOCUSED_BOWL,listHandles:async()=>[],
  verifyIdentity:async handle=>({handle,sub:'test:'+handle}),resolveHandleColors:async()=>null});
let browser,page;
const capture=process.env.ART_CAPTURE;
const snap=async name=>{if(capture) await page.screenshot({path:join(capture,(gl?'gl-':'')+'rc-'+name+'.png')});};
try {
  await app.ready;
  app.server.listen(0,'127.0.0.1');
  await once(app.server,'listening');
  const base='http://127.0.0.1:'+app.server.address().port;
  const channel=process.env.RAX_CHROME_CHANNEL || undefined;
  const args=!gl ? ['--disable-webgl'] : channel && process.platform==='linux'
    ? ['--enable-gpu','--use-angle=gl','--ignore-gpu-blocklist']
    : ['--enable-unsafe-swiftshader','--use-angle=swiftshader'];
  browser=await chromium.launch({channel,args});
  page=await browser.newPage({isMobile:phone,...(phone && phoneInput),viewport:phone?{width:390,height:844}:gl?{width:560,height:350}:{width:920,height:550}});
  const errors=[];
  page.on('pageerror',e=>{errors.push(e.message);console.error(e.stack);});
  page.on('console',e=>{if(e.type()==='error' && !e.text().includes('Failed to load resource')) {
    errors.push(e.text().slice(0,450)); console.error(errors.at(-1));
  }});
  await page.addInitScript(guest=>{
    if (!guest) window.acTOKEN='rose';
    window.RTCPeerConnection=undefined;
    window.pad={id:'Standard Gamepad',index:0,connected:true,mapping:'standard',axes:[0,0,0,0],
      buttons:Array.from({length:17},()=>({pressed:false,value:0}))};
    window.padOn=false;
    Object.defineProperty(navigator,'getGamepads',{value:()=>window.padOn?[window.pad]:[]});
  },guest);
  page.setDefaultTimeout(gl?60000:10000);
  await page.route('**/*',r=>r.request().url().startsWith(base) ? r.continue() : r.abort());
  await page.goto(base+'/~rc?debug&grain=0&lens=0'+(gl?'&gl=1&pixel=4&fovea=0':''));
  await page.waitForFunction(()=>window.raxDebug?.().seat>=0 && raxDebug().player && raxDebug().rc);
  await page.evaluate(()=>document.querySelector('#game').setAttribute('data-inspect-hud',''));
  const m=app.rooms.get(STAGE).match;
  const id=await page.evaluate(()=>raxDebug().seat), seat=m.seats[id];
  assert.equal(m.rc.cars.length,1);
  assert.equal(await page.evaluate(()=>raxDebug().rc.cars.length),1);
  assert.equal(!!seat.trial,guest);
  // The address walks from the normal spawn without claiming a remote,
  // switching bowl modes or replacing the player's seat.
  await page.waitForFunction(()=>raxDebug().rc.near!=null && !raxDebug().walkingToPoint);
  await page.waitForTimeout(500);
  assert.equal(m.focusedBowl,!open);
  assert.equal(seat.player.remote,undefined);
  assert.match(await page.locator('#game').getAttribute('aria-label'),/RC remote nearby/);
  assert.ok(await page.evaluate(()=>rax.state().nearby.some(o=>o.id==='rc-remote-'+raxDebug().rc.near)));
  const car=m.rc.cars[await page.evaluate(()=>raxDebug().rc.near)];
  const checkChase=async()=>{
    await page.waitForFunction(()=>document.querySelector('#game').raxStats.rc?.chase);
    assert.equal(seat.player.rcDrive,true);
    assert.match(await page.locator('#game').getAttribute('aria-label'),/RC car/);
    const regions=await page.evaluate(()=>document.querySelector('#game').raxStats.hudRegions);
    const readout=regions.filter(r=>r.id==='rc-speed' || r.id==='rc-controls');
    assert.equal(readout.length,phone?1:2);
    for (const other of regions.filter(r=>['trial-handle','portrait','handle','connection'].includes(r.id)))
      for (const r of readout) assert.ok(r.x>=other.x+other.w || r.x+r.w<=other.x ||
        r.y>=other.y+other.h || r.y+r.h<=other.y,r.id+' overlaps '+other.id);
  };
  // Read the actual 60 Hz simulation. A software GL frame can be longer
  // than an entire jump, even when the same inputs and poses are correct.
  let tookOff=false,powered=false;
  const step=m.rc.step.bind(m.rc);
  m.rc.step=(...args)=>{
    step(...args);
    if (car.owner===id && car.boost && Math.hypot(car.vx,car.vz)>3) powered=true;
    if (car.owner===id && car.cool>0 && car.air) tookOff=true;
  };
  const until=async fn=>{
    for(let i=0;i<(gl?1500:400);i++){
      if(fn()) return;
      await delay(20);
    }
    assert.fail(JSON.stringify({test:String(fn),car,driver:seat.player.rcDrive}));
  };
  const stand=(x,z)=>{
    if (!open) assert.ok(voyage(m.now()/1000,true).wash.pool.dry);
    Object.assign(seat.player,{x,z,y:rcBed(x,z)+CFG.eyeHeight,yaw:0,pitch:-12,skyEntry:false,vx:0,vy:0,vz:0,onGround:true,swimming:false});
  };
  const place=async()=>{
    stand(car.rx,car.rz-1.12);
    await page.evaluate(()=>rax.look({yaw:0,pitch:-8}));
    await page.waitForFunction(n=>raxDebug().rc.near===n,car.id);
  };
  if (phone) {
    const cdp=await page.context().newCDPSession(page);
    const point=async name=>{
      const c=await page.waitForFunction(n=>raxDebug().touchButtons.find(b=>b.name===n),name);
      const {x,y,w,h}=await c.jsonValue();
      return {x:x+w/2,y:y+h/2};
    };
    const tap=async(name,ms=90)=>{
      await cdp.send('Input.dispatchTouchEvent',{type:'touchStart',touchPoints:[await point(name)]});
      await page.waitForTimeout(ms);
      await cdp.send('Input.dispatchTouchEvent',{type:'touchEnd',touchPoints:[]});
    };
    await page.touchscreen.tap(78,220);
    await page.waitForTimeout(350);
    console.log('touch',await page.evaluate(()=>raxDebug().touchButtons.map(b=>b.name)));
    await snap('phone-found');
    await tap('take');
    await page.waitForFunction(()=>document.querySelector('#game').raxStats?.rc?.feed>=2);
    assert.equal(car.owner,id);
    await snap('phone-hand');
    await tap('drive');
    await checkChase();
    await snap('phone-race');
    await tap('boost',500);
    await until(()=>powered);
    await tap('jump',100);
    await until(()=>tookOff);
    await tap('back');
    await page.waitForFunction(()=>!raxDebug().rc.driving && document.querySelector('#game').raxStats.rc?.focus===0);
    await tap('drop');
    await page.waitForFunction(()=>raxDebug().rc.remote==null);
    assert.equal(car.owner,-1);
    stand(1.8,-7.5);
    await page.waitForFunction(()=>raxDebug().rc.near==null && raxDebug().player.x>1);
    await tap('build');
    await page.waitForFunction(()=>document.querySelector('#game').raxStats?.radial?.items?.includes('$berz'));
    await snap('phone-build');
    await page.touchscreen.tap(195,272);
    await page.waitForFunction(()=>rax.state().nearby.some(s=>s.name.includes('$berz')));
    console.log('touch buttons, driving and KidLisp in portrait passed');
  } else {
    if (!gl) await snap('found');
    await page.keyboard.press('KeyX');
    await page.waitForFunction(()=>document.querySelector('#game').raxStats?.rc?.feed>=2);
    assert.equal(car.owner,id);
    await snap('screen');
    await page.keyboard.press('KeyF');
    await checkChase();
    await snap('chase');
    const start={x:car.x,z:car.z};
    await page.keyboard.down('w');
    await page.keyboard.down('d');
    await page.keyboard.down('Shift');
    await until(()=>powered && Math.hypot(car.x-start.x,car.z-start.z)>.3);
    await page.keyboard.press('Space');
    await until(()=>tookOff);
    if(!gl) await page.waitForFunction(n=>raxDebug().rc.cars[n].air,car.id);
    if (!gl) await snap('jump');
    await page.keyboard.up('w');
    await page.keyboard.up('d');
    await page.keyboard.up('Shift');
    if (!gl) {
      // Point out from the court. Throttle alone must carry the car up and
      // back in, with the chase camera still following the same driver.
      await until(()=>!car.air);
      Object.assign(car,{x:0,y:0,z:-6,yaw:Math.PI,vx:0,vy:0,vz:-12});
      await page.keyboard.down('w');
      await until(()=>car.pipe && car.y>5);
      await page.waitForFunction(()=>raxDebug().rc.cars[0].air);
      await snap('lip');
      await until(()=>!car.air && car.z>-12 && car.vz>0);
      await page.keyboard.up('w');
      assert.equal(seat.player.rcDrive,true);
    }
    const back=async key=>{
      await page.keyboard.press(key);
      await page.waitForFunction(()=>!raxDebug().rc.driving && document.querySelector('#game').raxStats.rc?.focus===0);
      assert.equal(seat.player.remote,car.id);
      assert.ok(await page.evaluate(()=>raxDebug().sheetOpen));
    };
    await back('KeyB');
    if (!gl) await snap('back');
    if (!gl) {
      for(const key of ['Backspace','Escape']) {
        await page.keyboard.press('KeyF');
        await page.waitForFunction(()=>document.querySelector('#game').raxStats.rc?.chase);
        await back(key);
      }
      await page.keyboard.press('KeyX');
      await page.waitForFunction(()=>raxDebug().rc.remote==null);
      assert.equal(car.owner,-1);
      await place();
      await page.keyboard.press('KeyY');
      await page.waitForFunction(n=>raxDebug().rc.remote===n,car.id);
      assert.ok(!(await page.evaluate(()=>document.querySelector('#game').raxStats.radial)));
      await page.evaluate(()=>{window.padOn=true;});
      const button=async n=>{
        for (const on of [true,false]) {
          await page.evaluate(([id,on])=>{Object.assign(window.pad.buttons[id],{pressed:on,value:Number(on)});},[n,on]);
          await page.waitForTimeout(210);
        }
      };
      await page.waitForTimeout(300);
      await button(7);
      await page.waitForFunction(()=>raxDebug().rc.driving);
      await button(1);
      await page.waitForFunction(()=>!raxDebug().rc.driving);
      await button(2);
      await page.waitForFunction(()=>raxDebug().rc.remote==null);
      assert.equal(car.owner,-1);
    }
  }
  assert.equal(seat,m.seats[id]);
  assert.deepEqual(errors,[]);
  console.log('RC browser passed',await page.evaluate(()=>{const s=document.querySelector('#game').raxStats; return [s.backend,s.rc.feed];}));
} catch(e) {
  await snap('failure').catch(()=>{});
  console.error(await page?.evaluate(()=>{const d=window.raxDebug?.(),s=document.querySelector('#game')?.raxStats;return [d?.player,d?.rc?.remote,d?.rc?.near,d?.rc?.driving,s?.rc,s?.backend,d?.sheetOpen];}).catch(()=>{}));
  throw e;
} finally {
  await browser?.close();
  await app.close();
}
