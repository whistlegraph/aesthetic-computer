// Start at the normal spawn, walk to the north rim and play a full
// sequence. RAX_PHONE=1 uses two thumbs, RAX_PAD=1 a standard gamepad.
import assert from 'node:assert/strict';
import {once} from 'node:events';
import {join} from 'node:path';
import {setTimeout as delay} from 'node:timers/promises';
import {chromium} from 'playwright';
import {phoneInput} from './phone-input.mjs';
import {createRaxServer} from '../server.mjs';
import {STAGE,FOCUSED_BOWL} from '../world.mjs';
import {tide} from '../bowl-ship.mjs';
import {HIGH_BAR,swingPower} from '../high-bar.mjs';

const open=process.env.RAX_BOWL_MODE==='open';
const phone=!!process.env.RAX_PHONE, pad=!!process.env.RAX_PAD;
const guest=!!process.env.RAX_GUEST || (open && !phone), gl=!!process.env.RAX_GL;
const name=(open?'open':'focus')+'-'+(phone?'touch':pad?'pad':'keys');
const clock=Date.now, shift=Math.round(1000*((open?91:32)-tide(clock()/1000).age));
Date.now=()=>clock()+shift;
const app=createRaxServer({guests:false,guestPlay:true,keeper:'host',defaultBowlMode:open?'open':FOCUSED_BOWL,
  listHandles:async()=>[],verifyIdentity:async handle=>({handle,sub:'test:'+handle}),resolveHandleColors:async()=>null});
let browser,page;
const shot=async part=>{
  if (process.env.ART_CAPTURE)
    await page.screenshot({path:join(process.env.ART_CAPTURE,'highbar-'+name+'-'+part+'.png')});
};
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
  page=await browser.newPage({isMobile:phone,...(phone && phoneInput),
    viewport:phone ? {width:390,height:844} : {width:920,height:560}});
  const errors=[];
  page.on('pageerror',e=>errors.push(e.message));
  page.on('console',e=>{
    if (e.type()==='error' && !e.text().includes('Failed to load resource')) errors.push(e.text().slice(0,350));
  });
  await page.route('**/*',r=>r.request().url().startsWith(base) ? r.continue() : r.abort());
  await page.addInitScript(guest=>{
    if (!guest) window.acTOKEN='rose';
    window.RTCPeerConnection=undefined;
    window.pad={id:'Xbox Wireless Controller',index:0,connected:true,mapping:'standard',axes:[0,0,0,0],
      buttons:Array.from({length:17},()=>({pressed:false,value:0}))};
    Object.defineProperty(navigator,'getGamepads',{value:()=>window.padOn?[window.pad]:[]});
  },guest);
  await page.goto(base+'/~highbar?debug&grain=0&lens=0'+(gl?'&gl=1&pixel=2&fovea=0':''));
  await page.waitForFunction(()=>window.raxDebug?.().seat>=0 && raxDebug().player);
  await page.evaluate(()=>document.querySelector('#game').setAttribute('data-inspect-hud',''));
  const match=app.rooms.get(STAGE).match;
  const id=await page.evaluate(()=>raxDebug().seat), seat=match.seats[id];
  assert.equal(match.focusedBowl,!open);
  assert.equal(!!seat.trial,guest);
  await page.waitForFunction(()=>raxDebug().barReach && !raxDebug().walkingToPoint);
  await delay(350);
  assert.ok(!seat.player.highBar);
  assert.ok(await page.evaluate(()=>rax.state().nearby.some(o=>o.id==='highbar')));
  const canvas=page.locator('#game');
  assert.match(await canvas.getAttribute('aria-label'),/High bar.*catch/);
  const cdp=await page.context().newCDPSession(page);
  const touch=(type,...touchPoints)=>cdp.send('Input.dispatchTouchEvent',{type,touchPoints});
  let home,thumb,held;
  if (phone) {
    if (!await page.evaluate(()=>raxDebug().touchPad?.home)) await page.touchscreen.tap(70,220);
    home=await (await page.waitForFunction(()=>raxDebug().touchPad?.home)).jsonValue();
  }
  if (pad) {
    await page.evaluate(()=>window.padOn=true);
    await delay(350);
  }
  const jump=async()=>{
    if (phone) {
      const button=await page.evaluate(()=>raxDebug().touchButtons.find(b=>b.name==='jump'));
      const point={x:button.x+button.w/2,y:button.y+button.h/2,id:2};
      await touch('touchStart',...(thumb ? [thumb,point] : [point]));
      await delay(90);
      await touch('touchEnd');
      thumb=null;
    } else if (pad) {
      for (const pressed of [true,false]) {
        await page.evaluate(pressed=>Object.assign(window.pad.buttons[0],{pressed,value:+pressed}),pressed);
        await delay(110);
      }
    } else await page.keyboard.press('Space');
  };
  const push=async (dir,side=0)=>{
    if (phone) {
      if (!dir && !side) {
        if (thumb) await touch('touchEnd');
        thumb=null;
        return;
      }
      if (!thumb) await touch('touchStart',{x:home.x,y:home.y,id:1});
      thumb={x:home.x+side*home.r,y:home.y-dir*home.r,id:1};
      await touch('touchMove',thumb);
    } else if (pad) await page.evaluate(([dir,side])=>{
      window.pad.axes[0]=side; window.pad.axes[1]=-dir;
    },[dir,side]);
    else {
      if (held) await page.keyboard.up(held);
      held=side ? (side>0 ? 'd' : 'a') : dir ? (dir>0 ? 'w' : 's') : null;
      if (held) await page.keyboard.down(held);
    }
  };
  const until=async fn=>{
    const start=clock();
    while (clock()-start<16000) {
      if (await fn()) return;
      await delay(12);
    }
    assert.fail(JSON.stringify({wait:String(fn),p:seat.player,errors}));
  };
  const button=async (name,pressed)=>{
    if (phone) {
      if (!pressed) return touch('touchEnd');
      const b=await page.evaluate(name=>raxDebug().touchButtons.find(b=>b.name===name),name);
      await touch('touchStart',{x:b.x+b.w/2,y:b.y+b.h/2,id:2});
    } else if (pad) {
      await page.evaluate(([name,pressed])=>Object.assign(window.pad.buttons[name==='duck'?1:2],
        {pressed,value:+pressed}),[name,pressed]);
    } else await page.keyboard[pressed?'down':'up'](name==='duck'?'Shift':'x');
  };
  await shot('reach');
  await jump();
  await page.waitForFunction(()=>raxDebug().highBar);
  await page.waitForFunction(()=>document.querySelector('#game').raxStats.hudRegions.some(x=>x.id==='high-bar'));
  assert.match(await canvas.getAttribute('aria-label'),/High bar.*release/);
  const eyeOnBar=await page.evaluate(bar=>{
    const {origin,player,third}=raxDebug();
    return !third && Math.hypot(origin.x-player.x,origin.y-bar.y,origin.z-bar.z)<.55;
  },HIGH_BAR);
  assert.ok(eyeOnBar,'the camera is at the grip');
  if (phone) assert.deepEqual(await page.evaluate(()=>raxDebug().touchButtons.map(b=>b.name)),['jump','duck','drop','talk']);
  await shot('catch');
  await page.evaluate(()=>raxLook({pitch:-85}));
  await page.waitForFunction(bar=>{
    const {origin,player}=raxDebug();
    return Math.hypot(origin.x-player.x,origin.y-bar.y,origin.z-bar.z)>.62;
  },HIGH_BAR);
  await shot('down');
  await button('duck',true);
  await page.waitForFunction(()=>rax.state().you.highBar?.tuck>.99,undefined,{timeout:3500});
  await until(()=>seat.player.highBar?.tuck>.99);
  await shot('tuck');
  await button('duck',false);
  await page.waitForFunction(()=>rax.state().you.highBar?.tuck===0,undefined,{timeout:3500});
  await until(()=>seat.player.highBar?.tuck===0);
  await page.evaluate(()=>raxLook({pitch:0}));
  for (const side of [1,-1]) {
    const {x,highBar:{facing}}=seat.player;
    await push(0,side);
    await page.waitForFunction(([x,sign])=>(rax.state().you.x-x)*sign>.28,[x,-facing*side],{timeout:3500});
    await until(()=>(seat.player.x-x)*(-facing*side)>.28);
    await shot(side>0?'right':'left');
    await push(0);
    await page.waitForFunction(()=>rax.state().you.highBar && !rax.state().you.highBar.shimmy);
    await until(()=>seat.player.highBar && !seat.player.highBar.shimmy);
  }
  if (!phone && !pad) {
    const yaw=await page.evaluate(()=>raxDebug().yaw);
    await page.evaluate(()=>raxLook({yaw:50}));
    await page.waitForFunction(()=>raxDebug().forward.x>.5);
    await shot('look');
    await page.evaluate(yaw=>raxLook({yaw}),yaw);
    await page.waitForFunction(()=>Math.abs(raxDebug().forward.x)<.05);
    await page.keyboard.press('?');
    await page.waitForFunction(()=>!document.querySelector('#game').raxStats.hudRegions.some(x=>x.id==='high-bar'));
    await shot('controls');
    await page.keyboard.press('Escape');
    await page.waitForFunction(()=>document.querySelector('#game').raxStats.hudRegions.some(x=>x.id==='high-bar'));
  }
  await button('drop',true);
  await page.waitForFunction(()=>!rax.state().you.highBar,undefined,{timeout:3500});
  await button('drop',false);
  await until(()=>!seat.player.highBar);
  assert.ok(!seat.player.flipOpen && seat.player.barCooldown);
  await page.waitForFunction(()=>raxDebug().barReach,undefined,{timeout:5000});
  // Jump from the outside of the walkway with no catch prompt. A tap
  // before the hands come into range should be enough for both peers.
  const walkIn=open && !phone && !pad;
  if (walkIn) {
    await page.evaluate(()=>raxLook({yaw:0}));
    await push(1);
    await page.waitForFunction(z=>rax.state().you.z>z,HIGH_BAR.z+1.6,{timeout:4000});
    await push(0);
    await page.evaluate(()=>raxLook({yaw:180}));
    await until(()=>seat.player.z>HIGH_BAR.z+HIGH_BAR.reach && Math.abs(seat.player.vz)<1);
    assert.ok(!await page.evaluate(()=>raxDebug().barReach));
  }
  await jump();
  if (walkIn) await push(1);
  await page.waitForFunction(()=>!!rax.state().you.highBar,undefined,{timeout:3500});
  await until(()=>seat.player.highBar);
  if (walkIn) await push(0);
  // Drive against real angular velocity. Machine speed, buffer lag and
  // the moving deck can all shift the instant of the first turnaround.
  let dir=1, reversals=0;
  await push(dir);
  await until(async()=>{
    const g=seat.player.highBar;
    assert.ok(g,'grip lost during swing');
    if (g.speed*dir<-.12 && swingPower(g)<1) {
      reversals++;
      dir=-dir;
      await push(dir);
    }
    return g.giants>=2;
  });
  assert.ok(reversals>=1);
  assert.equal(Math.sign(seat.player.highBar.speed),dir);
  await page.waitForFunction(bar=>{
    const {highBar,origin,forward}=raxDebug();
    return rax.state().you.highBar?.giants>=2 && origin.y>bar.y && forward.z*highBar.facing<-.7;
  },HIGH_BAR);
  await shot('giant');
  let flight;
  const step=match.step.bind(match);
  match.step=(...args)=>{
    step(...args);
    if (seat.player.flipOpen?.bar && !flight) flight=seat.player;
  };
  // The rising side that points back into the bowl depends on the giant.
  await until(()=>{
    const {angle,facing}=seat.player.highBar;
    const phase=angle*dir;
    return dir*facing>0 ? phase>1.75 && phase<2.27 : phase>.36 && phase<.83;
  });
  await jump();
  if (held) await page.keyboard.up(held);
  if (pad) await page.evaluate(()=>window.pad.axes[1]=0);
  await until(()=>flight);
  assert.ok(!flight.highBar && flight.vy>0);
  assert.equal(flight.footTrick,dir>0 ? 'backflip' : 'frontflip');
  await page.waitForFunction(()=>raxDebug().barLayout);
  assert.ok(await page.evaluate(()=>{
    const {player,origin,third}=raxDebug();
    return !third && Math.abs(origin.x-player.x)<.1;
  }),'the layout stays in first person');
  await shot('layout');
  await until(()=>!seat.player.flipOpen && !seat.player.barCooldown);
  assert.equal(match.seats[id],seat);
  assert.ok(!seat.player.highBar);
  assert.deepEqual(errors,[]);
  console.log(name,'catch, tuck, shimmy both ways, drop, recatch,',reversals,'reversals, continuous giants and',flight.footTrick,'layout passed');
} catch(e) {
  await shot('failure').catch(()=>{});
  console.error(await page?.evaluate(()=>{
    const d=window.raxDebug?.();
    return [d?.player,d?.highBar,d?.stageScheme,d?.barReach,d?.walkingToPoint,d?.touchPad,d?.touchButtons?.map(b=>b.name)];
  }).catch(()=>{}));
  throw e;
} finally {
  await browser?.close();
  await app.close();
  Date.now=clock;
}
