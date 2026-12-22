// node rax/test/raxette-browser.mjs
// RAX_COMPETITIVE=1 checks both players' verified receipts on the court.
// Two separate browser identities share a bowl. No client position or
// damage overrides. Both players enter by the same address.
// RAX_TEST_RTT=350 delays both directions of the socket. With RAX_RTC=1
// delay the snapshots and drop the first or all copies of the fast swing
// with RAX_TEST_DROP_SWING=1 or RAX_TEST_DROP_SWING=all.
// RAX_ROCKET_FIGHT=1 starts solo, then adds a second player for a duel.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { mkdir, mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { setTimeout as delay } from 'node:timers/promises';
import { chromium } from 'playwright';
import { phoneInput } from './phone-input.mjs';
import { createRaxServer } from '../server.mjs';
import { STAGE, COMPETITIVE } from '../world.mjs';
import { tide } from '../bowl-ship.mjs';
import { atRack, ROCKET_BUTTON, ROCKET_CLIP, isLauncher } from '../raxette.mjs';

const competitive=process.env.RAX_COMPETITIVE==='1', room=competitive ? COMPETITIVE : STAGE;
const stateDir = await mkdtemp(join(tmpdir(),'raxette-'));
const movementRTC=process.env.RAX_RTC==='1', rtt=Number(process.env.RAX_TEST_RTT) || 0;
const drop=process.env.RAX_TEST_DROP_SWING;
const rockets=process.env.RAX_ROCKET_FIGHT==='1', address=rockets ? 'rocket-fight' : 'raxette';
// The physics, welcome packet and ping replies need the same tide. Freezing
// only match.now can put a dry duel behind the client's water surface.
const wallClock=Date.now;
const shift=Math.round(((process.env.RAXETTE_FLOOD ? 16 : 78)-tide(wallClock()/1000).age)*1000);
Date.now=()=>wallClock()+shift;
const app = createRaxServer({stateDir,guests:!competitive,resolveHandleColors:async()=>null,movementRTC,listHandles:async()=>['rose','ice'],
  verifyIdentity:async token=>({handle:token,sub:'test:'+token})});
const input=process.env.RAXETTE_INPUT || 'keys', capture=process.env.ART_CAPTURE;
const gl=!!process.env.RAXETTE_GL, errors=[];
let browser;
try {
  await app.ready;
  app.server.listen(0,'127.0.0.1');
  await once(app.server,'listening');
  const url = 'http://127.0.0.1:'+app.server.address().port+'/~'+(competitive ? room+':' : '')+address+'?debug&grain=0&lens=0'+(gl ? '&gl=1&fovea=0' : '');
  const args = !gl ? ['--disable-webgl'] : process.platform==='linux'
    ? ['--enable-gpu','--use-angle=gl','--ignore-gpu-blocklist'] : [];
  browser=await chromium.launch({channel:process.env.RAX_CHROME_CHANNEL || undefined,args});
  if (capture) await mkdir(capture,{recursive:true});
  const report = page=>page.evaluate(()=>{
    const d=window.raxDebug?.();
    const game=document.querySelector('#game');
    return {seat:d?.seat,room:d?.room,body:d?.player,holding:d?.holding,duel:d?.duel,
      backend:game?.raxStats?.backend,hud:game?.raxStats?.hudRegions?.map(r=>r.id)};
  });
  const snap = async (page,name) => {
    if (capture) await page.screenshot({path:join(capture,address+'-'+name+'.png')});
  };
  async function enter(name) {
    const hasTouch = name==='rose' && input==='touch';
    const viewport=hasTouch ? {width:390,height:744} : {width:960,height:540};
    const page=await browser.newPage({viewport,...(hasTouch && phoneInput)});
    page.on('pageerror',e=>{ errors.push(e.message);console.error(e.stack); });
    page.on('console',msg=>{
      if (/shader|validation error|INVALID_OPERATION|WGSL|WebGL.*off/i.test(msg.text())) console.log(msg.text().slice(0,640));
    });
    if (!process.env.RAXETTE_GUESTS) await page.addInitScript(token=>{ window.acTOKEN=token; },name);
    if (competitive) await page.route('**/*',r=>r.request().url().startsWith('http://127.0.0.1:') ? r.continue() : r.abort());
    await page.goto(url);
    await page.waitForFunction(()=>window.raxDebug?.().seat>=0 && raxDebug().player?.x!=null);
    if (movementRTC) await page.waitForFunction(()=>raxMovement().open);
    const match=app.rooms.get(STAGE).match;
    await page.evaluate(()=>document.querySelector('#game').setAttribute('data-inspect-hud',''));
    await page.waitForFunction(id=>document.querySelector('#game').raxStats?.hudRegions?.some(r=>r.id===id),
      rockets ? 'rocket-hint' : 'saber-hint',{timeout:18000});
    await delay(700);
    const info=await report(page);
    console.log('at rack',name,info.body,info.backend);
    if (gl) assert.equal(info.backend,'webgl2');
    assert.ok(atRack(match.seats[info.seat].player,rockets ? ROCKET_BUTTON : undefined));
    return page;
  }
  async function press(page,device='keys',returning=false) {
    const {width,height}=page.viewportSize();
    if (device==='touch') {
      const button=await page.evaluate(back=>raxDebug().touchButtons.find(b=>
        back ? b.name==='drop' : b.name==='strike' || b.name==='fire'),returning);
      if (returning) assert.ok(button,'the solo launcher can be returned by touch');
      if (button) await page.touchscreen.tap(button.x+button.w/2,button.y+button.h/2);
      else await page.touchscreen.tap(width*.52,height*.49);
    }
    else if (device==='click' && !returning) await page.mouse.click(width/2,height/2);
    else if (device==='use') await page.evaluate(back=>back ? rax.drop() : rax.use(),returning);
    else if (device==='pad') await page.evaluate(async button=>{
      const pad={id:'Xbox Controller',connected:true,index:0,mapping:'standard',
        buttons:Array.from({length:17},()=>({pressed:false,value:0})),axes:[0,0,0,0]};
      Object.defineProperty(navigator,'getGamepads',{value:()=>[pad],configurable:true});
      const frames=()=>new Promise(resolve=>requestAnimationFrame(()=>requestAnimationFrame(resolve)));
      await frames();
      pad.buttons[button]={pressed:true,value:1};
      await frames();
      pad.buttons[button]={pressed:false,value:0};
      await frames();
    },returning ? 2 : 7);
    else await page.keyboard.press(returning ? 'KeyX' : 'KeyF');
  }
  const a=await enter('rose');
  const m=app.rooms.get(STAGE).match;
  const watchRockets=page=>page.evaluate(()=>{
    const trace=window.rocketTrace={voice:[],door:[],launch:0,blast:0,motors:0,updates:0};
    const hatch=raxSfx.soccer.bind(raxSfx);
    raxSfx.soccer=(cue,site)=>{
      if (cue==='open' || cue==='pop') trace.door.push(cue);
      return hatch(cue,site);
    };
    const flight=raxSfx.rocketFlight.bind(raxSfx);
    raxSfx.rocketFlight=shots=>{
      flight(shots);
      const active=raxSfx.rocketMotors?.size || 0;
      trace.motors=Math.max(trace.motors,active);
      if (active) trace.updates++;
    };
    for (const key of ['rocketLaunch','rocketBlast','rocketAnnounce']) {
      const orig=raxSfx[key].bind(raxSfx);
      raxSfx[key]=(...args)=>{
        if (key==='rocketAnnounce') trace.voice.push(args[0]);
        else if (key==='rocketLaunch') trace.launch++;
        else trace.blast++;
        return orig(...args);
      };
    }
  });
  await snap(a,'rack');
  const firstDraw=rockets ? 'solo' : 'waiting';
  // Test the return first. A close practice shot can push the player
  // beyond the stone's reach before they can take the next launcher.
  if (rockets || input==='keys') {
    await press(a,input);
    await a.waitForFunction(phase=>rax.state().duel?.phase===phase,firstDraw);
    if (input==='touch') await a.waitForFunction(()=>raxDebug().touchButtons.some(b=>b.name==='drop'));
    await press(a,input,true);
    await a.waitForFunction(()=>!rax.state().duel && !rax.state().you.holding);
  }
  if (rockets) await watchRockets(a);
  await press(a,input);
  await a.waitForFunction(phase=>rax.state().duel?.phase===phase,firstDraw);
  if (rockets) {
    assert.equal(m.count,1);
    assert.match(await a.evaluate(()=>rax.describe()),/Solo practice/);
    if (input==='touch') {
      const buttons=await a.evaluate(()=>raxDebug().touchButtons.map(b=>b.name));
      assert.ok(buttons.includes('fire') && buttons.includes('drop'));
    }
    if (capture) { await delay(165); await snap(a,'opening'); }
    await a.waitForFunction(()=>rocketTrace.door.includes('pop'),null,{timeout:4000});
    if (capture) { await delay(160); await snap(a,'pop'); }
    await delay(600);
    await snap(a,'solo');
    assert.equal(m.rockets.length,0);
    await press(a,input);
    await a.waitForFunction(()=>rocketTrace.blast>0,null,{timeout:6000});
    const solo=await a.evaluate(()=>rocketTrace);
    assert.deepEqual(solo.door,['open','pop']);
    assert.equal(solo.launch,1);
    assert.equal(solo.blast,1);
    assert.equal(m.held(0).ammo,ROCKET_CLIP-1);
    assert.equal(m.duel.result,null);
    await snap(a,'practice-shot');
  } else {
    await delay(340);
    await snap(a,'waiting');
  }
  const b=await enter('ice');
  if (rockets) await watchRockets(b);
  if (rockets) await b.waitForFunction(()=>document.querySelector('#game').raxStats.hudRegions?.some(r=>r.id==='rocket-gun'),null,{timeout:4500});
  await snap(b,'join');
  await press(b);
  await a.waitForFunction(()=>rax.state().duel?.phase==='countdown');
  assert.deepEqual(new Set(m.duel.holders),new Set([0,1]));
  await delay(800);
  await snap(a,'countdown');
  await a.waitForFunction(()=>rax.state().duel?.phase==='fight');
  if (rockets) await a.waitForFunction(()=>document.querySelector('#game').raxStats.hudRegions?.some(r=>r.id==='rocket-target'||r.id==='target-bracket'),null,{timeout:4500});
  await snap(a,'fight');
  const first=await report(a), second=await report(b);
  console.log('fight',first.body,second.body);
  const watch=!rockets && (movementRTC || rtt);
  const restore=[];
  let copies=0, lost=0;
  if (watch) {
    for (const tab of [a,b]) {
      await tab.keyboard.press('Backquote');
      await tab.waitForFunction(()=>raxDebug().saberPreview && document.querySelector('#game').raxStats.hudRegions.some(r=>r.id==='saber-timing'));
      await tab.evaluate(seat=>{
        const t=window.bladeTrace={frames:[],sounds:[],rings:0};
        const noise=raxSfx.noise.bind(raxSfx), voice=raxSfx.voice.bind(raxSfx);
        raxSfx.noise=(duration,opts)=>{
          if (opts?.from===4100) t.sounds.push(performance.now());
          return noise(duration,opts);
        };
        raxSfx.voice=(hz,...rest)=>{
          if (hz===932) t.rings++;
          return voice(hz,...rest);
        };
        function sample() {
          const d=raxDebug(), row=d.saberPreview?.rows.find(x=>x.seat===seat);
          if (!row) return;
          if (d.duel.moves?.some(m=>m?.name==='slash')) t.ordered ??= performance.now();
          if (row.name==='slash' && row.phase!=='ready')
            t.frames.push({at:performance.now(),age:row.age,pending:row.pending});
          requestAnimationFrame(sample);
        }
        sample();
      },first.seat);
    }
    for (const ws of app.rooms.get(STAGE).clients.keys()) {
      const send=ws.send.bind(ws), emit=ws.emit.bind(ws), wait=rtt ? rtt/2 : 225;
      ws.send=(text,...args)=>{
        if (typeof text!=='string' || !text.startsWith('{"type":"snapshot",')) return send(text,...args);
        setTimeout(()=>{if (ws.readyState===1) send(text,...args);},wait);
      };
      if (!movementRTC) ws.emit=(type,...args)=>{
        if (type!=='message') return emit(type,...args);
        setTimeout(()=>{if (ws.readyState===1) emit(type,...args);},wait);
        return true;
      };
      restore.push(()=>{ws.send=send; ws.emit=emit;});
      if (!movementRTC) continue;
      const lane=ws.movementPeer, fast=lane.send.bind(lane);
      lane.send=(text,...args)=>{
        const packet=typeof text==='string' && JSON.parse(text);
        if (packet.blades) {
          assert.ok(Buffer.byteLength(text)<=1150);
          if (packet.blades.some(e=>e.type==='saberMove')) copies++;
          if (drop==='all' || (drop==='1' && packet.blades.some(e=>e.type==='saberMove' && e.tick===packet.tick))) {
            lost++; return;
          }
        }
        return fast(text,...args);
      };
      restore.push(()=>{lane.send=fast;});
    }
  }
  if (rockets) {
    assert.ok(isLauncher(m.held(first.seat).id) && isLauncher(m.held(second.seat).id));
    assert.equal(first.duel.kind,'rocket');
    assert.ok(Math.hypot(first.body.x-second.body.x,first.body.z-second.body.z)>12);
    assert.match(await a.evaluate(()=>rax.describe()),/Rocket Fight/);
    assert.ok(!first.hud.includes('trigger-keys'),'the launcher cannot be dropped mid-round');
    if (input==='click') {
      // Releasing the initial lock should hand off to the offscreen pointer.
      await b.keyboard.press('Tab');
      await b.evaluate(yaw=>raxLook({yaw,pitch:0}),Math.atan2(second.body.x-first.body.x,second.body.z-first.body.z)*180/Math.PI);
      await b.waitForFunction(()=>document.querySelector('#game').raxStats.hudRegions?.some(r=>r.id==='rocket-target-edge'),null,{timeout:4500});
      await snap(b,'edge');
      await b.evaluate(yaw=>raxLook({yaw,pitch:0}),second.body.yaw);
    }
    const gun=m.held(first.seat);
    const fired=[];
    const launch=m.fireGun.bind(m);
    m.fireGun=(p,it,c)=>{
      launch(p,it,c);
      if (it===gun) fired.push(m.rockets.at(-1));
    };
    // Give the initial turn toward the rival time to settle.
    await delay(550);
    await press(a,input);
    for (let i=0; !fired.length && i<40; i++) await delay(50);
    assert.equal(fired.length,1,'one shot on the first press');
    console.log('rocket direction',fired[0].dir);
    if (capture) {
      await delay(150);
      await Promise.all([snap(a,'flight'),snap(b,'incoming')]);
    }
  } else {
    let shown;
    const use=m.duel.use.bind(m.duel);
    m.duel.use=(match,p,c)=>{
      if (p.seat===first.seat && c.use) shown=c.saberStep;
      return use(match,p,c);
    };
    await press(a,input);
    await b.waitForFunction(()=>rax.state().you.health<100,null,{timeout:4000});
    await a.waitForFunction(()=>rax.state().duel.fighters.some(f=>f.health<100));
    assert.ok(Number.isSafeInteger(shown) && shown>0,'the server received the displayed rival step');
    await snap(a,'hit');
  }
  if (watch) {
    await delay(250);
    for (const restoreLane of restore) restoreLane();
    for (const tab of [a,b]) {
      const {frames,sounds,rings,ordered}=await tab.evaluate(()=>bladeTrace);
      assert.equal(sounds.length,1);
      assert.equal(rings,1);
      assert.ok(ordered && frames.length>=2 && frames.every((f,i)=>!i || f.age>=frames[i-1].age),
        `one continuous ${tab===a ? 'own' : 'rival'} stroke, ordered at ${ordered}, ages ${frames.map(f=>f.age.toFixed(2))}`);
      const early=tab===a || (movementRTC && drop!=='all');
      assert.equal(frames[0].at<ordered,early);
      if (early) assert.ok(sounds[0]<ordered);
      if (!movementRTC && tab===a) assert.ok(frames[0].pending);
      if (tab===b) assert.ok(frames.every(f=>!f.pending),'only the swinging hand predicts');
      console.log(tab===a ? 'own' : 'rival','stroke preceded snapshot by',Math.round(ordered-frames[0].at),'ms');
      await tab.keyboard.press('Backquote');
      await tab.waitForFunction(()=>!raxDebug().saberPreview);
    }
    if (movementRTC) assert.equal(copies,4,'two start packets per duelist');
    if (drop==='1') assert.equal(lost,2);
  }
  for (let n=0; !rockets && n<15 && m.duel.startedAt!=null; n++) {
    await delay(490);
    if (m.duel.startedAt==null) break;
    // Follow the knockback. Jump up the bank when the other player
    // has been lifted above the reach of a level cut.
    const p=m.seats[first.seat].player, q=m.seats[second.seat].player;
    const distance=Math.hypot(p.x-q.x,p.z-q.z);
    const uphill=q.y-p.y>.95;
    if (distance>(uphill ? 1.25 : 1.85))
      await a.evaluate(seconds=>{ void rax.move({fwd:.7,seconds}); },Math.min(.45,(distance-(uphill ? .85 : 1.15))/7));
    if (uphill && p.onGround) {
      await a.evaluate(()=>rax.jump());
      await delay(115);
    }
    await press(a,input);
  }
  await a.waitForFunction(()=>rax.state().duel?.phase==='won',null,{timeout:3000});
  // Read the result immediately. The match releases it after 2.4 seconds,
  // which is shorter than the capture sequence on a software renderer.
  assert.deepEqual(m.duel.holders,[null,null]);
  assert.equal(m.duel.result.winner,first.seat);
  assert.equal(m.duel.result.loser,second.seat);
  assert.equal(m.held(first.seat),null);
  assert.equal(m.held(second.seat),null);
  if (rockets) assert.equal(m.rockets.length,0);
  if (rockets) await a.waitForFunction(()=>document.querySelector('#game').raxStats.hudRegions.some(r=>r.id==='rocket-hit'),null,{timeout:3000});
  await snap(a,'won');
  if (rockets) {
    if (capture) {
      await delay(145);
      await snap(a,'fire');
      await delay(350);
      await snap(a,'smoke');
      await delay(790);
      await snap(a,'embers');
    }
    for (const tab of [a,b]) {
      const seen=await tab.evaluate(async()=>({...rocketTrace,ready:raxSfx.ready,
        active:raxSfx.rocketMotors?.size,bank:(await raxSfx.rocketBank)?.duration}));
      console.log('rocket feedback',JSON.stringify(seen));
      assert.equal(seen.launch,tab===a ? 2 : 1);
      assert.equal(seen.blast,tab===a ? 2 : 1);
      assert.deepEqual(seen.door,tab===a ? ['open','pop'] : []);
      if (seen.ready) {
        assert.equal(seen.motors,1);
        assert.ok(seen.updates>1);
        assert.equal(seen.active,0);
        assert.ok(Math.abs(seen.bank-12.5)<.04);
      }
      assert.equal(seen.voice.at(-1).call,'direct');
      assert.equal(seen.voice.at(-1).finish,tab===a ? 'win' : 'loss');
    }
  }
  if (competitive) {
    const receipts=await Promise.all([a,b].map(tab=>tab.evaluate(()=>rax.state().court)));
    assert.equal(receipts[0].status,'verified');
    assert.equal(receipts[0].game,rockets ? 'rocket' : 'saber');
    assert.deepEqual(receipts[0],receipts[1]);
    await a.keyboard.press('t');
    await a.keyboard.type('/standings');
    await a.keyboard.press('Enter');
    await a.waitForFunction(()=>rax.describe().includes('@rose 1'),null,{timeout:4000});
    if (receipts[0].review) {
      await b.evaluate(()=>rax.say('/report'));
      await b.waitForFunction(()=>rax.describe().includes('private review'),null,{timeout:4000});
      assert.ok(!await a.evaluate(()=>rax.state().said.some(line=>line.text.includes('/report'))));
    }
  }
  assert.deepEqual(errors,[]);
  console.log(address,input,'duel complete');
} catch (error) {
  for (const [i,context] of (browser?.contexts() || []).entries()) for (const page of context.pages()) {
    console.error(await page.evaluate(()=>{
      const d=window.raxDebug?.();
      return {room:d?.room,seat:d?.seat,body:d?.player,holding:d?.holding,duel:d?.duel,
        hud:document.querySelector('#game')?.raxStats?.hudRegions?.map(r=>r.id)};
    }));
    if (capture) await page.screenshot({path:join(capture,address+'-failed-'+i+'.png')});
  }
  throw error;
} finally {
  await browser?.close();
  await app.close();
  Date.now=wallClock;
  await rm(stateDir,{recursive:true,force:true});
}
