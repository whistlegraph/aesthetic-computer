// node rax/test/raxette-browser.mjs
// Two separate browser identities share Origin. No client position or
// damage overrides. Both players enter by the same address.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { mkdir, mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { setTimeout as delay } from 'node:timers/promises';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';
import { STAGE } from '../world.mjs';
import { atRack } from '../raxette.mjs';

const stateDir = await mkdtemp(join(tmpdir(),'raxette-'));
const app = createRaxServer({stateDir,guests:true,listHandles:async()=>['rose','ice'],
  verifyIdentity:async token=>({handle:token,sub:'test:'+token})});
const input=process.env.RAXETTE_INPUT || 'keys', capture=process.env.ART_CAPTURE;
const gl=!!process.env.RAXETTE_GL, errors=[];
let browser;
try {
  await app.ready;
  app.server.listen(0,'127.0.0.1');
  await once(app.server,'listening');
  const url = 'http://127.0.0.1:'+app.server.address().port+'/~raxette?debug&grain=0&lens=0'+(gl ? '&gl=1&fovea=0' : '');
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
    if (capture) await page.screenshot({path:join(capture,'raxette-'+name+'.png')});
  };
  async function enter(name) {
    const hasTouch = name==='rose' && input==='touch';
    const viewport=hasTouch ? {width:390,height:744} : {width:960,height:540};
    const page=await browser.newPage({viewport,hasTouch});
    page.on('pageerror',e=>{ errors.push(e.message);console.error(e.stack); });
    if (!process.env.RAXETTE_GUESTS) await page.addInitScript(token=>{ window.acTOKEN=token; },name);
    await page.goto(url);
    await page.waitForFunction(()=>window.raxDebug?.().seat>=0 && raxDebug().player?.x!=null);
    const match=app.rooms.get(STAGE).match;
    match.lastWash=null;
    match.now=()=>Date.UTC(2026,11,13,0,0,process.env.RAXETTE_FLOOD ? 20 : 0);
    await page.evaluate(()=>document.querySelector('#game').setAttribute('data-inspect-hud',''));
    await page.waitForFunction(()=>document.querySelector('#game').raxStats?.hudRegions?.some(r=>r.id==='saber-hint'),null,{timeout:18000});
    await delay(700);
    const info=await report(page);
    console.log('at rack',name,info.body,info.backend);
    if (gl) assert.equal(info.backend,'webgl2');
    assert.ok(atRack(match.seats[info.seat].player));
    return page;
  }
  async function press(page,device='keys') {
    const {width,height}=page.viewportSize();
    if (device==='touch') {
      const button=await page.evaluate(()=>raxDebug().touchButtons.find(b=>b.name==='strike'));
      if (button) await page.touchscreen.tap(button.x+button.w/2,button.y+button.h/2);
      else await page.touchscreen.tap(width*.52,height*.49);
    }
    else if (device==='click') await page.mouse.click(width/2,height/2);
    else if (device==='use') await page.evaluate(()=>rax.use());
    else if (device==='pad') await page.evaluate(async()=>{
      const pad={id:'Xbox Controller',connected:true,index:0,mapping:'standard',
        buttons:Array.from({length:17},()=>({pressed:false,value:0})),axes:[0,0,0,0]};
      Object.defineProperty(navigator,'getGamepads',{value:()=>[pad],configurable:true});
      const frames=()=>new Promise(resolve=>requestAnimationFrame(()=>requestAnimationFrame(resolve)));
      await frames();
      pad.buttons[7]={pressed:true,value:1};
      await frames();
      pad.buttons[7]={pressed:false,value:0};
      await frames();
    });
    else await page.keyboard.press('KeyF');
  }
  const a=await enter('rose');
  const m=app.rooms.get(STAGE).match;
  await snap(a,'rack');
  await press(a,input);
  await a.waitForFunction(()=>rax.state().duel?.phase==='waiting');
  if (input==='keys') {
    await a.keyboard.press('KeyX');
    await a.waitForFunction(()=>!rax.state().duel && !rax.state().you.holding);
    await press(a);
    await a.waitForFunction(()=>rax.state().duel?.phase==='waiting');
  }
  await delay(340);
  await snap(a,'waiting');
  const b=await enter('ice');
  await snap(b,'join');
  await press(b);
  await a.waitForFunction(()=>rax.state().duel?.phase==='countdown');
  assert.deepEqual(new Set(m.duel.holders),new Set([0,1]));
  await delay(800);
  await snap(a,'countdown');
  await a.waitForFunction(()=>rax.state().duel?.phase==='fight');
  await snap(a,'fight');
  const first=await report(a), second=await report(b);
  console.log('fight',first.body,second.body);
  await press(a,input);
  await b.waitForFunction(()=>rax.state().you.health<100,null,{timeout:4000});
  await a.waitForFunction(()=>rax.state().duel.fighters.some(f=>f.health<100));
  await snap(a,'hit');
  for (let n=0; n<15 && m.duel.startedAt!=null; n++) {
    await delay(490);
    if (m.duel.startedAt==null) break;
    // Follow the knockback with a short step then thrust.
    const p=m.seats[first.seat].player, q=m.seats[second.seat].player;
    const distance=Math.hypot(p.x-q.x,p.z-q.z);
    if (distance>1.85)
      await a.evaluate(seconds=>{ void rax.move({fwd:.7,seconds}); },Math.min(.45,(distance-1.15)/7));
    await press(a,input);
  }
  await a.waitForFunction(()=>rax.state().duel?.phase==='won',null,{timeout:3000});
  await snap(a,'won');
  assert.deepEqual(m.duel.holders,[null,null]);
  assert.equal(m.duel.result.winner,first.seat);
  assert.equal(m.duel.result.loser,second.seat);
  assert.equal(m.held(first.seat),null);
  assert.equal(m.held(second.seat),null);
  assert.deepEqual(errors,[]);
  console.log('Raxette',input,'duel complete');
} catch (error) {
  for (const [i,context] of (browser?.contexts() || []).entries()) for (const page of context.pages()) {
    console.error(await page.evaluate(()=>{
      const d=window.raxDebug?.();
      return {room:d?.room,seat:d?.seat,body:d?.player,holding:d?.holding,duel:d?.duel,
        hud:document.querySelector('#game')?.raxStats?.hudRegions?.map(r=>r.id)};
    }));
    if (capture) await page.screenshot({path:join(capture,'raxette-failed-'+i+'.png')});
  }
  throw error;
} finally {
  await browser?.close();
  await app.close();
  await rm(stateDir,{recursive:true,force:true});
}
