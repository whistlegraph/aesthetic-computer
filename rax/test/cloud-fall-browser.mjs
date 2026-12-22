// Walk the last player off the combat deck with a spectator connected.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { setTimeout as delay } from 'node:timers/promises';
import { chromium } from 'playwright';

// The combat deck has clouds below it. The live bowl has the sea.
process.env.RAX_FULL_STAGE = '1';
const { createRaxServer } = await import('../server.mjs');
const { CFG, STAGE, STAGE_HALF } = await import('../world.mjs');
const { STAGE_CLOUD_BOTTOM } = await import('../stage-furniture.mjs');
const { bowlHeight } = await import('../skate-bowl.mjs');

const dir = await mkdtemp(join(tmpdir(), 'rax-cloud-fall-'));
const app = createRaxServer({guests:true, debugClock:'film', stateDir:dir, listHandles:async()=>[]});
let browser;
try {
  await app.ready; app.server.listen(0, '127.0.0.1'); await once(app.server,'listening');
  const base='http://127.0.0.1:'+app.server.address().port;
  const gpu = process.platform === 'linux' ? ['--enable-gpu','--use-angle=gl'] : ['--enable-unsafe-webgpu'];
  browser=await chromium.launch({channel:'chrome',args:[...gpu,'--autoplay-policy=no-user-gesture-required',
    '--disable-background-timer-throttling','--disable-renderer-backgrounding']});
  const errors=[];
  async function open(watch) {
    const page=await browser.newPage({viewport:{width:384,height:240}});
    await page.addInitScript(()=>{globalThis.process={env:{RAX_FULL_STAGE:'1'}};});
    // Keep the spectator camera under raxLook control without a film server.
    if (watch) await page.route('**/film/stage.mjs*', route=>route.fulfill({
      contentType:'application/javascript', body:'export const stage = () => ({camera(){},frame(){}});'
    }));
    page.on('pageerror',error=>errors.push(error.message));
    const moduleErrors=[];
    page.on('response',r=>{
      if (r.status() >= 400 && new URL(r.url()).pathname.endsWith('.mjs')) moduleErrors.push(r.status()+' '+new URL(r.url()).pathname);
    });
    // The release checkout may be edited during the test.
    await page.route('**/release-window',route=>route.fulfill({json:{}}));
    await page.route('**/health',route=>route.fulfill({json:{}}));
    await page.goto(base+'/?debug&gl=1&grain=0'+(watch?'&film':''));
    try {
      await page.waitForFunction(w=>window.raxDebug && (w ? raxDebug().seat===-1 && window.rax?.state().connected : raxDebug().seat>=0),watch);
    } catch (error) {
      const state = await page.evaluate(()=>({seat:window.raxDebug?.().seat,connected:window.rax?.state().connected,canvas:!!document.querySelector('#game')}));
      throw new Error(`Failed to open ${watch ? 'spectator' : 'player'}: ${JSON.stringify(state)} ${[...errors,...moduleErrors].join(', ') || error.message}`);
    }
    await page.evaluate(async()=>{
      await raxSfx.wake();
      const [{Gore},{Projector}] = await Promise.all([import('./gore.mjs'),import('./project.mjs')]);
      window.fallLog={clouds:[],screams:0,hits:0,gibs:0,wash:0,draws:0};
      const s=window.raxSfx,log=window.fallLog;
      for (const name of ['cloudFall','fallScream','frag','streetHit']) {
        const old=s[name].bind(s);
        s[name]=(...args)=>{
          if(name==='cloudFall') log.clouds.push({...args[0]});
          else if(name==='fallScream') {if(args[0]!==null) log.screams++;}
          else log.hits++;
          return old(...args);
        };
      }
      const draw=Projector.prototype.draw;
      Projector.prototype.draw=function(mesh,x,y,z,...pose) {
        const at=log.clouds.at(-1), g=Math.round(mesh[4]*255), b=Math.round(mesh[5]*255);
        if(at && Math.hypot(x-at.x,y-at.y,z-at.z)<2 && mesh[3]>1.5 &&
          ((g===174 && b===183) || (g===209 && b===211) || (g===227 && b===221))) log.draws++;
        return draw.call(this,mesh,x,y,z,...pose);
      };
      const gib=Gore.prototype.gib;
      Gore.prototype.gib=function(...args){log.gibs++;return gib.apply(this,args);};
      const canvas=document.querySelector('#game');
      new MutationObserver(()=>{
        const m=canvas.style.filter.match(/saturate\(([\d.]+)\) contrast\(/);
        if (m) log.wash=Math.max(log.wash,1-Number(m[1]));
      }).observe(canvas,{attributes:true,attributeFilter:['style']});
    });
    return page;
  }
  const player=await open(false), spectator=await open(true);
  await player.bringToFront();
  const match=app.rooms.get(STAGE).match;
  match.setStageScheme('flying-heads');
  // Isolate environmental damage from head attacks while both browsers render.
  match.openingWaveAt = Infinity;
  await player.waitForFunction(()=>raxDebug().stageScheme==='flying-heads');
  const body = match.seats.find(Boolean).player, seat = body.seat;
  const moveBody = position => {
    const p = match.seats[seat].player;
    Object.assign(p, position, {vx:0, vz:0, onGround:false, life:p.life + 1});
  };
  moveBody({x:10.5, z:1, y:6, vy:-2});
  await player.waitForFunction(y=> {
    const {player:p,alive}=raxDebug();
    return alive && p && Math.abs(p.x-10.5)<.2 && Math.abs(p.y-y)<.03;
  }, CFG.eyeHeight + bowlHeight(10.5,1,STAGE_HALF));
  assert.equal(await player.evaluate(()=>fallLog.clouds.length),0);
  const edge = STAGE_HALF + 14;
  await spectator.evaluate(x=>window.raxLook({x,y:-17,z:-12,yaw:0,pitch:-55}),edge);
  moveBody({x:edge,z:0,y:-10,vy:-9});
  await player.waitForFunction(()=>window.fallLog.clouds.length,{},{timeout:25000});
  await spectator.waitForFunction(()=>window.fallLog.clouds.length);
  await player.waitForFunction(()=>window.fallLog.wash>.12);
  const logs=await Promise.all([player,spectator].map(p=>p.evaluate(()=>window.fallLog)));
  assert.deepEqual(logs[0].clouds,logs[1].clouds);
  assert.equal(logs[0].clouds.length,1);
  assert(logs[0].clouds[0].y<=STAGE_CLOUD_BOTTOM);
  for(const log of logs) assert.deepEqual([log.screams,log.hits,log.gibs],[0,0,0]);
  assert.equal(logs[1].wash,0);
  assert(logs[1].draws>0,'the spectator drew the pale puffs at the authoritative fall position');
  assert.equal(await player.evaluate(()=>raxDebug().stageScheme),'flying-heads');
  await player.waitForFunction(() => {
    const d=raxDebug();
    return d.alive && d.player?.y > 10 && d.pitch < -65;
  });
  await player.evaluate(() => window.raxLook({pitch:-30}));
  await player.waitForFunction(() => Math.abs(raxDebug().pitch + 30) < 1);
  await player.waitForFunction(y => Math.abs(raxDebug().player.y - y) < .03, match.waveDeckHeight()+CFG.eyeHeight);
  // The local prediction can touch down before the server sees the last input.
  for (let i=0; i<100 && !match.seats[seat].player.onGround; i++) await delay(20);
  assert(match.seats[seat].player.onGround);
  await player.waitForFunction(()=>!document.querySelector('#game').style.filter.includes('saturate('));
  assert.deepEqual(errors,[]);
  console.log('A deck drop lands on the roof. A fall into the clouds preserves the wave and returns the player skyward with a steerable downward view.');
} finally {
  await browser?.close(); await app.close(); await rm(dir,{recursive:true,force:true});
}
