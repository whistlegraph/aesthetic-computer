// Walk the last player off the combat deck with a spectator connected.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';
import { STAGE } from '../world.mjs';

const dir = await mkdtemp(join(tmpdir(), 'rax-cloud-fall-'));
const app = createRaxServer({guests:true, stateDir:dir, listHandles:async()=>[]});
let browser;
try {
  await app.ready; app.server.listen(0, '127.0.0.1'); await once(app.server,'listening');
  const base='http://127.0.0.1:'+app.server.address().port;
  browser=await chromium.launch({channel:'chrome',args:['--enable-unsafe-webgpu','--disable-background-timer-throttling','--disable-renderer-backgrounding']});
  const errors=[];
  async function open(watch) {
    const page=await browser.newPage({viewport:{width:384,height:240}});
    page.on('pageerror',error=>errors.push(error.message));
    // The release checkout may be edited during the test.
    await page.route('**/release-window',route=>route.fulfill({json:{}}));
    await page.route('**/health',route=>route.fulfill({json:{}}));
    await page.goto(base+'/?debug'+(watch?'&film':''));
    await page.waitForFunction(w=>window.raxDebug && (w ? raxDebug().seat===-1 && window.rax?.state().connected : raxDebug().seat>=0),watch);
    await page.evaluate(async()=>{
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
  await player.waitForFunction(()=>raxDebug().stageScheme==='flying-heads');
  await player.evaluate(()=>window.raxLook({yaw:0,pitch:0}));
  await spectator.evaluate(()=>window.raxLook({x:0,y:4.4,z:-12,yaw:0,pitch:0}));
  await player.keyboard.down('KeyW');
  await player.waitForFunction(()=>window.fallLog.clouds.length,{},{timeout:25000});
  await player.keyboard.up('KeyW');
  await spectator.waitForFunction(()=>window.fallLog.clouds.length);
  await player.waitForFunction(()=>window.fallLog.wash>.12);
  const logs=await Promise.all([player,spectator].map(p=>p.evaluate(()=>window.fallLog)));
  assert.deepEqual(logs[0].clouds,logs[1].clouds);
  assert.equal(logs[0].clouds.length,1);
  assert(logs[0].clouds[0].y<=3);
  for(const log of logs) assert.deepEqual([log.screams,log.hits,log.gibs],[0,0,0]);
  assert.equal(logs[1].wash,0);
  assert(logs[1].draws>0,'the spectator drew the pale puffs at the authoritative fall position');
  await player.waitForFunction(()=>!document.querySelector('#game').style.filter.includes('saturate(') && raxDebug().stageScheme==='practice');
  assert.deepEqual(errors,[]);
  console.log('A last-player fall fades to cloud, spectators receive its world position, and the fade clears in practice. Neither client played a scream or impact or generated gore.');
} finally {
  await browser?.close(); await app.close(); await rm(dir,{recursive:true,force:true});
}
