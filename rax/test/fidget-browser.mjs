// Exercise empty hands in the ship's own eye against a still background.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { mkdtemp, rm, writeFile } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { chromium } from 'playwright';
import { PNG } from 'pngjs';
import { createRaxServer } from '../server.mjs';

const dir = await mkdtemp(join(tmpdir(),'rax-fidget-'));
const app = createRaxServer({stateDir:dir,guests:false,listHandles:async()=>[]});
const fixture = `
import {createView} from './view.mjs';
import {spawn,slabOf,STAGE,STAGE_HALF} from './world.mjs';
const v=await createView(document.querySelector('#game'));
const p={...spawn(0),z:0,yaw:0,pitch:0,lookPitch:0,lookYaw:0,respawnTick:-1000};
const slab={...slabOf(STAGE_HALF),round:STAGE_HALF,ship:true};
let now=1000;
performance.now=()=>now;
window.idle=async until=>{
  do {
    v.render({seat:0,me:p,players:[p],roomKey:STAGE,roof:true,bare:true,stageScheme:'practice',
      half:STAGE_HALF,shotSlab:slab,windSeconds:Date.UTC(2026,11,13)/1000+53,sunAt:.43,
      worldTime:now/1000,shadows:false,items:[]});
    await new Promise(requestAnimationFrame);
    now+=200;
  } while(now<=until+1000);
};`;
let browser;
try {
  await app.ready;
  app.server.listen(0,'127.0.0.1');
  await once(app.server,'listening');
  browser=await chromium.launch({channel:'chrome',args:['--enable-unsafe-webgpu']});
  const page=await browser.newPage({viewport:{width:640,height:400},reducedMotion:'no-preference'});
  const errors=[];
  page.on('pageerror',e=>errors.push(e.message));
  await page.route('**/client.mjs*',r=>r.fulfill({contentType:'text/javascript',body:fixture}));
  await page.goto('http://127.0.0.1:'+app.server.address().port+'/?grain=0&lens=0&gl');
  await page.waitForFunction(()=>window.idle);
  async function shot(time,name) {
    await page.evaluate(ms=>idle(ms),time);
    const data=await page.locator('#game').screenshot();
    if(process.env.RAX_FIDGET_CAPTURE) await writeFile(join(process.env.RAX_FIDGET_CAPTURE,name+'.png'),data);
    const {data:rgba,width,height}=PNG.sync.read(data);
    // Count the bright cream mittens against the darker deck on each side.
    const hands=[0,0];
    for(let y=Math.floor(height*.6);y<height;y++) for(let x=0;x<width;x++) {
      const k=4*(x+y*width);
      if(rgba[k]>165 && rgba[k+1]>150 && rgba[k+2]>127 && rgba[k]>rgba[k+2]) hands[+(x>=width/2)]++;
    }
    console.log(name,hands);
    return hands;
  }
  const rest = await shot(800,'rest');
  const first = await shot(4000,'first');
  const down = await shot(5600,'lowered');
  const other = await shot(11000,'other');
  const both = await shot(20600,'both');
  await page.emulateMedia({reducedMotion:'reduce'});
  const reduced = await shot(21000,'reduced');
  assert.ok(first[1]>rest[1]+2000 && first[0]<rest[0]+800);
  assert.ok(other[0]>rest[0]+2000 && other[1]<rest[1]+800);
  assert.ok(both.every((n,i)=>n>rest[i]+2000));
  assert.ok(down.every((n,i)=>n<rest[i]+800));
  assert.ok(reduced.every((n,i)=>n<rest[i]+800));
  assert.deepEqual(errors,[]);
} finally {
  await browser?.close();
  await app.close();
  await rm(dir,{recursive:true,force:true});
}
