// Read the real stage colour buffer from the office height, the cloud top and inside.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { mkdtemp, rm, writeFile } from 'node:fs/promises';
import { join } from 'node:path';
import { tmpdir } from 'node:os';
import { chromium } from 'playwright';
import { PNG } from 'pngjs';
import { createRaxServer } from '../server.mjs';
import { STAGE } from '../world.mjs';

const dir=await mkdtemp(join(tmpdir(),'rax-cloud-bed-'));
const app=createRaxServer({stateDir:dir,guests:false,listHandles:async()=>[]});
let browser;
try {
  await app.ready; app.server.listen(0,'127.0.0.1'); await once(app.server,'listening');
  browser=await chromium.launch({channel:'chrome',args:['--enable-unsafe-webgpu','--disable-background-timer-throttling']});
  const page=await browser.newPage({viewport:{width:640,height:400}});
  const errors=[];
  page.on('pageerror',e=>errors.push(e.message));
  await page.route('**/release-window',route=>route.fulfill({json:{}}));
  await page.route('**/health',route=>route.fulfill({json:{}}));
  await page.goto('http://127.0.0.1:'+app.server.address().port+'/?debug&grain=0',{waitUntil:'domcontentloaded'});
  await page.waitForFunction(()=>window.raxDebug?.().tick>4).catch(async err=>{
    throw Error(JSON.stringify({errors,debug:await page.evaluate(()=>window.raxDebug?.()?.tick)}),{cause:err});
  });
  async function sample(name,eye,depth) {
    await page.evaluate(p=>{ clearInterval(window.testEye); raxLook(p); window.testEye=setInterval(()=>raxLook(p),70); },eye);
    await page.waitForFunction(([lo,hi])=>{const v=document.querySelector('#game').raxStats?.cloudDepth;return v>=lo&&v<=hi;},depth);
    await page.waitForTimeout(250);
    const data=await page.screenshot();
    if(process.env.RAX_CLOUD_CAPTURE) await writeFile(join(process.env.RAX_CLOUD_CAPTURE,name+'.png'),data);
    return PNG.sync.read(data);
  }
  const above=await sample('above',{x:31,y:7,z:34,yaw:-138,pitch:-16},[0,.01]);
  const match=app.rooms.get(STAGE).match;
  match.join();
  match.setStageScheme('flying-heads');
  match.openingWaveAt=match.tick+3600;
  await page.waitForFunction(()=>raxDebug().stageScheme==='flying-heads');
  const active=await sample('combat-clouds',{x:31,y:7,z:34,yaw:-138,pitch:-16},[0,.01]);
  const top=await sample('cloudtop',{x:38,y:-23,z:20,yaw:90,pitch:-16},[.01,.11]);
  const deep=await sample('immersed',{x:38,y:-35,z:20,yaw:90,pitch:-16},[.97,1]);
  const spread=p=>{
    const light=[]; for(let y=120;y<340;y+=3) for(let x=35;x<235;x+=3) {
      const k=(x+y*p.width)*4; light.push((p.data[k]+p.data[k+1]+p.data[k+2])/3);
    }
    light.sort((a,b)=>a-b); return light[Math.floor(light.length*.95)]-light[Math.floor(light.length*.05)];
  };
  const levels=[above,active,top,deep].map(spread);
  assert(levels[0]>20 && levels[1]>20 && levels[2]>12 && levels[3]<8,JSON.stringify(levels));
  assert.deepEqual(errors,[]);
  console.log('Rooftop, cloud top and deep immersion render at the expected world heights.',levels);
} finally {await browser?.close();await app.close();await rm(dir,{recursive:true,force:true});}
