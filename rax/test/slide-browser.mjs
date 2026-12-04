// Feed the same movement commands as running and holding Shift into the first-person renderer.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';
const dir = await mkdtemp(join(tmpdir(),'rax-slide-'));
const app = createRaxServer({guests:true,oneRoom:true,stateDir:dir,listHandles:async()=>[]});
let browser;
try {
  await app.ready;
  app.server.listen(0,'127.0.0.1');
  await once(app.server,'listening');
  browser = await chromium.launch({channel:'chrome',args:['--enable-unsafe-webgpu']});
  const page = await browser.newPage({viewport:{width:384,height:240}});
  await page.route('**/slide-fixture',route=>route.fulfill({contentType:'text/html',body:`<canvas width="384" height="240" style="width:384px;height:240px"></canvas><script type="importmap">{"imports":{"/system/public/aesthetic.computer/lib/pmove.mjs":"./pmove.mjs","/system/public/aesthetic.computer/lib/gamepad.mjs":"./gamepad.mjs","/system/public/aesthetic.computer/lib/note-colors.mjs":"./note-colors.mjs"}}</script>`}));
  await page.goto('http://127.0.0.1:'+app.server.address().port+'/slide-fixture');
  await page.evaluate(async()=>{
    const [{createView},{Projector},{spawn, move, HZ}] = await Promise.all([import('./view.mjs'),import('./project.mjs'),import('./world.mjs')]);
    const view = await createView(document.querySelector('canvas'));
    let now=1000, body, frame;
    performance.now = () => now;
    const camera=Projector.prototype.camera;
    Projector.prototype.camera=function(eye,target,aspect,roll,fov){
      camera.call(this,eye,target,aspect,roll,fov);
      if(fov && body) frame={bank:roll||0,y:eye.y,forward:this.forward[2],body:body.y};
    };
    window.drive = () => {
      body={...spawn(0),x:0,z:-7,yaw:0,pitch:0};
      const frames=[];
      for(let i=0;i<63;i++) {
        const active = i>=12 && i<30;
        body=move(body,{yaw:0,pitch:0,fwd:i<30?1:0,right:0,buttons:active?2:0},[],0,[],false,null,128);
        now += 1000/HZ;
        if(i%2) continue;
        frame=null;
        view.render({me:body,players:[body],seat:0,roomKey:'slide-test',members:[],shadows:false});
        frames.push({...frame,slide:body.footTrick==='slide'});
      }
      return frames;
    };
  });
  for (const reducedMotion of ['no-preference','reduce']) {
    await page.emulateMedia({reducedMotion});
    const frames=await page.evaluate(()=>window.drive());
    assert(frames.some(f=>f.slide) && frames.every(f=>f.forward>.97),'movement entered the slide and the camera kept forward aim');
    if(reducedMotion==='reduce') assert(frames.every(f=>Math.abs(f.bank)<.005));
    else assert(frames.some(f=>f.slide && Math.abs(f.bank)>.029 && f.body-f.y>.048),'eye drops and banks toward the trailing hip');
    assert(Math.abs(frames.at(-1).bank)<.005 && frames.at(-1).body>1.68,'eye settles after standing');
  }
  console.log('Normal and reduced-motion first-person slides settle upright with forward aim.');
} finally {
  await browser?.close(); await app.close(); await rm(dir,{recursive:true,force:true});
}
