// Compare the actual first-person framebuffer with the same pose and no wings.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { mkdtemp, rm, writeFile } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { chromium } from 'playwright';
import { PNG } from 'pngjs';
import { createRaxServer } from '../server.mjs';
const dir = await mkdtemp(join(tmpdir(),'rax-wings-'));
const server = createRaxServer({stateDir:dir, guests:false, listHandles:async()=>[]});
let browser;
try {
  await server.ready; server.server.listen(0,'127.0.0.1'); await once(server.server,'listening');
  browser = await chromium.launch({channel:'chrome',args:['--enable-unsafe-webgpu']});
  for (const flags of ['', '&console=ff1']) {
    const page=await browser.newPage({viewport:{width:800,height:450}});
    page.on('pageerror',e=>console.error(e.message));
    page.on('response',r=>{if(r.status()>=400) console.error(r.status(),r.url());});
    const fixture = `import {createView} from './view.mjs';import {spawn} from './world.mjs';
      const canvas=document.querySelector('#game'),v=await createView(canvas);
      Object.defineProperty(performance,'now',{value:()=>2300});
      window.wings=(hp,pitch)=>{const p={...spawn(0),x:0,y:1.7,z:0,yaw:0,pitch,onGround:true,alive:true};
        if(hp!==null)p.wings=hp;
        v.render({bare:true,me:p,players:[p],seat:0,third:false,stats:true,shadows:false,half:14,worldTime:3});
        return canvas.raxStats.backend;};`;
    await page.route('**/client.mjs*',r=>r.fulfill({contentType:'text/javascript',body:fixture}));
    await page.goto('http://127.0.0.1:'+server.server.address().port+'/?grain=0'+flags);
    await page.waitForFunction(()=>window.wings);
    async function snap(hp,pitch) {
      await page.evaluate(async ([hp,pitch])=>{for(let i=0;i<4;i++){wings(hp,pitch);await new Promise(requestAnimationFrame);}},[hp,pitch]);
      return page.locator('#game').screenshot();
    }
    for(const pitch of [-60,-78]){
      const before=PNG.sync.read(await snap(null,pitch)), buf=await snap(3,pitch), after=PNG.sync.read(buf);
      const count=[0,0]; let centre=0;
      for(let y=0;y<before.height;y++)for(let x=0;x<before.width;x++){
        const k=4*(y*before.width+x);
        if(Math.abs(before.data[k]-after.data[k])+Math.abs(before.data[k+1]-after.data[k+1])+Math.abs(before.data[k+2]-after.data[k+2])<45) continue;
        if(x<before.width*.43)count[0]++; else if(x>before.width*.57)count[1]++;else centre++;
      }
      console.log(flags||'desktop',pitch,count,centre);
      assert(count.every(n=>n>160),'Both wings enter the visible field when looking down');
      if (process.env.RAX_WING_CAPTURE) await writeFile(join(process.env.RAX_WING_CAPTURE,(flags?'ff1':'desktop')+pitch+'.png'),buf);
    }
    await page.close();
  }
} finally {await browser?.close();await server.close();await rm(dir,{recursive:true,force:true});}
