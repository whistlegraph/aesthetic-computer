// RAX_CHROME_CHANNEL=chrome node rax/test/no-paint-ff1-browser.mjs
// Reproduce a wall opened in the middle of a release. The first two
// downloads fail, the 3D engine is unreachable, then the same room resumes.
import assert from 'node:assert/strict';
import {once} from 'node:events';
import {mkdtemp, rm} from 'node:fs/promises';
import {tmpdir} from 'node:os';
import {join} from 'node:path';
import {chromium} from 'playwright';
import {createRaxServer} from '../server.mjs';

const stateDir=await mkdtemp(join(tmpdir(),'rax-wall-ff1-'));
const server=createRaxServer({stateDir,guests:false,listHandles:async()=>[]});
let browser;
try {
  await server.ready;
  server.server.listen(0,'127.0.0.1');
  await once(server.server,'listening');
  const base='http://127.0.0.1:'+server.server.address().port;
  browser=await chromium.launch({channel:process.env.RAX_CHROME_CHANNEL || undefined});
  const page=await browser.newPage({viewport:{width:1280,height:720},
    userAgent:'Mozilla/5.0 (X11; Linux x86_64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/150.0.0.0 Safari/537.36 RaxFF1/1'});
  const errors=[],heavy=[];
  let loads=0;
  page.on('pageerror',e=>errors.push(e.message));
  page.on('console',m=>{
    if (/Oskie panel:/.test(m.text()) && !m.text().includes('Game unavailable')) errors.push(m.text());
  });
  await page.route('**/*',route=>{
    const url=new URL(route.request().url());
    if (url.origin!==base) return route.abort();
    if (url.pathname.startsWith('/oskie/engine') || url.pathname.endsWith('oskie-scene.mjs')) {
      heavy.push(url.pathname);
      return route.abort();
    }
    if (url.pathname.endsWith('/nopaint.oskie') && ++loads<=2)
      return route.fulfill({status:503,body:'Unavailable'});
    return route.continue();
  });
  await page.goto(base+'/health');
  const info=await page.evaluate(async()=>{
    const {createPanels}=await import('/panel.mjs');
    const {noPaintDisplay}=await import('/no-paint-client.mjs');
    const {paintOrder,between}=await import('/no-paint.mjs');
    const wall=noPaintDisplay({panels:createPanels(),sound:()=>({ready:false}),renderer:'webgpu'});
    const eye={x:3,y:2,z:-5},dir={x:.58,z:-.81};
    const next=()=>new Promise(resolve=>setTimeout(resolve,14));
    const launch=performance.now();
    let retries=0, marks=[];
    const submit=async(turn,frame,base='blank')=>{
      const start=performance.now();
      wall.receive({round:0,turn,marks,base,age:frame<0 ? 0:frame+between-1,limit:37});
      do {
        const now=performance.now();
        wall.tick(now,eye,dir);
        wall.panel.step();
        const status=wall.stats();
        retries=Math.max(retries,status.retries);
        if(status.frame!==undefined && status.settled) return status;
        if (now-start>13000) throw Error('Stuck at '+JSON.stringify(status));
        await next();
      } while(true);
    };
    try {
      const first=await submit(0,144);
      const ms=Math.round(performance.now()-launch);
      // Inspect the paper between suggestions, above the brush label.
      const plain=()=>{
        const pixels=wall.panel.pixels.subarray(0,128*112*4);
        return pixels.every((value,i)=>value===pixels[i%4]);
      };
      await submit(0,-1,'garden');
      const illustrated=!plain();
      await submit(0,-1);
      const blank=plain();
      const frames=new Set();
      for (let t=0; t<paintOrder.length; t++) {
        const picture=await submit(t,100);
        frames.add(picture.checksum);
        marks.push([t,picture.frame]);
      }
      const complete=await submit(37,0);
      const final=complete.checksum;
      wall.leave();
      const back=await submit(37,0);
      return {ms,retries,first:first.checksum,illustrated,blank,frames:frames.size,final,joined:back.checksum};
    } finally {wall.leave();}
  });
  console.log(info);
  assert.equal(info.retries,2);
  assert.equal(loads,4);
  assert.ok(info.illustrated && info.blank,'the wall must distinguish old paintings from new paper');
  assert.equal(info.frames,37);
  assert.equal(info.final,info.joined);
  assert.deepEqual(errors,[]);
  assert.deepEqual(heavy,[]);
  console.log('Shared 2D wall recovered, changed on every brush, and rejoined without the 3D engine');
} finally {
  await browser?.close();
  await server.close();
  await rm(stateDir,{recursive:true,force:true});
}
