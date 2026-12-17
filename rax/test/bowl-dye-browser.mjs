// Measure both sides of the rendered scene. The dye should reach well
// beyond the patch of water under the jet while the HUD keeps its own ink.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { chromium } from 'playwright';
import { PNG } from 'pngjs';
import { createRaxServer } from '../server.mjs';
const app=createRaxServer({guests:false,listHandles:async()=>[]});
const probe=`
import {createView} from './view.mjs';
import {STAGE,STAGE_HALF,slabOf} from './world.mjs';
import {SEA_PERIOD} from './bowl-ship.mjs';
const canvas=document.querySelector('#game'),view=await createView(canvas);
const slab={...slabOf(STAGE_HALF),round:STAGE_HALF,ship:true};
window.dyeFrame=async ({cycle,age})=>{
  for(let i=0;i<2;i++) {
    view.render({windSeconds:Date.UTC(2026,11,13)/1000+SEA_PERIOD*cycle+age,
      camera:{x:0,y:13,z:-14,yaw:0,pitch:-36},roomKey:STAGE,half:STAGE_HALF,
      seat:-1,me:null,players:[],items:[],shotSlab:slab,roof:true,bare:true,
      stageScheme:'practice',shadows:false,sunAt:.43});
    await new Promise(requestAnimationFrame);
  }
};
`;
let browser;
try {
  await app.ready;
  app.server.listen(0,'127.0.0.1');
  await once(app.server,'listening');
  const gpu=process.env.RAX_DYE_GPU;
  browser=await chromium.launch({args:gpu ? ['--enable-unsafe-webgpu','--enable-unsafe-swiftshader',
    '--use-angle=swiftshader','--enable-features=Vulkan','--use-vulkan=swiftshader'] : ['--disable-webgl']});
  const page=await browser.newPage({viewport:{width:704,height:416}});
  if (!gpu) await page.addInitScript(()=>Object.defineProperty(navigator,'gpu',{value:undefined}));
  if (gpu==='gpu') await page.addInitScript(()=>{
    // Exercise the WGSL path on Chromium's software adapter in CI.
    if (window.GPUAdapter) {
      Object.defineProperty(GPUAdapter.prototype,'info',{get:()=>({})});
      Object.defineProperty(GPUAdapter.prototype,'isFallbackAdapter',{get:()=>false});
    }
  });
  const errors=[];
  page.on('pageerror',e=>errors.push(e.message));
  page.on('console',m=>{if(/validation error|error while parsing WGSL|shader.*failed/i.test(m.text())) errors.push(m.text().slice(0,500));});
  await page.route('**/client.mjs*',r=>r.fulfill({contentType:'application/javascript',body:probe}));
  await page.goto('http://127.0.0.1:'+app.server.address().port+'/?grain=0&lens=0'+(gpu==='gl'?'&gl':''));
  await page.waitForFunction(()=>window.dyeFrame).catch(e=>{throw Error(JSON.stringify(errors),{cause:e});});
  const samples=[];
  for (const [cycle,age] of [[0,16],[1,16],[1,76]]) {
    await page.evaluate(o=>dyeFrame(o),{cycle,age});
    const path=process.env.RAX_DYE_CAPTURE && process.env.RAX_DYE_CAPTURE+'-'+cycle+'-'+age+'.png';
    const {data,width,height}=PNG.sync.read(await page.screenshot({path}));
    const regions=[0,0,0,0];
    for(let y=0;y<height;y++) for(let x=0;x<width;x++) {
      const i=(y*width+x)*4;
      regions[+(x>=width/2)+2*(y>=height/2)]+=(data[i]-data[i+1])*4/(width*height);
    }
    samples.push(regions.map(Math.round));
  }
  assert.equal(await page.evaluate(()=>document.getElementById('game').raxStats?.backend),
    gpu==='gpu'?'webgpu':gpu==='gl'?'webgl2':'canvas2d');
  console.log('Dye red minus green in four quadrants',samples);
  assert.deepEqual(errors,[]);
  assert.ok(samples[0].every((v,i)=>v>samples[1][i]+15),'pink to turquoise reaches all four corners');
} finally {
  await browser?.close();
  await app.close();
}
