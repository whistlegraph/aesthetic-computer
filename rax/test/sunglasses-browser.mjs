// Render a saved pair through the real room and each of the three renderers.
// RAX_LENS_BACKEND=webgl2|webgpu|canvas2d, GIB_T_CAPTURE=directory for stills.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { mkdir, mkdtemp, rm, writeFile } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { chromium } from 'playwright';
import { PNG } from 'pngjs';
import { createRaxServer } from '../server.mjs';
import { rejoinKey } from '../rejoin.mjs';
import { STAGE } from '../world.mjs';
import { SEA_PERIOD, tide } from '../bowl-ship.mjs';
import { scrollCamera } from './camera-wheel.mjs';

function sample({data,width,height},x0,y0,x1,y1) {
  const sum=[0,0,0];
  let n=0;
  for(let y=Math.floor(y0*height);y<y1*height;y++) for(let x=Math.floor(x0*width);x<x1*width;x++){
    const p=4*(y*width+x);
    for(let k=0;k<3;k++) sum[k]+=data[p+k];
    n++;
  }
  return sum.map(v=>v/n);
}
// Sample the same ray on the short-axis camera after a resize. Tall
// screens crop the temples. Wide ones see past both pairs of hinge pins.
function frameInk(image,x,y) {
  const {width,height}=image, unit=Math.min(width,height);
  const w=unit/width, h=unit/height;
  return Math.max(...sample(image,.5+(x-.004)*w,.5+(y-.004)*h,.5+(x+.004)*w,.5+(y+.004)*h));
}
const brow=image=>frameInk(image,0,-.478);
const sky=image=>sample(image,.41,.17,.59,.27);

const backend=process.env.RAX_LENS_BACKEND || 'webgl2', gpu=backend==='webgpu';
const capture=process.env.GIB_T_CAPTURE;
const stateDir=await mkdtemp(join(tmpdir(),'rax-shades-'));
const handle='jeffrey', accountId='fixture:'+handle;
const id=rejoinKey({handle,accountId});
// Keep the world and its clock moving together, well clear of the wave.
// A change of dye mid-comparison would look like a change of lens.
const clock=Date.now, {cycle,age}=tide(clock()/1000);
const offset=Math.round((90-age+(5-cycle%12)*SEA_PERIOD)*1000);
Date.now=()=>clock()+offset;
process.env.RAX_BOWL_WRIST='attached';
await writeFile(join(stateDir,'scores.json'),JSON.stringify({sunglasses:{[id]:'rose'}}));
const app=createRaxServer({stateDir,guests:true,oneRoom:true,listHandles:async()=>[handle],
  resolveHandleColors:async()=>null,verifyIdentity:async token=>({handle:token,sub:'fixture:'+token})});
let browser;
try {
  if(capture) await mkdir(capture,{recursive:true});
  await app.ready;
  app.server.listen(0,'127.0.0.1');
  await once(app.server,'listening');
  const linux=process.platform==='linux';
  browser=await chromium.launch({channel:gpu && linux ? undefined : process.env.RAX_CHROME_CHANNEL || undefined,
    args:['--enable-unsafe-webgpu','--enable-unsafe-swiftshader','--disable-background-timer-throttling',
      '--disable-renderer-backgrounding','--host-resolver-rules=MAP * ~NOTFOUND, EXCLUDE 127.0.0.1',
      ...(linux?['--ignore-gpu-blocklist',...(gpu?
        ['--use-angle=vulkan','--enable-features=Vulkan','--use-vulkan=native','--disable-vulkan-surface']:
        ['--use-angle=gl'])]:[])]});
  const errors=[];
  const page=await browser.newPage({viewport:{width:1120,height:700}});
  page.on('pageerror',e=>{if(!errors.length)console.error(e.stack?.slice(0,640)); errors.push(e.message);});
  page.on('console',msg=>{
    if(/GPU validation|GL_INVALID|uncaptured.*GPU|error.*shader|shader.*error|failed to compile|unavailable.*webg/i.test(msg.text())){
      if(errors.length<3)console.error(msg.text().slice(0,660));
      errors.push(msg.text().slice(0,160));
    }
  });
  await page.addInitScript(({handle,software})=>{
    window.acTOKEN=handle;
    if(software){
      const get=HTMLCanvasElement.prototype.getContext;
      HTMLCanvasElement.prototype.getContext=function(kind,...args){
        return kind.startsWith('webgl') ? null : get.call(this,kind,...args);
      };
    }
  },{handle,software:backend==='canvas2d'});
  const base='http://127.0.0.1:'+app.server.address().port;
  const url=base+'/?debug&sun=0.42&grain=0'+(gpu?'':'&gl');
  await page.goto(url);
  await page.waitForFunction(()=>window.raxDebug?.().seat>=0 && raxDebug().player?.y<1.9 && !raxDebug().orbitMix);
  assert.equal(await page.locator('#game').getAttribute('data-engine'),backend);
  const seat=await page.evaluate(()=>raxDebug().seat);
  const match=app.rooms.get(STAGE).match;
  const body=match.seats[seat];
  assert.equal(body.sunglasses,'rose');
  Object.assign(body.player,{x:3,z:-10,vx:0,vy:0,vz:0,pitch:0,yaw:-14,onGround:true,skyEntry:false});
  await page.evaluate(()=>raxLook({yaw:-14,pitch:-4}));
  const shoot=async(name,view=page)=>{
    await view.waitForTimeout(620);
    assert.equal(errors.length,0,errors[0]);
    const buf=await view.screenshot({path:capture && join(capture,name+'.png')});
    return PNG.sync.read(buf);
  };
  const wear=async name=>{
    await page.evaluate(name=>rax.say('/shades '+name),name);
    await page.waitForFunction(name=>raxDebug().sunglasses===name,name);
    assert.equal(body.sunglasses,name);
  };
  const rose=await shoot('rose');
  await wear('off');
  const clear=await shoot('clear');
  await wear('blue');
  const blue=await shoot('blue');
  const [r,g]=sky(rose), [cr,cg,cb]=sky(clear), [br,,bb]=sky(blue);
  assert.ok(r-g>cr-cg+22,'rose warms the world');
  assert.ok(bb-br>cb-cr+22,'blue cools the world');
  assert.ok(brow(rose)<110 && brow(blue)<110 && brow(clear)>145,'the brow disappears on removal');
  for(const name of ['yellow','orange','dark']) {
    await wear(name);
    const image=await shoot(name);
    assert.ok(brow(image)<110);
    const [red,green,b]=sky(image);
    if(name==='dark') assert.ok(red+green+b<.83*(cr+cg+cb));
    else assert.ok(red-b>cr-cb+18);
  }
  await wear('rose');
  await scrollCamera(page);
  await page.waitForFunction(()=>raxDebug().third && raxDebug().deviceProgress>.9);
  assert.ok(brow(await shoot('third'))>145,'the drone has no sunglasses');
  await scrollCamera(page,false);
  await page.waitForFunction(()=>!raxDebug().third && raxDebug().deviceProgress<.01);
  await page.evaluate(()=>raxLook({yaw:54,pitch:5}));
  assert.ok(brow(await shoot('turn'))<110);
  // Use the full 480-column software grid so the status strip clears the brow.
  for(const [name,width,height] of [['portrait',410,820],['square',640,640],['wide',1440,540],['restored',1120,700]]) {
    await page.setViewportSize({width,height});
    const image=await shoot(name);
    assert.ok(frameInk(image,0,-.468)<125 && frameInk(image,0,.48)<85,name+' brow and lower rims');
    if (name==='wide') assert.ok(frameInk(image,-.825,0)<80 && frameInk(image,.825,0)<80,'both temples');
    if (name==='portrait') assert.ok(frameInk(image,0,-.63)>150,'clear sky above the brow');
  }
  console.log(backend,'saved pair, five tints, removal, drone, turn and frame proportions after resize passed');
} finally {
  await browser?.close();
  await app.close();
  Date.now=clock;
  await rm(stateDir,{recursive:true,force:true});
}
