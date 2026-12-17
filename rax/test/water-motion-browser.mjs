// Exercise the actual Rax view, including water contacts on the player rig.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { existsSync } from 'node:fs';
import { mkdtemp,rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';
const dir=await mkdtemp(join(tmpdir(),'rax-bowl-view-')),app=createRaxServer({stateDir:dir,guests:false,listHandles:async()=>[]});
const probe=`
import {DRAIN_AT,WASH_END} from './bowl-ship.mjs';
import {LensWater} from './lens-water.mjs';
const wetFrame=LensWater.prototype.frame;
let coverage,particles;
LensWater.prototype.frame=function(...args) {
  particles=args.at(-1);
  const wet=wetFrame.apply(this,args);
  coverage=wet ? wet.pixels.reduce((n,p)=>n+(p>0),0)/wet.pixels.length : 0;
  return wet;
};
import {createView} from './view.mjs';
import {Sfx} from './sfx.mjs';
import {CFG,DT,STAGE,STAGE_HALF,spawn,move,slabOf} from './world.mjs';
const canvas=document.querySelector('#game'), view=await createView(canvas);
let now=performance.now();
performance.now=()=>now;
window.wetShot=async ([mode,time])=>{
  now+=100;
  const camera={x:0,y:time<0?1.9:3.1,z:-3.5,yaw:0,pitch:time>=2?0:-12};
  const slab={...slabOf(STAGE_HALF),round:STAGE_HALF,ship:true};
  view.render({windSeconds:Date.UTC(2026,11,13)/1000+15+time,
    roomKey:STAGE,half:STAGE_HALF,seat:-1,camera,me:null,shotSlab:slab,
    players:[],roof:true,bare:true,stageScheme:'practice',items:[],shadows:false,sunAt:.43});
  await new Promise(requestAnimationFrame);
  // Fly a drop through the upper right of the moving particle system.
  if(mode==='launch') particles.push({x:-.115,y:3.17,z:-3.19,vx:0,vy:.35,vz:-2.9,size:.026,life:.6,air:false});
  return coverage;
};
window.waterShot=async mode=>{
  now+=1000;
  const walking=mode==='wade'||mode==='first';
  const slab={...slabOf(STAGE_HALF),round:STAGE_HALF,ship:true};
  const age=mode==='drain' ? DRAIN_AT+6 : mode==='dive' ? 18 : DRAIN_AT+(WASH_END-DRAIN_AT)*.625;
  const camera=mode==='dive'?{x:0,y:1,z:-4,yaw:0,pitch:6}:
    mode==='drain'?{x:1.2,y:6.4,z:-3.4,yaw:-20,pitch:-52}:
    {x:1.5,y:1.64,z:-3.1,yaw:-26,pitch:1};
  // The drain has exposed the centre by now. Jump and wade in the wet ring.
  let p={...spawn(0),x:0,z:4.5,y:CFG.eyeHeight,seat:0,vx:0,vy:0,vz:0,onGround:true,alive:true,
    yaw:0,lookYaw:0,pitch:0,lookPitch:0,respawnTick:-1000};
  const hits=[], bubbles=[];
  for(let i=0;i<(mode==='jump'?12:walking?60:mode==='drain'?12:3);i++) {
    now+=DT*1000;
    const seconds=Date.UTC(2026,11,13)/1000+age+i*DT;
    p=move(p,{seq:i,yaw:0,pitch:0,fwd:+walking,right:0,buttons:+(mode==='jump'&&i===2),jumpPressed:mode==='jump'&&i===2},
      [],i*DT,[slab],false,null,STAGE_HALF,null,null,seconds);
    view.render({windSeconds:seconds,roomKey:STAGE,half:STAGE_HALF,seat:mode==='first'?0:-1,camera:mode==='first'?null:camera,
      me:mode==='first'?{...p,pitch:-54,lookPitch:-54}:null,shotSlab:slab,
      players:mode==='jump'||walking?[p]:[],roof:true,bare:true,stageScheme:'practice',items:[],shadows:false,
      sunAt:.43,onSplash:hit=>hits.push(hit.kind),onBubbles:hit=>bubbles.push(hit.kind),
      onFootfall:(_,wet)=>hits.push(wet?'wet':'dry')});
    await new Promise(requestAnimationFrame);
  }
  if (mode==='wade') {
    const sfx=new Sfx({audible:()=>true});
    const audio=sfx.audio=new OfflineAudioContext(2,44100,44100);
    sfx.pulseAir=audio.destination;
    Object.defineProperty(sfx,'ready',{value:true});
    sfx.splash({kind:'step',x:0,y:0,z:0,power:.5});
    const buffer=await audio.startRendering();
    if(!buffer.getChannelData(0).some(x=>Math.abs(x)>.0001)) throw Error('silent step');
  }
  return {hits,bubbles};
};
`;
let browser;
try{
  await app.ready;app.server.listen(0,'127.0.0.1');await once(app.server,'listening');
  browser=await chromium.launch({channel:existsSync('/Applications/Google Chrome.app')?'chrome':undefined,args:['--enable-unsafe-webgpu']});
  const page=await browser.newPage({viewport:{width:640,height:400},reducedMotion:'no-preference'});
  const errors=[];page.on('pageerror',e=>errors.push(e.message));
  page.on('console',m=>{if(/validation error|error while parsing WGSL|shader.*failed/i.test(m.text())) errors.push(m.text().slice(0,700));});
  page.on('response',r=>{ if(r.status()>=400 && r.url().includes('.mjs')) errors.push(r.status()+' '+r.url()); });
  await page.route('**/client.mjs*',r=>r.fulfill({contentType:'application/javascript',body:probe}));
  await page.goto('http://127.0.0.1:'+app.server.address().port+'/?grain=0&lens=0&fovea=0'+(process.env.RAX_BOWL_GL?'&gl':''));
  await page.waitForFunction(()=>window.waterShot).catch(e=>{throw Error(JSON.stringify(errors),{cause:e});});
  for(const mode of ['drain','dive','jump','wade','first']) {
    const {hits,bubbles}=await page.evaluate(m=>waterShot(m),mode);
    if(process.env.RAX_WATER_CAPTURE) await page.screenshot({path:join(process.env.RAX_WATER_CAPTURE,mode+'.png')});
    if(mode==='drain') assert.ok(bubbles.includes('drain'),'air reaches the grate');
    if(mode==='wade'||mode==='first') {
      assert.ok(hits.includes('step'),'the planted shoe splashes during a stride');
      assert.ok(bubbles.includes('wade'),'submerged legs sweep through the water');
      assert.ok(bubbles.includes('drops'),'spray falls back in the water');
    }
    if(mode==='first') {
      assert.ok(hits.includes('wet'),'water replaces the dry step in first person');
      assert.ok(!hits.includes('dry'));
    }
    if(mode==='jump') assert.deepEqual(hits,['jump'],'jumping from the shallows splashes once');
  }
  const coverage={};
  for(const [mode,t] of Object.entries({under:-.06,rise:0,sheet:.24,drips:.68,beads:1.12,launch:2,impact:2.1,mist:2.2})) {
    coverage[mode]=await page.evaluate(args=>wetShot(args),[mode,t]);
    if(process.env.RAX_WATER_CAPTURE) await page.screenshot({path:join(process.env.RAX_WATER_CAPTURE,mode+'.png')});
  }
  console.log(coverage);
  assert.deepEqual(errors,[]);
  assert.equal(coverage.under,0);
  assert.ok(coverage.sheet>.85 && coverage.sheet>coverage.drips && coverage.drips>coverage.beads && coverage.beads>0);
  assert.equal(coverage.launch,0);
  assert.ok(coverage.mist>0 && coverage.mist<.02,'a single spray hit leaves a small cluster');
  console.log('Water and shallows passed.');
}finally{await browser?.close();await app.close();await rm(dir,{recursive:true,force:true});}
