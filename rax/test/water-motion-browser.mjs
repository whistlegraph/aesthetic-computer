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
import {createView} from './view.mjs';
import {Sfx} from './sfx.mjs';
import {CFG,DT,STAGE,STAGE_HALF,spawn,move,slabOf} from './world.mjs';
const canvas=document.querySelector('#game'), view=await createView(canvas);
let now=performance.now();
performance.now=()=>now;
window.waterShot=async mode=>{
  now+=1000;
  const walking=mode==='wade'||mode==='first';
  const slab={...slabOf(STAGE_HALF),round:STAGE_HALF,ship:true};
  const age=mode==='drain' ? 26 : mode==='dive' ? 18 : 32.5;
  const camera=mode==='dive'?{x:0,y:1,z:-4,yaw:0,pitch:6}:
    mode==='drain'?{x:1.2,y:6.4,z:-3.4,yaw:-20,pitch:-52}:
    {x:1.5,y:1.64,z:-3.1,yaw:-26,pitch:1};
  let p={...spawn(0),x:0,z:-.5,y:CFG.eyeHeight,seat:0,vx:0,vy:0,vz:0,onGround:true,alive:true,
    yaw:0,lookYaw:0,pitch:0,lookPitch:0,respawnTick:-1000};
  const hits=[];
  for(let i=0;i<(mode==='jump'?12:walking?60:3);i++) {
    now+=DT*1000;
    const seconds=Date.UTC(2026,11,13)/1000+age+i*DT;
    p=move(p,{seq:i,yaw:0,pitch:0,fwd:+walking,right:0,buttons:+(mode==='jump'&&i===2),jumpPressed:mode==='jump'&&i===2},
      [],i*DT,[slab],false,null,STAGE_HALF,null,null,seconds);
    view.render({windSeconds:seconds,roomKey:STAGE,half:STAGE_HALF,seat:mode==='first'?0:-1,camera:mode==='first'?null:camera,
      me:mode==='first'?{...p,pitch:-54,lookPitch:-54}:null,shotSlab:slab,
      players:mode==='jump'||walking?[p]:[],roof:true,bare:true,stageScheme:'practice',items:[],shadows:false,
      sunAt:.43,onSplash:hit=>hits.push(hit.kind)});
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
  return hits;
};
`;
let browser;
try{
  await app.ready;app.server.listen(0,'127.0.0.1');await once(app.server,'listening');
  browser=await chromium.launch({channel:existsSync('/Applications/Google Chrome.app')?'chrome':undefined,args:['--enable-unsafe-webgpu']});
  const page=await browser.newPage({viewport:{width:640,height:400}});
  const errors=[];page.on('pageerror',e=>errors.push(e.message));
  page.on('response',r=>{ if(r.status()>=400 && r.url().includes('.mjs')) errors.push(r.status()+' '+r.url()); });
  await page.route('**/client.mjs*',r=>r.fulfill({contentType:'application/javascript',body:probe}));
  await page.goto('http://127.0.0.1:'+app.server.address().port+'/?grain=0&lens=0&fovea=0'+(process.env.RAX_BOWL_GL?'&gl':''));
  await page.waitForFunction(()=>window.waterShot).catch(e=>{throw Error(JSON.stringify(errors),{cause:e});});
  for(const mode of ['drain','dive','jump','wade','first']) {
    const hits=await page.evaluate(m=>waterShot(m),mode);
    if(process.env.RAX_WATER_CAPTURE) await page.screenshot({path:join(process.env.RAX_WATER_CAPTURE,mode+'.png')});
    if(mode==='wade'||mode==='first') assert.ok(hits.includes('step'),'the planted shoe splashes during a stride');
    if(mode==='jump') assert.deepEqual(hits,['jump'],'jumping from the shallows splashes once');
  }
  assert.deepEqual(errors,[]);
  console.log('Water and shallows passed.');
}finally{await browser?.close();await app.close();await rm(dir,{recursive:true,force:true});}
