// Measure the drawn marble receiver in the real stage renderer.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { mkdtemp,rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';
const dir=await mkdtemp(join(tmpdir(),'rax-bowl-view-')),app=createRaxServer({stateDir:dir,guests:false,listHandles:async()=>[]});
const probe=`
import {createView} from './view.mjs';
import {Projector} from './project.mjs';
import {skinOf} from './skin.mjs';
import {nameOf} from './textures.mjs';
import {bowlHeight,bowlRings} from './skate-bowl.mjs';
import {STAGE,STAGE_HALF,spawn,eyeHeightOf} from './world.mjs';
const canvas=document.querySelector('#game'), view=await createView(canvas);
const draw=Projector.prototype.draw;
let found=null, watchingCourt=false, missing=0, feet;
const look=Projector.prototype.look;
Projector.prototype.look=function(points,...rest) {
  if(points?.length===5) feet=points[2].y;
  return look.call(this,points,...rest);
};
const veils=Projector.prototype.veils;
Projector.prototype.veils=function(points) {
  const hidden=veils.call(this,points);
  if(hidden && watchingCourt) missing++;
  return hidden;
};
Projector.prototype.draw=function(mesh,...args) {
  const skin=skinOf(mesh);
  if(!found && skin && mesh.length>1800) {
    const rings=new Set(),angles=new Set();
    let verticalError=0,uvError=0,faces=0;
    for(let t=0;t<mesh.length/18;t++) {
      if(!nameOf(skin[t*7])?.startsWith('fn:roof:')) continue;
      faces++;
      for(let v=0;v<3;v++){
        const off=t*18+v*6,x=mesh[off],y=mesh[off+1],z=mesh[off+2],r=Math.hypot(x,z);
        if(r<STAGE_HALF-.0001) verticalError=Math.max(verticalError,Math.abs(y-bowlHeight(x,z,STAGE_HALF)));
        rings.add(r.toFixed(3)); if(r>13.99)angles.add(Math.atan2(z,x).toFixed(4));
        uvError=Math.max(uvError,Math.abs(skin[t*7+v*2+1]-x/15),Math.abs(skin[t*7+v*2+2]-z/15));
      }
    }
    if(rings.size>2)found={rings:[...rings].sort(),expected:bowlRings(STAGE_HALF).map(x=>x.toFixed(3)).sort(),angles:angles.size,faces,verticalError,uvError};
  }
  watchingCourt=!!skin && nameOf(skin[0])?.startsWith('fn:roof:') && mesh.length>1800;
  try { return draw.call(this,mesh,...args); } finally { watchingCourt=false; }
};
window.crouchedCourt=function(crouchT) {
  const me={...spawn(0),x:6.8,z:-2,crouchT,duck:!!crouchT};
  me.y=eyeHeightOf(me);
  const camera={x:21,y:13,z:-6,yaw:-75,pitch:-30,cinematic:true};
  missing=0; feet=null;
  view.render({roomKey:STAGE,half:STAGE_HALF,me,players:[me],seat:0,camera,third:true,
    roof:true,bare:true,items:[],shadows:false,sunAt:.75});
  return {missing,feet};
};
window.bowlShot=async function(wave,close) {
  found=null;
  const camera=close?{x:-3,y:1.6,z:-6,yaw:78,pitch:0}:{x:18,y:15,z:19,yaw:-136,pitch:-28};
  for(let i=0;i<6;i++){view.render({roomKey:STAGE,half:STAGE_HALF,seat:-1,camera,roof:true,bare:true,stageScheme:wave?'flying-heads':'practice',wave:1,items:[],shadows:false,sunAt:.43});await new Promise(requestAnimationFrame);}
  return found;
};`;
let browser;
try{
  await app.ready;app.server.listen(0,'127.0.0.1');await once(app.server,'listening');
  browser=await chromium.launch({channel:'chrome',args:['--enable-unsafe-webgpu']});
  const page=await browser.newPage({viewport:{width:640,height:400}});
  const errors=[];page.on('pageerror',e=>errors.push(e.message));
  await page.route('**/client.mjs*',r=>r.fulfill({contentType:'application/javascript',body:probe}));
  await page.goto('http://127.0.0.1:'+app.server.address().port+'/?grain=0&lens=0&fovea=0');
  await page.waitForFunction(()=>window.bowlShot).catch(e=>{throw Error(JSON.stringify(errors),{cause:e});});
  for(const [wave,close] of [[false,false],[false,true],[true,false]]) {
    const shape=await page.evaluate(([w,c])=>bowlShot(w,c),[wave,close]);
    assert(shape);assert.deepEqual(shape.rings,shape.expected);assert.equal(shape.angles,96);
    assert(shape.verticalError<.00001 && shape.uvError<.000001);
    if(process.env.RAX_BOWL_CAPTURE) await page.screenshot({path:join(process.env.RAX_BOWL_CAPTURE,close?'bowl-bank.png':wave?'bowl-wave.png':'bowl-stage.png')});
  }
  for(const crouch of [0,.5,1]) {
    const {missing,feet} = await page.evaluate(c=>crouchedCourt(c),crouch);
    assert.equal(missing,0,'no missing roof triangles at crouch '+crouch);
    assert.ok(Math.abs(feet-.15)<.000001,'the feet sightline stays above the court at crouch '+crouch);
  }
  console.log('Practice and wave rooms render all shared bowl rings, 96 angular segments and continuous world-space marble.');
}finally{await browser?.close();await app.close();await rm(dir,{recursive:true,force:true});}
