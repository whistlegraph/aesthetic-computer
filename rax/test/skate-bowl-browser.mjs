// Measure the stage surface and coping in the meshes submitted by the game.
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
import {Projector} from './project.mjs';
import {skinOf,GLASS_SURFACE,OCEAN_SURFACE} from './skin.mjs';
import {nameOf} from './textures.mjs';
import {skateCamera} from './skateboard.mjs';
import {WALK} from './bowl-walk.mjs';
import {bowlHeight,bowlRings,bowlRay} from './skate-bowl.mjs';
import {CFG,DT,STAGE,STAGE_HALF,spawn,eyeHeightOf,move,slabOf} from './world.mjs';
import {trackMotion} from './hop-preview.mjs';
import {HudStrokes} from './hud-strokes.mjs';
const canvas=document.querySelector('#game'), view=await createView(canvas);
const draw=Projector.prototype.draw;
let mirrorFaces=0, seaY, found=null, watchingCourt=false, missing=0, feet;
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
  if(skin?.[0]===GLASS_SURFACE) mirrorFaces++;
  if(skin?.[0]===OCEAN_SURFACE && seaY===undefined) {
    for(let i=0;i<mesh.length;i+=6) if(Math.hypot(mesh[i],mesh[i+2])>=20) {
      seaY=mesh[i+1]; break;
    }
  }
  if(!found && skin && mesh.length>1800) {
    const rings=new Set(),angles=new Set(), pipeHeights=new Set();
    let stoneFaces=0, jointDepth=0;
    let verticalError=0,uvError=0,faces=0;
    for(let t=0;t<mesh.length/18;t++) {
      const material=nameOf(skin[t*7]);
      if (material?.startsWith('fn:flagstone:') || material?.startsWith('fn:metal:')) {
        for (let v=0;v<3;v++) {
          const off=t*18+v*6, x=mesh[off], y=mesh[off+1], z=mesh[off+2];
          if (material.startsWith('fn:metal:')) pipeHeights.add(y.toFixed(3));
          else if (Math.hypot(x,z)<STAGE_HALF-.001) jointDepth=Math.max(jointDepth,bowlHeight(x,z,STAGE_HALF)-y);
        }
        if (material.startsWith('fn:flagstone:')) stoneFaces++;
        continue;
      }
      if(!material?.startsWith('fn:roof:')) continue;
      faces++;
      for(let v=0;v<3;v++){
        const off=t*18+v*6,x=mesh[off],y=mesh[off+1],z=mesh[off+2],r=Math.hypot(x,z);
        if(r<STAGE_HALF-.0001) verticalError=Math.max(verticalError,Math.abs(y-bowlHeight(x,z,STAGE_HALF)));
        rings.add(r.toFixed(3)); if(r>13.99)angles.add(Math.atan2(z,x).toFixed(4));
        uvError=Math.max(uvError,Math.abs(skin[t*7+v*2+1]-4-x/15),Math.abs(skin[t*7+v*2+2]-z/15));
      }
    }
    if(stoneFaces && pipeHeights.size) found={stoneFaces, jointDepth, pipeHeights:[...pipeHeights].map(Number), lip:bowlHeight(STAGE_HALF,0,STAGE_HALF)};
    else if(rings.size>2)found={rings:[...rings].sort(),expected:bowlRings(STAGE_HALF).map(x=>x.toFixed(3)).sort(),angles:angles.size,faces,verticalError,uvError};
  }
  watchingCourt=!!skin && /^fn:(roof|flagstone):/.test(nameOf(skin[0])) && mesh.length>1800;
  try { return draw.call(this,mesh,...args); } finally { watchingCourt=false; }
};
window.crouchedCourt=function(crouchT) {
  const me={...spawn(0),x:6.8,z:-2,crouchT,duck:!!crouchT};
  me.y=eyeHeightOf(me);
  const camera={x:21,y:13,z:-6,yaw:-75,pitch:-30,cinematic:true};
  missing=0; feet=null;
  view.render({windSeconds:1800000050,roomKey:STAGE,half:STAGE_HALF,me,players:[me],seat:0,camera,third:true,
    roof:true,bare:true,items:[],shadows:false,sunAt:.75});
  return {missing,feet};
};
window.walkBank = (pitch) => {
  let me={...spawn(0),x:0,z:12.6,y:bowlHeight(0,12.6,STAGE_HALF)+CFG.eyeHeight,
    yaw:0,pitch,alive:true,wrist:false,onGround:true};
  const slab={...slabOf(STAGE_HALF),round:STAGE_HALF,ship:true};
  for(let i=0;i<9;i++) {
    me=move(me,{yaw:0,pitch,fwd:1,right:0,buttons:0},[],i*DT,[slab],false,null,STAGE_HALF);
    view.render({windSeconds:1800000050,roomKey:STAGE,half:STAGE_HALF,me,players:[me],seat:0,third:true,
      deckIn:true,wheelDevice:1,devicePreview:1,shotSlab:slab,roof:true,bare:true,shadows:false,
      items:[{kind:'wrist',x:.5,z:10,y:0,wearer:-1}],frameAt:12000+pitch*20+i*1000*DT});
  }
  const eye=view.aimOrigin();
  return {distance:Math.hypot(me.x-eye.x,me.y-eye.y,me.z-eye.z),out:view.deviceProgress(),watch:!!view.wristSpeaker()};
};
window.chaseBank = () => {
  const x=0,z=12.5,me={...spawn(0),wrist:true,x,z,y:bowlHeight(x,z,STAGE_HALF)+1.7,alive:true,
    yaw:180,lookYaw:180,lookPitch:-8,bike:true,monowheel:{type:'skateboard',speed:7,roll:0}};
  view.render({windSeconds:1800000050,roomKey:STAGE,half:STAGE_HALF,me,players:[me],seat:0,third:true,
    wheelDevice:1,shotSlab:{round:STAGE_HALF},roof:true,bare:true,shadows:false,boomLength:5});
  const eye=view.aimOrigin(), chest={x,y:me.y-.55,z};
  const dx=eye.x-x,dy=eye.y-chest.y,dz=eye.z-z,len=Math.hypot(dx,dy,dz);
  return {len,blocked:!!bowlRay(chest,{x:dx/len,y:dy/len,z:dz/len},len,STAGE_HALF)};
};
window.pipeChase = progress => {
  const launchVy=12, z=.965*STAGE_HALF, t=2*launchVy*progress/CFG.gravity;
  const me={...spawn(0),wrist:true,x:0,z,y:bowlHeight(0,z,STAGE_HALF)+CFG.eyeHeight+launchVy*t-CFG.gravity*t*t/2,
    vx:0,vz:0,vy:launchVy-CFG.gravity*t,alive:true,onGround:false,yaw:180*progress,bike:true,
    monowheel:{type:'skateboard',speed:13,roll:0,slope:1.2*Math.cos(Math.PI*progress),
      pipe:{launchVy,out:4,along:0,r:z,air:4}}};
  let cam={yaw:0,pitch:10};
  for(let i=0;i<=Math.round(t*60);i++)
    cam=skateCamera({...me,vy:launchVy-CFG.gravity*i/60},cam.yaw,cam.pitch,1/60);
  me.lookYaw=cam.yaw; me.lookPitch=cam.pitch;
  if(progress===1) {
    me.onGround=true;
    delete me.monowheel.pipe;
  }
  view.render({windSeconds:1800000050,roomKey:STAGE,half:STAGE_HALF,me,players:[me],seat:0,third:true,wheelDevice:1,
    shotSlab:{round:STAGE_HALF},roof:true,bare:true,shadows:false,boomLength:4,frameAt:5000+t*1000});
  const eye=view.aimOrigin();
  return {height:eye.y-(me.y-eyeHeightOf(me)), pitch:cam.pitch, distance:Math.hypot(eye.x,eye.z-z),
    insideRail:Math.hypot(eye.x,eye.z)<WALK.railAt};
};
window.debugJump = async board => {
  let me={...spawn(0),x:0,y:CFG.eyeHeight,z:-3,vx:0,vy:0,vz:9,yaw:0,alive:true,onGround:true,
    bike:board,monowheel:board?{type:'skateboard',speed:9,roll:0}:null};
  const slab={...slabOf(STAGE_HALF),round:STAGE_HALF}, fixed=[slab];
  let hop=null;
  for(let i=1;i<=9;i++){
    const cmd={buttons:i===1?1:0,yaw:0,right:.35,fwd:0}, before=me;
    me=move(before,cmd,[],i*DT,fixed,false,null,STAGE_HALF);
    hop=trackMotion(hop,before,me,cmd,i,[],fixed,false,null,STAGE_HALF);
  }
  let width, segments;
  const project=HudStrokes.prototype.project;
  HudStrokes.prototype.project=function(lines,camera,w,h,radius){
    width=radius;
    segments=lines.length;
    return project.call(this,lines,camera,w,h,radius);
  };
  try {
    me.lookYaw=34; me.lookPitch=-16;
    for(let i=0;i<5;i++) {
      view.render({windSeconds:1800000050,roomKey:STAGE,half:STAGE_HALF,me,players:[me],seat:0,third:true,wheelDevice:1,
        shotSlab:slab,roof:true,stats:true,physicsDebug:{hop,fraction:i/5,vy:me.vy,speed:Math.hypot(me.vx,me.vz),grounded:me.onGround},shadows:false,boomLength:4});
      await new Promise(requestAnimationFrame);
    }
  } finally { HudStrokes.prototype.project=project; }
  return {width,segments};
};
window.mirrorShot=async (yaw,z,age) => {
  mirrorFaces=0;
  const me={...spawn(0),x:0,z,y:CFG.eyeHeight+bowlHeight(0,z,STAGE_HALF),seat:0,onGround:true,alive:true,
    yaw,lookYaw:yaw,pitch:0,lookPitch:0,respawnTick:-1000};
  const slab={...slabOf(STAGE_HALF),round:STAGE_HALF};
  for(let i=0;i<5;i++) {
    view.render({windSeconds:Date.UTC(2026,11,13)/1000+age+i/60,roomKey:STAGE,half:STAGE_HALF,
      me,players:[me],seat:0,shotSlab:slab,roof:true,stageScheme:'practice',items:[],shadows:false,sunAt:.43});
    await new Promise(requestAnimationFrame);
  }
  return mirrorFaces && canvas.raxStats?.glass?.triangles || 0;
};
window.swell=async (age,position) => {
  seaY=undefined;
  const board=position==='board';
  const camera=board?{x:-.8,y:1.15,z:-2,yaw:0,pitch:-25}:position==='sea'?{x:28,y:11,z:-24,yaw:-48,pitch:-14}:
    position==='rim'?{x:0,y:5.8,z:15,yaw:15,pitch:-13}:
    position==='swim'?{x:0,y:-.15,z:24,yaw:12,pitch:0}:
    position==='hull'?{x:0,y:1.6,z:-39,yaw:0,pitch:0}:
    position==='deck'?{x:-2,y:1.65,z:-7,yaw:8,pitch:3}:
    {x:8,y:17,z:-17,yaw:-25,pitch:-40};
  for(let i=0;i<3;i++) {
    view.render({windSeconds:Date.UTC(2026,11,13)/1000+age,roomKey:STAGE,half:STAGE_HALF,seat:-1,
      camera,roof:true,bare:!board,stageScheme:'practice',items:[],shadows:false,sunAt:.43,
      bikes:board?[['skateboard-1',-.8,CFG.eyeHeight,0,73,-1,0]]:[]});
    await new Promise(requestAnimationFrame);
  }
  return {seaY,backend:canvas.raxStats?.backend};
};
window.bowlShot=async function(wave,close) {
  found=null;
  const camera=close?{x:-3,y:1.6,z:-6,yaw:78,pitch:0}:{x:18,y:15,z:19,yaw:-136,pitch:-28};
  for(let i=0;i<6;i++){view.render({windSeconds:1800000050,roomKey:STAGE,half:STAGE_HALF,seat:-1,camera,roof:true,bare:true,stageScheme:wave?'flying-heads':'practice',wave:1,items:[],shadows:false,sunAt:.43});await new Promise(requestAnimationFrame);}
  return found;
};`;
let browser;
try{
  await app.ready;app.server.listen(0,'127.0.0.1');await once(app.server,'listening');
  browser=await chromium.launch({channel:existsSync('/Applications/Google Chrome.app')?'chrome':undefined,args:['--enable-unsafe-webgpu']});
  const page=await browser.newPage({viewport:{width:640,height:400}});
  const errors=[];page.on('pageerror',e=>errors.push(e.message));
  // Compile the full WebGPU world shader even on machines where the
  // renderer prefers WebGL to a software adapter.
  if(process.env.RAX_BOWL_WGSL) await page.route('**/lens-host.mjs*',async route=>{
    const response=await route.fetch();
    await route.fulfill({response,body:await response.text()+'\nglobalThis.bowlShaders=[world,LENS];'});
  });
  await page.route('**/client.mjs*',r=>r.fulfill({contentType:'application/javascript',body:probe}));
  await page.goto('http://127.0.0.1:'+app.server.address().port+'/?grain=0&lens=0&fovea=0'+(process.env.RAX_BOWL_GL?'&gl':''));
  await page.waitForFunction(()=>window.bowlShot).catch(e=>{throw Error(JSON.stringify(errors),{cause:e});});
  if(process.env.RAX_BOWL_WGSL) {
    const problems=await page.evaluate(async()=>{
      const adapter=await navigator.gpu.requestAdapter(), device=await adapter.requestDevice();
      try {
        const errors=[];
        for(const code of window.bowlShaders) {
          const info=await device.createShaderModule({code}).getCompilationInfo();
          errors.push(...info.messages.filter(m=>m.type==='error').map(m=>[m.lineNum,m.message]));
        }
        return errors;
      } finally {device.destroy();}
    });
    assert.deepEqual(problems,[]);
    console.log('WebGPU world and lens shaders compiled');
  }
  for(const [wave,close] of [[false,false],[false,true],[true,false]]) {
    const shape=await page.evaluate(([w,c])=>bowlShot(w,c),[wave,close]);
    assert(shape);
    if (shape.stoneFaces) {
      assert(Math.abs(shape.jointDepth-.025)<.0001);
      assert(shape.pipeHeights.length >= 5 && Math.max(...shape.pipeHeights) > shape.lip+.06);
    } else {
      assert.deepEqual(shape.rings,shape.expected);assert.equal(shape.angles,96);
      assert(shape.verticalError<.00001 && shape.uvError<.000001);
    }
    if(process.env.RAX_BOWL_CAPTURE) await page.screenshot({path:join(process.env.RAX_BOWL_CAPTURE,close?'bowl-bank.png':wave?'bowl-wave.png':'bowl-stage.png')});
  }
  for(const progress of [.25,.5,.75,.95,1]) {
    const frame=await page.evaluate(p=>pipeChase(p),progress);
    if(process.env.RAX_BOWL_CAPTURE) console.log(progress,frame);
    if (progress === .5) assert(frame.height < .9 && frame.pitch > 8, 'low drone looking up at the apex');
    if (progress === .25) assert(frame.pitch > 17, 'track the rising board into the sky');
    assert(frame.height >= .299 && frame.height < 1.55 && frame.distance > 2, 'the lens stays low and behind the rider');
    if (progress === 1) assert(frame.insideRail, 'the rail stays behind the drone at landing');
    if(process.env.RAX_BOWL_CAPTURE) await page.screenshot({path:join(process.env.RAX_BOWL_CAPTURE,'pipe-'+progress+'.png')});
  }
  const chase=await page.evaluate(()=>chaseBank());
  assert(chase.len>.3 && !chase.blocked,'the chase lens stays clear of the returning bank');
  for(const pitch of [-62,0]) {
    const pose=await page.evaluate(p=>walkBank(p),pitch);
    assert(!pose.watch && !pose.out && pose.distance<.2,JSON.stringify(pose));
    if(process.env.RAX_BOWL_CAPTURE) await page.screenshot({path:join(process.env.RAX_BOWL_CAPTURE,'walk-'+pitch+'.png')});
  }
  for(const crouch of [0,.5,1]) {
    const {missing,feet} = await page.evaluate(c=>crouchedCourt(c),crouch);
    assert.equal(missing,0,'no missing roof triangles at crouch '+crouch);
    assert.ok(Math.abs(feet-.15)<.000001,'the feet sightline stays above the court at crouch '+crouch);
  }
  for(const board of [false,true]) {
    const {width,segments}=await page.evaluate(b=>debugJump(b),board);
    assert(width===1.5 && segments>40,'wide motion strokes including contact rings');
    if(process.env.RAX_BOWL_CAPTURE) await page.screenshot({path:join(process.env.RAX_BOWL_CAPTURE,board?'board.png':'hop.png')});
  }
  const phases=process.env.RAX_BOWL_CAPTURE ? [[37,'board'],[35,'sea'],[36,'sea'],[24,'hull'],[26,'hull'],[28,'hull'],[33,'rim'],[32,'swim'],[4,'sea'],[5.5,'deck'],[8.8,'deck'],[9.45,'deck'],[10.6,'deck'],[6,'top'],[8,'top'],[11,'deck'],[14,'top'],[20,'top']] :
    [[37,'board'],[35,'sea'],[36,'sea'],[4,'sea'],[8,'top'],[20,'top']];
  for (const [yaw,z,age] of [[0,0,35],[0,9.6,36],[0,11.45,38],[0,12.25,39],[0,12.92,40],[180,9.6,37]]) {
    const count=await page.evaluate(args=>mirrorShot(...args),[yaw,z,age]);
    if(process.env.RAX_BOWL_CAPTURE) await page.screenshot({path:join(process.env.RAX_BOWL_CAPTURE,'mirror-'+age+'.png')});
    if(process.env.RAX_BOWL_GL) assert.equal(count>0,yaw===0,'draw the mirror only while it is in view');
  }
  let lastSea;
  for(const [age,pos] of phases) {
    const {seaY,backend}=await page.evaluate(([t,p])=>swell(t,p),[age,pos]);
    if(pos==='sea' && age>=35) {
      assert.ok(Number.isFinite(seaY),'ocean submitted to the projector');
      if(lastSea!==undefined) assert.ok(Math.abs(lastSea-seaY)>.01,'the displaced surface moves');
      lastSea=seaY;
      console.log('Ocean',backend,age,seaY);
      if(process.env.RAX_BOWL_GL) assert.equal(backend,'webgl2');
    }
    if(process.env.RAX_BOWL_CAPTURE) await page.screenshot({path:join(process.env.RAX_BOWL_CAPTURE,'wash-'+age+'.png')});
  }
  assert.deepEqual(errors,[]);
  console.log('Stage geometry, coping, court visibility and motion overlays passed.');
}finally{await browser?.close();await app.close();await rm(dir,{recursive:true,force:true});}
