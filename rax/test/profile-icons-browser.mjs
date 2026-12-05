// The FF1 hides controls during its cinematic shot while keeping the pilot's identity.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { mkdtemp, rm } from 'node:fs/promises';
import { join } from 'node:path';
import { tmpdir } from 'node:os';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';

const probe = `
import { createView } from './view.mjs';
import { Projector } from './project.mjs';
import { ff1Player } from './pair-desk.mjs';
const canvas=document.querySelector('#game'), view=await createView(canvas);
const overlay=Projector.prototype.overlay;
let row;
Projector.prototype.overlay=function(mesh,w,h,...rest) {
  const colors=new Map(), cameraInks=[0x7fd4ff,0x287592,0xf2a34c,0xc34e77,0x343451,0xafeee4];
  for(let i=0;i<mesh.length;i+=6) {
    const rgb=(Math.round(mesh[i+3]*255)<<16)|(Math.round(mesh[i+4]*255)<<8)|Math.round(mesh[i+5]*255);
    if(rgb!==0x6cdd54 && rgb!==0xb44887 && !cameraInks.includes(rgb)) continue;
    const points=colors.get(rgb) || [];
    points.push([w/2-mesh[i],h/2-mesh[i+1]]);colors.set(rgb,points);
  }
  if(colors.has(0x6cdd54)) {
    const agentPixels=[];
    for(let i=0;i<mesh.length;i+=6){
      const rgb=(Math.round(mesh[i+3]*255)<<16)|(Math.round(mesh[i+4]*255)<<8)|Math.round(mesh[i+5]*255);
      if([0x46c85a,0xb44887,0x782c5c].includes(rgb)) agentPixels.push(h/2-mesh[i+1]);
    }
    const name=colors.get(0x6cdd54), right=Math.max(...name.map(p=>p[0]));
    const agent=colors.get(0xb44887), agentLeft=agent ? Math.min(...agent.map(p=>p[0])) : Infinity;
    const painted=cameraInks.map(ink=>(colors.get(ink)||[]).filter(p=>p[0]>=right && p[0]<agentLeft));
    const cam=painted.flat();
    const top=Math.min(...name.map(p=>p[1])), bottom=Math.max(...name.map(p=>p[1]));
    row={right,top,bottom,agentMid:agentPixels.length?(Math.min(...agentPixels)+Math.max(...agentPixels))/2:null,colors:painted.filter(p=>p.length).length,agentLeft:Number.isFinite(agentLeft)?agentLeft:null,
      left:cam.length?Math.min(...cam.map(p=>p[0])):null, end:cam.length?Math.max(...cam.map(p=>p[0])):null,
      topIcon:cam.length?Math.min(...cam.map(p=>p[1])):null,
      bottomIcon:cam.length?Math.max(...cam.map(p=>p[1])):null};
  }
  return overlay.call(this,mesh,w,h,...rest);
};
window.scanLayout=(spectator,scanner,object,login=false)=>{
  const self={handle:'pilot',name:'pilot',owner:'local',seat:spectator?-1:0};
  const code=object?{id:'wheel',code:'6oj',vehicle:true,name:'monowheel',x:3,y:1,z:3}:null;
  view.render({camera:{x:0,y:3,z:0,yaw:0,pitch:0},players:[],seat:self.seat,
    spectator,scanner,focusObject:code,self,members:[self,{owner:'peer',seat:2}],stats:true,
    pair:login?{url:'https://rax.ac/1234',address:'1234'}:null,shadows:false});
  const regions=canvas.raxStats.hudRegions;
  return {join:regions.find(r=>r.id===(login?'pair':'invite')),object:regions.find(r=>r.id==='code')||null};
};
window.drawProfile=async({handle,name,agents,mode})=>{
  row=null;
  const self={handle,name,seat:-1,owner:'local',colors:Array.from({length:handle.length+1},()=>({r:108,g:221,b:84}))};
  const camera={x:0,y:3,z:0,yaw:90,pitch:0,zoom:1};
  const peer={handle:'other',owner:'other',seat:-1};
  const state={camera,version:"abc123",input:"pad",padSaid:{id:"Xbox",battery:77}, served:"ca",
    deployPhase:mode==="ordinary"?1:0,seat:-1,spectator:true,self,owner:'local',members:[peer,self],agents,shadows:false,
    scheme:mode==='spectator'?{}:null,bare:mode==='cinematic',idleCamera:mode==='cinematic'?{...camera,weight:1}:null};
  for(let i=0;i<4;i++){view.render(state);await new Promise(requestAnimationFrame);}
  await new Promise(r=>setTimeout(r,135));view.render(state);
  const rects=window.raxStatusStrip.rects;
  const center=ink=>{
    const faces=rects.filter(r=>r[5]===ink);
    return faces.length ? (Math.min(...faces.map(r=>r[1]))+Math.max(...faces.map(r=>r[1]+r[4])))/2 : null;
  };
  return {...row,ff1Player,engine:canvas.dataset.engine,centers:{
    badge:center(0x28323c), pad:center(0x26272e), charge:center(0xa4dba7), fpsGraph:center(0x1c222b)
  }};
};`;
const dir=await mkdtemp(join(tmpdir(),'rax-profile-icons-')),app=createRaxServer({stateDir:dir,guests:false,listHandles:async()=>[]});
let browser;
try {
  await app.ready;app.server.listen(0,'127.0.0.1');await once(app.server,'listening');
  browser=await chromium.launch({channel:'chrome',args:['--enable-unsafe-webgpu']});
  const page=await browser.newPage({viewport:{width:960,height:540}});
  await page.addInitScript(()=>Object.defineProperty(navigator,'gpu',{value:undefined}));
  const errors=[];
  page.on('pageerror',e=>errors.push(e.message));
  await page.route('**/client.mjs*',r=>r.fulfill({contentType:'application/javascript',body:probe}));
  await page.goto('http://127.0.0.1:'+app.server.address().port+'/?console=ff1&grain=0');
  await page.waitForFunction(()=>window.drawProfile);
  for (const login of [false,true]) {
    const anchor=(await page.evaluate(l=>scanLayout(false,false,false,l),login)).join;
    assert(anchor && anchor.x>0);
    for(const [drone,scan,focus] of [[false,false,true],[false,true,true],[true,false,true],[true,true,true],[true,true,false]]) {
      const layout=await page.evaluate(args=>scanLayout(...args),[drone,scan,focus,login]);
      assert.deepEqual(layout.join,anchor);
      assert.equal(!!layout.object,drone && scan && focus);
    }
  }
  const rows=[];
  for(const [handle,name,agents,mode] of [
    ['jeffrey','',0,'cinematic'],['jeffrey','',2,'cinematic'],['jeffrey','nori',1,'spectator'],
    ['li','',0,'cinematic'],['a-name-with-a-long-tail','',1,'cinematic'],['li','nori',1,'ordinary']]) {
    const row=await page.evaluate(s=>drawProfile(s),{handle,name,agents,mode});
    rows.push(row);
    for(const value of Object.values(row.centers)) {
      assert(value!==null && Math.abs(value-row.centers.badge)<=.5, JSON.stringify(row.centers));
    }
    assert(row.ff1Player,JSON.stringify(row));
    if(agents) assert(Math.abs(row.agentMid-(row.top+row.bottom)/2)<=.5,JSON.stringify(row));
    if(mode==='ordinary') {
      assert.equal(row.left,null);
      assert.equal(row.agentLeft-row.right,5);
    } else {
      // All widths are in native HUD pixels; the leftmost painted column is five beyond the label.
      assert.equal(row.left-row.right,5,JSON.stringify({mode,handle,row}));
      assert.equal(row.end-row.left,9);
      assert.equal(row.colors,6,'camera housing, lens and tally inks at native scale');
      assert(Math.abs((row.topIcon+row.bottomIcon)-(row.top+row.bottom))<=1,JSON.stringify(row));
      if(agents) assert.equal(row.agentLeft-row.end,4);
    }
    if(handle==='jeffrey' && agents===2 && process.env.RAX_PROFILE_CAPTURE)
      await page.screenshot({path:process.env.RAX_PROFILE_CAPTURE});
  }
  assert.deepEqual(errors,[]);
  console.log('FF1 camera, spectator and agent glyphs share the measured handle row for solo and multiple badges.',rows.map(r=>r.right));
} finally {await browser?.close();await app.close();await rm(dir,{recursive:true,force:true});}
