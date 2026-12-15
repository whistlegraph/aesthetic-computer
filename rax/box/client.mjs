import { LensScene3D } from '../lens-host.mjs';
import { LensScene3DGL } from '../lens-host-gl.mjs';
import { CanvasScene } from '../scene-canvas.mjs';
import { Projector } from '../project.mjs';
import { parseSource, sourceFrame } from '../object-language.mjs';
import { objectSkin, setSkin } from '../skin.mjs';
import { poolInk } from '../bowl-wash.mjs';
import { DRAIN_AT, FULL_AT, SEA_PERIOD } from '../bowl-ship.mjs';
import { Cornell, Pool } from './room.mjs';
import { fit, pose, placed, clamp, walker, probe, step, camera, duration, benchmarkPose, stats } from './space.mjs';
import { BoxHud, scenes } from './hud.mjs';

const models=new Map(), keys=new Set(), balls=[];
const cursor={turn:0,tilt:.054,distance:9}, pool=new Pool(), hud=new BoxHud();
const ball=parseSource('(ink 255 114 23)(material gloss)(goo .05 (orb 0 .19 0 .19 8))');
const options={smooth:true,wire:false,material:'',light:0,neutral:false,grid:false,density:1};
const rootMode=location.pathname.startsWith('/~raxbox');
const inPool=()=>scene==='pool', active=()=>models.get(scene);
let host,canvas,projector,room,backend,scene,mode='studio',person=walker();
let time=0,running=true,spin=false,sound=false,cycle=0,bench=null,report=null,edit=null;
let snapshot=false,dragging,previous,accumulated=0,lastFps=0,frames=0,fps=0;
let shot=null,tools=false,hidden=false,hover='',touch=matchMedia('(pointer:coarse)').matches,notice,until;
const note=message=>{notice=message; until=performance.now()+3300;};
const next=(list,value)=>list[(list.indexOf(value)+1)%list.length];
function download(blob,name) {
  if (!blob) return note('Download unavailable');
  const a=document.createElement('a');
  a.href=URL.createObjectURL(blob); a.download=name; a.click();
  setTimeout(()=>URL.revokeObjectURL(a.href),3000);
}
function compile(text) {
  const shape=parseSource(text);
  return {shape,fit:fit(shape.boxes),skin:null,applied:null};
}
function load(id,text) {
  models.set(id,{...compile(text),text,original:text});
}
function reset() {
  Object.assign(cursor,{turn:0,tilt:inPool()?.87:.054,distance:inPool()?36:9});
  shot=null; person=walker(); keys.clear(); balls.length=0; spin=false;
}
function choose(id,update=true) {
  if(!models.has(id) && id!=='pool')return;
  scene=id;
  if(inPool() && mode==='walk')mode='studio';
  options.material=''; options.wire=false;
  time=inPool()?14:0;
  tools=hidden=false; running=true; report=null; reset();
  const name=id==='input'?'':id;
  if(update)history.replaceState(null,'',(rootMode?'/~raxbox':'/')+(name?'~'+name:''));
}
function setMode(id) {
  mode=id;
  if(id==='walk' && inPool())choose('goo');
  tools=false; reset();
}
function start() {
  bench={time,running,spin,cursor:{...cursor},ms:[],start:null,age:0,width:canvas.width,height:canvas.height};
  report=null;
}
function finish(done) {
  const b=bench;
  if(done && b.ms.length) {
    report={scene,backend,width:b.width,height:b.height,...options,dye:inPool()?poolInk(cycle)[0]:null,
      ...stats(b.ms),intervalsMs:b.ms};
  } else note('Run cancelled');
  Object.assign(cursor,b.cursor); running=b.running; spin=b.spin; time=b.time; bench=null;
}

// The OS handles text composition, selection, clipboard and undo. Only RAX
// paints the editor. The input bridge exists while editing and has no UI.
function editor(on) {
  if(!on) {
    edit?.input.remove(); edit=null; canvas.focus(); return;
  }
  const data=active(), input=document.createElement('textarea');
  edit={input,scroll:0};
  input.setAttribute('aria-label','KidLisp source');
  input.spellcheck=false; input.autocapitalize='off'; input.maxLength=8000;
  input.value=data.text;
  input.oninput=()=>{
    data.text=input.value;
    try { Object.assign(data,compile(data.text)); data.error=''; }
    catch(e) { data.error=e.message; }
    edit.scroll=null;
  };
  input.onkeydown=()=>edit.scroll=null;
  document.body.append(input); input.focus({preventScroll:true}); input.setSelectionRange(0,0);
  keys.clear(); tools=false;
}
function selection() {
  const {value,selectionStart:start,selectionEnd:end,selectionDirection}=edit.input;
  return {text:value,start,end,caret:selectionDirection==='backward'?start:end,scroll:edit.scroll,error:active().error};
}
async function openFile(file) {
  try {
    if(!file)return;
    if(file.size>32000)throw Error('Maximum 8000 characters');
    load('input',await file.text()); choose('input');
  } catch(e) { note(e.message); }
}
const actions={
  tools:()=>tools=!tools, hide:()=>{tools=false;hidden=!hidden;},
  play:()=>running=!running, spin:()=>spin=!spin, reset, snap:()=>snapshot=true,
  edit:()=>editor(true), back:()=>editor(false),
  undo:()=>{ const el=edit.input; el.value=active().original; el.oninput(); el.setSelectionRange(0,0); el.focus(); },
  save:()=>download(new Blob([edit.input.value]),scene+'.lisp'),
  open:()=>{
    const picker=document.createElement('input');picker.type='file';picker.accept='.lisp,.kidlisp,.txt';
    picker.onchange=()=>openFile(picker.files[0]); picker.click();
  },
  ink:()=>cycle++, pour:()=>{reset();shot='pour';time=FULL_AT-.3;running=true;},
  dip:()=>{reset();shot='dip';time=29;running=true;},
  drain:()=>{reset();Object.assign(cursor,{tilt:1.37,distance:7.5});time=DRAIN_AT-2.5;running=true;},
  sound:async()=>{if(!sound)await pool.enable();sound=!sound;},
  finish:()=>options.material=next(['','gloss','iridescent','emissive','metal','plain'],options.material),
  light:()=>options.light=next([0,.95,1.9,-1.9,-.95],options.light),
  grid:()=>options.grid=!options.grid, walls:()=>options.neutral=!options.neutral,
  fields:()=>options.smooth=!options.smooth,wire:()=>options.wire=!options.wire,
  density:()=>{options.density=next([1,2,.5],options.density);resize();},
  drop:()=>{if(balls.length>=10)balls.shift();const b=probe();b.vx+=Math.sin(balls.length)*.65;balls.push(b);},
  clear:()=>balls.length=0,jump:()=>keys.add('Space'),
  run:()=>bench?finish(false):start(),
  report:()=>download(new Blob([JSON.stringify(report,null,2)]),'raxbox-'+report.scene+'.json'),
};
function act(id) {
  if(scenes.includes(id))return choose(id);
  if(['studio','walk','bench'].includes(id))return setMode(id);
  if(['snap','reset','open'].includes(id))tools=false;
  actions[id]?.();
}
function key(e) {
  if(e.key==='Escape'){
    if(shot)reset();
    if(edit)editor(false);
    else if(bench)finish(false);
    else hidden=tools=false;
    return;
  }
  if(edit||bench||e.ctrlKey||e.altKey||e.metaKey||e.repeat)return;
  if(mode==='walk' && /^(Key[WASD]|Arrow\w+|Space)$/.test(e.code)){
    e.preventDefault(); keys.add(e.code); return;
  }
  let action=({Tab:'tools',KeyF:'hide',KeyP:'snap',KeyR:'reset',KeyO:'open',Space:'play',
    KeyT:'spin',KeyE:'edit',KeyG:'grid',KeyB:'drop',KeyM:'sound',KeyV:'pour',KeyD:'drain',KeyI:'dip'})[e.code];
  if(e.code.startsWith('Digit')) action=scenes[+e.key-1];
  if(!action || (action==='edit' && inPool()) || (action==='spin' && mode==='walk') ||
    (['sound','pour','drain','dip'].includes(action) && !inPool()) || (action==='drop' && mode!=='walk'))return;
  e.preventDefault();act(action);
}
const seek=(x,b)=>{running=false;time=clamp((x-b.x)/b.w,0,1)*(inPool()?SEA_PERIOD:duration);};
function controls() {
  const held=new Map();
  canvas.onpointerdown=e=>{
    e.preventDefault();
    const [x,y]=hud.point(e), hit=hud.pick(x,y);
    if(e.pointerType==='touch')touch=true;
    canvas.setPointerCapture(e.pointerId);
    if(hit){
      if(hit.id==='source'){
        const at=hud.lineAt(x,y);
        edit.input.focus(); edit.input.setSelectionRange(at,at);
        dragging={id:e.pointerId,at};
      } else if(hit.id==='seek'){
        seek(x,hit); dragging={id:e.pointerId,seek:hit};
      } else if(hit.id.startsWith('Key')){
        keys.add(hit.id); held.set(e.pointerId,hit.id);
      } else act(hit.id);
    } else if(!bench){
      if(tools){tools=false;return;}
      if(shot)reset();
      if(!edit)canvas.focus();
      dragging={id:e.pointerId,x:e.clientX,y:e.clientY};spin=false;
    }
  };
  canvas.onlostpointercapture=e=>{
    if(dragging?.id===e.pointerId)dragging=null;
    if(held.has(e.pointerId))keys.delete(held.get(e.pointerId));
    held.delete(e.pointerId);
  };
  canvas.onpointermove=e=>{
    const [x,y]=hud.point(e);
    hover=hud.pick(x,y)?.id;
    canvas.style.cursor=hover==='source'?'text':hover?'pointer':dragging?'grabbing':'grab';
    if(!dragging||dragging.id!==e.pointerId||bench)return;
    if(dragging.seek)return seek(x,dragging.seek);
    if(dragging.at!=null){
      const i=hud.lineAt(x,y), j=dragging.at;
      return edit?.input.setSelectionRange(Math.min(i,j),Math.max(i,j),i<j?'backward':'forward');
    }
    const dx=e.clientX-dragging.x,dy=e.clientY-dragging.y;
    dragging.x=e.clientX;dragging.y=e.clientY;
    if(mode==='walk'){
      person.heading-=dx*.006;person.tilt=clamp(person.tilt-dy*.006,-1.45,1.45);
    }else{
      cursor.turn+=dx*.009;
      cursor.tilt=inPool()?clamp(cursor.tilt+dy*.005,.23,1.55):clamp(cursor.tilt+dy*.005,-.21,.31);
    }
  };
  canvas.onwheel=e=>{
    e.preventDefault();
    if(shot)reset();
    if(edit && hud.editor){
      const {lines,row,rows}=hud.editor;
      edit.scroll=clamp(row+Math.sign(e.deltaY)*3,0,Math.max(0,lines.length-rows));
    } else if(!bench && mode!=='walk')cursor.distance=clamp(cursor.distance*Math.exp(e.deltaY*.0013),inPool()?6:3.35,inPool()?60:10.4);
  };
  window.onkeydown=key;window.onkeyup=e=>keys.delete(e.code);
  window.onblur=()=>keys.clear();
  canvas.ondragover=e=>e.preventDefault();
  canvas.ondrop=e=>{e.preventDefault();if(!bench && !edit)openFile(e.dataTransfer.files[0]);};
  document.onvisibilitychange=()=>{
    previous=null;frames=0;lastFps=0;
    if(document.hidden){pool.sound(0,false);if(bench)finish(false);}
  };
}

function sample(data,t,material,at,lamp) {
  // Rotate the overhead light into the model's frame for diffuse shading.
  const x=lamp-at.x, z=-.35-at.z, y=3.6, norm=Math.hypot(x,y,z);
  const direction=[(x*at.c-z*at.s)/norm,y/norm,(z*at.c+x*at.s)/norm];
  const f=sourceFrame(data.shape,t,true,{material,direction});
  let mesh=f.vertices;
  if (!options.smooth || options.wire || material==='metal') delete mesh.volumes;
  if (material) {
    f.materials=material==='plain'?null:new Map(f.ranges.map((_,i)=>[i,material]));
    if (mesh.volumes) mesh.volumes=mesh.volumes.map(g=>({...g,material}));
  }
  if (data.applied!==material) {
    data.skin=objectSkin(f); data.applied=material;
  }
  if (data.skin) setSkin(mesh,data.skin);
  return f;
}

function draw(dt) {
  const p=projector, wet=inPool(), walk=mode==='walk', wire=options.wire;
  const {distance,tilt,turn}=cursor, lamp=-options.light;
  const aspect=canvas.width/canvas.height;
  const at=wet?null:pose(models.get(scene).fit,turn);
  const f=wet?null:sample(models.get(scene),time,options.material,at,lamp);
  const boxes=wet?[]:placed(f.boxes,at);
  if (walk) {
    accumulated+=dt;
    while(accumulated>=1/120) {
      step(person,boxes,1/120,keys);
      for(const b of balls) step(b,boxes,1/120);
      accumulated-=1/120;
    }
  }
  const [eye,target,fov]=wet && !bench && shot==='pour'?
    [{x:9.3,y:3.18,z:-2.5},{x:11.85,y:2.82,z:0},63]:
    wet && !bench && shot==='dip'?
    [{x:0,y:3.16-1.47*Math.sin(clamp((time-29)/1.25,0,1)*Math.PI)**2,z:-3.5},{x:0,y:2.58,z:0},66]:
    wet?
    [{x:distance*Math.cos(tilt)*Math.sin(turn),y:distance*Math.sin(tilt)+1,z:-distance*Math.cos(tilt)*Math.cos(turn)},{x:0,y:1,z:0},52]:
    camera(walk,person,distance,tilt);
  host.beginFrame();
  p.camera(eye,target,aspect,0,fov);
  p.shiftX=edit && hud.w>430 ? -Math.min(.56,328/hud.w) : 0;
  p.shiftY=(!edit && !hidden && !snapshot && !walk && !bench && !shot && hud.h>240) ? .09 : 0;
  p.frame();
  const sun=[lamp,3.6,-1.75], mag=Math.hypot(...sun);
  const axis=v=>[p.right,p.up,p.forward].map(row=>row.reduce((s,r,i)=>s+r*v[i],0));
  const metal={layer:6,up:axis([0,1,0]),east:axis([1,0,0]),shift:[0,0],power:.94,
    lamp:axis(sun.map(x=>x/mag)),seaEye:[eye.x,eye.y,eye.z],zenith:[.52,.7,.87]};
  let tris=0;
  if (wet) {
    pool.draw(host,p,time,cycle);
    tris=p.scene.triangleCount;
  } else {
    room.draw(p,boxes.concat(balls.map(b=>({...b,y:b.y+.19,w:.38,h:.38,d:.38}))),
      {lamp,grid:options.grid,neutral:options.neutral},walk);
    const before=p.scene.triangleCount;
    p.draw(f.vertices,at.x,at.y,at.z,turn,0,at.k);
    tris=p.scene.triangleCount-before;
    for(const b of balls) p.draw(sourceFrame(ball).vertices,b.x,b.y,b.z);
  }
  const clear=wire?[.86,.91,.96,1]:wet?[.086,.13,.2,1]:[.082,.086,.1,1];
  const lens={sx:p.sx,sy:p.sy,wide:1,lens:0,aa:1,over:1,mist:0,still:true,fovea:0,time,blueprint:wire};
  if(wet && !bench && shot==='dip')pool.wet(lens,p,time,cycle,eye);
  else pool.glass.room=null;
  const fields=p.scene.goo?.count||0;
  p.hudRuns=[];
  if(!snapshot)hud.draw(p,canvas.clientWidth,canvas.clientHeight,{
    ...options,tools,hidden,hover,touch,scene,mode,running,spin,sound,cycle,bench,report,time,backend,fps,
    note:performance.now()<until?notice:'',input:models.has('input'),model:wet?'dye pool':active().shape.name,
    edit:edit?selection():null,tris,fields,
  });
  host.present({clear,lens,metal,blueprint:wire,hudRuns:p.hudRuns});
  if(snapshot){snapshot=false;canvas.toBlob(blob=>download(blob,scene+'.png'));}
}

function resize() {
  const rect=canvas.getBoundingClientRect();
  const cap=backend==='Canvas'?660:2304;
  const ratio=Math.min(options.density,cap/Math.max(rect.width,rect.height));
  const w=Math.max(1,Math.round(rect.width*ratio)),h=Math.max(1,Math.round(rect.height*ratio));
  if(bench && (bench.width!==w || bench.height!==h))finish(false);
  if(canvas.width!==w || canvas.height!==h)host.resize(w,h);
}
function tick(now) {
  const elapsed=previous==null?0:now-previous,dt=Math.min(.06,elapsed/1000);
  previous=now;
  if(bench) {
    const b=bench;
    b.start??=now;
    const age=b.age=(now-b.start)*.001, t=clamp(age-1,0,duration);
    if(age-elapsed*.001>=1)b.ms.push(elapsed);
    Object.assign(cursor,benchmarkPose(t));
    if(inPool())Object.assign(cursor,{distance:36, tilt:.83});
    time=inPool()?12+t*2:t;
    if(t>=duration)finish(true);
  } else {
    if(spin)cursor.turn+=dt*.76;
    if(running) {
      const end=inPool()?SEA_PERIOD:duration,advance=inPool()?elapsed/1000:dt;
      if(inPool() && time+advance>=end){cycle+=Math.floor((time+advance)/end);shot=null;}
      time=(time+advance)%end;
    }
  }
  pool.sound(time,inPool() && sound && running && !bench);
  draw(dt);
  if(!lastFps)lastFps=now;
  if(++frames && now-lastFps>850){fps=Math.round(frames*1000/(now-lastFps));lastFps=now;frames=0;}
  requestAnimationFrame(tick);
}

async function init() {
  await Promise.all(['goo','hermit','blocks'].map(async id=>{
    const response=await fetch(new URL('../examples/'+id+'.lisp',import.meta.url));
    load(id==='hermit'?'model':id,await response.text());
    if(id==='goo' && response.headers.has('X-Raxbox-Input'))
      load('input',await (await fetch('/input.lisp')).text());
  }));
  for(const [name,Class] of [['WebGPU',LensScene3D],['WebGL 2',LensScene3DGL],['Canvas',CanvasScene]]) {
    canvas=document.createElement('canvas');
    try {
      const settings={maxTriangles:32768,shadows:false,onDeviceLost:()=>note('Graphics connection lost')};
      host=Class.create?await Class.create(canvas,settings):new Class(canvas,settings);
      backend=name; break;
    }catch(err){console.warn(name,err);}
  }
  if(!host) throw Error('No renderer available');
  if(host.optics)host.optics.worldGlass=false;
  canvas.id='game'; canvas.tabIndex=0;
  canvas.setAttribute('aria-label','Raxbox. 1 to 4 change scenes, Tab opens tools, E edits KidLisp, R resets view.');
  document.body.append(canvas);
  options.smooth=backend==='WebGPU';
  projector=new Projector(host.scene);
  projector.card=backend!=='Canvas';
  room=new Cornell(host);
  projector.textures=key=>room.layers.get(key)??-1;
  const word=location.pathname.split('~').at(-1);
  choose(scenes.includes(word)&&word!=='input'?word:models.has('input')?'input':'goo',false);
  controls();window.onresize=resize;resize();
  requestAnimationFrame(tick);
}
init().catch(err=>{document.body.textContent=err.message;document.body.style.color='white';console.error(err);});
