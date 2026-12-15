import { LensScene3D } from '../lens-host.mjs';
import { LensScene3DGL } from '../lens-host-gl.mjs';
import { CanvasScene } from '../scene-canvas.mjs';
import { Projector } from '../project.mjs';
import { parseSource, sourceFrame } from '../object-language.mjs';
import { objectSkin, setSkin } from '../skin.mjs';
import { poolInks, poolInk, secondsLeft } from '../bowl-wash.mjs';
import { DRAIN_AT, FULL_AT, WASH_END, SEA_PERIOD } from '../bowl-ship.mjs';
import { Cornell, Pool } from './room.mjs';
import { fit, pose, placed, clamp, walker, probe, step, camera, duration, benchmarkPose, stats } from './space.mjs';

const $ = id => document.getElementById(id), all = selector => document.querySelectorAll(selector);
const icons = {
  box:'M12 2 3 7v10l9 5 9-5V7ZM3 7l9 5 9-5M12 12v10',
  walk:'M14 6a2 2 0 1 0 0-4 2 2 0 1 0 0 4ZM5 14l2-5 5-1 3 4 4 1M12 8l-2 7 5 2 1 5M10 15l-2 4-4 2',
  bench:'M4 19a10 10 0 1 1 16 0ZM12 15l5-7M6 14H4M7 9 5 7M12 6V4M18 14h2',
  home:'M9 4H4v5m11-5h5v5M4 15v5h5m6 0h5v-5M8 12h8m-4-4v8',
  camera:'M3 7h4l2-3h6l2 3h4v13H3zM16 13a4 4 0 1 1-8 0 4 4 0 1 1 8 0',
  wide:'M9 4H4v5m11-5h5v5M4 15v5h5m6 0h5v-5',
  spin:'M4 9C-2 14 7 18 14 17c12-1 10-8 1-9M6 13l-3-4 5-2M12 4v8',
  play:'M6 4v16l13-8z', pause:'M7 5v14M17 5v14',
  open:'M2 19V5h7l3 3h9v3M2 19h17l3-8H5Z',
  file:'M6 2h8l5 5v15H6ZM14 2v6h5',code:'m7 7-5 5 5 5m10-10 5 5-5 5M14 3l-4 18',
};
const icon = name => '<svg aria-hidden="true" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="'+(name==='pause'?3:1.7)+'" stroke-linecap="round" stroke-linejoin="round"><path d="'+icons[name]+'"/></svg>';
for (const i of all('[data-icon]')) i.innerHTML=icon(i.dataset.icon);
const toggle = (id,value) => $(id).setAttribute('aria-pressed',value);
const error = message => { $('error').textContent=message; $('error').hidden=false; $('loading').hidden=true; };
function download(blob, name) {
  if (!blob) return error('Image unavailable. Try saving again.');
  const a=document.createElement('a');
  a.href=URL.createObjectURL(blob); a.download=name; a.click();
  setTimeout(()=>URL.revokeObjectURL(a.href),2000);
}
const models=new Map(), keys=new Set(), balls=[];
const cursor = {turn:0, tilt:.054, distance:9};
const pool = new Pool();
let host, canvas, projector, room, backend, scene, mode='studio', person=walker();
let time=0, running=true, spin=false, sound=false, cycle=0, benchmark=null, report=null, editing=false;
let snapshot=false, dragging, previous, accumulated=0, lastFps=0, frames=0, lastInfo=0;
const inPool = () => scene==='pool';
const isGPU = () => backend==='WebGPU';
const ball = parseSource('(ink 255 114 23)(material gloss)(goo .05 (orb 0 .19 0 .19 8))');

function compile(text) {
  const shape=parseSource(text), frame=sourceFrame(shape);
  return {shape, fit:fit(shape.boxes), hasFields:!!frame.vertices.volumes};
}
function load(id, text) {
  models.set(id,{...compile(text), text, original:text});
}
function setTime(t) {
  time=t;
  $('seek').value=t;
  $('seconds').textContent=t.toFixed(1)+' s';
}
function play(on) {
  running=on;
  const label=on?'Pause':'Play';
  $('play').innerHTML=icon(on?'pause':'play');
  $('play').setAttribute('aria-label',label);
  $('play').title=label+' (Space)';
}
function rotate(on) {
  spin=on; toggle('spin',spin);
}
function reset() {
  Object.assign(cursor,{turn:0, tilt:inPool()?.87:.054, distance:inPool()?36:9});
  person=walker(); keys.clear(); balls.length=0; rotate(false);
}
function edit(on) {
  editing=on;
  document.body.classList.toggle('editing',on);
  $('panel').hidden=on; $('editor').hidden=!on;
  if (on) {
    $('source').value=models.get(scene).text;
    $('source').focus(); feedback();
  }
}
function feedback() {
  const data=models.get(scene);
  $('notice').textContent=data.error || 'Live preview · '+data.text.length+' / 8000';
  $('notice').classList.toggle('bad',!!data.error);
}
function choose(id, update=true) {
  if (benchmark || (!models.has(id) && id!=='pool')) return;
  scene=id;
  const wet=inPool();
  if (wet && mode==='walk') setMode('studio');
  $('name').textContent=wet?'Dye pool':models.get(id).shape.name;
  for (const b of all('[data-scene]')) b.setAttribute('aria-pressed',b.dataset.scene===id);
  $('lightPanel').hidden=$('matLabel').hidden=$('edit').hidden=wet;
  $('fieldLabel').hidden=wet || !models.get(id).hasFields;
  $('poolPanel').hidden=!wet;
  $('seek').max=wet?SEA_PERIOD:duration;
  $('material').value=''; $('wire').checked=false;
  setTime(wet?14:0); reset(); edit(false); play(true);
  if(update) history.replaceState(null,'',id==='input'?'/':'/~'+id);
}
function setMode(next) {
  if (benchmark) return;
  mode=next;
  if (next==='walk' && inPool()) choose('goo');
  edit(false); reset();
  for (const b of all('[data-mode]')) b.setAttribute('aria-pressed',b.dataset.mode===mode);
  $('walkPanel').hidden=$('dot').hidden=$('walkpad').hidden=mode!=='walk';
  $('benchPanel').hidden=mode!=='bench';
  $('spin').disabled=mode==='walk';
  $('view').focus();
}
function keyAction(e, down) {
  if (e.key==='Escape' && down) {
    if (benchmark) finish(false);
    else if (editing) edit(false);
    else document.body.classList.remove('wide');
    toggle('wide',document.body.classList.contains('wide'));
    return;
  }
  if (benchmark || e.altKey || e.metaKey || e.ctrlKey || e.target.matches('textarea,select,input')) return;
  if (mode==='walk' && /^(Key[WASD]|Arrow\w+|Space)$/.test(e.code)) {
    e.preventDefault();
    if (down && !e.repeat) keys.add(e.code);
    if (!down) keys.delete(e.code);
  } else if (down && !e.repeat) {
    if (e.code==='Space' && !e.target.closest('button')) { e.preventDefault(); play(!running); }
    if (e.code==='KeyF') $('wide').click();
    if (e.code==='KeyT') $('spin').click();
    if (e.code==='KeyR') reset();
  }
}
function controls() {
  for (const b of all('[data-scene]')) b.onclick=()=>choose(b.dataset.scene);
  for (const b of all('[data-mode]')) b.onclick=()=>setMode(b.dataset.mode);
  for (const b of all('[data-key]')) {
    b.onpointerdown=e=>{ b.setPointerCapture(e.pointerId); keys.add(b.dataset.key); };
    b.onlostpointercapture=()=>keys.delete(b.dataset.key);
  }
  $('edit').onclick=()=>edit(true); $('back').onclick=()=>edit(false);
  $('source').oninput=()=>{
    const data=models.get(scene);
    data.text=$('source').value;
    try {
      Object.assign(data,compile(data.text),{error:'',skin:null,applied:null});
      $('name').textContent=data.shape.name;
      $('fieldLabel').hidden=!data.hasFields;
    } catch (err) { data.error=err.message; }
    feedback();
  };
  $('undo').onclick=()=>{
    const text=$('source'); text.select();
    text.setRangeText(models.get(scene).original,0,text.value.length,'end');
    text.oninput();
  };
  $('save').onclick=()=>download(new Blob([$('source').value]),scene+'.lisp');
  $('open').onclick=()=>$('file').click();
  $('file').onchange=async()=>{
    const file=$('file').files[0];
    if (!file) return;
    try {
      if(file.size>32000) throw Error('Use a KidLisp object up to 8000 characters.');
      load('input',await file.text()); $('error').hidden=true;
      document.querySelector('[data-scene=input]').hidden=false;
      choose('input'); edit(true);
    } catch (err) { error(err.message); }
    $('file').value='';
  };
  $('error').onclick=()=>$('error').hidden=true;
  $('play').onclick=()=>play(!running);
  $('spin').onclick=()=>rotate(!spin);
  $('home').onclick=reset;
  $('wide').onclick=()=>toggle('wide',document.body.classList.toggle('wide'));
  $('snap').onclick=()=>snapshot=true;
  $('lamp').oninput=()=>$('lampValue').value=(+$('lamp').value).toFixed(1)+' m';
  $('seek').oninput=()=>{ play(false); setTime(+$('seek').value); };
  $('drop').onclick=()=>{ if (balls.length>=10) balls.shift(); const b=probe(); b.vx+=Math.sin(balls.length)*.65; balls.push(b); };
  $('clear').onclick=()=>balls.length=0;
  $('run').onclick=()=>benchmark?finish(false):start();
  $('report').onclick=()=>download(new Blob([JSON.stringify(report,null,2)]),'raxbox-'+report.scene+'.json');
  for(const [name] of poolInks) $('ink').add(new Option(name));
  $('ink').onchange=()=>cycle=$('ink').selectedIndex;
  $('pour').onclick=()=>{ reset(); setTime(FULL_AT-.3); play(true); };
  $('drain').onclick=()=>{ reset(); Object.assign(cursor,{tilt:1.37,distance:7.5});
    setTime(DRAIN_AT-2.5); play(true); };
  $('sound').onclick=async()=>{
    if (!sound) await pool.enable();
    sound=!sound; toggle('sound',sound); $('sound').textContent=sound?'Sound on':'Sound off';
  };
  canvas.onpointerdown=e=>{
    if (benchmark) return;
    canvas.setPointerCapture(e.pointerId);
    dragging={x:e.clientX,y:e.clientY}; $('view').focus(); rotate(false);
  };
  canvas.onlostpointercapture=()=>dragging=null;
  canvas.onpointermove=e=>{
    if (!dragging || benchmark) return;
    const dx=e.clientX-dragging.x, dy=e.clientY-dragging.y;
    dragging={x:e.clientX,y:e.clientY};
    if(mode==='walk') {
      person.heading-=dx*.006; person.tilt=clamp(person.tilt-dy*.006,-1.45,1.45);
    } else {
      cursor.turn+=dx*.009;
      cursor.tilt=inPool()?clamp(cursor.tilt+dy*.005,.23,1.55):clamp(cursor.tilt+dy*.005,-.21,.31);
    }
  };
  canvas.onwheel=e=>{
    if (benchmark || mode==='walk') return;
    e.preventDefault();
    cursor.distance=clamp(cursor.distance*Math.exp(e.deltaY*.0013),inPool()?6:3.35,inPool()?60:10.4);
  };
  window.onkeydown=e=>keyAction(e,true); window.onkeyup=e=>keyAction(e,false);
  window.onblur=()=>keys.clear();
  document.onvisibilitychange=()=>{
    previous=null; frames=0; lastFps=0;
    if (document.hidden) { pool.sound(0,false); if (benchmark) finish(false); }
  };
}
function lock(on) {
  for(const b of all('button:not(#run),select,input')) b.disabled=on;
  $('fields').disabled=!isGPU() || on;
  $('progress').hidden=!on;
  $('run').textContent=on?'Cancel':'Run benchmark';
}
function start() {
  benchmark={time, running, spin, cursor:{...cursor}, ms:[], start:null, width:canvas.width, height:canvas.height};
  lock(true); $('result').textContent='Warming up…';
  $('report').hidden=true;
}
function finish(done) {
  const b=benchmark;
  if (!b) return;
  const last=report;
  if (done && b.ms.length) {
    report={scene,backend,width:b.width,height:b.height,fields:$('fields').checked,wire:$('wire').checked,
      finish:$('material').value || 'source', light:+$('lamp').value, walls:$('walls').value,
      grid:$('grid').checked, dye:inPool()?poolInk(cycle)[0]:null, ...stats(b.ms), intervalsMs:b.ms};
    $('result').textContent=report.fps.toFixed(1)+' FPS   '+report.mean.toFixed(2)+' ms avg\n'+
      report.p95.toFixed(2)+' ms p95    '+report.frames+' frames'+(last?'\nPrevious  '+last.fps.toFixed(1)+' FPS · '+last.scene:'');
    $('report').hidden=false;
  } else $('result').textContent='Run cancelled';
  Object.assign(cursor,b.cursor); play(b.running); setTime(b.time); rotate(b.spin);
  benchmark=null; lock(false);
}

function sample(data,t,material,at,lamp) {
  // Rotate the overhead light into the model's frame for diffuse shading.
  const x=lamp-at.x, z=-.35-at.z, y=3.6, norm=Math.hypot(x,y,z);
  const direction=[(x*at.c-z*at.s)/norm,y/norm,(z*at.c+x*at.s)/norm];
  const f=sourceFrame(data.shape,t,true,{material,direction});
  let mesh=f.vertices;
  if (!$('fields').checked || $('wire').checked || material==='metal') delete mesh.volumes;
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

function draw(dt, thumbnail=false) {
  const p=projector, wet=inPool(), walk=mode==='walk', wire=$('wire').checked;
  const {distance,tilt,turn}=cursor, lamp=-Number($('lamp').value);
  const aspect=canvas.width/canvas.height;
  const at=wet?null:pose(models.get(scene).fit,turn);
  const f=wet?null:sample(models.get(scene),time,$('material').value,at,lamp);
  const boxes=wet?[]:placed(f.boxes,at);
  if (walk) {
    accumulated+=dt;
    while(accumulated>=1/120) {
      step(person,boxes,1/120,keys);
      for(const b of balls) step(b,boxes,1/120);
      accumulated-=1/120;
    }
  }
  const [eye,target,fov]=wet?
    [{x:distance*Math.cos(tilt)*Math.sin(turn),y:distance*Math.sin(tilt)+1,z:-distance*Math.cos(tilt)*Math.cos(turn)},{x:0,y:1,z:0},52]:
    thumbnail?[{x:2,y:2.9,z:-6.25},{x:0,y:1.72,z:0},39]:camera(walk,person,distance,tilt);
  host.beginFrame();
  p.camera(eye,target,aspect,0,fov);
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
    if(!thumbnail) room.draw(p,boxes.concat(balls.map(b=>({...b,y:b.y+.19,w:.38,h:.38,d:.38}))),
      {lamp,grid:$('grid').checked,neutral:$('walls').value==='Neutral'},walk);
    const before=p.scene.triangleCount;
    p.draw(f.vertices,at.x,at.y,at.z,turn,0,at.k);
    tris=p.scene.triangleCount-before;
    for(const b of balls) p.draw(sourceFrame(ball).vertices,b.x,b.y,b.z);
  }
  const clear=wire?[.86,.91,.96,1]:wet?[.086,.13,.2,1]:[.082,.086,.1,1];
  const lens={sx:p.sx,sy:p.sy,wide:1,lens:0,aa:1,over:1,mist:0,still:true,fovea:0,time,blueprint:wire};
  host.present({clear,lens,metal,blueprint:wire});
  if (snapshot) { snapshot=false; canvas.toBlob(blob=>download(blob,scene+'.png')); }
  return [tris,p.scene.goo?.count || 0];
}

function resize() {
  const rect=$('view').getBoundingClientRect();
  const cap=backend==='Canvas'?660:2304;
  const ratio=Math.min(+$('density').value,cap/Math.max(rect.width,rect.height));
  const w=Math.max(1,Math.round(rect.width*ratio)),h=Math.max(1,Math.round(rect.height*ratio));
  if (benchmark && (benchmark.width!==w || benchmark.height!==h)) finish(false);
  if (canvas.width!==w || canvas.height!==h) host.resize(w,h);
  $('resolution').value=w+' × '+h;
}
function tick(now) {
  const elapsed=previous==null?0:now-previous,dt=Math.min(.06,elapsed/1000);
  previous=now;
  if (benchmark) {
    const b=benchmark;
    b.start??=now;
    const age=(now-b.start)*.001, t=clamp(age-1,0,duration);
    if(age>=1) {
      $('result').textContent='Measuring…';
      if (age-elapsed*.001>=1) b.ms.push(elapsed);
    }
    $('progress').value=age;
    Object.assign(cursor,benchmarkPose(t));
    if(inPool()) Object.assign(cursor,{distance:36, tilt:.83});
    setTime(inPool()?12+t*2:t);
    if (t>=duration) finish(true);
  } else {
    if (spin) cursor.turn+=dt*.76;
    if (running) {
      const end=inPool()?SEA_PERIOD:duration, advance=inPool()?elapsed/1000:dt;
      if (inPool() && time+advance>=end) { cycle++; $('ink').selectedIndex=cycle%poolInks.length; }
      setTime((time+advance)%end);
    }
  }
  pool.sound(time,inPool() && sound && running && !benchmark);
  const [tris,fields]=draw(dt);
  if(now-lastInfo>220) {
    $('counts').textContent=[fields?fields+' fields':'',tris?tris+' tris':''].filter(Boolean).join(' · ') || '0 tris';
    $('position').value=[person.x,person.y,person.z].map(n=>n.toFixed(2)).join('   ')+' m';
    if(inPool()) $('timer').value=(time<FULL_AT?'Filling':time<DRAIN_AT?'Drain in '+secondsLeft(time)+' s':time<WASH_END?'Draining':'Dry')+' · '+poolInk(cycle)[0];
    lastInfo=now;
  }
  if(!lastFps) lastFps=now;
  if (++frames && now-lastFps>850) {
    $('fps').textContent=Math.round(frames*1000/(now-lastFps))+' FPS'; lastFps=now; frames=0;
  }
  requestAnimationFrame(tick);
}

async function init() {
  const [goo,hermit,blocks]=await Promise.all(['goo','hermit','blocks'].map(id=>fetch('/rax/examples/'+id+'.lisp')));
  load('goo',await goo.text()); load('model',await hermit.text()); load('blocks',await blocks.text());
  if (goo.headers.has('X-Raxbox-Input')) {
    load('input',await (await fetch('/input.lisp')).text());
    document.querySelector('[data-scene=input]').hidden=false;
  }
  for(const [name,Class] of [['WebGPU',LensScene3D],['WebGL 2',LensScene3DGL],['Canvas',CanvasScene]]) {
    canvas=document.createElement('canvas');
    try {
      const options={maxTriangles:18432,shadows:false,onDeviceLost:()=>error('Graphics connection lost. Reload to reconnect.')};
      host=Class.create?await Class.create(canvas,options):new Class(canvas,options);
      backend=name; break;
    } catch(err) { console.warn(name,err); }
  }
  if (!host) throw Error('No renderer available.');
  if (host.optics) host.optics.worldGlass=false;
  $('backend').textContent=backend;
  $('fields').checked=isGPU(); $('fields').disabled=!isGPU();
  $('view').append(canvas);
  projector=new Projector(host.scene);
  projector.card=backend!=='Canvas';
  room=new Cornell(host);
  projector.textures=key=>room.layers.get(key)??-1;
  host.resize(216,150);
  for (const img of all('[data-scene] img')) {
    scene=img.parentElement.dataset.scene;
    reset(); time=inPool()?19:.25;
    draw(0,true);
    img.src=canvas.toDataURL();
  }
  const id=location.pathname.split('~')[1] || (models.has('input')?'input':'goo');
  choose(id,false); controls();
  $('density').onchange=resize;
  new ResizeObserver(resize).observe($('view')); resize();
  $('loading').hidden=true;
  requestAnimationFrame(tick);
}
window.addEventListener('error',e=>error(e.message));
init().catch(err=>error(err.message));
