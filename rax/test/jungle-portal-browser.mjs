// node rax/test/jungle-portal-browser.mjs
// RAX_GL=1 selects WebGL, RAX_GPU=1 WebGPU. ART_CAPTURE=<dir> saves each view.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { mkdir, mkdtemp, rm, writeFile } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { setTimeout as delay } from 'node:timers/promises';
import { chromium } from 'playwright';
import { PNG } from 'pngjs';
import WebSocket from 'ws';
import { createRaxServer } from '../server.mjs';
import { PROTOCOL, STAGE, STAGE_HALF, CFG } from '../world.mjs';
import { JUNGLE_ROOM, JUNGLE_DOOR } from '../jungle.mjs';
import { WALL_DOOR, DOOR_AXES, portalAcross, portalDistance, portalTurn } from '../jungle-door.mjs';
import { bowlHeight } from '../skate-bowl.mjs';
import { voyage } from '../bowl-ship.mjs';

// Stand at a quiet point in the tide on both sides of the socket.
const wallClock = Date.now;
const offset = (94-voyage(wallClock()/1000).wash.age)*1000;
Date.now = () => wallClock()+offset;
const dir = await mkdtemp(join(tmpdir(),'rax-portal-'));
const app = createRaxServer({stateDir:dir,defaultBowlMode:'open',guests:true,listHandles:async()=>['walker'],
  verifyIdentity:async handle=>({handle,sub:'test:'+handle})});
const gl = !!process.env.RAX_GL, webgpu=!!process.env.RAX_GPU, capture = process.env.ART_CAPTURE;
const peers = [], errors = [], travels = [];
let browser;
try {
  await app.ready;
  app.server.listen(0,'127.0.0.1');
  await once(app.server,'listening');
  const base = 'http://127.0.0.1:'+app.server.address().port;
  const gpu = process.platform==='linux' ? ['--enable-gpu','--ignore-gpu-blocklist',
    '--use-angle=vulkan','--use-vulkan=native','--enable-features=Vulkan'] : [];
  if (webgpu) gpu.push('--enable-unsafe-webgpu');
  browser = await chromium.launch({channel:process.env.RAX_CHROME_CHANNEL || undefined,args:gl || webgpu ? gpu : ['--disable-webgl','--disable-webgpu']});
  const page = await browser.newPage({viewport:{width:960,height:540}});
  page.on('pageerror',e=>errors.push(e.stack));
  page.on('console',m=>{ if (/is not defined|stopped drawing|TypeError|ReferenceError|validation error|error while parsing WGSL|INVALID_OPERATION/i.test(m.text())) errors.push(m.text().slice(0,350)); });
  const sockets = [];
  let waiting=false;
  page.on('websocket',ws=>{
    if (!ws.url().includes('/play?')) return;
    sockets.push(ws);
    ws.on('framereceived',({payload})=>{
      if (typeof payload !== 'string') return;
      if (payload.includes('"jungle-busy"')) waiting=true;
      if (!payload.includes('"travel"')) return;
      const data=JSON.parse(payload);
      if (data.type==='travel') travels.push(data);
    });
  });
  await page.addInitScript(offset=>{
    window.acTOKEN='walker';
    const wallClock = Date.now;
    Date.now = () => wallClock()+offset;
  }, offset);
  const until = async (what,test,ms=10000) => {
    for (const end=Date.now()+ms; Date.now()<end;) {
      assert.deepEqual(errors,[]);
      const result=await test();
      if (result) return result;
      await delay(30);
    }
    if (capture) {
      const m = match(STAGE);
      console.log('bowl',m?.tick,m?.jungleDoor,await page.evaluate(()=>window.rax?.state()?.you));
      await snap('failure');
    }
    assert.fail('never: '+what);
  };
  const match = key => app.rooms.get(key)?.match;
  const me = key => {
    const member=[...app.rooms.get(key)?.sessions.values() || []].find(m=>m.handle==='walker');
    return match(key)?.seats[member?.seat]?.player;
  };
  const peer = async key => {
    const ws = new WebSocket(base.replace('http:','ws:')+'/play?room='+key+'&protocol='+PROTOCOL+'&stay=1');
    peers.push(ws);
    const id = await until('a second player in '+key,()=>{
      const guest=[...app.rooms.get(key)?.sessions.values() || []].find(m=>m.handle!=='walker' && m.seat>=0);
      return guest && {seat:guest.seat};
    });
    return ()=>match(key).seats[id.seat].player;
  };
  const stats = () => page.evaluate(()=>document.querySelector('#game').raxStats?.junglePortal);
  const look = (yaw,pitch=0) => page.evaluate(aim=>window.rax.look(aim),{yaw,pitch});
  if (capture) await mkdir(capture,{recursive:true});
  const snap = async name => {
    const check = name==='palm' || name==='arch' || name==='oblique';
    if (!capture && !check) return;
    const bytes = await page.screenshot(capture ? {path:join(capture,name+'.png')} : {});
    if (check) {
      const {data,width,height} = PNG.sync.read(bytes), colors = new Set();
      let across=0,down=0;
      for(let y=height/2-60;y<height/2+60;y+=3) for(let x=width/2-65;x<width/2+65;x+=3) {
        const i=4*(y*width+x);
        colors.add(data.readUInt32BE(i));
        for(let c=i;c<i+3;c++) {
          across+=Math.abs(data[c]-data[c+4]);
          down+=Math.abs(data[c]-data[c+4*width]);
        }
      }
      assert.ok(colors.size>24,'picture inside the '+name+' should have detail');
      // Binding a resident mesh in place of the image produces bright
      // vertical stripes. It still has thousands of distinct colours.
      assert.ok(across<down*3 && down<across*3,'picture inside the '+name+' should have detail on both axes');
    }
  };
  const court = await peer(STAGE);
  const runner = await peer(JUNGLE_ROOM);
  const stand = (body,x,z,y=CFG.eyeHeight) =>
    Object.assign(body(),{x,y,z,vx:0,vy:0,vz:0,skyEntry:false,swimming:false,onGround:true});
  const {n,t}=DOOR_AXES;
  const bank = (body,d,u=0) => {
    const x=WALL_DOOR.x-n.x*d+t.x*u, z=WALL_DOOR.z-n.z*d+t.z*u;
    stand(body,x,z,bowlHeight(x,z,STAGE_HALF)+CFG.eyeHeight);
  };
  bank(court,5,.45);
  stand(runner,.33,JUNGLE_DOOR.z+4.1);
  await page.goto(base+(gl ? '/?gl=1&fovea=0' : '/'));
  await until('walker',()=>me(STAGE),30000);
  const backend = await until('the first frame',()=>page.evaluate(()=>document.querySelector('#game').raxStats?.backend),30000);
  assert.equal(backend,gl ? 'webgl2' : webgpu ? 'webgpu' : 'canvas2d');
  const home=()=>me(STAGE), away=()=>me(JUNGLE_ROOM);
  const facing=portalTurn(true);
  bank(home,2);
  await until('the palm in reach',()=>page.evaluate(x=>{
    const me=window.rax?.state()?.you;
    return me?.seated && Math.abs(me.x-x)<.15 && me.y<3;
  },home().x));
  await look(facing,5);
  await delay(400);
  await snap('closed');
  await page.keyboard.press('KeyF');
  const door=await until('the far runner in the opening',async()=>{
    const view=await stats();
    return view?.gap===1 && view.players===1 && view;
  });
  assert.ok(!door.back && door.triangles>100);
  await snap('palm');
  bank(home,3.6,1.6);
  await look(facing-23,4);
  await delay(600);
  const oblique=await stats();
  assert.ok(oblique.eye.x-door.eye.x>1,'a lateral step moves the virtual eye');
  await snap('oblique');
  bank(home,1.7,.33);
  await look(facing,4);
  await delay(650);
  await page.keyboard.down('KeyW');
  await until('walking north without releasing W',()=>away()?.z>JUNGLE_DOOR.z+1);
  await page.keyboard.up('KeyW');
  assert.equal(travels.length,1);
  const entry=travels[0];
  assert.ok(entry.here && entry.junglePortal && entry.room===JUNGLE_ROOM);
  assert.ok(entry.at.z<JUNGLE_DOOR.z+.4 && Math.abs(entry.at.x-.33)<.12);
  assert.ok(entry.at.vz>1 && Math.abs(entry.at.vx)<1);
  assert.ok(Math.abs(entry.at.yaw%360)<.1 && Math.abs(entry.at.pitch-4)<.1);
  await look(180);
  await until('the far player on the court',async()=>{
    const view=await stats();
    return view?.back && view.players===1 && view.triangles>100;
  });
  await delay(350);
  await snap('arch');
  // Occupy the remaining seats. Keep holding the same key as one opens.
  const bowl=match(STAGE), visitors=[];
  while (bowl.seats.includes(null)) visitors.push(bowl.join());
  await look(0,4);
  await page.keyboard.down('KeyS');
  await until('a full bowl holds the runner at the arch',()=>waiting);
  assert.equal(travels.length,1);
  assert.ok(away() && portalDistance(away(),true)>=-1e-6);
  assert.ok(match(JUNGLE_ROOM).held(away().seat)?.scatter);
  for (const seat of visitors) bowl.leave(seat);
  await until('walking backwards into the bowl',()=>home() && portalDistance(home(),false)>.9);
  await page.keyboard.up('KeyS');
  await delay(400);
  assert.equal(travels.length,2);
  const back=travels[1];
  assert.ok(back.here && back.junglePortal && back.room===STAGE);
  assert.ok(Math.abs(portalAcross(back.at,false)-.33)<.15);
  assert.ok(Math.abs(back.at.pitch-4)<.1 && Math.abs((back.at.yaw-facing)%360)<.1);
  assert.ok(!match(STAGE).held(home().seat),'the shotgun stays on the trail');
  assert.equal(sockets.length,1,'one continuous play socket');
  await snap('returned');
  assert.deepEqual(errors,[]);
  console.log('ok: live view both ways, lateral parallax, one socket, full room retry, held W / S, aim, speed and offset');
  if (gl) {
    await page.route('**/portal-xr*',route=>route.fulfill({contentType:'text/html',body:'<!doctype html><body></body>'}));
    await page.goto(base+'/portal-xr?gl=1');
    const results=await page.evaluate(stereoPortal,!!capture);
    for (const {back,colors,different,portal,error,png} of results) {
      assert.equal(error,0);
      assert.equal(portal?.back,back);
      assert.ok(colors.every(n=>n>50),'scenery through each eye');
      assert.ok(different>100,'depth produces disparity inside the aperture');
      if (capture) await writeFile(join(capture,back?'eyes-arch.png':'eyes-palm.png'),Buffer.from(png.split(',')[1],'base64'));
    }
    assert.deepEqual(errors,[]);
    console.log('ok: stereo views through both openings');
  }
} finally {
  for (const ws of peers) ws.terminate();
  await browser?.close();
  await app.close();
  Date.now = wallClock;
  await rm(dir,{recursive:true,force:true});
}

// Can run in a test page with the Rax module routes. Only tracking
// and the headset framebuffer are simulated.
async function stereoPortal(capture) {
  const {createView}=await import('./view.mjs');
  const {stereoRenderer,Headset}=await import('./immersive.mjs');
  const {STAGE,STAGE_HALF,CFG,HZ}=await import('./world.mjs');
  const {JUNGLE_ROOM,JUNGLE,JUNGLE_DOOR}=await import('./jungle.mjs');
  const {portalPoint,portalTurn,DOOR_TICKS}=await import('./jungle-door.mjs');
  const canvas=document.createElement('canvas');
  canvas.id='game';
  canvas.width=640;canvas.height=320;
  document.body.append(canvas);
  const view=await createView(canvas);
  const surface=document.createElement('canvas');
  surface.width=800;surface.height=400;
  const gl=surface.getContext('webgl2',{stencil:true,antialias:false,preserveDrawingBuffer:true});
  const matrix=x=>new Float32Array([1,0,0,0,0,1,0,0,0,0,1,0,x,0,0,1]);
  const transform=x=>({matrix:matrix(x),inverse:{matrix:matrix(-x)}});
  const pose={transform:transform(0),views:[-.032,.032].map((x,i)=>({i,transform:transform(x),
    projectionMatrix:new Float32Array([1.1,0,0,0,0,1.1,0,0,0,0,-1,-1,0,0,-.1,0])}))};
  const draw=stereoRenderer(gl);
  const layer={framebuffer:null,getViewport:({i})=>({x:400*i,y:0,width:400,height:400})};
  const results=[];
  for (const back of [false,true]) {
    const yaw=back ? 180 : portalTurn(true);
    const eye={x:0,y:CFG.eyeHeight,z:JUNGLE_DOOR.z+(back ? 2.65 : -2.65)};
    const camera={...(back ? eye : portalPoint(eye,true)),yaw,pitch:0};
    const xr={...new Headset().update(pose,[],yaw),mixed:false,pose,layer,draw};
    for(let i=0;i<4;i++){
      view.render({camera,players:[],seat:-1,watchOnly:true,roomKey:back?JUNGLE_ROOM:STAGE,
        half:back?JUNGLE.half:STAGE_HALF,roof:true,stageScheme:'practice',bare:true,xr,
        sunAt:.505,worldTime:1,windSeconds:Date.UTC(2026,11,13)/1000+95,jungleDoor:DOOR_TICKS,jungleDoorOpened:0});
      await new Promise(requestAnimationFrame);
    }
    const pixels=new Uint8Array(800*400*4);
    gl.readPixels(0,0,800,400,gl.RGBA,gl.UNSIGNED_BYTE,pixels);
    const colors=[new Set(),new Set()];
    let different=0;
    for(let y=140;y<260;y++)for(let x=130;x<270;x++){
      const i=4*(800*y+x),j=i+4*400;
      if(pixels[i]!==pixels[j] || pixels[i+1]!==pixels[j+1] || pixels[i+2]!==pixels[j+2])different++;
      colors.forEach((s,k)=>{const p=k?j:i;s.add((pixels[p]<<16)|(pixels[p+1]<<8)|pixels[p+2]);});
    }
    results.push({back,error:gl.getError(),colors:colors.map(s=>s.size),different,
      portal:canvas.raxStats?.junglePortal, png:capture && surface.toDataURL()});
  }
  return results;
}
