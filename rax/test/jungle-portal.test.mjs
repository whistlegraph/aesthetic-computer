// node --test rax/test/jungle-portal.test.mjs
import test from 'node:test';
import assert from 'node:assert/strict';
import { OskiewarScene3D } from '../../xbox/live/scene3d.mjs';
import { portalSize, reflectionSize } from '../marble-mirror.mjs';

// Use the shipped Origin bank, as in jungle.test.mjs.
const context = process.env.NODE_TEST_CONTEXT;
delete process.env.NODE_TEST_CONTEXT;
const { Match } = await import('../match.mjs');
const { CFG, HZ, STAGE, STAGE_HALF, direction, roofBoxes } = await import('../world.mjs');
const { JUNGLE_DOOR, JUNGLE_ROOM } = await import('../jungle.mjs');
const { bowlWindows, bankWindow, homeWindow, windowById, portalYaw, portalTurn, portalCommand,
  portalPoint, portalVector, portalArrival, stepCamera, nearHome, aimsHome }=await import('../bowl-windows.mjs');
const { canStep, windowAim, windowFrame, tellWindows }=await import('../window-view.mjs');
const { roomWindows, portalCamera } = await import('../jungle-portal.mjs');
const { bowlHeight } = await import('../skate-bowl.mjs');
const { Projector } = await import('../project.mjs');
const { DECK_MIRROR_LAYER } = await import('../platform-material.mjs');
const { model } = await import('../paint.mjs');
if (context !== undefined) process.env.NODE_TEST_CONTEXT = context;

const w=windowById('jungle');
const near=(actual,expected,e=1e-6)=>assert.ok(Math.abs(actual-expected)<e,actual+' != '+expected);
const bank=(d,u=0,link=w)=>{
  const {n,site}=link;
  return {alive:true,x:site.x-n.x*d+n.z*u,y:site.y,z:site.z-n.z*d-n.x*u,
    yaw:portalTurn(link,true),pitch:0,vx:5*n.x,vy:0,vz:5*n.z,onGround:true};
};
const arch=(d,u=0)=>({...w.home,z:w.home.z+d,x:u,yaw:180,pitch:0});

test('one return per destination, a reversible camera and a safe, armed-room-only loadout',()=>{
  assert.equal(bowlWindows.length,5);
  assert.equal(new Set(bowlWindows.map(w=>w.to)).size,5);
  for (const w of bowlWindows) {
    const p=bank(2,.13,w);
    p.y=CFG.eyeHeight+bowlHeight(p.x,p.z,STAGE_HALF);
    assert.equal(homeWindow(w.to),w);
    const v=portalPoint(w,p,false), out=portalPoint(w,v,true);
    for (const k of ['x','y','z']) near(out[k],p[k]);
    near(portalYaw(w,portalYaw(w,123,true),false),123);
    near(portalVector(w,w.n.z,-w.n.x,false).x,1);
    near(portalVector(w,w.n.x,w.n.z,false).z,1);
    const there={...portalArrival(w,p,false),alive:true};
    near(there.y,CFG.eyeHeight+w.floor);
    near(there.vx,0); near(there.vz,5);
    assert.ok(nearHome(there,w));
    assert.ok(aimsHome(there,w,direction(180)));
    assert.ok(!aimsHome(there,w,direction(150)));
    const back=portalArrival(w,{...there,yaw:180,vz:-5},true);
    assert.ok(w.near({...back,alive:true}));
    near(back.vx,-5*w.n.x); near(back.vz,-5*w.n.z);
    const c=portalCommand(w,{seq:1,yaw:p.yaw,pitch:3,fwd:1,use:true,drop:true,fire:true},false);
    assert.ok(!c.fire && !c.use && !c.drop);
    near(c.yaw%360,0); near(c.pitch,3); near(c.fwd,1);
    assert.equal(bankWindow(p,direction(p.yaw),false),w);
    if (w.part) assert.equal(bankWindow(p,direction(p.yaw),true),w);
    else assert.notEqual(bankWindow(p,direction(p.yaw),true),w);
    const other=portalArrival(w,p,false,[{player:there}]);
    assert.ok(Math.abs(other.x-there.x)>.8);
  }
});

test('both half strides face along the same ray at the glass, then give control back',()=>{
  for (const w of bowlWindows) for (const back of [true,false]) {
    const p=back ? arch(2) : bank(2,.35,w);
    const eye={x:p.x,y:p.y,z:p.z}, aim={x:eye.x+1,y:eye.y+.43,z:eye.z+.25};
    for (const arriving of [false,true]) {
      const normal=stepCamera(eye,aim,{window:w,back,arriving,t:arriving ? 1 : 0});
      assert.deepEqual(normal.eye,eye);
      const torso=Object.freeze({...p,x:eye.x-.03,y:eye.y-.1,z:eye.z+.02});
      const a=stepCamera(eye,aim,{window:w,back,arriving,t:arriving ? 0 : 1},torso);
      for (const k of ['x','y','z']) near(a.eye[k]-a.self[k],eye[k]-torso[k]);
      const s=arriving ? -1 : 1;
      near(a.aim.x-a.eye.x,s*(back ? 0 : w.n.x));
      near(a.aim.y-a.eye.y,0);
      near(a.aim.z-a.eye.z,s*(back ? -1 : w.n.z));
      assert.ok(Math.abs(a.eye.y-(back ? w.home : w.site).y)<.01);
    }
  }
});

test('a return during Raxball clears the bank and lands outside the glass',()=>{
  for (const w of bowlWindows) {
    const p=portalArrival(w,{yaw:180,pitch:0,vx:0,vz:0},true,[],true);
    assert.equal(p.raxball,false);
    assert.ok(Math.hypot(p.x,p.z)>STAGE_HALF);
    const aim={...p,x:p.x-w.n.x,z:p.z-w.n.z};
    for (let i=0;i<=40;i++) {
      const {eye}=stepCamera(p,aim,{window:w,arriving:true,rim:true,t:i/40});
      assert.ok(eye.y>bowlHeight(eye.x,eye.z,STAGE_HALF)+.04,'spectator clears '+w.id);
    }
  }
});

function bowl() {
  const m=new Match();
  m.half=STAGE_HALF;
  m.setWalls(roofBoxes(m.half,STAGE));
  m.setStageScheme('practice');
  const seat=m.join();
  const p=Object.assign(m.seats[seat].player,bank(2),{skyEntry:false,y:CFG.eyeHeight});
  return {room:{match:m,key:STAGE,members:[]},m,p,seat};
}

test('looking through the palm in third person follows the camera while the body faces away',()=>{
  const {room,m,p,seat}=bowl(), s=m.seats[seat];
  const aim={yaw:p.yaw,pitch:-8,freeWalk:true};
  Object.assign(p,{yaw:180,pitch:0,freeWalk:true});
  s.last=aim;
  room.clients=new Map([[{bufferedAmount:0},seat]]);
  const frames=[];
  tellWindows(new Map([[STAGE,room]]),false,(_,frame)=>frames.push(frame));
  assert.deepEqual(frames.map(f=>f.id),['jungle']);
  const {yaw,pitch}=windowAim(s);
  const next=portalArrival(w,{...p,yaw,pitch},false);
  near(next.yaw%360,0);
  near(next.pitch,-8);
  assert.equal(p.yaw,180);
  p.freeWalk=false;
  assert.equal(windowAim(s),p);
});

test('only the actual nearby seat can use an available window',()=>{
  const {room,m,p,seat}=bowl();
  assert.ok(canStep(room,seat,w));
  assert.ok(!canStep(room,seat,undefined));
  assert.ok(!canStep(room,seat+1,w));
  assert.ok(!canStep(room,seat,windowById('foundry-zombies')));
  for (const field of ['trial','grab']) {
    m.seats[seat][field]=true;
    assert.ok(!canStep(room,seat,w));
    delete m.seats[seat][field];
  }
  for (const field of ['frozen','midlife','skyEntry','seaTicks','limp']) {
    p[field]=true;
    assert.ok(!canStep(room,seat,w));
    delete p[field];
  }
  room.handoff=true;
  assert.ok(!canStep(room,seat,w));
  delete room.handoff;
  m.focusedBowl=true;
  assert.ok(!canStep(room,seat,w));
  const door=windowById('foundry-zombies');
  Object.assign(p,bank(2,0,door),{y:CFG.eyeHeight});
  assert.ok(canStep(room,seat,door));
  m.items.set('gun',{holder:seat});
  assert.ok(!canStep(room,seat,door));
  m.items.clear();
  m.competitive=true;
  assert.ok(!canStep(room,seat,door));
});

test('a live view has public poses and shapes, skips stale and private state, never joins a room',()=>{
  const {room,m,p,seat}=bowl();
  room.members[seat]={handle:'private',accountId:'private',colors:[{r:1,g:2,b:3}]};
  room.clients=new Map([[{bufferedAmount:0},seat]]);
  m.items.set('chalk',{house:true,id:'house-chalk-stage',x:0,y:0,z:0,holder:-1,owner:'private'});
  m.items.set('buried',{house:true,id:'private',x:0,y:0,z:0,holder:-1,awayUntil:100});
  m.tapeObjects=[{x:0,y:0,z:0,id:'private',geometry:{source:'private',boxes:[
    {x:0,y:1,z:0,w:1,h:2,d:1,color:7}]}}];
  const v=windowFrame(room,w,true,arch(2),false);
  assert.equal(v.players.length,1);
  assert.deepEqual(v.players[0].colors,[0x010203]);
  assert.equal(v.items.length,1);
  assert.equal(v.solids.length,1);
  assert.ok(!JSON.stringify(v).includes('private'));
  const rooms=new Map([[STAGE,room]]), sent=[];
  tellWindows(rooms,false,(_,frame)=>sent.push(frame));
  assert.equal(rooms.size,1);
  assert.equal(m.count,1);
  assert.deepEqual(sent,[{type:'window-view',id:'jungle',players:[],back:false}]);
  Object.assign(p,{x:0,z:0});
  tellWindows(rooms,false,()=>assert.fail('out of reach'));
  m.competitive=true;
  assert.deepEqual(windowFrame(room,w,true,arch(2),false).players,[]);
  assert.equal(homeWindow(JUNGLE_ROOM),w);
});

test('the far-side flight and pressure front carry no hit records or private object IDs',()=>{
  const {room,m}=bowl(),at={x:0,y:1,z:0},dir={x:1,y:0,z:0};
  const rocket={id:7,born:0,dir,coop:true};
  m.tick=HZ;
  m.rockets=[{...at,...rocket,owner:0,weaponId:'private'}];
  m.events=[
    {type:'blast',tick:HZ-3,at,rocket:{...rocket,hits:[{seat:0,dmg:99}]}},
    {type:'blast',tick:-3*HZ,at,rocket},
  ];
  m.survival={phase:'fight',wave:3,field:{space:3},foes:[{id:'z5',kind:'runner',...at,yaw:45,
    wind:{seat:0,life:33,...at,y:CFG.eyeHeight,spit:true,start:HZ-5,end:HZ+15}}]};
  const frame=windowFrame(room,w,true,arch(2),false);
  assert.deepEqual(JSON.parse(JSON.stringify(frame.rockets)),[{...at,...rocket}]);
  assert.deepEqual(frame.bursts,[{at,tick:HZ-3,rocket}]);
  assert.equal(frame.effects,undefined);
  assert.deepEqual(frame.survival.foes[0].wind,{start:HZ-5,end:HZ+15,aim:[0,0,0]});
  assert.equal(frame.survival.space,3);
});

test('backpressure never builds a queue of obsolete window frames',()=>{
  const {room,seat}=bowl(),ws={bufferedAmount:65537};
  room.clients=new Map([[ws,seat]]);
  const rooms=new Map([[STAGE,room]]);
  tellWindows(rooms,false,()=>assert.fail('slow socket'));
  ws.bufferedAmount=0;
  const sent=[];
  tellWindows(rooms,false,(target,frame)=>sent.push([target,frame.id]));
  assert.deepEqual(sent,[[ws,'jungle']]);
});

function projector() {
  const scene=new OskiewarScene3D({maxTriangles:4096});
  scene.uvs=new Float32Array(scene.maxTriangles*12);
  const cam=new Projector(scene);
  cam.marks=true;
  return cam;
}

test('the off-axis view reproduces the same rays with roll, lens and view shift',()=>{
  const bounds={left:-.55,right:.7,bottom:-.44,top:.91};
  for (const back of [false,true]) for (const gpu of [false,true]) {
    const eye=projector(), far=projector(), pose=back ? arch : bank;
    eye.camera(pose(3,.72),pose(-2,-.35),1.7,.1);
    Object.assign(eye,{card:gpu,lens:gpu ? 0 : .6,stretch:gpu ? .65 : 1,shiftX:.11,shiftY:-.04});
    portalCamera(far,eye,w,back,bounds);
    for (const p of [pose(0,-.91),pose(-3,.4),{...pose(-7,1.2),y:3.4}]) {
      const v=portalPoint(w,p,back), a=eye.project(p.x,p.y,p.z), b=far.project(v.x,v.y,v.z);
      near(a.depth,b.depth);
      near((a.x-eye.shiftX)*eye.stretch+eye.shiftX,bounds.left+(b.x+1)*(bounds.right-bounds.left)/2);
      near((a.y-eye.shiftY)*eye.stretch+eye.shiftY,bounds.bottom+(b.y+1)*(bounds.top-bounds.bottom)/2);
    }
  }
});

test('a distant room oversamples the opening, reusing its target until the eye moves away', () => {
  const size = (span, width) => portalSize(1408, 881, span, width ? {width} : undefined);
  assert.deepEqual(size([.1, .14]), [256, 160]);
  assert.deepEqual(size([.2, .14]), [512, 320]);
  assert.deepEqual(size([.17, .14], 512), [512, 320]);
  assert.deepEqual(size([.1, .10], 512), [256, 160]);
  assert.deepEqual(size([.1, .44]), [1024, 640]);
  assert.deepEqual(size([2, 2]), reflectionSize(1408, 881));
  assert.deepEqual(size(undefined), reflectionSize(1408, 881));
  for (const [w,h] of [[540,960], [1408,881], [1920,1080], [640,480]]) {
    const [fw,fh] = reflectionSize(w,h);
    for (let i=1; i<=100; i++) {
      const sx = i/100, sy = i/150;
      const [x,y] = portalSize(w,h,[sx,sy]);
      assert.ok(x >= Math.min(fw,w*sx) && y >= Math.min(fh,h*sy));
      assert.ok(x <= fw && y <= fh);
    }
  }
});

test('clip the far wall and texture only the mouth, with no extra pass looking away',()=>{
  const source=projector(), far=projector();
  let passes=0,destroyed=0;
  const portal=roomWindows({replayTarget:()=>({scene:far.scene,
    present(frame,layer){ passes++; assert.equal(layer,DECK_MIRROR_LAYER); },destroy(){destroyed++;}})});
  const draw = d=>{
    const eye=bank(d,.25);
    source.scene.beginFrame();
    source.camera(eye,bank(d-1,.25),1.6);
    source.frame();
    return portal.draw(source,w,false,(camera,terrain,part)=>{
      const block=model(({box})=>box(0,0,0,.6,.7,.5,0xff0000,0xff0000,0xff0000));
      part(block,0,CFG.eyeHeight,JUNGLE_DOOR.z-.6);
      assert.equal(camera.scene.triangleCount,0);
      part(block,0,CFG.eyeHeight,JUNGLE_DOOR.z+2);
      assert.ok(camera.scene.triangleCount>0);
      return {};
    });
  };
  for (const d of [2,.45,.14]) {
    const {bounds}=draw(d), {vertices:v,uvs,triangleCount}=source.scene;
    let mapped=0;
    for(let i=0;i<triangleCount*3;i++) {
      if (uvs[i*4+3]!==DECK_MIRROR_LAYER) continue;
      near(v[6*i],bounds.left+uvs[i*4]*(bounds.right-bounds.left),.00001);
      near(v[6*i+1],bounds.top-uvs[i*4+1]*(bounds.top-bounds.bottom),.00001);
      assert.ok(v[6*i+2]>=-1e-7 && v[6*i+2]<1,'allow vertices clipped to the near plane');
      mapped++;
    }
    assert.ok(mapped>=6);
  }
  source.scene.beginFrame();
  source.camera(bank(2),bank(4),1.6);
  assert.equal(portal.draw(source,w,false,()=>assert.fail('hidden')),null);
  assert.equal(passes,3);
  portal.destroy();
  assert.equal(destroyed,1);
});
