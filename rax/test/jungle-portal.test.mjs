// node --test rax/test/jungle-portal.test.mjs
import test from 'node:test';
import assert from 'node:assert/strict';
import { OskiewarScene3D } from '../../xbox/live/scene3d.mjs';

// Use the shipped Origin bank, as in jungle.test.mjs.
const context = process.env.NODE_TEST_CONTEXT;
delete process.env.NODE_TEST_CONTEXT;
const { Match } = await import('../match.mjs');
const { CFG, HZ, STAGE, STAGE_HALF, roofBoxes, halfOf, spawn } = await import('../world.mjs');
const { JUNGLE_DOOR, JUNGLE_ROOM } = await import('../jungle.mjs');
const { DOOR_AXES, WALL_DOOR, portalPoint, portalVector, portalDistance,
  portalAcross, portalYaw, stepPortal, portalArrival, doorGap, previewPortal, portalCommand } = await import('../jungle-door.mjs');
const { junglePortal, portalCamera } = await import('../jungle-portal.mjs');
const { bowlHeight } = await import('../skate-bowl.mjs');
const { Projector } = await import('../project.mjs');
const { DECK_MIRROR_LAYER } = await import('../platform-material.mjs');
const { model } = await import('../paint.mjs');
const { reconcile } = await import('../net.mjs');
if (context !== undefined) process.env.NODE_TEST_CONTEXT = context;

const {n,t}=DOOR_AXES;
const near = (actual,expected,e=1e-6) => assert.ok(Math.abs(actual-expected)<e,actual+' != '+expected);
const bank = (d,u=0) => ({
  alive:true, x:WALL_DOOR.x-n.x*d+t.x*u, y:WALL_DOOR.y+CFG.eyeHeight, z:WALL_DOOR.z-n.z*d+t.z*u,
  yaw:300, pitch:8, vx:7*n.x, vy:0, vz:7*n.z, onGround:true,
});
const arch = (d,u=0) => ({
  alive:true, x:JUNGLE_DOOR.x+u, y:CFG.eyeHeight, z:JUNGLE_DOOR.z+d,
  yaw:180, pitch:-12, vx:0, vy:0, vz:-5, onGround:true,
});

test('the two mouths are inverse rigid transforms, including handedness and elevation',()=>{
  for (const back of [false,true]) for (const d of [-.25,0,2,8]) for (const u of [-1,0,.55]) {
    const p=(back ? arch : bank)(d,u), out=portalPoint(p,back), home=portalPoint(out,!back);
    near(portalAcross(out,!back),u);
    near(portalDistance(out,!back),-d);
    near(out.y,back ? CFG.eyeHeight+WALL_DOOR.y : CFG.eyeHeight);
    for (const k of ['x','y','z']) near(home[k],p[k]);
    near(portalYaw(portalYaw(p.yaw,back),!back),p.yaw);
  }
  near(portalYaw(300,false),0);
  near(portalYaw(180,true),120);
  near(portalVector(t.x,t.z,false).x,1);
  near(portalVector(n.x,n.z,false).z,1);
});

test('a step must pass through the exposed gap in the right direction',()=>{
  for (const [pose,back] of [[bank,false],[arch,true]]) {
    const pass=(a,b,gap=1)=>stepPortal(a,b,back,gap);
    assert.ok(pass(pose(.05,.2),pose(-.05,.3)));
    assert.ok(pass(pose(.05,.7),pose(-.2,1.2)),'test the intersection, not the endpoint');
    assert.ok(!pass(pose(.2),pose(.01)));
    assert.ok(!pass(pose(-.1),pose(.1)));
    assert.ok(!pass(pose(-.05),pose(-.1)));
    assert.ok(!pass(pose(0),pose(0)));
    assert.ok(!pass(pose(.1),pose(-.1),0));
    assert.ok(!pass(pose(.1,.95),pose(-.1,.95)));
    assert.ok(!pass(pose(.1,.38),pose(-.1,.38),.5));
    assert.ok(pass(pose(.1,.2),pose(-.1,.2),.5));
    const overhead={...pose(.1),y:5};
    assert.ok(!pass(overhead,{...pose(-.1),y:5}));
    for (const state of [{alive:false},{skyEntry:true},{frozen:true},{midlife:{}},{seaTicks:1}])
      assert.ok(!pass(pose(.1),{...pose(-.1),...state}));
  }
});

test('hold a rushing runner at the sliding stone, leaving strafe intact',()=>{
  const before=bank(.07), after=bank(-.08,.02);
  after.vx+=t.x; after.vz+=t.z;
  assert.ok(!stepPortal(before,after,false,.13));
  near(portalDistance(after,false),.07);
  near(portalAcross(after,false),.02);
  near(after.vx,t.x); near(after.vz,t.z);
  near(after.y,bowlHeight(after.x,after.z,STAGE_HALF)+CFG.eyeHeight);
  assert.ok(stepPortal(after,bank(-.04,.03),false,.5));
});

test('carry the excess step, look, strafe and jump without a second crossing or borrowed items',()=>{
  const before=bank(.12,.37), p=bank(-.09,.37);
  for (const b of [before,p]) Object.assign(b,{y:b.y+.45,vy:2,onGround:false,yaw:307,vx:b.vx+2*t.x,vz:b.vz+2*t.z});
  assert.ok(stepPortal(before,p,false,1));
  const next={...portalArrival({...p,held:'spraypaint',health:12},false),alive:true};
  near(next.x,.37); near(next.z,JUNGLE_DOOR.z+.09);
  near(next.y,CFG.eyeHeight+.45); near(next.yaw,7); near(next.pitch,8);
  near(next.vx,2); near(next.vz,7); near(next.vy,2);
  assert.ok(!next.onGround && !('held' in next) && !('health' in next));
  assert.ok(!stepPortal(next,{...next,z:next.z+.1},true,1));
  assert.ok(stepPortal(next,{...next,z:next.z-.15},true,1));
  const swimmer=d=>({...bank(d),y:3.03,onGround:false,swimming:true});
  assert.ok(stepPortal(swimmer(.08),swimmer(-.05),false,1));
  assert.ok(!portalArrival(swimmer(-.05),false).swimming);
  const back=portalArrival(arch(-.06),true);
  near(back.y,bowlHeight(back.x,back.z,STAGE_HALF)+CFG.eyeHeight);
  near(portalDistance(back,false),.06);
});

function setupRoom(key) {
  const m=new Match();
  m.half=halfOf(key);
  m.setWalls(roofBoxes(m.half,key));
  m.now=()=>Date.UTC(2026,11,13)+94000;
  if (key===STAGE) m.setStageScheme('practice');
  else m.startJungle();
  const seat=m.join(), s=m.seats[seat];
  return {m,s,seat};
}
const walk=(seq,yaw=300)=>({seq,fwd:1,right:0,yaw,pitch:8,buttons:0});

test('the palm respects the focused bowl, competition and trial seats',()=>{
  const {m,s,seat}=setupRoom(STAGE);
  Object.assign(s.player,bank(.02),{skyEntry:false});
  for (const [target,key] of [[m,'focusedBowl'],[m,'competitive'],[s,'trial']]) {
    const old=target[key];
    target[key]=true;
    assert.equal(m.openJungleDoor(seat),false);
    assert.equal(m.jungleDoor,0);
    target[key]=old;
  }
  assert.ok(m.openJungleDoor(seat));
  m.jungleDoorOpened-=HZ;
  s.trial=true;
  m.input(seat,[walk(1)]);
  m.step();
  assert.ok(!s.portalStep,'another runner opening the door does not bypass the trial');
});

test('returning through the arch opens the palm for an immediate reversal',()=>{
  const {m,s,seat}=setupRoom(STAGE);
  const at=portalArrival(arch(-.03,.32),true);
  Object.assign(s.player,at);
  assert.ok(m.popFromJungle(seat,true));
  for (const key of Object.keys(at)) assert.equal(s.player[key],at[key]);
  assert.equal(doorGap(m.jungleDoor,m.tick,m.jungleDoorOpened),1);
  assert.equal(doorGap(m.jungleDoor,m.jungleDoor,m.jungleDoorOpened),0);
  assert.ok(!m.popFromJungle(seat),'an old return cannot teleport a walking player');
});

test('the button works even when pressed from between the sill and the bank',()=>{
  const {m,s,seat}=setupRoom(STAGE);
  const at=bank(-.7);
  Object.assign(s.player,at,{y:bowlHeight(at.x,at.z,STAGE_HALF)+CFG.eyeHeight,skyEntry:false,vx:0,vz:0});
  assert.ok(m.openJungleDoor(seat));
  assert.ok(s.player.insidePalm);
  for (let k=0;k<35;k++) m.step();
  assert.ok(!s.portalStep,'pressing alone does not cross');
  m.input(seat,[walk(1)]);
  m.step();
  assert.ok(s.portalStep);
});

test('authority and local replay hold at the opening and resume at the same tick',()=>{
  const {m,s,seat}=setupRoom(STAGE);
  Object.assign(s.player,bank(.02),{skyEntry:false});
  assert.ok(m.openJungleDoor(seat));
  const p={...s.player};
  const commands=Array.from({length:5},(_,i)=>walk(i+1));
  for (const c of commands) {
    m.input(seat,[c]);
    m.step();
    assert.ok(!s.portalStep);
  }
  const replay=reconcile(p,commands,0,[],0,m.walls,false,null,STAGE_HALF,null,null,[],m.now(),false,
    (a,b,tick)=>stepPortal(a,b,false,doorGap(m.jungleDoor,tick,m.jungleDoorOpened)));
  for (const k of ['x','y','z','vx','vz']) near(replay.player[k],s.player[k],.002);
  for (let i=6;i<60 && !s.portalStep;i++) { m.input(seat,[walk(i)]); m.step(); }
  assert.ok(s.portalStep && s.ack>=10 && s.ack<HZ/2);
});

test('a clumped input packet stops at the crossing command on either side',()=>{
  for (const key of [STAGE,JUNGLE_ROOM]) {
    const {m,s,seat}=setupRoom(key), back=key===JUNGLE_ROOM;
    Object.assign(s.player,back?arch(.01):bank(.01),{skyEntry:false});
    if (!back) {
      assert.ok(m.openJungleDoor(seat));
      m.jungleDoorOpened-=HZ;
    }
    m.owe(seat,6);
    m.input(seat,[1,2,3,4].map(i=>walk(i,s.player.yaw)));
    m.step();
    assert.ok(s.portalStep);
    assert.equal(s.ack,1);
    assert.deepEqual(s.queue.map(c=>c.seq),[2,3,4]);
    assert.ok(s.budget>=3);
    assert.ok(portalDistance(s.player,back)<0);
  }
});

test('a delayed acknowledgement follows the far floor on both sides of the bank',()=>{
  for (const back of [false,true]) {
    const from=back ? JUNGLE_ROOM : STAGE, to=back ? STAGE : JUNGLE_ROOM;
    const {m,s,seat}=setupRoom(from);
    Object.assign(s.player,back ? arch(.01,.25) : bank(.01,.25),{skyEntry:false});
    const start={...s.player};
    if (!back) {
      assert.ok(m.openJungleDoor(seat));
      m.jungleDoorOpened-=HZ;
    }
    const commands=Array.from({length:13},(_,i)=>({...walk(i+1,start.yaw),right:.1,fire:true,drop:true}));
    const predicted=reconcile(start,commands,0,[],0,m.walls,false,null,m.half,null,null,[],m.now(),false,
      (a,b,t,c,seconds)=>previewPortal(a,b,back,1,c,t,seconds)).player;
    m.input(seat,[commands[0]]);
    m.step();
    assert.ok(s.portalStep && s.ack===1);
    const half=halfOf(to), at={...spawn(seat,start.life,half),...portalArrival(s.player,back)};
    const owed=commands.slice(1).map(c=>portalCommand(c,back));
    assert.ok(owed.every(c=>!c.fire && !c.drop));
    const arrived=reconcile(at,owed,0,[],1,roofBoxes(half,to),false,null,half,null,null,[],m.now()+1000/HZ).player;
    const eye=portalPoint(predicted,back);
    for (const axis of ['x','y','z']) near(eye[axis],arrived[axis],.002);
    assert.ok(portalDistance(arrived,!back)>1);
  }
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
    portalCamera(far,eye,back,bounds);
    for (const p of [pose(0,-.91),pose(-3,.4),{...pose(-7,1.2),y:3.4}]) {
      const v=portalPoint(p,back), a=eye.project(p.x,p.y,p.z), b=far.project(v.x,v.y,v.z);
      near(a.depth,b.depth);
      near((a.x-eye.shiftX)*eye.stretch+eye.shiftX,bounds.left+(b.x+1)*(bounds.right-bounds.left)/2);
      near((a.y-eye.shiftY)*eye.stretch+eye.shiftY,bounds.bottom+(b.y+1)*(bounds.top-bounds.bottom)/2);
    }
  }
});

test('clip the far wall and texture only the mouth, with no extra pass looking away',()=>{
  const source=projector(), far=projector();
  let passes=0,destroyed=0;
  const portal=junglePortal({replayTarget:()=>({scene:far.scene,
    present(frame,layer){ passes++; assert.equal(layer,DECK_MIRROR_LAYER); },destroy(){destroyed++;}})});
  const draw = d=>{
    const eye=bank(d,.25);
    source.scene.beginFrame();
    source.camera(eye,bank(d-1,.25),1.6);
    source.frame();
    return portal.draw(source,false,1,null,d<0,(camera,terrain,part)=>{
      const block=model(({box})=>box(0,0,0,.6,.7,.5,0xff0000,0xff0000,0xff0000));
      part(block,0,CFG.eyeHeight,JUNGLE_DOOR.z-.6);
      assert.equal(camera.scene.triangleCount,0);
      part(block,0,CFG.eyeHeight,JUNGLE_DOOR.z+2);
      assert.ok(camera.scene.triangleCount>0);
      return {};
    });
  };
  for (const d of [2,.01,-.08]) {
    const {bounds}=draw(d), {vertices:v,uvs,triangleCount}=source.scene;
    let mapped=0;
    for(let i=0;i<triangleCount*3;i++) {
      if (uvs[i*4+3]!==DECK_MIRROR_LAYER) continue;
      near(v[6*i],bounds.left+uvs[i*4]*(bounds.right-bounds.left),.00001);
      near(v[6*i+1],bounds.top-uvs[i*4+1]*(bounds.top-bounds.bottom),.00001);
      assert.ok(v[6*i+2]>0 && v[6*i+2]<1);
      mapped++;
    }
    assert.ok(mapped>=6);
  }
  source.scene.beginFrame();
  source.camera(bank(2),bank(4),1.6);
  assert.equal(portal.draw(source,false,1,null,false,()=>assert.fail('hidden')),null);
  assert.equal(passes,3);
  portal.destroy();
  assert.equal(destroyed,1);
});
