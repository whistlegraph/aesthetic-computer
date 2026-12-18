import test from 'node:test';
import assert from 'node:assert/strict';
import { falling, gate, showroom, tables, swim } from '../midlife.mjs';
import { gibDisplay, printScene } from '../midlife-view.mjs';
import { impactParts, renderImpact, seaImpact, visibleImpact } from '../gib-print.mjs';
import { voyage, waterSurface } from '../bowl-ship.mjs';
import { HZ, slabOf, STAGE_HALF } from '../world.mjs';
import { model } from '../paint.mjs';
import { OskiewarScene3D } from '../../xbox/live/scene3d.mjs';
import { Match } from '../match.mjs';
import { reconcile } from '../net.mjs';

const advance=(s,c,ticks)=>{
  for(let i=0;i<ticks;i++) s=swim(s,c,1/HZ);
  return s;
};
const forward={fwd:1}, left={right:-1}, idle={fwd:0};
const near=(a,b)=>assert.ok(Math.abs(a-b)<1e-6,a+' vs '+b);

test('a fall takes input before the ring, even if forward was already held',()=>{
  const top=falling(29);
  const first=swim(top,forward,1/HZ);
  assert.ok(first.z>0);
  assert.ok(first.y<top.y);
  near(swim(top,left,1/HZ).x,-first.z);
  near(swim(top,{yaw:-90,fwd:1},1/HZ).x,first.z);
  assert.ok(swim(top,{buttons:2},1/HZ).y<first.y);
  const ledge=advance(top,idle,36);
  assert.ok(ledge.grounded && ledge.phase==='fall');
  const late=advance(ledge,forward,23);
  assert.ok(late.z>0 && late.phase==='fall');
  assert.equal(advance(late,forward,35).phase,'hall');
  const gap=advance(first,{noInput:true},HZ);
  assert.equal(gap.phase,'fall');
  assert.ok(gap.z<gate.z-gate.radius);
  const above=advance(top,forward,10);
  assert.equal(above.phase,'fall');
  const turn=swim(above,left,1/HZ);
  assert.ok(turn.x<above.x && turn.y<above.y);
  const below=advance(turn,forward,HZ);
  assert.equal(below.phase,'hall');
  assert.ok(below.grounded);
  const jump=swim(below,{buttons:1},1/HZ);
  assert.ok(jump.y>below.y);
  assert.ok(advance(jump,{buttons:1},HZ).grounded,'a held jump cannot bounce forever');
  const last=tables.at(-1), edge=last.z+last.depth/2;
  let past=below;
  for(let i=0;i<8*HZ && past.z<=edge;i++) past=swim(past,forward,1/HZ);
  assert.ok(past.z>edge && past.phase==='hall','the exit is beyond all the tables');
});

function frag(){
  const match=new Match(),seat=match.join(),killer=match.join();
  const s=match.seats[seat];
  match.step();
  const life=s.player.life;
  match.damage(seat,1000,killer);
  let seq=0;
  function step(move) {
    const command={seq:++seq,yaw:0,pitch:0,buttons:0,right:0,fwd:0,...move};
    const prediction=reconcile(s.player,[command],seq-1,[],match.tick).player;
    match.input(seat,[command]);
    match.step();
    if (s.player.life===life) assert.deepEqual(s.player.midlife,prediction.midlife);
    return s.player.midlife;
  }
  return {match,s,seat,step,life,killer};
}

test('one frag, a patient room, one steerable exit and a fresh life at the same score',()=>{
  const {match,s,step,life,killer}=frag();
  for(let i=0;i<HZ;i++) step(forward);
  assert.ok(s.player.midlife.z>gate.z);
  assert.equal(s.player.midlife.phase,'hall');
  for(let i=0;i<6*HZ;i++) match.step();
  assert.equal(s.player.midlife.phase,'hall');
  assert.equal(s.player.life,life);
  assert.equal(s.player.alive,false);
  assert.ok(!s.player.drowned);
  for(let i=0;i<32;i++) step(left);
  near(s.player.midlife.x,-32*5/HZ);
  for(let i=0;i<HZ;i++) step(forward);
  assert.ok(s.player.midlife.z<tables[0].z);
  for(let i=0;i<32;i++) step({right:1});
  for(let i=0;i<8*HZ && s.player.midlife.phase==='hall';i++) step(forward);
  const exit=s.player.midlife;
  assert.equal(exit.phase,'exit');
  assert.ok(exit.z>showroom.exit.z-showroom.exit.radius);
  assert.ok(step(left).x<exit.x);
  for(let i=0;i<HZ && s.player.midlife?.phase!=='return';i++) step(idle);
  assert.equal(s.player.midlife.phase,'return');
  match.step();
  assert.equal(s.player.life,life+1);
  assert.ok(s.player.alive && s.player.skyEntry);
  assert.equal(s.player.midlife,undefined);
  assert.equal(s.deaths,1);
  assert.equal(match.seats[killer].player.score,1);
});

test('a late first stroke can reach the entrance without extending a missed approach indefinitely',()=>{
  for (const pace of [1,.25,0]) {
    const {s,step,life}=frag();
    for(let i=0;i<HZ-2;i++) step(idle);
    step(forward);
    for(let i=0;i<HZ;i++) step({fwd:pace});
    if (pace===1) {
      assert.equal(s.player.life,life);
      assert.equal(s.player.midlife.phase,'hall');
    } else {
      assert.equal(s.player.life,life+1);
      assert.ok(s.player.alive);
    }
  }
});

test('missing the entrance respects the original respawn timer and a handover clears a visit',()=>{
  for(const move of [idle,left]) {
    const {s,step,life}=frag();
    for(let i=0;i<HZ-1;i++) step(move);
    assert.equal(s.player.life,life);
    step(idle);
    assert.equal(s.player.life,life+1);
    assert.ok(s.player.alive);
  }
  const {s,match,seat,step}=frag();
  for(let i=0;i<HZ;i++) step(forward);
  assert.equal(s.player.midlife.phase,'hall');
  match.handover(seat);
  assert.equal(s.player.midlife,undefined);
  match.step();
  assert.ok(s.player.alive);
});

test('prints reconstruct the hit in world metres even if the last pose was far away',()=>{
  const body=Object.freeze({x:3,base:1,z:-9,yaw:76,pitch:-13,vx:2,vy:-12,vz:1});
  const world={half:8,slab:slabOf(8)};
  const event={tick:129,seat:1,at:{x:14,y:-84,z:10},hit:{x:14.1,y:-84.6,z:10},dir:{x:1,y:.1,z:0}};
  for(const cause of [{kind:'shot',zone:'leg-left'},{kind:'blast'}, {kind:'blast',fell:1},
      {kind:'landing',up:-.8,heading:2,yaw:76,mph:52,mirror:true},{kind:'impact'}]){
    const hit=Object.freeze({...event,...cause});
    const print=impactParts(hit,body,world);
    assert.deepEqual(impactParts(hit,body,world),print);
    assert.notDeepEqual(impactParts({...hit,tick:130},body,world).parts,print.parts);
    assert.ok(print.parts.some(p=>p.part.startsWith('gib-')));
    assert.ok(print.parts.every(p=>Number.isFinite(p.x+p.y+p.z)));
    assert.ok(print.points.length>=8);
    assert.ok(print.points.every(p=>Math.hypot(p.x-14,p.y+84,p.z-10)<5));
  }
});

test('a drowning bursts above the actual swell, independent of the swimmer’s sinking view',()=>{
  const course=voyage(1797304502), x=3, z=-21;
  const swimmer={x,y:-49,z,life:13,midlife:{phase:'hall',x:1,y:-4,z:25}};
  const event=seaImpact(swimmer,course,2,126);
  assert.deepEqual(event.hit,{x,y:waterSurface(course,x,z,-1),z});
  assert.deepEqual(seaImpact({...swimmer,y:-2,midlife:null},course,2,126),event);
  const {parts}=impactParts(event,{yaw:0},{half:STAGE_HALF,slab:slabOf(STAGE_HALF)});
  for (const name of ['gib-torso','gib-head','gib-limb'])
    assert.ok(parts.some(g=>g.part===name && g.y>event.hit.y));
});

test('a print needs visible body and world geometry together, with the body in front',()=>{
  const tri=(r,d)=>[-r,-r,d,1,0,0,r,-r,d,1,0,0,0,r,d,1,0,0];
  const view=(...faces)=>({vertices:Float32Array.from(faces.flat()),triangleCount:faces.length});
  const body=tri(.45,.3), back=tri(3,.9);
  assert.ok(visibleImpact(view(body,back),1));
  assert.ok(!visibleImpact(view(body,tri(3,.2)),1),'a wall in front');
  assert.ok(!visibleImpact(view(body),1),'empty sky behind a body');
  assert.ok(!visibleImpact(view(back),0),'empty room');
  assert.ok(!visibleImpact(view(tri(.02,.3),back),1),'distant speck');
});

test('a different room, seat or life cannot supply scenery for a new print',()=>{
  const world={parts:[[]],room:'origin',life:3,seat:0};
  const record={world,room:'origin',life:3,seat:0,event:{seat:0}};
  const host={beginFrame(){assert.fail('stale world reached the camera')}};
  for(const wrong of [{room:'arena'},{life:2},{seat:1},{parts:[]}])
    renderImpact(host,null,{...record,world:{...world,...wrong}});
  renderImpact(host,null,{...record,event:{seat:2}});
});

test('the camera can turn past a wall, but never substitutes a prior scene or a sky-only shot',()=>{
  const scene=new OskiewarScene3D();
  scene.uvs=new Float32Array(scene.maxTriangles*12);
  let attempts=0, captures=0;
  const host={scene,beginFrame(){scene.beginFrame();attempts++;}};
  const solid=(x,y,z,w,h,d,ink)=>model(({box})=>box(x,y,z,w,h,d,ink,ink,ink));
  const floor=solid(0,-.1,0,24,.2,24,0x989997);
  const wall=solid(0,2,1.9,6,4,.15,0x445566);
  const part=solid(0,0,0,.29,.29,.29,0xff3333);
  const figure={'gib-head':part,'gib-hand':part,'gib-limb':part,'gib-torso':part};
  const source={seat:1,room:'origin',life:1};
  const event={at:{x:0,y:.8,z:0},kind:'blast',seat:1,tick:29};
  const shoot=parts=>{
    attempts=captures=0;
    // Leave a full-screen triangle in the scene as if the hall were still up.
    scene.triangle(0,0,-1,1920,0,-1,0,1080,-1);
    const gib={capture(){
      captures++;
      for(let i=2;i<scene.triangleCount*18;i+=6) assert.ok(scene.vertices[i]>=0);
    }};
    renderImpact(host,gib,{...source,body:{yaw:0},world:{...source,parts,half:8},event},
      figure,{}, {resolve:()=>-1},false);
    return captures;
  };
  assert.equal(shoot([[floor]]),1);
  assert.equal(attempts,1);
  assert.equal(shoot([[floor],[wall]]),1);
  assert.ok(attempts>1);
  assert.equal(shoot([[new Float32Array(0)]]),0);
});

test('a fresh square camera excludes overlays, the old ocean frame and all Midlife lens effects',()=>{
  const frame={strokes:{},overlay:{},hudRuns:[4,5],flight:1,worldWaves:{pulse:[.9,1],sx:.75,sy:1},
    lens:{time:53,sx:1,sy:.75,grain:1,ring:1,pulse:1,saveSea:true,dof:5,spray:{},lost:1}};
  const print=printScene(frame,1800);
  assert.ok(print.worldOnly && !print.strokes && !print.overlay && !print.flight);
  assert.ok(!print.worldWaves && !print.stillWater);
  assert.deepEqual(print.hudRuns,[]);
  assert.deepEqual(frame.hudRuns,[4,5]);
  assert.equal(print.lens.time,53);
  assert.equal(print.lens.sy,.75);
  assert.equal(print.lens.baseWidth,1800);
  for(const effect of ['grain','ring','pulse','saveSea','dof','spray','lost'])
    assert.ok(!print.lens[effect] && frame.lens[effect],effect);
  const display=gibDisplay({register(){}});
  let request;
  display.capture({canvas:{width:320,height:180},renderPrint:(...args)=>{request=args;return null;}},frame,0,1,'origin','water');
  assert.equal(request[0].worldOnly,true);
  assert.deepEqual(request.slice(1),[1800,1800]);
  assert.equal(display.frame,null);
});
