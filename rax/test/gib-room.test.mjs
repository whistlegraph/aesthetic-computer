import test from 'node:test';
import assert from 'node:assert/strict';
import { falling, shaft, swim } from '../midlife.mjs';
import { gibDisplay, printScene } from '../midlife-view.mjs';
import { impactParts } from '../gib-print.mjs';
import { HZ } from '../world.mjs';
import { Match } from '../match.mjs';
import { reconcile } from '../net.mjs';

const advance=(s,c,ticks)=>{
  for(let i=0;i<ticks;i++) s=swim(s,c,1/HZ);
  return s;
};
const forward={fwd:1}, left={right:-1}, idle={fwd:0};
const near=(a,b)=>assert.ok(Math.abs(a-b)<1e-6,a+' vs '+b);

test('a fall takes input before either ledge, even if forward was already held',()=>{
  const top=falling(29);
  const first=swim(top,forward,1/HZ);
  near(first.z,5/HZ);
  assert.ok(first.y<top.y);
  near(swim(top,left,1/HZ).x,-5/HZ);
  near(swim(top,{yaw:-90,fwd:1},1/HZ).x,5/HZ);
  assert.ok(swim(top,{buttons:2},1/HZ).y<first.y);
  const ledge=advance(top,idle,36);
  assert.ok(ledge.grounded && ledge.phase==='fall');
  const late=advance(ledge,forward,23);
  assert.equal(late.phase,'enter');
  assert.equal(advance(late,forward,20).phase,'hall');
  const gap=advance(first,{noInput:true},HZ);
  assert.equal(gap.phase,'fall');
  assert.ok(gap.z<shaft.entry.z-shaft.entry.radius);
  const above=advance(top,forward,33);
  assert.equal(above.phase,'enter');
  const turn=swim(above,left,1/HZ);
  assert.ok(turn.x<above.x && turn.y<above.y);
  const below=advance(turn,forward,HZ);
  assert.equal(below.phase,'hall');
  assert.ok(below.grounded);
  const jump=swim(below,{buttons:1},1/HZ);
  assert.ok(jump.y>below.y);
  assert.ok(advance(jump,{buttons:1},HZ).grounded,'a held jump cannot bounce forever');
  assert.equal(advance(below,forward,3*HZ).phase,'hall','straight ahead never drops through the exit');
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
  near(s.player.midlife.z,5);
  assert.equal(s.player.midlife.phase,'hall');
  for(let i=0;i<6*HZ;i++) match.step();
  assert.equal(s.player.midlife.phase,'hall');
  assert.equal(s.player.life,life);
  assert.equal(s.player.alive,false);
  assert.ok(!s.player.drowned);
  for(let i=0;i<32;i++) step(left);
  near(s.player.midlife.x,-32*5/HZ);
  for(let i=0;i<HZ && s.player.midlife.phase==='hall';i++) step(forward);
  const exit=s.player.midlife;
  assert.equal(exit.phase,'exit');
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

test('prints reconstruct the event in local coordinates with reproducible simulated motion',()=>{
  const body=Object.freeze({x:14,base:-85,z:10,yaw:76,pitch:-13,vx:2,vy:-12,vz:1});
  const event={tick:129,seat:1,at:{x:14,y:-84,z:10},hit:{x:14.1,y:-84.6,z:10},dir:{x:1,y:.1,z:0}};
  for(const cause of [{kind:'shot',zone:'leg-left'},{kind:'blast'}, {kind:'blast',fell:1},
      {kind:'landing',up:-.8,heading:2,yaw:76,mph:52,mirror:true},{kind:'impact'}]){
    const hit=Object.freeze({...event,...cause});
    const print=impactParts(hit,body);
    assert.deepEqual(impactParts(hit,body),print);
    assert.notDeepEqual(impactParts({...hit,tick:130},body).parts,print.parts);
    assert.ok(print.parts.some(p=>p.part.startsWith('gib-')));
    assert.ok(print.parts.every(p=>Number.isFinite(p.x+p.y+p.z)));
    assert.ok(print.parts.some(p=>p.y>1 && p.y<10));
    assert.notDeepEqual(print.parts,print.first);
  }
});

test('a print keeps camera and HUD boundaries but strips all overlays and never reads the screen',()=>{
  const frame={strokes:{},overlay:{},hudRuns:[4,5],flight:1,worldWaves:{pulse:[.9,1],sx:.75,sy:1},
    lens:{time:53,sx:1,sy:.75,grain:1,ring:1,pulse:1,saveSea:true,dof:5,spray:{},lost:1}};
  const print=printScene(frame,1800);
  assert.ok(print.worldOnly && !print.strokes && !print.overlay && !print.flight);
  assert.equal(print.worldWaves,null);
  const fallback=printScene({...frame,lens:null},1800,.62);
  assert.equal(fallback.worldWaves,null);
  assert.deepEqual(fallback.stillWater,{sx:.75,sy:1,time:.62});
  assert.deepEqual(print.hudRuns,frame.hudRuns);
  assert.deepEqual(printScene({...frame,cameraFace:[1,4]},1800).hudRuns,[1,4,4,5]);
  assert.deepEqual(printScene({...frame,cameraFace:[9,14]},1800).hudRuns,[4,5,9,14]);
  assert.deepEqual(frame.hudRuns,[4,5]);
  assert.equal(print.lens.time,53);
  assert.equal(print.lens.sy,.75);
  assert.equal(print.lens.baseWidth,1800);
  for(const effect of ['grain','ring','pulse','saveSea','dof','spray','lost'])
    assert.ok(!print.lens[effect] && frame.lens[effect],effect);
  const display=gibDisplay({register(){}});
  let request;
  display.capture({canvas:{width:320,height:180},renderPrint:(...args)=>{request=args;return null;}},frame,0,1,'origin');
  assert.equal(request[0].worldOnly,true);
  assert.deepEqual(request.slice(1),[1800,1013]);
  assert.equal(display.frame,null);
});
