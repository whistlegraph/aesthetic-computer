import test from 'node:test';
import assert from 'node:assert/strict';
import { CFG, DT, STAGE, STAGE_HALF, move, spawn, slabOf } from '../world.mjs';
import { DRAIN_AT, DRAIN_RADIUS, WASH_END, SEA_PERIOD, bowlSurface, deckWaterLevel, drainCurrent, voyage } from '../bowl-ship.mjs';
import { bowlHeight } from '../skate-bowl.mjs';
import { WaterMotion } from '../water-motion.mjs';

const draining = fraction => DRAIN_AT + fraction*(WASH_END-DRAIN_AT);
const slab = {...slabOf(STAGE_HALF),round:STAGE_HALF,ship:true};
const epoch = Date.UTC(2026,11,13)/1000;
function step(p,i,age,fwd=1,jump=false) {
  return move(p,{seq:i,yaw:0,pitch:0,fwd,right:0,buttons:+jump,jumpPressed:jump},
    [],i*DT,[slab],false,null,STAGE_HALF,null,null,epoch+age);
}
function frame(w,i,age,hits) {
  const course = voyage(epoch+age);
  w.advance(i*DT*1000,STAGE,course,p=>deckWaterLevel(course,p.x,p.z),e=>hits.push(e));
}

test('swim out over the bank, plant both feet, wade and walk clear without falling',()=>{
  let p = {...spawn(0),z:9,y:3.03,swimming:true,onGround:false};
  const seen = new Set();
  let falling = 0;
  for (let i=0;i<168;i++) {
    const age = 15+i*DT;
    p = step(p,i,age);
    const bed = bowlHeight(p.x,p.z,STAGE_HALF);
    const depth = bowlSurface(voyage(epoch+age).wash,p.x,p.z)-bed;
    if (p.swimming) {
      assert.ok(depth>1.22);
      seen.add('swim');
    } else if (!p.onGround) {
      // The pool leans away as the bowl rolls and may set a swimmer down from a little above the bed: a short drop, never a fall.
      assert.ok(p.vy<0 && p.y-CFG.eyeHeight-bed<.7 && ++falling<10);
    } else {
      assert.ok(Math.abs(p.y-CFG.eyeHeight-bed)<.02);
      seen.add(depth>.4 ? 'wade' : depth>0 ? 'shallow' : 'dry');
    }
  }
  assert.deepEqual([...seen],['swim','wade','shallow','dry']);
});

test('the same forward input speeds up as the water drains',()=>{
  const speeds = [15,draining(.55),draining(.625),draining(.7),draining(.8),WASH_END,SEA_PERIOD+3].map(age=>{
    let p = {...spawn(0),z:DRAIN_RADIUS-2.87}; // (off the dry mat and into the water round its rim)
    for (let i=0;i<36;i++) p = step(p,i,age);
    assert.equal(!!p.swimming,age===15);
    assert.equal(p.onGround,age!==15);
    // The pool leans with the roll, so order the runs by the water actually underfoot.
    return {vz:p.vz, depth:Math.max(0,deckWaterLevel(voyage(epoch+age),p.x,p.z))};
  }).sort((a,b)=>b.depth-a.depth || a.vz-b.vz).map(run=>run.vz);
  assert.ok(speeds.every((s,i)=>!i || s>speeds[i-1]),speeds.join(', '));
  assert.ok(speeds.at(-1)>10);
});

test('a jump throws spray on takeoff and impact in deep or shallow water only',()=>{
  for (const start of [15,draining(.625),WASH_END]) {
    let p = {...spawn(0),x:5,z:-.5};
    const w = new WaterMotion(()=>.41), hits = [];
    for (let i=0;i<115;i++) {
      const age = start+i*DT;
      p = step(p,i,age,0,i===25);
      frame(w,i,age,hits);
      w.body(0,p);
      if (i===25 && start<WASH_END) {
        assert.ok(w.particles.some(d=>!d.air && d.vy>0));
        assert.ok(w.particles.some(d=>d.air && d.y<hits[0].y));
      }
    }
    assert.deepEqual(hits.map(h=>h.kind),start<WASH_END?['jump','entry']:[]);
  }
});

test('a footfall displaces water at the shoe, spreads and settles',()=>{
  const w = new WaterMotion(()=>.3), hits = [];
  const p = {...spawn(0),x:5,z:0}, foot = {x:5.5,z:0};
  frame(w,0,draining(.65),hits);
  w.foot({...p,onGround:false},foot,1);
  assert.ok(!w.foot(p,{x:13.7,z:0},1));
  assert.equal(hits.length,0);
  assert.equal(w.foot(p,foot,.3),true);
  assert.ok(hits[0].depth > 0);
  assert.equal(hits[0].x,foot.x);
  assert.ok(w.wake.sample(5.5,0)<0);
  assert.equal(w.wake.sample(6.5,0),0);
  frame(w,3,draining(.65)+.05,hits);
  assert.ok(w.wake.sample(6.5,0)>0);
  w.foot(p,foot,1);
  assert.ok(hits[1].power>hits[0].power);
  for(let i=4;i<160;i+=4) frame(w,i,draining(.65)+i*DT,hits);
  assert.equal(w.wake,null);
});

test('the draining current carries bubbles around the intake and down the grate',()=>{
  const w = new WaterMotion(()=>.5);
  frame(w,0,DRAIN_AT+6,[]);
  w.bubble(3.6,1,0,.03);
  w.bubble(2.04,.02,0,.015);
  const [moving,sinking] = w.particles.slice(-2);
  frame(w,4,DRAIN_AT+6+4*DT,[]);
  assert.ok(moving.x<3.6 && moving.z>0 && moving.y>1);
  assert.ok(!w.particles.includes(sinking));
  assert.equal(drainCurrent(WASH_END-1,6,0),null);
  frame(w,5,WASH_END,[]);
  assert.equal(w.particles.length,0);
});

test('strokes break the surface, diving exhales underwater, standing still makes no spray',()=>{
  const w = new WaterMotion(()=>.6), hits = [];
  const p = {...spawn(0),swimming:true,onGround:false,y:3.03,z:0};
  for(let i=0;i<36;i++) {
    frame(w,i,15+i*DT,hits);
    w.body(0,{...p,z:Math.min(i,20)*.04});
  }
  assert.deepEqual(hits.map(h=>h.kind),['stroke']);
  frame(w,36,15.6,hits);
  w.body(0,{...p,y:2.1,z:.8});
  assert.ok(w.particles.slice(-4).every(d=>d.air && d.y<2.1));
  assert.equal(hits.length,1);
  w.advance(640,'elsewhere',null,()=>-Infinity);
  assert.equal(w.particles.length,0);
  assert.equal(w.wake,null);
});

test('several sprays per stroke sound once per swimmer',()=>{
  const w = new WaterMotion(()=>.6), hits = [];
  const p = {...spawn(0),swimming:true,onGround:false,y:3.03,z:0};
  for (let i=0;i<60;i++) {
    frame(w,i,15+i*DT,hits);
    w.body(0,{...p,x:0,z:i*.09});
    w.body(1,{...p,x:1,z:i*.09});
  }
  const count = x=>hits.filter(h=>h.kind==='stroke' && h.x===x).length;
  assert.ok(count(0)>=2 && count(0)<=3);
  assert.equal(count(0), count(1));
});

test('only submerged leg motion between steps displaces water',()=>{
  function sweep(level,speed,swimming=false) {
    const w = new WaterMotion(), hits = [];
    const p = {...spawn(0),x:0,y:CFG.eyeHeight,z:0,swimming,onGround:!swimming};
    for (let i=0;i<=10;i++) {
      w.advance(20*i,'pool',null,()=>level,null,h=>hits.push(h));
      w.body(0,p);
      const x = speed*i*.02;
      w.wade(0,[{ankle:[x,.075,0],knee:[x,.42,0]}]);
    }
    return hits;
  }
  assert.deepEqual(sweep(.4,0),[]);
  assert.deepEqual(sweep(-Infinity,3),[]);
  assert.deepEqual(sweep(1.5,3,true),[]);
  const deep = sweep(.4,3);
  assert.equal(deep.length,3);
  assert.ok(deep.every(h=>h.kind==='wade' && h.duration===.06 && h.depth===.4));
  assert.ok(deep[0].power>sweep(.04,3)[0].power);
  assert.ok(deep[0].power>sweep(.4,1)[0].power);
});

test('droplets sound once on reentry, grouped by position and impact energy',()=>{
  const w = new WaterMotion(), hits = [];
  const tick = (ms,room='pool')=>w.advance(ms,room,null,()=>1,null,h=>hits.push(h));
  tick(0);
  const bead = (x,size)=>({x,y:1.01,z:0,vx:0,vy:-4,vz:0,size,air:false,life:.6});
  w.particles.push(bead(-.5,.015),bead(.5,.03),bead(5,.015));
  tick(20);
  assert.equal(hits.length,0);
  tick(55);
  tick(120);
  assert.equal(hits.length,2);
  assert.ok(hits.every(h=>h.kind==='drops' && h.y===1 && h.z===0));
  assert.ok(hits[0].x>.35 && hits[0].x<.5 && hits[0].power>hits[1].power);
  assert.equal(hits[1].x,5);
  w.particles.push(bead(.5,.03));
  tick(130);
  tick(145,'next');
  tick(210,'next');
  assert.equal(hits.length,2);
});

test('only air near a flowing intake drives the drain resonance',()=>{
  function intake(age,count,r) {
    const w = new WaterMotion(()=>.6), hits = [];
    const course = voyage(epoch+age);
    const tick = ms=>w.advance(ms,STAGE,course,p=>deckWaterLevel(course,p.x,p.z),null,h=>hits.push(h));
    tick(0);
    w.particles.length=0;
    for(let i=0;i<count;i++) w.bubble(r,.65,0,.03);
    tick(60);
    return hits;
  }
  assert.deepEqual(intake(15,20,.5),[]);
  const near = DRAIN_RADIUS+1.03;
  assert.deepEqual(intake(DRAIN_AT+6,20,DRAIN_RADIUS+3.13),[]);
  assert.deepEqual(intake(DRAIN_AT+6,20,.5),[]);
  const [sparse] = intake(DRAIN_AT+6,2,near), [dense] = intake(DRAIN_AT+6,20,near);
  assert.equal(dense.kind,'drain');
  assert.ok(dense.density>sparse.density && dense.power>sparse.power);
});
