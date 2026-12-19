import test from 'node:test';
import assert from 'node:assert/strict';
import { WALK } from '../bowl-walk.mjs';
import { BELL_GRIP, PAD, bellNear, chimeMounts, padMidi, padMounts, padUnder, stepBell } from '../bell-grip.mjs';
import { direction, move } from '../world.mjs';
import { musicPads, windChimes } from '../pool-view.mjs';

const docked = {up:[0,1,0],right:[1,0,0],forward:[0,0,1],speed:0,heading:0};
const beside = (b, back = .8) => {
  const r = Math.hypot(b.x,b.z), k = (r-back)/r;
  return {alive:true,onGround:true,x:b.x*k,y:b.y-BELL_GRIP.hold,z:b.z*k,yaw:0,pitch:0,vx:0,vy:0,vz:0};
};

test('the bells stand a step apart and each is reached from beside it alone', () => {
  const bells = chimeMounts();
  for (const [n,b] of bells.entries()) {
    assert.equal(bellNear(beside(b)), n);
    if (n) assert.ok(Math.hypot(b.x-bells[n-1].x,b.z-bells[n-1].z) < 1.3);
  }
  assert.equal(bellNear({...beside(bells[0]),x:0,z:0}), -1);
});

test('a hand on the cord keeps the body still, draws the cord with movement and lets go at use, a jump or a duck', () => {
  const b = chimeMounts()[2], start = {...beside(b), bell:{n:2,pull:0,age:0}};
  let p = start;
  for (let i=0;i<12;i++) p = move(p,{fwd:1,right:0,yaw:Math.atan2(b.dx,b.dz)*180/Math.PI,pitch:30,buttons:0});
  assert.equal(p.x,start.x); assert.equal(p.z,start.z);
  assert.ok(Math.abs(p.bell.pull) > .9);
  assert.equal(p.bell.oct,1);
  // (The press that took the cord is not the press that lets it go.)
  assert.ok(stepBell({...start},{use:true,buttons:0},direction).bell);
  for (const cmd of [{use:true,buttons:0},{buttons:1},{buttons:2}]) assert.equal(move(p,cmd).bell,undefined);
  assert.ok(move(p,{use:true,repeatUse:true,buttons:0}).bell);
});

test('a drawn cord strikes the cup, and harder for a faster hand', () => {
  const step = windChimes(), held = new Map(), hits = [];
  let t = 1000;
  step(t,null,docked,null,null,held);
  for (let i=0;i<240;i++) {
    t += 1/60;
    held.set(2,{pull:Math.sin((t-1000)*7),oct:-1});
    step(t,null,docked,null,(at,n,power,hand)=>hits.push({n,power,hand}),held);
  }
  assert.ok(hits.length >= 4);
  assert.ok(hits.every(h=>h.n===2-5 && h.hand && h.power>0 && h.power<=1));
});

test('the piano goes round in a ring with no seam: white keys alone, C2 across the bowl, C6 before the bells', () => {
  const pads = padMounts(), n = pads.length;
  assert.equal(n,56);
  assert.equal(padMidi(0),36); assert.equal(padMidi(n/2),84);
  for (const p of pads) {
    const gap = Math.abs(padMidi(p.k)-padMidi((p.k+1)%n));
    assert.ok(gap === 1 || gap === 2);
    assert.ok([0,2,4,5,7,9,11].includes(padMidi(p.k)%12));
    assert.equal(padMidi(p.k),padMidi((n-p.k)%n));
    assert.equal(p.step,padMidi(p.k)-21);
    assert.equal(padUnder({x:Math.sin(p.yaw)*PAD.r,y:WALK.y+1.7,z:Math.cos(p.yaw)*PAD.r,onGround:true}),p.k);
    assert.equal(padUnder({x:Math.sin(p.yaw)*PAD.r,y:WALK.y+1.7,z:Math.cos(p.yaw)*PAD.r,onGround:false}),-1);
  }
  assert.equal(padUnder({x:0,y:WALK.y+1.7,z:0,onGround:true}),-1);
  // The whole strip is the key: at the bowl's lip, at the rail, and at the edge of its slice.
  const at = (yaw,r)=>({x:Math.sin(yaw)*r,y:WALK.y+1.7,z:Math.cos(yaw)*r,onGround:true});
  assert.equal(padUnder(at(pads[39].yaw,WALK.inner+.05)),39);
  assert.equal(padUnder(at(pads[39].yaw,WALK.outer-.05)),39);
  assert.equal(padUnder(at(pads[39].yaw+PAD.turn*.49,PAD.r)),39);
  assert.equal(padUnder(at(pads[39].yaw,WALK.inner-.2)),-1);
});

test('a key sounds as a foot comes on to it and is held until the foot leaves; a body found standing there is not sounded', () => {
  const step = musicPads(), pads = padMounts(), notes = [], off = [];
  const ring = (at,key,power,k,id)=>notes.push([k,power,key,id]), release = id=>off.push(id);
  const on = (k,onGround=true)=>new Map([[7,{x:Math.sin(pads[k].yaw)*PAD.r,y:WALK.y+1.7,z:Math.cos(pads[k].yaw)*PAD.r,onGround}]]);
  step(1,on(39),ring,release);
  assert.deepEqual(notes,[]);
  step(1.1,on(40),ring,release);
  assert.equal(step(1.2,on(40),ring,release)[40].held,1);
  assert.deepEqual(off,[7]); // (the key it was found on is let go, though it was never sounded)
  step(1.3,on(41,false),ring,release);
  const lit = step(1.4,on(41),ring,release);
  assert.deepEqual(notes,[[40,.55,pads[40].step,7],[41,1,pads[41].step,7]]);
  assert.deepEqual(off,[7,7]);
  assert.equal(lit[41].lit,1.4);
  step(1.5,new Map(),ring,release);
  assert.deepEqual(off,[7,7,7]);
});
