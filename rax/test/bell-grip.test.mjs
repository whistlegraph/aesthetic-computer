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

test('the bells stand in two groups at opposite ends of the bowl, a step and a half apart, and each is reached from beside it alone', () => {
  const bells = chimeMounts();
  for (const [n,b] of bells.entries()) {
    assert.equal(bellNear(beside(b)), n);
    if (n) assert.ok(n === 3 ? Math.hypot(b.x-bells[2].x,b.z-bells[2].z) > 20 : Math.abs(Math.hypot(b.x-bells[n-1].x,b.z-bells[n-1].z)-1.5) < .2);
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

test('the piano is two octaves across the bowl from the bells: white keys alone, C4 in the middle, C6 at each end, and the glass by the bells is still', () => {
  const pads = padMounts(), n = pads.length, keys = pads.filter(p=>p.key);
  assert.equal(n,56); assert.equal(keys.length,29);
  assert.equal(padMidi(0),60); assert.equal(padMidi(14),84); assert.equal(padMidi(42),84);
  assert.deepEqual([...new Set(keys.map(p=>padMidi(p.k)))].sort((a,b)=>a-b),[60,62,64,65,67,69,71,72,74,76,77,79,81,83,84]);
  const stand = p => ({x:Math.sin(p.yaw)*PAD.r,y:WALK.y+1.7,z:Math.cos(p.yaw)*PAD.r,onGround:true});
  for (const p of pads) {
    assert.equal(padMidi(p.k),padMidi((n-p.k)%n));
    assert.equal(p.step,padMidi(p.k)-21);
    assert.equal(padUnder(stand(p)),p.key ? p.k : -1);
    assert.equal(padUnder({...stand(p),onGround:false}),-1);
  }
  for (const p of keys) assert.ok([0,2,4,5,7,9,11].includes(padMidi(p.k)%12));
  // No key is within four metres of a bell: there is plain walkway between the piano's ends and the bells.
  for (const b of chimeMounts()) for (const p of keys) assert.ok(Math.hypot(p.x-b.x,p.z-b.z) > 4);
  assert.equal(padUnder({x:0,y:WALK.y+1.7,z:0,onGround:true}),-1);
  // The whole strip is the key: at the bowl's lip, at the rail, and at the edge of its slice.
  const at = (yaw,r)=>({x:Math.sin(yaw)*r,y:WALK.y+1.7,z:Math.cos(yaw)*r,onGround:true});
  assert.equal(padUnder(at(pads[44].yaw,WALK.inner+.05)),44);
  assert.equal(padUnder(at(pads[44].yaw,WALK.outer-.05)),44);
  assert.equal(padUnder(at(pads[44].yaw+PAD.turn*.49,PAD.r)),44);
  assert.equal(padUnder(at(pads[44].yaw,WALK.inner-.2)),-1);
});

test('a key sounds as a foot comes on to it and is held until the foot leaves; a body found standing there is not sounded', () => {
  const step = musicPads(), pads = padMounts(), notes = [], off = [];
  const ring = (at,key,power,k,id)=>notes.push([k,power,key,id]), release = id=>off.push(id);
  const on = (k,onGround=true)=>new Map([[7,{x:Math.sin(pads[k].yaw)*PAD.r,y:WALK.y+1.7,z:Math.cos(pads[k].yaw)*PAD.r,onGround}]]);
  step(1,on(44),ring,release);
  assert.deepEqual(notes,[]);
  step(1.1,on(45),ring,release);
  assert.equal(step(1.2,on(45),ring,release)[45].held,1);
  assert.deepEqual(off,[7]); // (the key it was found on is let go, though it was never sounded)
  step(1.3,on(46,false),ring,release);
  const lit = step(1.4,on(46),ring,release);
  assert.deepEqual(notes,[[45,.55,pads[45].step,7],[46,1,pads[46].step,7]]);
  assert.deepEqual(off,[7,7]);
  assert.equal(lit[46].lit,1.4);
  step(1.5,new Map(),ring,release);
  assert.deepEqual(off,[7,7,7]);
});

test('a key under another body sounds when its picture steps on, not when the wire says it has', async () => {
  const { SeatClocks, shownCast } = await import('../presentation.mjs');
  const { interpolate } = await import('../net.mjs');
  const step = musicPads(), pads = padMounts(), notes = [];
  const at = k => ({alive:true,life:1,onGround:true,x:Math.sin(pads[k].yaw)*PAD.r,y:WALK.y+1.7,z:Math.cos(pads[k].yaw)*PAD.r,yaw:0,pitch:0,vx:0,vy:0,vz:0});
  // Seat 1 stands on key 44 for 30 of its steps, then is on key 45. Its word comes a tick at a time.
  const clocks = new SeatClocks(), history = [];
  let rung = null, wireSaid = null;
  for (let tick = 0; tick < 80; tick++) {
    const now = tick*1000/60, players = [null, at(tick < 30 ? 44 : 45)];
    history.push({tick, moves:[0,tick], players});
    clocks.receive([0,tick], players, now);
    if (tick === 30) wireSaid = now;
    const cast = shownCast(players, 0, i => {
      const own = clocks.sample(i, now);
      return own && interpolate(history, own.tick, i, own.ahead, true);
    });
    step(now/1000, new Map([[1,cast[1]]]), (place,key,power,k) => { notes.push(k); rung ??= {now, shown: clocks.sample(1, now).tick}; });
  }
  assert.deepEqual(notes,[45]);
  assert.ok(rung.now > wireSaid + 50, 'the note waits for the picture: '+(rung.now-wireSaid)+' ms');
  assert.ok(rung.shown >= 29.5 && rung.shown < 31.5, 'and sounds as the drawn foot crosses: step '+rung.shown);
});

test('the cast keeps this page’s own seat and empty seats as the room says', async () => {
  const { shownCast } = await import('../presentation.mjs');
  const mine = {x:1}, other = {x:2}, drawn = {x:1.5};
  assert.deepEqual(shownCast([mine,null,other], 0, i => i === 2 ? drawn : {x:9}), [mine,null,drawn]);
  assert.deepEqual(shownCast([mine,other], 0, () => null), [mine,other]);
  assert.deepEqual(shownCast(undefined, 0, () => drawn), []);
});

test('a key that is down shows its name turned to whoever looks: one reader, the average of several, and no turn for looks that cancel', async () => {
  const { noteFacing } = await import('../pool-view.mjs');
  const step = musicPads(), pads = padMounts(), p = pads[5];
  const body = (dx,dz,yaw)=>({alive:true,onGround:true,x:p.x+dx,y:WALK.y+1.7,z:p.z+dz,yaw});
  const near = (a,b)=>Math.abs(Math.atan2(Math.sin(a-b),Math.cos(a-b))) < 1e-6;
  // Whoever stands on it reads along their own look.
  assert.ok(near(noteFacing(p,new Map([[1,body(0,0,90)]])),Math.PI/2));
  // One who looks at it from the south has the letter's head to the north; one who looks away does not count.
  assert.ok(near(noteFacing(p,new Map([[1,body(0,-4,0)]])),0));
  assert.equal(noteFacing(p,new Map([[1,body(0,-4,180)]])),null);
  // Two at right angles: it lies between them. Two face to face: it is not turned.
  assert.ok(near(noteFacing(p,new Map([[1,body(0,-4,0)],[2,body(-4,0,90)]])),Math.PI/4));
  assert.equal(noteFacing(p,new Map([[1,body(0,-4,0)],[2,body(0,4,180)]])),null);
  // The nearer reader counts for more.
  const leaning = noteFacing(p,new Map([[1,body(0,-2,0)],[2,body(-9,0,90)]]));
  assert.ok(leaning > 0 && leaning < Math.PI/4);
  // It turns over a few frames, is shown while the key is down and a moment after, and a still pane shows none.
  const on = new Map([[1,body(0,0,0)]]);
  step(0,new Map([[1,body(3,0,0)]]));
  let lit = step(.1,on)[5];
  const first = lit.face;
  on.get(1).yaw = 90;
  for (let i=2;i<=60;i++) lit = step(i/10,on)[5];
  assert.ok(Number.isFinite(first) && near(lit.face,Math.PI/2));
  assert.equal(step(6.2,new Map())[5].face != null,true);
  assert.equal(step(7,new Map())[5].face,null);
  assert.ok(pads.filter(q=>!q.key).every(q=>step(8,new Map([[1,{...body(0,0,0),x:q.x,z:q.z}]]))[q.k].face == null));
});
