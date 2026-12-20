import test from 'node:test';
import assert from 'node:assert/strict';
import { CFG, DT, move, slabOf, spawn, STAGE_HALF as half } from '../world.mjs';
import { DECK_FEEL, SEA_PERIOD, WASH_END, deckFeel, voyage } from '../bowl-ship.mjs';
import { SKATE } from '../skateboard.mjs';

// 🛹 Bodies on the bowl's deck feel the deck move (bowl-ship.mjs deckFeel; 2026-12-20, @jeffrey: "i want the hull and water etc to really be really simmed / that would make stuff like using the skateboard and jumping etc very interesting").
const walls = [{...slabOf(half),round:half,ship:true}];
const idle = {yaw:0,pitch:0,fwd:0,right:0,buttons:0};
const jump = {...idle,buttons:1,jumpPressed:true};
const stand = (x = 2, z = 1) => ({...spawn(0),x,z,y:CFG.eyeHeight,vx:0,vy:0,vz:0,yaw:0,pitch:0,onGround:true,alive:true});
const board = (yaw = 0, more = {}) => ({...stand(),yaw,bike:true,...more,monowheel:{type:'skateboard',speed:0,lean:0,charge:0,turbo:false,roll:0}});
// `sea`: the sea's clock, a pose of the bowl, or nothing (no sea at all: the court as it was before it floated).
const go = (p, cmd, sea) => move(p,cmd,[],0,walls,false,null,half,null,null,sea);
const roll = (p, sea) => go(p,{...idle,yaw:p.yaw},sea);

// A stretch of the real voyage with the court dry: from just after one wave has drained to just before the next.
const DRY = (() => { const t = 1.8e9; return t + WASH_END + 2 - voyage(t).wash.age; })();
const DRY_SECONDS = SEA_PERIOD - WASH_END - 6;
// The bowl held still in one pose: `slope` up toward +x and +z, `rise` its acceleration upward in m/s².
const held = ({x = 0, z = 0, rise = 0} = {}) => {
  const n = Math.hypot(x,1,z);
  return {...voyage(DRY),up:[x/n,1/n,z/n],rates:[0,0,0],accel:[0,rise,0]};
};
const flight = (sea, from = stand()) => {
  let p = go(from,jump,sea), ticks = 0, top = 0;
  while (!p.onGround && ticks < 300) { ticks++; top = Math.max(top,p.y-CFG.eyeHeight); p = go(p,idle,sea); }
  return {p,ticks,top};
};

test('the strength of it is one number, and it is on', () => {
  assert.equal(DECK_FEEL,1);
  assert.ok(voyage(DRY).wash.age > WASH_END && voyage(DRY+DRY_SECONDS).wash.age < SEA_PERIOD);
});

test('a level, steady deck changes nothing: every step is the one a court with no sea takes', () => {
  const level = held(), feel = deckFeel(level,5,-3);
  assert.ok(feel.x === 0 && feel.z === 0);
  assert.equal(feel.y,1);
  const runs = [
    [stand(), i => i === 20 || i === 90 ? jump : {...idle,fwd:1,right:i > 60 ? .4 : 0,yaw:i*2}],
    [board(30), i => ({...idle,fwd:i < 90 ? 1 : 0,right:i > 120 ? .5 : 0,buttons:i === 150 ? 1 : 0,jumpPressed:i === 150})],
    [board(200,{riderless:true}), () => idle],
  ];
  for (const [start,input] of runs) {
    let a = start, b = start;
    for (let i = 0; i < 240; i++) {
      a = go(a,{...input(i),...(a.bike ? {yaw:a.yaw} : {})},level);
      b = go(b,{...input(i),...(b.bike ? {yaw:b.yaw} : {})},undefined);
      assert.deepEqual(a,b,`step ${i}`);
    }
    assert.ok(Math.hypot(a.x-start.x,a.z-start.z) > 1 || start.riderless);
  }
});

test('a board at rest on the court of a rolled deck rolls to the low side', () => {
  // +x is uphill. A board lying along x rolls back down it, tail first.
  const rolled = held({x:.07});
  let along = board(90), aslant = board(40), across = board(0);
  for (let i = 0; i < 90; i++) { along = roll(along,rolled); aslant = roll(aslant,rolled); across = roll(across,rolled); }
  assert.ok(along.x < 2-.5 && along.monowheel.speed < -.5, `${along.x} ${along.monowheel.speed}`);
  assert.ok(Math.abs(along.z-1) < 1e-6);
  assert.ok(aslant.x < 2-.2 && aslant.monowheel.speed < 0);
  // Side-on to the slope its wheels hold it: it neither rolls nor swings round.
  assert.equal(across.x,2); assert.equal(across.z,1); assert.equal(across.yaw,0);
  // The other way up the same deck, it rolls the other way.
  let other = board(90);
  for (let i = 0; i < 90; i++) other = roll(other,held({x:-.07}));
  assert.ok(other.x > 2+.5 && other.monowheel.speed > .5);
  // On the real sea it goes the way the deck is leaning at the time.
  const c = voyage(DRY), yaw = Math.atan2(c.up[0],c.up[2])*180/Math.PI;
  let real = board(yaw);
  for (let i = 0; i < 30; i++) real = roll(real,DRY+i*DT);
  assert.ok((real.x-2)*c.up[0]+(real.z-1)*c.up[2] < -.01);
});

test('a rolling board is drawn round to the low side, and a board left by itself stays where it was left', () => {
  // Rolling along z over a deck that is low toward -x: the line bends that way.
  let p = board(0), flat = board(0);
  p.monowheel.speed = flat.monowheel.speed = 5;
  for (let i = 0; i < 60; i++) { p = roll(p,held({x:.07})); flat = roll(flat,held()); }
  assert.ok(Math.abs(flat.x-2) < 1e-9 && flat.yaw === 0);
  assert.ok(p.x < flat.x-.3, `${p.x}`);
  let loose = board(90,{riderless:true});
  for (let i = 0; i < 120; i++) loose = roll(loose,held({x:.07}));
  assert.equal(loose.x,2); assert.equal(loose.monowheel.speed,0);
});

test('a body on its feet does not slide, however the deck rolls', () => {
  const rolled = held({x:.15,z:-.1,rise:2});
  let p = stand();
  for (let i = 0; i < 300; i++) { p = go(p,idle,rolled); assert.ok(p.onGround); }
  assert.deepEqual([p.x,p.y,p.z,p.vx,p.vy,p.vz],[2,CFG.eyeHeight,1,0,0,0]);
  // Through the whole dry stretch of the real voyage it is on the ground at every step, where it stood.
  p = stand();
  for (let i = 0; i < DRY_SECONDS*60; i++) { p = go(p,idle,DRY+i*DT); assert.ok(p.onGround,`tick ${i}`); }
  assert.deepEqual([p.x,p.y,p.z],[2,CFG.eyeHeight,1]);
  // Walking is the walk it was: the deck slows a climb a little (skate-bowl.mjs footing) and never pushes the feet sideways.
  p = stand();
  for (let i = 0; i < 120; i++) p = go(p,{...idle,fwd:1},held({x:.15}));
  assert.equal(p.x,2);
  assert.ok(p.z > 1+12);
});

test('the same jump is longer and higher on a deck dropping away than on one coming up', () => {
  const still = flight(held()), falling = flight(held({rise:-1.5})), rising = flight(held({rise:1.5}));
  assert.ok(falling.ticks > still.ticks && still.ticks > rising.ticks, `${falling.ticks} ${still.ticks} ${rising.ticks}`);
  assert.ok(falling.top > still.top+.1 && still.top > rising.top+.1);
  // Straight up and down: a deck that only heaves moves nobody sideways.
  for (const f of [still,falling,rising]) assert.deepEqual([f.p.x,f.p.z],[2,1]);
  // No sea at all jumps as the level deck does.
  assert.deepEqual(flight(undefined),still);
});

test('a jump from a rolled deck comes down toward its low side', () => {
  const still = flight(held()), rolled = flight(held({x:.07}));
  // (Four times the height of the jump times the slope, as off any tilted floor.)
  assert.ok(Math.abs(2-rolled.p.x - 4*still.top*.07) < .06, `${2-rolled.p.x} ${4*still.top*.07}`);
  assert.equal(rolled.p.z,1);
  assert.ok(Math.abs(rolled.ticks-still.ticks) <= 1);
  // An ollie is carried the same way.
  let p = go(board(0),{...jump,yaw:0},held({x:.07}));
  assert.ok(!p.onGround && p.bike);
  for (let i = 0; i < 300 && !p.onGround; i++) p = roll(p,held({x:.07}));
  assert.ok(p.onGround && p.bike && p.x < 2-.1, `${p.x}`);
});

test('out over the water and under a balloon nothing of it is felt', () => {
  const rolled = held({x:.1,rise:-2});
  const drop = more => {
    const from = {...stand(),y:CFG.eyeHeight+3,onGround:false,...more};
    return [go(from,idle,rolled),go(from,idle,held())];
  };
  for (const more of [{x:half+3,y:CFG.eyeHeight+30},{balloon:true}]) {
    const [a,b] = drop(more);
    assert.equal(a.vx,b.vx); assert.equal(a.vy,b.vy);
  }
  const [a,b] = drop({});
  assert.ok(a.vx < b.vx && a.vy > b.vy);
});

test('the server and a page step the same body to the same place', () => {
  const run = () => {
    let p = stand(), b = board(40);
    const seen = [];
    for (let i = 0; i < 600; i++) {
      const t = DRY+20+i*DT;
      p = go(p,i%70 === 0 ? {...jump,fwd:1,yaw:i} : {...idle,fwd:1,yaw:i},t);
      b = go(b,{...idle,yaw:b.yaw,fwd:i < 60 ? 1 : 0,buttons:i === 200 ? 1 : 0,jumpPressed:i === 200},t);
      seen.push(p,b);
    }
    return seen;
  };
  const first = run();
  // A late joiner asks for the same ticks with nothing remembered in between.
  for (let i = 0; i < 80; i++) voyage(DRY+3000+i*7.3);
  assert.deepEqual(run(),first);
});

test('a rider left standing on a board is swayed about the court for two minutes and never run away with', () => {
  let p = board(0), fastest = 0, far = 0;
  for (let i = 0; i < 120*60; i++) {
    p = roll(p,DRY+i*DT);
    assert.ok(p.bike && p.monowheel && p.onGround,`tick ${i}`);
    fastest = Math.max(fastest,Math.abs(p.monowheel.speed));
    far = Math.max(far,Math.hypot(p.x-2,p.z-1));
  }
  assert.ok(far > .5,`it moved ${far} m`);
  assert.ok(fastest < 6,`${fastest} m/s`);
  assert.ok(p.monowheel.adrift);
  // The same rider, who pushed off and then let go, pumps the bowl as on a still deck, and no faster for the sea.
  const pumped = sea => {
    let q = board(0), most = 0;
    for (let i = 0; i < 120*60; i++) {
      q = go(q,{...idle,yaw:q.yaw,fwd:i < 180 ? 1 : 0},sea && DRY+i*DT);
      assert.ok(q.monowheel && !q.monowheel.adrift);
      most = Math.max(most,Math.abs(q.monowheel.speed));
    }
    return most;
  };
  const atSea = pumped(true), ashore = pumped(false);
  assert.ok(atSea > 15 && atSea < ashore+3 && atSea < SKATE.top/1.5,`${atSea} ${ashore}`);
});
