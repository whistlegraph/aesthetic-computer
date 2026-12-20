import test from 'node:test';
import assert from 'node:assert/strict';
import { BowlUploads } from '../bowl-texture.mjs';
import { BowlPaint, LocalBowlPaint, PAINT_HALF, PAINT_SIZE, PAINT_TILE, keyOf } from '../bowl-paint.mjs';
import { paintScale } from '../bowl-surface.mjs';
import { bowlHeight } from '../skate-bowl.mjs';
import { CLEAN_PAD, stageFurnitureBoxes } from '../stage-furniture.mjs';
import { Match } from '../match.mjs';
import { CFG, seatColor, STAGE_HALF, slabOf } from '../world.mjs';

test('a late bowl snapshot preserves live edits and local previews and rejects partial data', () => {
  const room = new BowlPaint(), local = new LocalBowlPaint();
  for (const x of [0, 32, 64]) room.pixel(x, 0, 0xff0000, 255);
  room.finish();
  const rows = [0, 1, 2].map(id => room.packet(id));
  assert.equal(local.restore([rows[0], [1, 1, 'broken']]), 0);
  assert.equal(local.tiles.size, 0);
  room.pixel(0, 0, 0x0000ff, 255);
  room.finish();
  local.apply(room.packet(0));
  local.lastAt = 10;
  local.pixel(32, 0, 0x00ff00, 255);
  local.finish();
  assert.equal(local.restore(rows), 1);
  assert.equal(local.revision, 2);
  assert.equal(local.tiles.size, 3);
  assert.deepEqual(local.tiles.get(0).bytes, room.tiles.get(0).bytes);
  assert.equal(local.tiles.get(1).bytes[1], 255);
  local.expire(2000);
  assert.deepEqual(local.tiles.get(1).bytes, room.tiles.get(1).bytes);
});

function sample(map, x, z) {
  const k = map.square ? 1 : paintScale(Math.hypot(x,z));
  const pixel = (n) => Math.floor(((n*k + PAINT_HALF) * PAINT_SIZE) / (2 * PAINT_HALF));
  const u = pixel(x),
    v = pixel(z),
    offset = ((v & 31) * PAINT_TILE + (u & 31)) * 4;
  const id = keyOf(u,v);
  return [...(map.tiles.get(id)?.bytes.slice(offset, offset + 4) || [0, 0, 0, 0])];
}

test('stroke coverage measured along the marble stays uniform across bank joints and the lip', () => {
  const step = 2 * PAINT_HALF / PAINT_SIZE;
  function coverage(z, radius) {
    const map = new BowlPaint();
    map.line({x:-.2,z}, {x:.2,z}, radius, 0xff00ff, 255);
    // Integrate opacity across the stroke, weighting rows by their physical
    // length on the mesh. Average several columns to smooth the brush grain.
    let total = 0;
    for (let col = -6; col < 6; col++) {
      const x = (col + .5) * step;
      // One projected row near the lip now crosses up to seven texels.
      const dt = step/16;
      for (let row = -128; row <= 128; row++) {
        const t = z + row*dt;
        const rise = bowlHeight(x,t+dt,PAINT_HALF) - bowlHeight(x,t,PAINT_HALF);
        total += sample(map,x,t+dt/2)[3] * Math.hypot(dt,rise);
      }
    }
    return total;
  }
  for (const radius of [.16, .03]) {
    const flat = coverage(0, radius);
    for (const z of [10.3, 12.1, 12.95, 13.34, 13.45, 13.51, 13.52, 13.6, 13.8]) {
      const ratio = coverage(z, radius) / flat;
      assert.ok(Math.abs(ratio - 1) < .2, `radius ${radius} at ${z} covered ${ratio} times the flat width`);
    }
  }
});

test('spray preview and room agree on steep banks while square platforms stay flat', () => {
  const room = new BowlPaint(), local = new LocalBowlPaint(), square = new BowlPaint(true);
  const p = {x:-13.52, y:0, z:0}, color = 0xff167d;
  room.spray(null,p,color,8,2);
  local.preview(0,p,color,8,2);
  square.spray(null,p,color,8,2);
  assert.ok(sample(room,p.x,.07)[3] > 0);
  assert.equal(sample(room,p.x+.07,0)[3], 0);
  assert.ok(sample(square,p.x+.07,0)[3] > 0);
  assert.equal(room.tiles.size,local.tiles.size);
  for (const [id,tile] of room.tiles) assert.deepEqual(local.tiles.get(id).bytes,tile.bytes);
});

test('a wave fades every tile together without per-frame uploads or fading fresh paint', () => {
  const room = new BowlPaint(), local = new LocalBowlPaint(), gpu = new BowlUploads();
  const writes = new Map();
  const draw = now => gpu.update(local, (x,y,bytes)=>writes.set(x+','+y,bytes), now);
  for (const x of [0,1,32]) room.pixel(x,0,0xff2255,255);
  room.finish();
  for (const id of room.tiles.keys()) local.apply(room.packet(id));
  draw(0);
  const original = writes.get('0,0');
  room.weather();
  const wash = {revision:room.revision, ids:[0,1]};
  local.applyWash(wash,100);
  draw(100);
  assert.equal(gpu.washMix,1);
  assert.deepEqual(writes.get('0,'+PAINT_SIZE),original);
  for (const id of wash.ids) assert.deepEqual(writes.get(id*PAINT_TILE+',0'),room.tiles.get(id).bytes);
  writes.clear();
  for (let frame=1; frame<=60; frame++) {
    const previous = gpu.washMix;
    draw(100+frame*1000/60);
    assert.ok(gpu.washMix < previous);
  }
  assert.equal(gpu.washMix,.5);
  assert.equal(writes.size,0);
  room.pixel(0,0,0x22ff66,255);
  room.finish();
  local.apply(room.packet(0));
  draw(1150);
  const from = writes.get('0,'+PAINT_SIZE), to = writes.get('0,0');
  assert.deepEqual(from.slice(0,4),to.slice(0,4),'new paint is fully visible');
  assert.deepEqual(from.slice(4),original.slice(4),'adjacent paint keeps fading');
  draw(2100);
  assert.equal(gpu.washMix,0);
  assert.equal(local.fade,null);
});

test('a wash and delayed paint replies keep the newest local pass visible',()=>{
  const room = new BowlPaint(), local = new LocalBowlPaint();
  const p = {x:0,y:0,z:0};
  room.spray(null,p,0x22ff00,12,1);
  for (const id of room.tiles.keys()) local.apply(room.packet(id));
  local.preview(10,p,0xff0055,13,1,21);
  const fresh = sample(local,0,0);
  room.weather();
  local.applyWash({revision:room.revision,ids:[...room.tiles.keys()]},20);
  assert.deepEqual(sample(local,0,0),fresh);
  room.spray(null,p,0x2200ff,14,1);
  for (const id of room.tiles.keys()) local.apply(room.packet(id),20);
  assert.deepEqual(sample(local,0,0),fresh);
  room.spray(null,p,0xff0055,13,1);
  for (const id of room.tiles.keys()) local.apply(room.packet(id),21);
  assert.deepEqual(sample(local,0,0),sample(room,0,0));
  assert.equal(local.pending.size,0);
});

test('waves leave a stable tint on stone and fresh paint can cover it', () => {
  const paint = new BowlPaint(), peer = new LocalBowlPaint();
  paint.pixel(512, 512, 0xfa2440, 255);
  paint.pixel(513, 512, 0x999999, 15);
  paint.finish();
  const [id] = paint.tiles.keys();
  const original = paint.packet(id);
  assert.ok(peer.apply(original));
  paint.weather();
  const [r,g,b,a] = sample(paint, 0, 0);
  assert.ok(r > b && b > g && r - g < 0xfa - 0x24);
  assert.ok(a > 160 && a < 200);
  assert.equal(paint.epoch, 0);
  assert.ok(peer.apply(paint.packet(id)));
  assert.deepEqual(sample(peer,0,0), [r,g,b,a]);
  assert.equal(peer.apply(original), false);
  for (let i=0; i<20; i++) paint.weather();
  const stain = sample(paint,0,0), rev = paint.revision;
  assert.ok(stain[0] - stain[1] >= 55 && stain[3] >= 64 && stain[3] < 96);
  assert.deepEqual(sample(paint,.03,0), [153,153,153,15], 'faint edges never darken');
  assert.deepEqual(sample(paint,.06,0), [0,0,0,0]);
  paint.weather();
  assert.equal(paint.revision, rev, 'settled tiles stop sending updates');
  paint.pixel(512,512,0x0044ff,255);
  paint.finish();
  assert.deepEqual(sample(paint,0,0), [0,68,255,255]);
  paint.weather();
  assert.equal(sample(paint,0,0)[3], a, 'new paint weathers again');
});

test('ragged chalk and blood mix in order with soft coverage, including at a tile seam', () => {
  const p = { x: 0, z: 0 },
    a = new BowlPaint(),
    b = new BowlPaint();
  const chalk = (m) => m.chalk({ x: -0.15, z: 0 }, { x: 0.15, z: 0 }, seatColor(1), 1);
  chalk(a);
  const base = sample(a, 0, 0);
  a.blood(0, 0, 0.55, 0);
  b.blood(0, 0, 0.55, 0);
  chalk(b);
  const red = sample(a, 0, 0),
    dust = sample(b, 0, 0);
  assert.ok(base[3] > 0 && base[3] < 255);
  assert.ok(red[0] > red[1] * 2 && red[3] > base[3]);
  assert.notDeepEqual(dust, red);
  assert.ok(dust[1] > red[1]);
  for (const m of [a, b]) {
    assert.ok(m.tiles.size >= 4);
    const remote = new BowlPaint();
    for (const id of m.tiles.keys()) assert.ok(remote.apply(m.packet(id)));
    assert.deepEqual(sample(remote, -0.015, -0.015), sample(m, -0.015, -0.015));
    assert.equal(remote.apply(m.packet(m.tiles.keys().next().value)), false);
    assert.equal(remote.apply([-1, 5, '']), false);
  }
});

test('screen-blended chalk brightens crossing colours and multiply-blended rubber darkens them again', () => {
  const point = { x: 0.01, z: 0.01 },
    map = new BowlPaint(),
    single = new BowlPaint();
  map.chalk({ x: -0.5, z: 0.01 }, { x: 0.5, z: 0.01 }, 0xff2244, 0);
  single.chalk({ x: 0.01, z: -0.5 }, { x: 0.01, z: 0.5 }, 0x2475ff, 1);
  const first = sample(map, point.x, point.z),
    second = sample(single, point.x, point.z);
  map.chalk({ x: 0.01, z: -0.5 }, { x: 0.01, z: 0.5 }, 0x2475ff, 1);
  const mixed = sample(map, point.x, point.z);
  // Compare the visible result over dark marble, including each layer's coverage.
  const brightness = ([r, g, b, a]) =>
    ((r * 0.2126 + g * 0.7152 + b * 0.0722) * a) / 255 + 22 * (1 - a / 255);
  assert.ok(brightness(mixed) > Math.max(brightness(first), brightness(second)) + 10);
  map.line(point, point, 0.08, 0x222025, 185, 0, 'multiply');
  assert.ok(brightness(sample(map, point.x, point.z)) < brightness(mixed) - 30);
});

test('oldest rooftop pigment survives the 800-point history, a scheme change and a flight restore', () => {
  const m = new Match();
  m.half = 14;
  m.setStageScheme('practice');
  m.join();
  m.bowlPaint = new BowlPaint();
  Object.assign(m.seats[0].player, { x: 0, y: CFG.eyeHeight, z: 0 });
  m.addChalk(0, { x: -4, y: 0, z: -2 });
  const old = sample(m.bowlPaint, -4, -2);
  assert.ok(old[3] > 0);
  m.chalking[0] = true;
  for (let i = 0; i < 806; i++) m.addChalk(0, { x: 1 + (i % 2) * 0.15, y: 0, z: 1 });
  assert.equal(m.chalk[0].flat().length, 800);
  assert.ok(!m.chalk[0].flat().some((p) => p.x < 0));
  m.setStageScheme('flying-heads');
  m.setStageScheme('practice');
  assert.deepEqual(sample(m.bowlPaint, -4, -2), old);
  const m2 = new Match();
  m2.half = 14;
  m2.setStageScheme('practice');
  m2.bowlPaint = new BowlPaint();
  m2.resume({
    chalk: [
      [
        [
          { x: 1, y: 0, z: 1 },
          { x: 1.15, y: 0, z: 1 },
        ],
      ],
    ],
  });
  assert.ok(sample(m2.bowlPaint, 1, 1)[3] > 0);
});

// Keep the marble dry for contact tests regardless of the live tide.
const betweenWaves = () => Date.UTC(2026, 11, 13) + 72_000;

test('normal running leaves spaced shoe treads, sliding draws continuous twin tracks and ends on stopping', () => {
  const m = new Match(),
    seat = m.join();
  m.now = betweenWaves;
  m.half = STAGE_HALF;
  m.bowlPaint = new BowlPaint();
  m.setWalls([slabOf(STAGE_HALF)]);
  const p = m.seats[seat].player;
  Object.assign(p, { x: 2.45, z: -4, y: CFG.eyeHeight, yaw: 0, onGround: true });
  let seq = 0;
  function step(buttons = 0, fwd = 0) {
    m.input(seat, [{ seq: ++seq, buttons, fwd, right: 0, yaw: 0, pitch: 0 }]);
    m.step();
  }
  for (let i = 0; i < 29; i++) step(0, 1);
  assert.ok(m.stains.some((r) => r[3] === 4));
  const prints = m.bowlPaint.revision,
    start = m.seats[seat].player.z;
  for (let i = 0; i < 18; i++) step(2, i === 0 ? 1 : 0);
  const end = m.seats[seat].player.z;
  assert.ok(end > start + 0.65 && m.bowlPaint.revision > prints + 10);
  for (const side of [-1, 1])
    for (let z = start + 0.28; z < end - 0.1; z += 0.033)
      assert.ok(sample(m.bowlPaint, 2.45 + side * 0.12, z)[3] > 0);
  assert.equal(sample(m.bowlPaint, 2.45, (start + end) / 2)[3], 0);
  for (let i = 0; i < 110; i++) step();
  const resting = m.bowlPaint.revision;
  for (let i = 0; i < 15; i++) step();
  assert.equal(m.bowlPaint.revision, resting);
});

test('straight braking leaves a central monowheel track and two rear skateboard tracks', () => {
  for (const type of ['monowheel', 'skateboard']) {
    const m = new Match(),
      seat = m.join();
    m.now = betweenWaves;
    m.half = STAGE_HALF;
    m.bowlPaint = new BowlPaint();
    m.setWalls([{...slabOf(STAGE_HALF), round:STAGE_HALF}]);
    Object.assign(m.seats[seat].player, {
      x: 2.45,
      z: -4,
      y: CFG.eyeHeight,
      yaw: 0,
      onGround: true,
      vz: 11,
      bike: true,
      monowheel: { type, speed: 11, roll: 0, lean: 0, ...(type === 'monowheel' ? {pipe:{yaw:0,lane:2.45}} : {}) },
    });
    for (let seq = 1; seq <= 19; seq++) {
      m.input(seat, [{ seq, buttons: 0, fwd: -1, right: 0, yaw: 0, pitch: 0 }]);
      m.step();
    }
    const z = (m.seats[seat].player.z - 4) / 2;
    const centre = sample(m.bowlPaint, 2.45, z)[3];
    const sides = [-1, 1].map((sign) => sample(m.bowlPaint, 2.45 + sign * 0.125, z)[3]);
    if (type === 'monowheel') assert.ok(centre > 0 && sides.every((n) => n === 0));
    else assert.ok(centre === 0 && sides.every((n) => n > 0));
  }
});

test('a rolling board paints four distinct wheel contacts and lifts both front wheels in a kickturn', () => {
  const m = new Match(), seat = m.join();
  m.now = betweenWaves;
  m.half = STAGE_HALF;
  m.bowlPaint = new BowlPaint();
  m.setWalls([{...slabOf(STAGE_HALF), round:STAGE_HALF}]);
  const lines = [];
  m.bowlPaint.line = (from, to) => lines.push([from, to]);
  Object.assign(m.seats[seat].player, {
    x:0, z:0, y:CFG.eyeHeight, yaw:0, onGround:true, vz:3, bike:true,
    monowheel:{type:'skateboard', speed:3, roll:0},
  });
  let seq = 0;
  const step = (right = 0) => {
    lines.length = 0;
    m.input(seat, [{seq:++seq, right, fwd:0, yaw:0, pitch:0, buttons:0}]);
    m.step();
  };
  step(); step();
  assert.equal(lines.length, 4);
  const z = m.seats[seat].player.z;
  for (const [i, [,to]] of lines.entries()) {
    assert.ok(Math.abs(to.z-z-(i < 2 ? -.27 : .27)) < .001);
    assert.ok(Math.abs(to.x-(i % 2 ? .125 : -.125)) < .001);
  }
  const p = m.seats[seat].player;
  p.vx = p.vz = p.monowheel.speed = 0;
  for (let i = 0; i < 14; i++) step(1);
  assert.equal(lines.length, 2);
  m.seats[seat].player.onGround = false;
  m.seats[seat].player.y += 1;
  step();
  assert.equal(lines.length, 0);
});

test('chalk speed changes the powder, with a repeatable continuous core and bounded scattered edges', () => {
  const pixel = 2*PAINT_HALF/PAINT_SIZE;
  const stripe = speed => {
    const m = new BowlPaint();
    m.chalk({x:-.8,z:pixel/2},{x:.8,z:pixel/2},0x55df95,2,speed);
    return m;
  };
  const slow=stripe(1), fast=stripe(8), again=stripe(1);
  assert.deepEqual([...slow.tiles.keys()].map(id=>slow.packet(id)), [...again.tiles.keys()].map(id=>again.packet(id)));
  let flecks=0, gaps=0, changed=0;
  for(let i=-26;i<=26;i++) {
    const x=(i+.5)*pixel;
    const core=sample(slow,x,pixel/2);
    assert(core[3]>120 && core[1]>core[0] && core[1]>core[2]);
    for(let j=-7;j<=7;j++) {
      const z=(j+.5)*pixel, opacity=sample(slow,x,z)[3];
      if(Math.abs(j)===2 || Math.abs(j)===3) opacity ? flecks++ : gaps++;
      if(Math.abs(j)*pixel>.13) assert.equal(opacity,0);
      if(opacity!==sample(fast,x,z)[3]) changed++;
    }
  }
  assert(flecks>5 && gaps>flecks && changed>60, JSON.stringify({flecks,gaps,changed}));
});

test('landing on CLEAN erases the marble once and leaves platform paint in place', () => {
  const m = new Match();
  m.half = STAGE_HALF;
  m.setStageScheme('practice');
  m.setWalls([{ ...slabOf(STAGE_HALF), ship:false }, ...stageFurnitureBoxes().filter(b => b.fixture === 'cleanPad')]);
  m.bowlPaint = new BowlPaint();
  m.platformPaint = new BowlPaint(true);
  const seat = m.join();
  Object.assign(m.seats[seat].player, { x:CLEAN_PAD.x, z:CLEAN_PAD.z, y:CFG.eyeHeight + CLEAN_PAD.height + 1,
    vy:-1, vx:0, vz:0, onGround:false, sitting:false, skyEntry:false });
  m.bowlPaint.blood(0, 0, .5, 1);
  m.bowlPaint.weather();
  m.platformPaint.blood(0, 0, .5, 1);
  for (let i=0; i<60; i++) m.step();
  assert.equal(m.bowlPaint.epoch, 1);
  assert.equal(m.bowlPaint.tiles.size, 0);
  assert(m.platformPaint.tiles.size > 0);
  m.bowlPaint.blood(0, 0, .5, 1);
  for (let i=0; i<10; i++) m.step();
  assert(m.bowlPaint.tiles.size > 0, 'standing still on CLEAN allows new marks');
});

test('spray is visible immediately, builds up and yields to server tiles or a wash',()=>{
  const room=new BowlPaint(), local=new LocalBowlPaint(), uploads=new BowlUploads();
  const p={x:0,y:0,z:0}, pink=0xff167d;
  const writes=[];
  const draw=()=>uploads.update(local,(x,z,bytes)=>writes.push(bytes));
  local.preview(0,p,pink,11,3);
  draw();
  assert.ok(writes.length>0 && writes.every(bytes=>bytes.some(Boolean)));
  const first=sample(local,0,0)[3];
  assert.ok(first>160);
  local.preview(65,p,pink,18,3);
  assert.ok(sample(local,0,0)[3]>first);
  assert.equal(local.revision,0);
  room.spray(null,p,pink,8,3);
  for (const id of room.tiles.keys()) assert.ok(local.apply(room.packet(id)));
  assert.deepEqual(sample(local,0,0),sample(room,0,0));
  local.preview(150,p,pink,19,3);
  for (const id of room.tiles.keys()) assert.equal(local.apply(room.packet(id)),false);
  local.expire(1750);
  assert.equal(local.pending.size,0);
  assert.deepEqual(sample(local,0,0),sample(room,0,0));
  local.preview(1810,{...p,x:3},pink,20,3);
  draw();
  local.expire(3400);
  writes.length=0;
  draw();
  assert.ok(writes.some(bytes=>!bytes.some(Boolean)));
  assert.equal(sample(local,3,0)[3],0);
  local.preview(3500,p,pink,21,3);
  local.clear();
  local.expire(6000);
  assert.equal(local.tiles.size,0);
});

test('live strokes blend once over confirmed pixels while a local pass is pending', () => {
  const room = new BowlPaint(), local = new LocalBowlPaint(), messages = [];
  const point = {x:0, z:11.7, pressure:.85};
  room.onStroke = (stroke, before, revision) => {
    const ids = before.map(([id]) => id);
    messages.push(JSON.parse(JSON.stringify({stroke, ids, revision})));
  };
  const compare = () => {
    assert.equal(local.tiles.size, room.tiles.size);
    for (const [id, tile] of room.tiles) {
      assert.equal(local.tiles.get(id).rev, tile.rev);
      assert.deepEqual(local.tiles.get(id).bytes, tile.bytes);
    }
  };
  room.spray(null, point, 0xff0000, 11, 4);
  local.applyStroke(messages[0]);
  compare();
  const old = [...room.tiles.keys()].map(id => room.packet(id));
  local.preview(10, point, 0x22ff00, 42, 2, 7);
  const visible = sample(local, point.x, point.z);
  room.chalk(undefined, point, 0x3333ff, 3, 2, .4);
  local.applyStroke({...messages[1], ack:6});
  assert.deepEqual(sample(local, point.x, point.z), visible);
  room.spray(null, point, 0x22ff00, 43, 2);
  local.applyStroke({...messages[2], ack:7});
  assert.equal(local.pending.size, 0);
  compare();
  local.restore(old);
  for (const message of messages) local.applyStroke(message);
  compare();
  room.weather();
  local.applyWash({revision:room.revision, ids:[...room.wash.before.keys()]});
  room.spray(point, {...point, x:.6}, 0xaa4411, 55, 4);
  local.applyStroke(messages[3]);
  compare();
});

test('live chalk keeps platform coordinates flat at the edge of the map', () => {
  const room = new BowlPaint(true), local = new BowlPaint(true);
  room.onStroke = (stroke, before, revision) => {
    local.applyStroke({stroke, ids:before.map(([id]) => id), revision});
  };
  room.chalk({x:0,z:12}, {x:.4,z:12.3}, 0xff3040, 4, 3, .7, .2);
  assert.ok(local.tiles.size);
  assert.equal(local.tiles.size, room.tiles.size);
  for (const id of room.tiles.keys()) assert.deepEqual(local.packet(id), room.packet(id));
});
