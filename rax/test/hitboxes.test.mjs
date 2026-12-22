import test from 'node:test';
import assert from 'node:assert/strict';
import { Match, HEAD } from '../match.mjs';
import { HZ, CFG, bodyBox, wallsOf, cityBoxes, rayBox, moteBlocked, spawn } from '../world.mjs';
import { MoteGrid } from '../air.mjs';
import { objectBoxes } from '../objects.mjs';
import { ENEMIES } from '../enemies.mjs';
import { rackFor } from '../armory.mjs';
import { PICKUP, WATCHER, KINDS, biteReach, headRadius, cube, still, moving, lines } from '../hitboxes.mjs';

// 🔲 What the debugging layer draws is what the room's sums use: each test here sets the drawn shape against the room itself.
const box = ({ xMin, xMax, yMin, yMax, zMin, zMax }) => ({ xMin, xMax, yMin, yMax, zMin, zMax });
test('water without side faces cannot hide the next screen along a ray', () => {
  const eye={x:0,y:1,z:0}, look={x:.6,y:0,z:.8};
  const pool={water:true,yMin:-2,yMax:2};
  const panel={xMin:1,xMax:4,yMin:0,yMax:2,zMin:2,zMax:3};
  assert.equal(rayBox(eye,look,pool), Infinity);
  assert.equal(Math.min(...[pool,panel].map(b=>rayBox(eye,look,b))), 2.5);
});

test('a wind streak stops at a thin wall or a player even when both ends are clear', () => {
  const wind={x:10,y:0,z:0}, t=.16;
  const wall={xMin:0,xMax:.03,yMin:0,yMax:2,zMin:-1,zMax:1};
  assert.ok(moteBlocked(.8,1,0,wind,t,[wall]));
  assert.ok(moteBlocked(-.8,1,0,{...wind,x:-10},t,[wall]));
  assert.ok(!moteBlocked(.8,2.1,0,wind,t,[wall]));
  assert.ok(!moteBlocked(2,1,0,wind,t,[wall]));
  assert.ok(!moteBlocked(.8,1,0,{x:10,y:8,z:0},t,[{...wall,yMin:.9}]));
  assert.ok(moteBlocked(.8,1,0,wind,t,[bodyBox({x:0,y:CFG.eyeHeight,z:0})]));
});

test('wind grid follows a whole trail through cells and clears the previous view', () => {
  const grid = new MoteGrid(moteBlocked);
  const stops = [
    { xMin:0, xMax:.03, yMin:0, yMax:2, zMin:-1, zMax:1 },
    { xMin:-22, xMax:22, yMin:1, yMax:3, zMin:6, zMax:6.1 },
    { xMin:17, xMax:21, yMin:0, yMax:2, zMin:12, zMax:19 },
  ];
  const trails = [
    [-10, 1, -10, 10, 1, 10], [10, 1, 10, -10, 1, -10],
    [0, 1, 0, 0, 1, 0], [0, 3, 0, 0, 3, 0],
    [-16, 1, 4, -16, 1, 7], [24, 1, 15, 16, 1, 15],
    [8, 1, 1, 8, 1, 5], [12, 4, 12, 12, 4, -12],
  ];
  for (const center of [0, 3.25, -6]) {
    grid.reset(center, -center);
    assert.equal(grid.blocked(0, 1, 0, { x:0, y:0, z:0 }, .16), false);
    for (const box of stops) grid.add(box);
    for (const [x, y, z, a, b, c] of trails) {
      const wind = { x:(x-a)/.16, y:(y-b)/.16, z:(z-c)/.16 };
      assert.equal(grid.blocked(x, y, z, wind, .16), moteBlocked(x, y, z, wind, .16, stops));
    }
  }
});

const stage = () => {
  const m = new Match(), seat = m.join();
  m.waves = true; m.random = () => 0.25;
  m.setObjects([{ ...rackFor('origin')[0], x: 0, z: 0, shelf: 0 }]);
  Object.assign(m.seats[seat].player, { x: 0, z: 0 });
  return { m, seat };
};

test('a head is drawn the size the room meets a round at: every kind, and a boss at each stage', () => {
  const { m, seat } = stage();
  for (let k = 0; k < 4 * HZ && !m.heads.length; k++) m.step();
  const plain = m.heads[0];
  assert.ok(plain && !plain.kind, 'a plain red head, with no size of its own');
  const far = () => Object.assign(m.seats[seat].player, { x: -9, z: -9, alive: true, health: 100 });
  const made = [{ ...plain, id: 'head-p', x: 5, y: 4, z: 5 }];
  for (const rec of Object.values(ENEMIES)) {
    if (rec.id === 'head') continue;
    const at = { x: 5 - made.length * 4, y: 6, z: 9, vx: 0, vy: 0, vz: 0 };
    if (rec.stages) rec.stages.forEach((st, stage) => made.push({ ...plain, ...at, y: 6 + stage * 5, id: `head-${rec.id}-${stage}`, boss: true, kind: rec.id, stage, r: st.r, hp: st.hp, max: st.hp, move: st.move, speed: st.speed }));
    else made.push({ ...plain, ...at, id: `head-${rec.id}`, kind: rec.id, tier: rec.tier, r: rec.r, pace: rec.pace || 1, move: rec.move, shots: rec.hp, max: rec.hp });
  }
  m.heads = made; m.headsOwed = 0; m.headQueue = [];
  far(); m.step();
  assert.equal(m.heads.length, made.length);
  m.aimHeads();
  const told = m.snapshot().heads, drawn = moving({ heads: told, time:m.tick/HZ });
  m.heads.forEach((h, n) => {
    const [, , , , , kind, stage] = told[n];
    assert.equal(headRadius(kind, stage), h.r || HEAD.r, `${h.id}: its size`);
    assert.equal(biteReach({ r: kind ? headRadius(kind, stage) : 0, boss: !!h.boss }), biteReach(h), `${h.id}: how near it bites`);
    // (A snapshot says where a head is to the centimetre, so its box is the room's to within that. The room makes each head's box where the head is as a tick begins: the one it makes next is the one set against here.)
    const shape = drawn.filter((s) => s.kind === 'head')[n], bite = drawn.filter((s) => s.kind === 'bite')[n], next = h.box;
    if (h.boss) assert.ok(shape.mesh?.length);
    for (const k of Object.keys(next)) assert.ok(Math.abs(shape[k] - next[k]) <= (h.boss?.015:.0051), `${h.id}: ${k}`);
    assert.equal(bite.ball, biteReach(h));
  });
  assert.equal(HEAD.r, ENEMIES.head.r); assert.equal(biteReach(plain), HEAD.bite);
});

test('a body is drawn as the box a round is tested against, and not from inside it', () => {
  const p = { ...spawn(0), x: 2, z: -3 }, shapes = moving({ players: [p, null, { ...p, alive: false }] });
  assert.deepEqual(shapes.map((s) => s.kind), ['body', 'hull']);
  assert.deepEqual(box(shapes[0]), bodyBox(p));
  assert.deepEqual(box(shapes[1]), { xMin: p.x - CFG.playerRadius, xMax: p.x + CFG.playerRadius, yMin: p.y, yMax: p.y, zMin: p.z - CFG.playerRadius, zMax: p.z + CFG.playerRadius });
  assert.deepEqual(moving({ players: [p], from: { x: p.x, y: p.y, z: p.z } }), [], 'seen from its own eye, it is left out');
  assert.equal(moving({ players: [p], from: { x: p.x + 3, y: p.y, z: p.z } }).length, 2);
  // A round that just meets the drawn box meets the room's, and one just past it does not.
  const d = { x: 0, y: 0, z: 1 }, edge = shapes[0].xMax;
  assert.ok(rayBox({ x: edge - 0.001, y: p.y, z: p.z - 5 }, d, bodyBox(p), 10) < 10);
  assert.equal(rayBox({ x: edge + 0.001, y: p.y, z: p.z - 5 }, d, bodyBox(p), 10), Infinity);
});

test('a thing lying loose is ringed at the distance it is taken up from', () => {
  const gun = { id: 'g', x: 0, z: 0, item: 'shoot', geometry: { name: 'Gun', boxes: [{ x: 0, y: 0.2, z: 0, w: 0.2, h: 0.2, d: 0.6 }] } };
  const near = (off) => {
    const m = new Match(), seat = m.join();
    m.setObjects([gun]);
    Object.assign(m.seats[seat].player, { x: PICKUP.reach + off, z: 0 });
    const ring = moving({ items: m.snapshot().items }).find((s) => s.kind === 'pickup');
    assert.deepEqual([ring.ring, ring.x, ring.z], [PICKUP.reach, 0, 0]);
    m.step();
    return m.snapshot().items[0].holder;
  };
  assert.equal(near(-0.01), 0, 'just inside the ring: taken');
  assert.equal(near(0.01), -1, 'just outside: not');
  assert.deepEqual(moving({ items: [{ id: 'g', x: 0, y: 0, z: 0, holder: 2 }, { id: 'h', x: 0, y: PICKUP.under, z: 0, holder: -1 }] }), [], 'none round a thing in a hand, or one too high to take');
});

test('what stands still: the walls a side at a time, fixed boxes by what they are, built parts, a target as one box', () => {
  const scarecrow = { id: 's', x: 0, z: 6, target: true, geometry: { name: 'Scarecrow', boxes: [{ x: 0, y: 0.9, z: 0, w: 0.8, h: 1.8, d: 0.4 }, { x: 0, y: 1.5, z: 0, w: 1.6, h: 0.2, d: 0.2 }] } };
  const crate = { id: 'c', x: -4, z: 2, geometry: { name: 'Crate', boxes: [{ x: 0, y: 0.5, z: 0, w: 1, h: 1, d: 1 }] } };
  const objects = [scarecrow, crate], b = (extra) => ({ xMin: 1, xMax: 2, yMin: 0, yMax: 1, zMin: 1, zMax: 2, ...extra });
  const fixed = [b(), b({ platform: true }), b({ stair: true }), b({ ceiling: true }), b({ lift: true, platform: true }), { water: true, level: -8, bottom: -11 }, { ball: true, r: 5, x: 0, y: 30, z: 0 }];
  const shapes = still({ fixed, objects, half: 8, open: ['east'] });
  assert.equal(still({ fixed, objects, half: 8, open: shapes && ['east'] }) === shapes, false, 'a new list of sides is a new room');
  const open = ['east'], first = still({ fixed, objects, half: 8, open });
  assert.equal(still({ fixed, objects, half: 8, open }), first, 'the same list back while nothing changed');
  const of = (kind) => first.filter((s) => s.kind === kind);
  assert.deepEqual(of('wall').map(box), wallsOf(8).filter((_, k) => k !== 1).map(box), 'no wall on the side that leads on');
  assert.deepEqual([of('solid').length, of('ledge').length, of('ceiling').length], [1, 2, 1], 'the lift is not among what stands still, nor the water (no box)');
  assert.deepEqual(of('planet'), [{ kind: 'planet', ball: 5, x: 0, y: 30, z: 0 }]);
  assert.deepEqual(of('object').map(box), objectBoxes(objects, 0).map(box));
  const m = new Match(); m.setObjects(objects);
  assert.deepEqual(of('target').map(box), m.targets.map((t) => box(t.box)));
  assert.deepEqual(moving({ fixed }).map((s) => s.kind), ['ledge'], 'the lift is among what moves');
  // A platform's block: no walls round it; a disc is two rings, not its square.
  const slab = { xMin: -14, xMax: 14, yMin: -0.4, yMax: 0, zMin: -14, zMax: 14, slab: true };
  const roof = still({ fixed: [slab], half: 14 });
  assert.deepEqual(roof.filter((s) => s.kind !== 'city').map((s) => s.kind), ['slab']);
  assert.deepEqual(roof.filter((s) => s.kind === 'city').map(box), cityBoxes(14).map(box), 'round a roof, the buildings an enemy meets');
  assert.equal(first.some((s) => s.kind === 'city'), false, 'and nowhere else');
  assert.deepEqual(still({ fixed: [{ ...slab, round: 14 }], half: 14 }).filter((s) => s.kind !== 'city'), [{ kind: 'slab', ring: 14, x: 0, y: -0.4, z: 0 }, { kind: 'slab', ring: 14, x: 0, y: 0, z: 0 }]);
});

test('someone looking on is drawn the size a round meets them at', () => {
  const [w] = moving({ eyes: [{ x: 1, y: 5, z: 2 }] });
  assert.deepEqual(box(w), { xMin: 1 - WATCHER.half, xMax: 1 + WATCHER.half, yMin: 5 - WATCHER.tall, yMax: 5 + WATCHER.tall, zMin: 2 - WATCHER.half, zMax: 2 + WATCHER.half });
  assert.deepEqual(moving({ eyes: [{ x: 1, y: 5, z: 2 }], from: { x: 1, y: 5, z: 2 } }), []);
});

test('lines: a box is twelve edges, a flat one eight, a ring its chords, a ball three rings; far ones are left out', () => {
  const crate = { kind: 'solid', xMin: 0, xMax: 1, yMin: 0, yMax: 2, zMin: 0, zMax: 3 };
  const edges = lines([crate]);
  assert.equal(edges.length, 12);
  assert.ok(edges.every((e) => e[6] === KINDS.solid));
  assert.deepEqual(edges.map((e) => Math.hypot(e[3] - e[0], e[4] - e[1], e[5] - e[2])).sort(), [1, 1, 1, 1, 2, 2, 2, 2, 3, 3, 3, 3]);
  for (const e of edges) for (const [k, lo, hi] of [[0, 0, 1], [1, 0, 2], [2, 0, 3]]) assert.ok([lo, hi].includes(e[k]) && [lo, hi].includes(e[k + 3]), 'every end is a corner');
  assert.equal(lines([{ ...crate, yMax: 0 }]).length, 8);
  const ring = lines([{ kind: 'pickup', ring: 2, x: 1, y: 0.5, z: -1 }], { sides: 16 });
  assert.equal(ring.length, 16);
  for (const e of ring) { assert.ok(Math.abs(Math.hypot(e[0] - 1, e[2] + 1) - 2) < 1e-9); assert.equal(e[1], 0.5); }
  assert.ok(Math.abs(ring[0][3] - ring[1][0]) < 1e-9 && Math.abs(ring[15][3] - ring[0][0]) < 1e-9, 'end to end, and closed');
  const ball = lines([{ kind: 'bite', ball: 0.75, x: 0, y: 0, z: 0 }], { sides: 8 });
  assert.equal(ball.length, 24);
  for (const e of ball) assert.ok(Math.abs(Math.hypot(e[0], e[1], e[2]) - 0.75) < 1e-9);
  const eye = { x: 0, y: 0, z: -50 };
  assert.equal(lines([crate], { eye, far: 49 }).length, 0); assert.equal(lines([crate], { eye, far: 51 }).length, 12);
});

test('a gun leads a floating balloon like a moving enemy and a rail aims directly', () => {
  const m = new Match();
  m.balloons = { balls: [{ id: 7, x: 2, y: 2, z: 8, vx: 3, vy: 1, vz: 0 }] };
  const origin = { x: 0, y: 2, z: 0 }, facing = { x: 1, y: 0, z: 0 };
  const shot = m.lockAim('balloon:7', origin, facing, origin, 24);
  const rail = m.lockAim('balloon:7', origin, facing, origin, Infinity);
  assert(shot.x > rail.x && shot.y > rail.y);
  assert.equal(m.lockAim('balloon:8', origin, facing, origin, 24), null);
});
