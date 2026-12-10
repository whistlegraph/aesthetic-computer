// 🪞 The hall of mirrors (mirrors.mjs): a partition north of the origin's
// neighbourhood. Its cells unfold the box exactly, a round through a pane
// breaks it and ricochets off the wall behind, the glass heals, and the shards
// fall, skitter and lie still.
import test from 'node:test';
import assert from 'node:assert/strict';
import { roofBoxes, halfOf, placeFor, worldPlace, spawn, move } from '../world.mjs';
import { fromWord, key } from '../lattice.mjs';
import { clearOfOrigin, partition } from '../partitions.mjs';
import { rackFor } from '../armory.mjs';
import { Match } from '../match.mjs';
import { MIRRORS_ROOM, MIRRORS_WORDS, HALL, PANES, HEAL, paneAt, hallCells, hallBoxes, mirrorsSpawn, shardsFrom, stepShards, shardMesh, paintHallInside, paintHallOutside, paintBroken } from '../mirrors.mjs';
import { Projector } from '../project.mjs';

test('the hall is a partition of its own, by its numbers and its words, clear of the origin', () => {
  assert.equal(MIRRORS_ROOM, 'c0x0y0z4');
  assert.equal(worldPlace(MIRRORS_ROOM), false);
  for (const one of [true, false]) {
    assert.equal(placeFor(key(fromWord('0,0,4')), one), MIRRORS_ROOM);
    for (const w of MIRRORS_WORDS) assert.equal(placeFor(w, one), MIRRORS_ROOM, w);
  }
  assert.ok(clearOfOrigin(partition('mirrors').cube));
  const fixed = roofBoxes(halfOf(MIRRORS_ROOM), MIRRORS_ROOM);
  for (const b of hallBoxes()) assert.ok(fixed.includes(b));
  assert.ok(fixed.some((b) => b.slab), 'it stands on its block');
  assert.ok(rackFor(MIRRORS_ROOM).some((o) => o.item === 'shoot' && !o.auto && !o.scatter && !o.rail && o.shelf === HALL.plinth.tall), 'a pistol on the plinth');
});

test('every pane is found where it is, and nowhere else', () => {
  assert.equal(PANES.length, 2 * 2 * (HALL.cols.x + HALL.cols.z));
  PANES.forEach((q, i) => {
    const mid = (q.a0 + q.a1) / 2, y = (q.y0 + q.y1) / 2;
    assert.equal(paneAt(q.axis === 'x' ? { x: q.at, y, z: mid } : { x: mid, y, z: q.at }), i);
  });
  assert.equal(paneAt({ x: 0, y: 1, z: 0 }), -1);
  assert.equal(paneAt({ x: -3, y: 0.05, z: 0 }), -1, 'the steel at the foot is not glass');
});

test('the cells unfold the box: a mirror between two cells puts each point at its reflection', () => {
  const cells = hallCells(3);
  assert.equal(cells.length, 24);
  assert.equal(cells[0].n, 1);
  // The cell across the east wall (x = 3): a point at x is seen at 6 - x, turned over.
  const east = cells.find((c) => c.ox === HALL.wide && c.oz === 0);
  assert.deepEqual([east.sx, east.sz], [-1, 1]);
  for (const x of [-2.5, 0, 1.2]) assert.equal(east.ox + east.sx * x, 2 * (HALL.wide / 2) - x);
  // Two bounces east, not turned over; one north and one east, turned over both ways (a half turn).
  const two = cells.find((c) => c.ox === 2 * HALL.wide && c.oz === 0), corner = cells.find((c) => c.ox === HALL.wide && c.oz === HALL.long);
  assert.deepEqual([two.sx, two.sz, corner.sx, corner.sz], [1, 1, -1, -1]);
  assert.ok(two.dim < east.dim && east.dim < 1);
});

test('a projector drawing through a cell draws the mirror image', () => {
  const tris = [];
  const scene = { vertices: new Float32Array(1 << 16), triangleCount: 0, maxTriangles: 1000 };
  const p = new Projector(scene);
  p.eye = { x: 0, y: 1, z: 0 }; p.forward = [1, 0, 0]; p.right = [0, 0, -1]; p.up = [0, 1, 0]; p.sx = 1; p.sy = 1;
  // Where a point at (1, 1, 0.5) lands on the screen through the east cell: as the point (5, 1, 0.5) does.
  const at = (vertex) => { const m = p.modelToView; return [m[0] * vertex[0] + m[1] * vertex[1] + m[2] * vertex[2] + m[3], m[4] * vertex[0] + m[5] * vertex[1] + m[6] * vertex[2] + m[7], m[8] * vertex[0] + m[9] * vertex[1] + m[10] * vertex[2] + m[11]]; };
  const tri = new Float32Array([0, 0, 0, 1, 1, 1, 0.1, 0, 0, 1, 1, 1, 0, 0.1, 0, 1, 1, 1]);
  p.reflect = { ox: 6, oz: 0, sx: -1, sz: 1 };
  try { p.draw(tri, 1, 1, 0.5, 0.4); } catch {}
  const mirrored = at([0.3, 0, 0]);
  p.reflect = null;
  try { p.draw(tri, 5, 1, 0.5, -0.4); } catch {}
  const plain = at([-0.3, 0, 0]);
  for (let k = 0; k < 3; k++) assert.ok(Math.abs(mirrored[k] - plain[k]) < 1e-9, `${mirrored} vs ${plain}`);
  void tris;
});

test('a round through a pane breaks it and is spent; through the hole it ricochets; the glass heals', () => {
  const m = new Match();
  m.setWalls(roofBoxes(halfOf(MIRRORS_ROOM), MIRRORS_ROOM));
  const events = [];
  m.emit = (type, fields) => events.push({ type, ...fields });
  m.bullets.push({ x: 0, y: 1, z: -3, vx: 0, vy: 0, vz: 60, owner: 0, born: 0, safeUntil: 0, bounces: 0 });
  for (let t = 0; t < 20; t++) { m.tick++; m.stepBullets(); }
  const glass = events.find((e) => e.type === 'glass');
  assert.ok(glass, 'a pane broke: ' + JSON.stringify(events.map((e) => e.type)));
  const q = PANES[glass.pane];
  assert.equal(q.axis, 'z'); assert.equal(q.at, HALL.long / 2);
  assert.ok(!m.bullets.length && !events.some((e) => e.type === 'ricochet'), 'spent in the wall behind it: one round, one pane');
  assert.deepEqual(m.snapshot().glass, [glass.pane]);
  // A second round at the same place: the glass is gone, so it ricochets off the wall.
  m.bullets.push({ x: 0, y: 1, z: -3, vx: 0, vy: 0, vz: 60, owner: 0, born: m.tick, safeUntil: 0, bounces: 0 });
  for (let t = 0; t < 8; t++) { m.tick++; m.stepBullets(); }
  assert.ok(events.some((e) => e.type === 'ricochet'), 'off the bare wall');
  m.tick += HEAL * 60 + 1; m.stepBullets();
  assert.deepEqual(m.snapshot().glass, [], 'whole again');
});

test('a body in the hall stays in it', () => {
  const half = halfOf(MIRRORS_ROOM), fixed = roofBoxes(half, MIRRORS_ROOM);
  let p = { ...spawn(0, 1, half), ...mirrorsSpawn(0) };
  for (let i = 0; i < 400; i++) p = move(p, { yaw: 0, pitch: 0, fwd: 1, right: 0.3, buttons: 0 }, [], 0, fixed, false, null, half);
  assert.ok(Math.abs(p.x) < HALL.wide / 2 && Math.abs(p.z) < HALL.long / 2 && p.alive, JSON.stringify(p));
});

test('shards fly, fall, lie still on the floor, and shine', () => {
  const list = shardsFrom(5, { x: -3, y: 2, z: -1 }, { x: -1, y: 0, z: 0 }, 7);
  assert.ok(list.length > 10 && list.every((s) => s.x > -3));
  for (let t = 0; t < 600; t++) stepShards(list, 1 / 60);
  assert.ok(list.length && list.every((s) => s.still && Math.abs(s.x) < 3 && Math.abs(s.z) < 5 && s.y < 1), 'all down');
  for (const s of list) assert.ok(Math.abs(Math.cos(s.b)) < 1e-9, 'lying flat');
  const mesh = shardMesh(list, { eye: { x: 0, y: 1.7, z: 0 }, horizon: [0.8, 0.9, 1], zenith: [0.4, 0.6, 0.9], sun: { x: 0, y: 1, z: 0 } });
  assert.equal(mesh.length, list.length * 18);
  assert.ok(mesh.every(Number.isFinite));
});

test('the hall draws', () => {
  const count = (paint, ...args) => { let n = 0; paint({ box: () => n++, quad: () => n++, tri: () => n++ }, ...args); return n; };
  assert.ok(count(paintHallInside) > 60);
  assert.ok(count(paintHallOutside, [1, 2]) > PANES.length);
  assert.ok(count(paintBroken, 3) > 5);
});
