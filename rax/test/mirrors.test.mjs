// 🪞 The hall of mirrors (mirrors.mjs): in the main room, on the pavilion. Its cells unfold the box exactly, a round through a pane
// breaks it and ricochets off the wall behind, the glass heals, and the shards
// fall, skitter and lie still.
import test from 'node:test';
import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import { roofBoxes, halfOf, spawn, move, STAGE, BARE_STAGE } from '../world.mjs';
import { PAVILION, pavilionBoxes } from '../pavilion.mjs';
import { mirrorsPistol } from '../armory.mjs';
import { Match } from '../match.mjs';
import { HALL, PANES, HEAL, paneAt, hallCells, hallBoxes, hallHides, eyeInHall, shardsFrom, stepShards, shardMesh, paintHallInside, paintHallOutside, paintBroken } from '../mirrors.mjs';
import { Projector } from '../project.mjs';

const H = { x: HALL.x, y: HALL.y, z: HALL.z }; // the hall's floor's middle
// (Under the test runner the stage is the old full one, without the pavilion: its solids, and the hall's, are added here as the bare stage has them.)
const stageSolids = () => BARE_STAGE ? roofBoxes(halfOf(STAGE), STAGE) : [...roofBoxes(halfOf(STAGE), STAGE), ...pavilionBoxes(), ...hallBoxes()];

test('the hall stands in the main room, on the pavilion, with a pistol on its plinth and a door to the bowl', () => {
  assert.deepEqual([HALL.x, HALL.y, HALL.z], [PAVILION.x, PAVILION.y, PAVILION.z]);
  assert.ok(Math.hypot(HALL.wide / 2, HALL.long / 2) < PAVILION.r, 'on the disc');
  // The bare stage (what is served) has the hall's solids, as a process outside the test runner sees it.
  const env = { ...process.env }; delete env.NODE_TEST_CONTEXT;
  const probe = spawnSync(process.execPath, ['--input-type=module', '-e', `import { roofBoxes, halfOf, STAGE } from ${JSON.stringify(new URL('../world.mjs', import.meta.url).href)}; import { hallBoxes } from ${JSON.stringify(new URL('../mirrors.mjs', import.meta.url).href)}; const f = roofBoxes(halfOf(STAGE), STAGE); console.log(hallBoxes().every((b) => f.includes(b)))`], { env, encoding: 'utf8' });
  assert.equal(probe.stdout.trim(), 'true', probe.stderr);
  const o = mirrorsPistol();
  assert.ok(o.item === 'shoot' && !o.auto && !o.scatter && !o.rail && Math.abs(o.shelf - (HALL.y + HALL.plinth.tall)) < 1e-6 && o.x === H.x && o.z === H.z, 'a pistol on the plinth');
  const door = PANES.filter((q) => q.door);
  assert.equal(door.length, 2);
  assert.ok(door.every((q) => q.at === H.z + HALL.long / 2), 'in the north wall, the one facing the bowl');
});

test('a label is hidden by the hall\'s walls, not by the air over them', () => {
  const inside = { x: H.x, y: H.y + 1.5, z: H.z }, out = { x: H.x + 6, y: H.y + 1.5, z: H.z };
  assert.ok(hallHides(inside, out));
  assert.ok(!hallHides({ ...inside, z: H.z + 1 }, { ...inside, z: H.z - 1 }));
  assert.ok(!hallHides({ ...out, y: H.y + 9 }, inside), 'seen from high over the top');
  assert.ok(eyeInHall(inside) && !eyeInHall(out) && !eyeInHall({ ...inside, y: H.y + 4 }));
});

test('every pane is found where it is, and nowhere else', () => {
  assert.equal(PANES.length, 2 * 2 * (HALL.cols.x + HALL.cols.z));
  PANES.forEach((q, i) => {
    const mid = (q.a0 + q.a1) / 2, y = (q.y0 + q.y1) / 2;
    assert.equal(paneAt(q.axis === 'x' ? { x: q.at, y, z: mid } : { x: mid, y, z: q.at }), q.door ? -1 : i);
  });
  assert.equal(paneAt({ x: H.x, y: H.y + 1, z: H.z }), -1);
  assert.equal(paneAt({ x: H.x - 3, y: H.y + 0.05, z: H.z }), -1, 'the steel at the foot is not glass');
});

test('the cells unfold the box: a mirror between two cells puts each point at its reflection', () => {
  const cells = hallCells(3);
  assert.equal(cells.length, 24);
  assert.equal(cells[0].n, 1);
  // The cell across the east wall (x = H.x + 3): a point at x is seen at its reflection in that wall, turned over.
  const at = (c, x, z) => [c.ox + c.sx * x, c.oz + c.sz * z];
  const east = cells.find((c) => c.sx === -1 && c.sz === 1 && at(c, H.x, H.z)[0] === H.x + HALL.wide);
  for (const x of [-2.5, 0, 1.2]) assert.equal(at(east, H.x + x, H.z)[0], 2 * (H.x + HALL.wide / 2) - (H.x + x));
  assert.equal(at(east, H.x, H.z + 1)[1], H.z + 1);
  // Two bounces east, not turned over; one north and one east, turned over both ways (a half turn).
  const two = cells.find((c) => c.sx === 1 && c.sz === 1 && at(c, H.x, H.z)[0] === H.x + 2 * HALL.wide && at(c, H.x, H.z)[1] === H.z);
  const corner = cells.find((c) => c.sx === -1 && c.sz === -1 && at(c, H.x, H.z)[0] === H.x + HALL.wide && at(c, H.x, H.z)[1] === H.z + HALL.long);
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

test('a round through a pane breaks it and is spent; through the hole it flies on out; the glass heals', () => {
  const m = new Match();
  m.half = halfOf(STAGE); m.slab = true;
  m.setWalls(stageSolids());
  const events = [];
  m.emit = (type, fields) => events.push({ type, ...fields });
  m.bullets.push({ x: H.x - 1.8, y: H.y + 1, z: H.z + 3, vx: 0, vy: 0, vz: 60, owner: 0, born: 0, safeUntil: 0, bounces: 0 });
  for (let t = 0; t < 20; t++) { m.tick++; m.stepBullets(); }
  const glass = events.find((e) => e.type === 'glass');
  assert.ok(glass, 'a pane broke: ' + JSON.stringify(events.map((e) => e.type)));
  const q = PANES[glass.pane];
  assert.equal(q.axis, 'z'); assert.equal(q.at, H.z + HALL.long / 2); assert.ok(!q.door);
  assert.ok(!m.bullets.length && !events.some((e) => e.type === 'ricochet'), 'spent in the wall behind it: one round, one pane');
  assert.deepEqual(m.snapshot().glass, [glass.pane]);
  // A second round at the same place: the glass is gone and nothing is behind it, so it flies on out of the hall.
  m.bullets.push({ x: H.x - 1.8, y: H.y + 1, z: H.z + 3, vx: 0, vy: 0, vz: 60, owner: 0, born: m.tick, safeUntil: 0, bounces: 0 });
  for (let t = 0; t < 8; t++) { m.tick++; m.stepBullets(); }
  assert.ok(!events.some((e) => e.type === 'ricochet') && events.filter((e) => e.type === 'glass').length === 1, 'no wall, no second pane');
  assert.ok(!m.bullets.length || m.bullets.every((b) => b.z > H.z + HALL.long / 2 + HALL.back), 'out through the hole: ' + JSON.stringify(m.bullets.map((b) => b.z)));
  m.tick += HEAL * 60 + 1; m.stepBullets();
  assert.deepEqual(m.snapshot().glass, [], 'whole again');
});

test('a body in the hall meets its walls, and leaves by the door; its safety is off there only', () => {
  const half = halfOf(STAGE), fixed = stageSolids();
  const start = (yaw) => ({ ...spawn(0, 1, half), x: H.x, y: H.y + 1.7, z: H.z + 2, vx: 0, vy: 0, vz: 0, yaw });
  let p = start(90);
  for (let i = 0; i < 300; i++) p = move(p, { yaw: 90, pitch: 0, fwd: 1, right: 0, buttons: 0 }, [], 0, fixed, false, null, half);
  assert.ok(Math.abs(p.x - H.x) < HALL.wide / 2 && p.y > H.y, 'stopped by a long wall: ' + JSON.stringify([p.x, p.y, p.z]));
  p = start(0);
  const north = (yaw) => { for (let i = 0; i < 200; i++) p = move(p, { yaw, pitch: 0, fwd: 1, right: 0, buttons: 0 }, [], 0, fixed, false, null, half); };
  north(0); if (!(p.z > H.z + HALL.long / 2)) { p = start(180); north(180); }
  assert.ok(p.z > H.z + HALL.long / 2 + 0.3, 'out through the door: ' + JSON.stringify([p.x, p.y, p.z]));
  const m = new Match();
  m.half = halfOf(STAGE);
  m.setWalls(fixed);
  m.seats[0] = { player: { x: H.x, y: H.y, z: H.z + 1, alive: true, seat: 0 } };
  m.seats[1] = { player: { x: 0, y: 0, z: 0, alive: true, seat: 1 } };
  assert.ok(!m.gunSafeFor(0), 'in the hall');
  assert.equal(m.gunSafeFor(1), m.gunSafe, 'on the stage, as before');
});

test('shards fly, fall, lie still on the floor, and shine', () => {
  const list = shardsFrom(5, { x: H.x - 3, y: H.y + 2, z: H.z - 1 }, { x: -1, y: 0, z: 0 }, 7);
  assert.ok(list.length > 10 && list.every((s) => s.x > H.x - 3));
  for (let t = 0; t < 600; t++) stepShards(list, 1 / 60);
  assert.ok(list.length && list.every((s) => s.still && Math.abs(s.x - H.x) < 3 && Math.abs(s.z - H.z) < 5 && s.y < H.y + 1), 'all down');
  for (const s of list) assert.ok(Math.abs(Math.cos(s.b)) < 1e-9, 'lying flat');
  const mesh = shardMesh(list, { eye: { x: H.x, y: H.y + 1.7, z: H.z }, horizon: [0.8, 0.9, 1], zenith: [0.4, 0.6, 0.9], sun: { x: 0, y: 1, z: 0 } });
  assert.equal(mesh.length, list.length * 18);
  assert.ok(mesh.every(Number.isFinite));
});

test('the hall draws', () => {
  const count = (paint, ...args) => { let n = 0; paint({ box: () => n++, quad: () => n++, tri: () => n++ }, ...args); return n; };
  assert.ok(count(paintHallInside) > 60);
  assert.ok(count(paintHallOutside, [1, 2]) > PANES.length);
  assert.ok(count(paintBroken, 3) > 5);
});
