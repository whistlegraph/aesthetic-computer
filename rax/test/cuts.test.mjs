import test from 'node:test';
import assert from 'node:assert/strict';
import { Match } from '../match.mjs';
import { CFG, HZ, move, roofBoxes, spawn, STAGE, STAGE_HALF } from '../world.mjs';
import { CUT, carve, cutBox, cutMesh, cutsComing, cutsDone, drawCordon, holeAt } from '../cuts.mjs';

const volume = (boxes) => boxes.reduce((sum, b) => sum + (b.xMax - b.xMin) * (b.yMax - b.yMin) * (b.zMax - b.zMin), 0);

test('a cut is a fair box, from its middle and size or its six sides', () => {
  assert.deepEqual(cutBox({ x: 0, y: 1, z: -2, w: 4, h: 2, d: 6 }, 'a', 9), { id: 'a', at: 9, xMin: -2, xMax: 2, yMin: 0, yMax: 2, zMin: -5, zMax: 1 });
  assert.deepEqual(cutBox({ xMin: -1, xMax: 1, yMin: 0, yMax: 1, zMin: 2, zMax: 4 }, 'b', 0), { id: 'b', at: 0, xMin: -1, xMax: 1, yMin: 0, yMax: 1, zMin: 2, zMax: 4 });
  for (const bad of [null, {}, { x: 0, y: 0, z: 0, w: 0.1, h: 2, d: 2 }, { x: 500, y: 0, z: 0, w: 2, h: 2, d: 2 }, { x: NaN, y: 0, z: 0, w: 2, h: 2, d: 2 }]) assert.equal(cutBox(bad, 'x', 0), null);
});

test('carving takes just the cut out of a solid, keeps what it was, and opens the floor of the block', () => {
  const wall = { type: 'box', xMin: 0, xMax: 4, yMin: 0, yMax: 3, zMin: 0, zMax: 1, walk: 'rail' }, apart = { type: 'box', xMin: 20, xMax: 21, yMin: 0, yMax: 1, zMin: 0, zMax: 1 };
  const slab = { type: 'box', slab: true, round: 16, xMin: -16, xMax: 16, yMin: -1, yMax: 0, zMin: -16, zMax: 16 }, sea = { type: 'box', water: true, xMin: -9, xMax: 9, yMin: -9, yMax: 0, zMin: -9, zMax: 9 };
  const boxes = [slab, wall, apart, sea], cut = [cutBox({ xMin: 1, xMax: 2, yMin: 1, yMax: 2, zMin: -1, zMax: 2 }, 'a', 0)];
  const out = carve(boxes, cut), parts = out.filter(b => b.walk);
  assert.ok(Math.abs(volume(parts) - (12 - 1)) < 1e-9, 'the wall less the metre cut through it');
  assert.ok(parts.every(b => b.type === 'box' && b.walk === 'rail'));
  assert.ok(out.includes(apart) && out.includes(sea), 'a box the cut misses, and water, are left as they are');
  assert.equal(carve(boxes, cut), out, 'carved once for one set of cuts');
  assert.equal(carve(boxes, []), boxes);
  const holed = out.find(b => b.slab);
  assert.ok(holeAt(holed, 1.5, 0.5, 1.5) && !holeAt(holed, 1.5, 0.5, 0.5) && !holeAt(holed, 3, 0.5, 1.5) && !holeAt(slab, 1.5, 0.5, 1.5));
});

test('a body on the court falls through a cut under it, and one beside the cut stands', () => {
  const whole = roofBoxes(STAGE_HALF, STAGE), cut = [cutBox({ x: 6, y: 0, z: 6, w: 3, h: 6, d: 3 }, 'a', 0)], holed = carve(whole, cut);
  const stand = (walls, x) => {
    let p = { ...spawn(0), x, z: 6, y: 3, onGround: false };
    for (let tick = 0; tick < HZ * 2; tick++) p = move(p, { seq: tick, yaw: 0, pitch: 0, fwd: 0, right: 0, buttons: 0 }, [], tick / HZ, walls, false, null, STAGE_HALF);
    return p;
  };
  const on = stand(whole, 6), through = stand(holed, 6), beside = stand(holed, 9);
  assert.ok(on.onGround && beside.onGround && Math.abs(beside.y - on.y) < 0.5);
  assert.ok(!through.onGround || through.y < on.y - 1.5, `through the floor: ${through.y} against ${on.y}`);
  assert.ok(through.y < on.y - 1.5);
});

test('the match warns of a cut, takes it at its tick, sends it, and puts it back', () => {
  const m = new Match();
  m.setWalls(roofBoxes(STAGE_HALF, STAGE));
  const whole = m.walls;
  assert.equal(m.cut({ x: 0, y: 0, z: 0, w: 0.1, h: 1, d: 1 }), null);
  const c = m.cut({ x: 6, y: 0, z: 6, w: 3, h: 6, d: 3 }, 0.5);
  assert.equal(c.at, m.tick + HZ / 2);
  assert.deepEqual(cutsComing(m.cuts, m.tick), [c]);
  assert.equal(m.walls, whole, 'warned of, not yet cut');
  for (let k = 0; k < HZ; k++) m.step();
  assert.deepEqual(cutsDone(m.cuts, m.tick), [c]);
  assert.ok(m.walls !== whole && holeAt(m.walls.find(b => b.slab), 6, 6, 0));
  assert.deepEqual(m.snapshot().cuts, [c]);
  assert.equal(m.uncut(c.id), 1);
  assert.equal(m.walls, whole);
  assert.equal(m.snapshot().cuts, undefined);
  for (let k = 0; k < CUT.most; k++) assert.ok(m.cut({ x: k, y: 0, z: 0, w: 1, h: 1, d: 1 }));
  assert.equal(m.cut({ x: 0, y: 0, z: 9, w: 1, h: 1, d: 1 }), null, 'no more than eight at once');
  assert.equal(m.uncut(), CUT.most);
});

test('what is drawn loses the faces and the part of a box inside a cut; the falling piece is just those; the cordon is twelve striped edges', () => {
  const drawn = () => { const list = []; return { list, tri: (...a) => list.push(['tri', ...a]), quad: (...a) => list.push(['quad', ...a]), box: (...a) => list.push(['box', ...a]) }; };
  const cut = [cutBox({ xMin: 0, xMax: 2, yMin: 0, yMax: 2, zMin: 0, zMax: 2 }, 'a', 0)];
  const paint = (mesh) => {
    mesh.tri([0.5, 1, 0.5], [1.5, 1, 0.5], [1, 1, 1.5], 7);
    mesh.tri([5, 1, 5], [6, 1, 5], [5, 1, 6], 7);
    mesh.quad([0.2, 1, 0.2], [1.8, 1, 0.2], [1.8, 1, 1.8], [0.2, 1, 1.8], 7);
    mesh.box(2, 1, 1, 4, 1, 1, 1, 2, 3); // x 0…4: half of it in the cut
    mesh.box(9, 9, 9, 1, 1, 1, 1, 2, 3);
  };
  const kept = drawn(), fell = drawn();
  paint(cutMesh(kept, cut)); paint(cutMesh(fell, cut, true));
  assert.deepEqual(kept.list.map(d => d[0]), ['tri', 'box', 'box']);
  assert.deepEqual(kept.list[1].slice(1), [3, 1, 1, 2, 1, 1, 1, 2, 3]);
  assert.deepEqual(fell.list.map(d => d[0]), ['tri', 'quad', 'box']);
  assert.deepEqual(fell.list[2].slice(1), [1, 1, 1, 2, 1, 1, 1, 2, 3]);
  const bars = drawn();
  drawCordon(bars, cut[0]);
  assert.equal(bars.list.length, 12 * 3);
  assert.ok(bars.list.every(([, x, y, z]) => x >= -0.1 && x <= 2.1 && y >= -0.1 && y <= 2.1 && z >= -0.1 && z <= 2.1));
});

test('a box put in is warned of, then stands: a body lands on its top, a cut goes through it, and undoing takes it out', async () => {
  const { withAdds, rebuilt, addBox } = await import('../cuts.mjs');
  const m = new Match();
  m.setWalls(roofBoxes(STAGE_HALF, STAGE));
  const whole = m.walls, a = m.add({ x: 6, y: 3, z: 0, w: 4, h: 0.4, d: 4, color: 0x336699 }, 0.5);
  assert.equal(a.id[0], 'a'); assert.equal(a.color, 0x336699);
  assert.equal(addBox({ x: 0, y: 0, z: 0, w: 2, h: 2, d: 2 }, 'a', 0).color, 0x8d9098);
  assert.equal(m.walls, whole, 'on its way, not yet there');
  assert.deepEqual(m.snapshot().adds, [a]);
  for (let k = 0; k < HZ; k++) m.step();
  const walls = m.walls;
  assert.equal(walls.filter(b => b.added === a.id).length, 2, 'the box and its top');
  let p = { ...spawn(0), x: 6, z: 0, y: 8, onGround: false };
  for (let tick = 0; tick < HZ * 2; tick++) p = move(p, { seq: tick, yaw: 0, pitch: 0, fwd: 0, right: 0, buttons: 0 }, [], tick / HZ, walls, false, null, STAGE_HALF);
  assert.ok(p.onGround && Math.abs(p.y - CFG.eyeHeight - 3.2) < 0.05, `stood on it: ${p.y}`);
  const cut = [cutBox({ x: 6, y: 3, z: 0, w: 1, h: 2, d: 1 }, 'c', 0)];
  assert.ok(rebuilt(whole, [a], cut).filter(b => b.added === a.id && !b.platform).length > 1, 'a cut goes through it');
  assert.equal(withAdds(whole, []), whole);
  assert.equal(m.uncut(a.id), 1);
  assert.equal(m.walls, whole);
});
